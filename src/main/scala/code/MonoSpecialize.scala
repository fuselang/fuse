package code

import cats.data.State
import cats.implicits.*
import core.Bindings.*
import core.Context.*
import core.Desugar
import core.Desugar.{MethodNamePrefix, SelfTypeName}
import core.Instantiations
import core.Instantiations.{
  BindTypeSeparator,
  BindTypeSeparatorChar,
  Instantiation,
  Resolution
}
import core.Shifting.*
import core.TermFold
import core.Terms.*
import core.TypeChecker.*
import core.Types.*
import code.GrinUtils.{toContextState, toContextStateOption, getNameFromType}
import code.MonoTypes.*
import fuse.SpecializedMethodUtils
import parser.Info.Info
import parser.Info.UnknownInfo

object MonoSpecialize {

  case class ReplacementResult(binding: Binding, insts: List[Instantiation])

  case class SpecializationContext(
      parentTys: List[Type],
      specCtxLength: Int,
      shiftCtxLength: Int,
      specializedTerm: Term,
      regularTypeVarIndices: List[Int],
      deferredDataConstrSpecializations: Map[Instantiation, List[Type]],
      originalBindName: String,
      allBindNames: Set[String] = Set.empty,
      referenceBaseCtxLen: Option[Int] = None,
      typeParams: List[String] = Nil
  )

  case class DataConstrContext(
      regularTypeVarIndices: List[Int],
      regularCtxLen: Option[Int],
      numParentTypeParams: Int
  )

  /** Result of computing type variable indices from instantiations. */
  case class TypeVarInfo(
      regularTypeVarIndices: List[Int],
      regularCtxLen: Option[Int],
      numParentTypeParams: Int = 0
  )

  /** Unwrap a TermTAbs and substitute the type variable at index 0. When called
    * with more types than the term has outer TermTAbs wrappers (e.g. a
    * type-class default method body whose inst carries extra receiver-type
    * arguments beyond the term's actual TypeAbs depth), the extra types land
    * here and leave the term unchanged.
    */
  def specializeTerm(
      term: Term,
      typeVarIndex: Int,
      tyS: Type
  ): Term =
    term match {
      case TermTAbs(_, _, _, body) =>
        termSubstituteType(tyS, 0, body)
      case _ =>
        term
    }

  def hasNegativeTypeVarIndex(ty: Type): Boolean = ty match {
    case TypeVar(_, idx, _, _) => idx < 0
    case TypeApp(_, t1, t2)    =>
      hasNegativeTypeVarIndex(t1) || hasNegativeTypeVarIndex(t2)
    case TypeArrow(_, t1, t2) =>
      hasNegativeTypeVarIndex(t1) || hasNegativeTypeVarIndex(t2)
    case TypeAll(_, _, _, _, t) => hasNegativeTypeVarIndex(t)
    case _                      => false
  }

  def getTypeContextLength(ty: Type): Option[Int] = ty match {
    case TypeVar(_, _, n, _) => Some(n)
    case TypeApp(_, t1, t2)  =>
      getTypeContextLength(t1).orElse(getTypeContextLength(t2))
    case TypeArrow(_, t1, t2) =>
      getTypeContextLength(t1).orElse(getTypeContextLength(t2))
    case TypeAll(_, _, _, _, t) =>
      getTypeContextLength(t)
    case _ => None
  }

  def isTypeFullyResolved(
      ty: Type,
      numBinds: Int
  ): ContextState[Boolean] = ty match {
    case TypeVar(info, index, ctxLen, _) =>
      (index < 0) match {
        case true  => false.pure[ContextState]
        case false =>
          toContextStateOption(getBinding(info, index)).map {
            case Some(TypeAbbBind(_, _)) => true
            case Some(_)                 => false
            case None                    =>
              numBinds > 0 && (ctxLen.intValue - index) <= numBinds
          }
      }
    case _: TypeEVar =>
      false.pure[ContextState]
    case TypeApp(_, t1, t2) =>
      List(t1, t2).forallM(isTypeFullyResolved(_, numBinds))
    case TypeArrow(_, t1, t2) =>
      List(t1, t2).forallM(isTypeFullyResolved(_, numBinds))
    case _ => true.pure[ContextState]
  }

  def extractTypeVarIndices(ty: Type): List[Int] = ty match {
    case TypeVar(_, idx, _, _) => List(idx)
    case TypeApp(_, t1, t2)    =>
      extractTypeVarIndices(t1) ::: extractTypeVarIndices(t2)
    case TypeArrow(_, t1, t2) =>
      extractTypeVarIndices(t1) ::: extractTypeVarIndices(t2)
    case TypeAll(_, _, _, _, t) => extractTypeVarIndices(t)
    case _                      => Nil
  }

  def specializeType(ty: Type, tys: List[Type], ctxLength: Int): Type =
    tys.zipWithIndex.foldLeft(ty) {
      case (TypeAll(_, _, _, _, tyT), (tyS, _)) =>
        typeSubstituteTop(tyS, tyT)
      case (tyT: TypeVar, (tyS, idx)) =>
        tyS
      case (tyT @ TypeApp(info, ctor, param), (tyS, idx)) =>
        ctor match {
          case _: TypeId =>
            val paramIndices = extractTypeVarIndices(param)
            paramIndices.distinct.sorted.reverse.headOption match {
              case Some(c) => TypeApp(info, ctor, typeSubstitute(tyS, c, param))
              case None    => tyT
            }
          case _ =>
            val indices = extractTypeVarIndices(tyT).distinct.sorted.reverse
            indices.headOption match {
              case Some(c) => typeSubstitute(tyS, c, tyT)
              case None    => tyT
            }
        }
      case (tyT @ TypeArrow(_, _, _), (tyS, idx)) =>
        val indices = extractTypeVarIndices(tyT).distinct.sorted.reverse
        indices.headOption match {
          case Some(c) => typeSubstitute(tyS, c, tyT)
          case None    => tyT
        }
      case (tyT, _) if tyT.isPrimitive => tyT
      case (tyT, _)                    => tyT
    }

  def specializeInstTys(
      instTys: List[Type],
      parentTys: List[Type],
      ctxLength: Int,
      referenceTypeVarIndices: List[Int] = List(),
      referenceBaseCtxLen: Option[Int] = None,
      typeParams: List[String] = Nil
  ): List[Type] = {
    // NOTE: A type variable that refers to a type parameter by name is
    // replaced with the type argument at the position of that parameter.
    // The indices below are matched with the type arguments by the order
    // they're found in, which holds only when every type parameter is
    // mentioned.
    val namedParentTypes = typeParams.zip(parentTys).toMap
    // One tagged walk over instTys yields both views:
    //   - `instTypeVarPairs`: skips TypeApp constructor positions; used for
    //     the primary ordering.
    //   - `allInstTypeVarPairs`: includes TypeApp constructor positions;
    //     needed so the substitution mapping covers the receiver-type
    //     parameter in closure captures of type-class default method bodies
    //     where the receiver constructor itself is a type variable.
    val tagged = instTys.flatMap(collectTypeParamPairs(_))
    val instTypeVarPairs =
      tagged.collect { case (p, false) => p }.distinct
    val allInstTypeVarPairs = tagged.map(_._1).distinct
    referenceTypeVarIndices match {
      case Nil =>
        val allInstTypeVarIndices = instTypeVarPairs.map(_._1).distinct
        val allIndices = allInstTypeVarIndices.distinct.sorted.reverse
        val indexToParentType: Map[Int, Type] =
          allIndices.zipWithIndex.collect {
            case (tvIdx, parentPos) if parentPos < parentTys.length =>
              tvIdx -> parentTys(parentPos)
          }.toMap
        instTys.map(ty =>
          substituteTypeVarsWithMapping(ty, indexToParentType, namedParentTypes)
        )
      case refIndices =>
        // Primary: map TypeVars that normalize into refIndices (cross-capture-
        // context case — an inner closure nested inside a monadic
        // continuation needs this when its TypeVars carry a deeper ctxLen
        // than the bind's regular insts).
        // Fallback: rawIdx-based ordering for TypeVars that only appear in
        // `instTys` (receiver/type-parameter TypeVars in a type-class
        // default method's closure body). Both paths are necessary.
        val refIndexToPos = refIndices.zipWithIndex.toMap
        val instOwnIndices = instTypeVarPairs.map(_._1).distinct.sorted.reverse
        val instOwnIndexToPos = instOwnIndices.zipWithIndex.toMap
        val indexToParentType: Map[Int, Type] = allInstTypeVarPairs.flatMap {
          case (rawIdx, tvCtxLen) =>
            val normalizedIdx = referenceBaseCtxLen match {
              case Some(base) => rawIdx - (tvCtxLen - base)
              case None       => rawIdx
            }
            refIndexToPos
              .get(normalizedIdx)
              .flatMap(pos => parentTys.lift(pos).map(rawIdx -> _))
              .orElse {
                instOwnIndexToPos
                  .get(rawIdx)
                  .flatMap(pos => parentTys.lift(pos).map(rawIdx -> _))
              }
        }.toMap
        instTys.map(ty =>
          substituteTypeVarsWithMapping(ty, indexToParentType, namedParentTypes)
        )
    }
  }

  /** Collect `(idx, ctxLen)` pairs for every TypeVar in `ty`, tagged with
    * `inCtor = true` when the TypeVar appears in a TypeApp constructor
    * position. Constructor-position pairs are only relevant when the
    * constructor itself is a type parameter (e.g. a type-class default method
    * body where the receiver constructor is a type variable).
    */
  def collectTypeParamPairs(
      ty: Type,
      inCtor: Boolean = false
  ): List[((Int, Int), Boolean)] = ty match {
    case TypeVar(_, idx, n, _) =>
      List(((idx.intValue, n.intValue), inCtor))
    case TypeApp(_, t1, t2) =>
      collectTypeParamPairs(t1, true) ::: collectTypeParamPairs(t2, false)
    case TypeArrow(_, t1, t2) =>
      collectTypeParamPairs(t1, false) ::: collectTypeParamPairs(t2, false)
    case _ => Nil
  }

  def extractTypeParamPairs(ty: Type): List[(Int, Int)] =
    collectTypeParamPairs(ty).collect { case (p, false) => p }

  def substituteTypeVarsWithMapping(
      ty: Type,
      mapping: Map[Int, Type],
      named: Map[String, Type] = Map.empty
  ): Type = ty match {
    case TypeVar(_, idx, _, name) =>
      name
        .flatMap(named.get)
        .getOrElse(mapping.getOrElse(idx.intValue, ty))
    case TypeApp(info, t1, t2) =>
      TypeApp(
        info,
        substituteTypeVarsWithMapping(t1, mapping, named),
        substituteTypeVarsWithMapping(t2, mapping, named)
      )
    case TypeArrow(info, t1, t2) =>
      TypeArrow(
        info,
        substituteTypeVarsWithMapping(t1, mapping, named),
        substituteTypeVarsWithMapping(t2, mapping, named)
      )
    case _ => ty
  }

  def specializeDataConstrInstTys(
      dataConstrInst: Instantiation,
      parentTys: List[Type],
      ctxLength: Int,
      dataConstrCtx: DataConstrContext
  ): List[Type] = {
    val dataConstrCtxLen = dataConstrInst.tys.collectFirst { case tv: TypeVar =>
      tv.length.intValue
    }
    val contextShift = (dataConstrCtx.regularCtxLen, dataConstrCtxLen) match {
      case (Some(regLen), Some(dataConstrLen)) => dataConstrLen - regLen
      case _                                   => dataConstrInst.tys.length
    }
    val referenceIndices = dataConstrCtx.regularTypeVarIndices match {
      case Nil =>
        val typeVarIndices = dataConstrInst.tys.collect { case tv: TypeVar =>
          tv.index.intValue
        }
        typeVarIndices.headOption match {
          case Some(knownIdx) =>
            (0 until dataConstrCtx.numParentTypeParams)
              .map(i => knownIdx + (dataConstrCtx.numParentTypeParams - 1 - i))
              .toList
              .sorted
              .reverse
          case None => Nil
        }
      case indices => indices.map(_ + contextShift)
    }
    specializeInstTys(
      dataConstrInst.tys,
      parentTys,
      ctxLength,
      referenceIndices
    )
  }

  /** Resolve an abstract method ID containing "Self" to its concrete
    * counterpart. Returns it with the parent type the method is resolved for,
    * i.e. the instance type applied to its type arguments.
    */
  def resolveAbstractMethodId(
      instId: String,
      parentTys: List[Type],
      allBindNames: Set[String],
      typeParams: List[String]
  ): ContextState[(String, Option[Type])] = {
    val methodPrefix =
      instId.takeWhile(_ != BindTypeSeparatorChar) + BindTypeSeparator
    instId.contains(SelfTypeName) match {
      case true =>
        parentTys.headOption match {
          case None         => (instId, Option.empty[Type]).pure[ContextState]
          case Some(selfTy) =>
            for {
              selfTypeName <- getNameFromType(selfTy)
            } yield allBindNames
              .find(n =>
                n.startsWith(methodPrefix) && n.contains(
                  s"${BindTypeSeparator}$selfTypeName${BindTypeSeparator}"
                )
              )
              .map((_, Option(selfTy)))
              .getOrElse((instId, None))
        }
      case false =>
        // NOTE: A method called on a receiver whose type is a bounded type
        // parameter is named after that parameter, e.g. `!show#T`. The type
        // the parameter is specialized with is the one the method is
        // resolved for, whatever the other type arguments are.
        val receiverTy = typeParams.zip(parentTys).collectFirst {
          case (name, ty) if instId == methodPrefix + name => ty
        }
        receiverTy match {
          case None         => (instId, Option.empty[Type]).pure[ContextState]
          case Some(selfTy) =>
            for {
              tyName <- getNameFromType(selfTy)
            } yield allBindNames
              .find(_.startsWith(methodPrefix + tyName + BindTypeSeparator))
              .map((_, Option(selfTy)))
              .getOrElse((instId, None))
        }
    }
  }

  def resolveInstSpecialization(
      inst: Instantiation,
      ctx: SpecializationContext
  ): ContextState[Instantiation] =
    for {
      (concreteInstId, instanceTy) <- resolveAbstractMethodId(
        inst.i,
        ctx.parentTys,
        ctx.allBindNames,
        ctx.typeParams
      )
      specializedTys = (inst.r, inst.i == ctx.originalBindName) match {
        case (Resolution.DeferredDataConstr, _) =>
          ctx.deferredDataConstrSpecializations.getOrElse(inst, inst.tys)
        case (_, true) => ctx.parentTys
        case _         =>
          specializeInstTys(
            inst.tys,
            ctx.parentTys,
            ctx.specCtxLength,
            ctx.regularTypeVarIndices,
            ctx.referenceBaseCtxLen,
            ctx.typeParams
          )
      }
      ownTypeArity <- methodOwnTypeArity(concreteInstId)
      // NOTE: The instance method takes the type arguments of the instance
      // type first, e.g. `show` of `impl Show for Option[T]` resolved for
      // `Option[i32]` is specialized for `i32`. The instance type itself
      // isn't one of its type parameters, but it's collected with them when
      // a nested call is solved for it. It's dropped only as long as there
      // are more types than the method has type parameters of its own, as
      // one of those can be the instance type too.
      trimmedTys = (concreteInstId != inst.i, instanceTy) match {
        case (true, Some(ty)) =>
          val surplus = ownTypeArity
            .map(specializedTys.length - _)
            .getOrElse(specializedTys.length)
          Instantiations.typeArgs(ty) ++
            dropSurplus(specializedTys, ty, surplus)
        case _ => specializedTys
      }
      resolvedCls = (concreteInstId != inst.i) match {
        case true  => List()
        case false => inst.cls
      }
      n <- toContextState(
        Instantiation(concreteInstId, inst.term, trimmedTys, resolvedCls)
          .bindName()
      )
      tIdx <- State.inspect { (c: Context) => nameToIndex(c, n) }
      specializedDataConstrIdx <- inst.r match {
        case Resolution.DeferredDataConstr =>
          for {
            sn <- toContextState(
              Instantiation(inst.i, inst.term, specializedTys, inst.cls)
                .bindName()
            )
            idx <- State.inspect { (c: Context) => nameToIndex(c, sn) }
          } yield idx
        case _ => None.pure[ContextState]
      }
    } yield {
      val newR: Resolution = inst.r match {
        case Resolution.Closure            => Resolution.Closure
        case Resolution.DeferredDataConstr =>
          specializedDataConstrIdx match {
            case Some(idx) => Resolution.Resolved(idx + 1)
            case None      => Resolution.DeferredDataConstr
          }
        case _ =>
          tIdx
            .map(idx => Resolution.Resolved(idx + 1))
            .getOrElse(Resolution.Unresolved)
      }
      // Align inst.term with the specialized body: specializeTerm shifts
      // body TermVars down by 1 per peeled TypeTAbs. Look up the actual
      // idx/n in the specialized body by info so replaceVar's
      // tC.i1 == x match succeeds; fall back to a -1 shift when the info
      // is not present in the specialized body.
      val actualTerm: Term = inst.term match {
        case tv: TermVar =>
          TermFold.findVarByInfo(ctx.specializedTerm, tv.info) match {
            case Some((actualIdx, actualN, _)) =>
              TermVar(tv.info, actualIdx, actualN)
            case None =>
              termShiftAbove(-1, ctx.shiftCtxLength, tv)
          }
        case other =>
          termShiftAbove(-1, ctx.shiftCtxLength, other)
      }
      Instantiation(concreteInstId, actualTerm, trimmedTys, resolvedCls, newR)
    }

  /** Number of type parameters a trait method declares itself, i.e. without
    * `Self`, for the instance method `instId` that implements it.
    */
  def methodOwnTypeArity(instId: String): ContextState[Option[Int]] =
    instId match {
      case Desugar.TypeInstanceMethodPattern(method, _, cls) =>
        for {
          idx <- State.inspect { (c: Context) =>
            nameToIndex(c, Desugar.toMethodID(method, cls))
          }
          ty <- idx.flatTraverse(i =>
            toContextStateOption(getType(UnknownInfo, i))
          )
        } yield ty.map(Instantiations.getTypeArrity(_) - 1)
      case _ => Option.empty[Int].pure[ContextState]
    }

  /** Drops the first `n` types equal to `ty`. */
  def dropSurplus(tys: List[Type], ty: Type, n: Int): List[Type] =
    tys
      .foldLeft((List.empty[Type], n)) {
        case ((acc, left), t) if left > 0 && t == ty => (acc, left - 1)
        case ((acc, left), t)                        => (acc :+ t, left)
      }
      ._1

  /** Build a specialized bind for one instantiation of a generic function.
    * Creates the specialized term, resolves all nested instantiations, and
    * produces the final Bind with closure types.
    */
  def buildSpecializedBind(
      bind: Bind,
      inst: Instantiation,
      idx: Int,
      allBindNames: Set[String] = Set.empty
  ): ContextState[Bind] =
    bind.b match {
      case TermAbbBind(term: TermTAbs, ty) =>
        for {
          shiftedInst <- instantantionShiftOnContextDiff(inst)
          name <- toContextState(shiftedInst.bindName())
          ctxlen <- State.inspect { (ctx: Context) => ctx._1.length }
          closureInsts = bind.insts.filter(_.r == Resolution.Closure)
          regularInsts = bind.insts.filter(i =>
            i.r match {
              case Resolution.Closure | Resolution.DeferredDataConstr => false
              case _                                                  => true
            }
          )
          regularTypeVarPairs = regularInsts
            .flatMap(i => i.tys.flatMap(extractTypeParamPairs(_)))
          // Normalize regular insts' TypeVar indices relative to the shallowest
          // ctxLen among them. This keeps the index ordering stable when a
          // regular inst was captured at a slightly deeper ctxLen than another
          // (e.g. two TermApp layers at different depths in the same body).
          baseCtxLen = regularTypeVarPairs.map(_._2).minOption
          regularTypeVarIndices = baseCtxLen match {
            case Some(base) =>
              regularTypeVarPairs
                .map { case (idx, ctxLen) => idx - (ctxLen - base) }
                .filter(_ >= 0)
                .distinct
                .sorted
                .reverse
            case None => List()
          }
          specializedClosureInsts = closureInsts.map { cInst =>
            val specializedTys = specializeInstTys(
              cInst.tys,
              shiftedInst.tys,
              ctxlen - idx,
              regularTypeVarIndices,
              baseCtxLen,
              typeParamNames(term)
            )
            cInst.copy(tys = specializedTys)
          }
          termWithClosureTypes = TermFold.applyClosureTypes(
            term,
            specializedClosureInsts
          )
          specializedTerm = renameSelfRecursiveBinding(
            shiftedInst.tys.foldLeft(termWithClosureTypes: Term)(
              specializeTerm(_, idx, _)
            ),
            bind.i,
            name
          )
          deferredDataConstrInsts = bind.insts.filter(
            _.r == Resolution.DeferredDataConstr
          )
          numParentTypeParams = shiftedInst.tys.length
          regularCtxLen = regularInsts
            .flatMap(i => i.tys.flatMap(getTypeContextLength(_)))
            .headOption
          dataConstrCtx = DataConstrContext(
            regularTypeVarIndices,
            regularCtxLen,
            numParentTypeParams
          )
          deferredDataConstrSpecializations = deferredDataConstrInsts.map {
            dataConstrInst =>
              dataConstrInst -> specializeDataConstrInstTys(
                dataConstrInst,
                shiftedInst.tys,
                ctxlen - idx,
                dataConstrCtx
              )
          }.toMap
          binding = TermAbbBind(
            specializedTerm,
            ty.map(originalTy =>
              specializeType(originalTy, shiftedInst.tys, ctxlen - idx)
            )
          )
          specCtx = SpecializationContext(
            shiftedInst.tys,
            ctxlen - idx,
            ctxlen,
            specializedTerm,
            regularTypeVarIndices,
            deferredDataConstrSpecializations,
            bind.i,
            allBindNames,
            baseCtxLen,
            typeParamNames(term)
          )
          resolvedInsts <- bind.insts.traverse(i =>
            resolveInstSpecialization(i, specCtx).map((i, _))
          )
          // NOTE: A method resolved to an instance method that takes no type
          // arguments has nothing to specialize, it's found by the type of
          // its receiver when generating the code.
          insts = resolvedInsts.collect {
            case (i, resolved) if i.tys.nonEmpty || resolved.tys.nonEmpty =>
              resolved
          }
          syntheticDataConstrInsts <- synthesizeBareDataConstrInsts(
            specializedTerm,
            insts,
            shiftedInst.tys
          )
          finalized <- finalizeSpecializedBind(
            name,
            binding,
            insts ::: syntheticDataConstrInsts,
            bind.i,
            inst.tys,
            specializedClosureInsts
          )
        } yield finalized
      case _ =>
        throw new RuntimeException(
          s"can't build specialized binding ${inst.i}"
        )
    }

  /** Names of the type parameters of a generic term, outermost first. */
  def typeParamNames(term: Term): List[String] = term match {
    case TermTAbs(_, name, _, body) => name :: typeParamNames(body)
    case _                          => Nil
  }

  /** Rename the recursion-combinator parameter inside the specialized term so
    * its self-references resolve to the specialized name at GRIN codegen time.
    *
    * Top-level generic `fun` declarations are desugared (see
    * `Desugar.withFixCombinator`) to `TermFix(TermAbs(prefix+name, ty, body))`,
    * where `prefix+name` is the synthetic recursion-combinator parameter.
    * Self-calls inside `body` are TermVars pointing to that binding. After
    * monomorphization, the outer `Bind.i` becomes the type-suffixed spec name
    * but the inner TermAbs binding name is unchanged. Without renaming,
    * `Grin.toVariable` would resolve the recursive TermVar to the original
    * prefixed name, strip the prefix, and emit the un-suffixed function name —
    * which has no GRIN definition, breaking the linker.
    *
    * Renaming the inner binding to the prefixed spec name makes
    * `Grin.toVariable` emit the spec name, matching the function header emitted
    * from `Bind.i` after the standard `#`→`'` post-processing.
    *
    * `Grin.toParamVariable` already returns `""` for any prefix-marked name, so
    * the recursion parameter remains invisible in the function header
    * regardless of the rename.
    *
    * Methods inside `impl` blocks self-call via qualified names which produce
    * `TermAssocProj` and are covered by the `containsAssocProjInBinding` path
    * in `finalizeSpecializedBind`; this rename specifically handles bare-name
    * self-calls in top-level `fun` bodies.
    */
  def renameSelfRecursiveBinding(
      term: Term,
      originalBindName: String,
      specializedBindName: String
  ): Term = {
    val oldRecName =
      s"${Desugar.RecursiveFunctionParamPrefix}$originalBindName"
    val newRecName =
      s"${Desugar.RecursiveFunctionParamPrefix}$specializedBindName"
    term match {
      case TermFix(info, TermAbs(absInfo, name, ty, body, retTy))
          if name == oldRecName =>
        TermFix(info, TermAbs(absInfo, newRecName, ty, body, retTy))
      case _ => term
    }
  }

  /** Synthesize insts for bare TermVars in the specialized body that resolve
    * (via ctx lookup) to an already-specialized data-constructor bind but have
    * no existing `Instantiation` covering them.
    *
    * Source of the gap: `Instantiations.build` early-returns on empty type
    * solutions. Bare data-constructor references inside a type-class default
    * method body carry no local solutions, so no inst is recorded — leaving the
    * TermVar's idx stale when MonoRewrite reorders the bind list, and the
    * backend's codegen resolves to a wrong position.
    *
    * Fix: at specialization time (when `parentTys` is concrete), find bare
    * data-constructor TermVars not yet covered and emit a
    * `BareSpecializedDataConstr` inst whose `bindName()` reconstructs the
    * specialized target. The list-based rewrite path in `replaceInstantiations`
    * then fixes the idx.
    */
  def synthesizeBareDataConstrInsts(
      specializedTerm: Term,
      existingInsts: List[Instantiation],
      parentTys: List[Type]
  ): ContextState[List[Instantiation]] = {
    val coveredInfos = existingInsts.collect {
      case Instantiation(_, tv: TermVar, _, _, _) => tv.info
    }.toSet
    val candidates = TermFold
      .collectBindTermVars(specializedTerm)
      .distinctBy(_.info)
      .filterNot(tv => coveredInfos.contains(tv.info))
    State.inspect { (ctx: Context) =>
      candidates.flatMap(tv =>
        indexToName(ctx, tv.i1.intValue)
          .flatMap(synthesizeForName(tv, _, parentTys))
      )
    }
  }

  /** Build a `BareSpecializedDataConstr` inst for a TermVar whose resolved name
    * has shape `<BaseName>#<ty1>[#<ty2>...]` where BaseName is a
    * data-constructor (starts uppercase, no `#` inside — excludes specialized
    * method names and class-qualifier-only names).
    *
    * `bindName()` of the synthesized inst reconstructs the specialized target
    * from `BaseName` + `parentTys.takeRight(dataConstrArity)`, so list-based
    * rewriting in `replaceInstantiations` finds the right bind.
    *
    * Bare generic data-constructors (name without `#`): not synthesized —
    * existing `DeferredDataConstr` insts from `Instantiations.build` handle
    * those.
    */
  def synthesizeForName(
      tv: TermVar,
      name: String,
      parentTys: List[Type]
  ): Option[Instantiation] =
    name.split(BindTypeSeparatorChar).toList match {
      case baseName :: typeParts
          if typeParts.nonEmpty
            && Instantiations.isDataConstrName(baseName)
            && parentTys.length >= typeParts.length =>
        Some(
          Instantiation(
            i = baseName,
            term = tv,
            tys = parentTys.takeRight(typeParts.length),
            cls = Nil,
            r = Resolution.BareSpecializedDataConstr
          )
        )
      case _ => None
    }

  def finalizeSpecializedBind(
      name: String,
      binding: Binding,
      insts: List[Instantiation],
      originalBindName: String,
      instTys: List[Type],
      specializedClosureInsts: List[Instantiation]
  ): ContextState[Bind] = for {
    // Drop insts whose tys still carry a generic-parameter TypeVar
    // (binding = TypeVarBind). TypeVars whose binding is a TypeAbbBind
    // (a concrete top-level type constructor) are real references and must
    // be kept. The previous `!getTypeContextLength(ty).isDefined`
    // predicate dropped both indiscriminately and stripped legitimate
    // insts whose type arguments contained nested concrete constructors,
    // leaving the corresponding spec ungenerated.
    filteredInsts <- insts.filterA(inst =>
      inst.tys.forallM(ty => isFreeOfGenericTypeVar(ty))
    )
    dedupedInsts = Instantiations.distinct(filteredInsts, byTerm = true)
    selfInstantiation = containsAssocProjInBinding(
      binding,
      originalBindName
    ) match {
      case true =>
        List(
          Instantiation(
            originalBindName,
            TermAssocProj(UnknownInfo, instTys.head, originalBindName),
            instTys,
            List(),
            Resolution.Resolved(0)
          )
        )
      case false => List()
    }
    selfMethodInstantiations = selfMethodProjInsts(
      binding,
      originalBindName,
      instTys,
      dedupedInsts
    )
    finalInsts =
      (selfInstantiation ::: selfMethodInstantiations ::: dedupedInsts)
        .distinctBy(inst => (inst.i, inst.tys, inst.term))
    closureTypesMap = specializedClosureInsts
      .flatMap(cInst => cInst.tys.headOption.map(ty => cInst.i -> ty))
      .toMap
  } yield Bind(name, binding, finalInsts, closureTypesMap)

  /** True iff `ty` contains no `TypeVar` whose binding is a `TypeVarBind` (a
    * generic parameter). `TypeVar`s whose binding is a top-level `TypeAbbBind`
    * (a concrete top-level type constructor) are kept. Drifted `TypeVar`s
    * pointing at a non-type binding (`TermAbbBind`, `VarBind`, etc.) are
    * treated as non-concrete and thus filtered — accepting them causes
    * `bindName()` to render method/term names into spec suffixes, producing
    * pathological recursive spec names.
    */
  def isFreeOfGenericTypeVar(ty: Type): ContextState[Boolean] = ty match {
    case TypeVar(info, idx, _, referent) =>
      // Loophole K Option 1: the `referent` carries the original
      // type-name. Prefer name-based lookup (via the current ctx)
      // over the cached `idx` — the idx is a snapshot from when the
      // type was created, and mono routinely adds binds that shift
      // it, causing a name to resolve to the wrong (term) binding
      // via stale idx.
      referent match {
        case Some(name) =>
          State.inspect[Context, Option[Int]](nameToIndex(_, name)).flatMap {
            case None =>
              // Name not in ctx → fall back to idx-based lookup so a
              // not-yet-added type still resolves through its captured
              // idx if that idx happens to land on a TypeAbbBind.
              isFreeViaIdx(info, idx)
            case Some(curIdx) =>
              GrinUtils.toContextStateOption(getBinding(info, curIdx)).map {
                case Some(_: TypeAbbBind) => true
                case _                    => false
              }
          }
        case None => isFreeViaIdx(info, idx)
      }
    case TypeApp(_, t1, t2) =>
      isFreeOfGenericTypeVar(t1).flatMap {
        case false => false.pure[ContextState]
        case true  => isFreeOfGenericTypeVar(t2)
      }
    case TypeArrow(_, t1, t2) =>
      isFreeOfGenericTypeVar(t1).flatMap {
        case false => false.pure[ContextState]
        case true  => isFreeOfGenericTypeVar(t2)
      }
    case TypeAll(_, _, _, _, t) => isFreeOfGenericTypeVar(t)
    case _: TypeEVar            => false.pure[ContextState]
    case _                      => true.pure[ContextState]
  }

  def isFreeViaIdx(info: parser.Info.Info, idx: Int): ContextState[Boolean] =
    idx < 0 match {
      case true  => false.pure[ContextState]
      case false =>
        GrinUtils.toContextStateOption(getBinding(info, idx)).map {
          case Some(_: TypeAbbBind) => true
          case _                    => false
        }
    }

  def containsAssocProjInBinding(
      binding: Binding,
      methodName: String
  ): Boolean = binding match {
    case TermAbbBind(term, _) => TermFold.containsAssocProj(term, methodName)
    case _                    => false
  }

  /** A method that recurses on a receiver gets no instantiation out of type
    * checking: the self-call sits at the method's own type parameter, so
    * `Instantiations.build` has no type solution to record and its
    * `tys.nonEmpty` guard skips the site. Left alone, the specialized body
    * keeps calling the generic method name while the definition is emitted
    * under the type-suffixed one, and the backend emits a call to a function
    * that was never defined.
    *
    * One inst per call site, carrying that site's own position, so
    * `MonoRewrite.replaceInstantiations` renames exactly that node. Sites
    * already covered by a real inst — a call on some other receiver that
    * happens to share the method name — are left to it.
    *
    * The two other self-call shapes are covered elsewhere: qualified calls by
    * `containsAssocProjInBinding` above, bare-name calls in top-level `fun`
    * bodies by `renameSelfRecursiveBinding`.
    */
  def selfMethodProjInsts(
      binding: Binding,
      originalBindName: String,
      instTys: List[Type],
      covered: List[Instantiation]
  ): List[Instantiation] = binding match {
    case TermAbbBind(term, _) =>
      val methodName =
        SpecializedMethodUtils.extractBaseMethodName(originalBindName)
      // Insts that already target this same method do not count as coverage:
      // they are the self-call, recorded against a name that no longer leads
      // anywhere concrete. Only a call resolved to some *other* bind is left
      // to its own inst.
      val selfTargets =
        Set(originalBindName) ++ abstractTraitMethodName(originalBindName)
      val coveredInfos = covered.collect {
        case Instantiation(i, proj: TermMethodProj, _, _, _)
            if !selfTargets.contains(i) =>
          proj.info
      }.toSet
      TermFold
        .collectMethodProjInfos(term, methodName)
        .distinct
        .filterNot(coveredInfos.contains)
        .map(info =>
          Instantiation(
            originalBindName,
            TermMethodProj(info, TermUnit(info), methodName),
            instTys,
            List(),
            Resolution.Resolved(0)
          )
        )
    case _ => List()
  }

  /** The abstract trait method a trait-instance method implements: `!m#C` for a
    * bind named `!m#T#C`. A self-call inside such a bind is recorded against
    * this name whenever the receiver is still the instance's type parameter,
    * because that is all type checking can see at the call site.
    */
  def abstractTraitMethodName(bindName: String): Option[String] =
    bindName match {
      case Desugar.TypeInstanceMethodPattern(method, _, cls) =>
        Some(s"$MethodNamePrefix$method$BindTypeSeparator$cls")
      case _ => None
    }

  /** Separate instantiation categories and compute De Bruijn index mapping for
    * regular type parameters.
    */
  def computeTypeVarIndices(
      bindInsts: List[Instantiation]
  ): TypeVarInfo = {
    val regularInsts = bindInsts.filter(i =>
      i.r match {
        case Resolution.Closure | Resolution.DeferredDataConstr => false
        case _                                                  => true
      }
    )
    val regularTypeVarPairs = regularInsts
      .flatMap(i => i.tys.flatMap(extractTypeParamPairs(_)))
    val baseCtxLen = regularTypeVarPairs.map(_._2).minOption
    val regularTypeVarIndices = baseCtxLen match {
      case Some(base) =>
        regularTypeVarPairs
          .map { case (idx, ctxLen) => idx - (ctxLen - base) }
          .filter(_ >= 0)
          .distinct
          .sorted
          .reverse
      case None => List()
    }
    val regularCtxLen = regularInsts
      .flatMap(i => i.tys.flatMap(getTypeContextLength(_)))
      .headOption
    TypeVarInfo(regularTypeVarIndices, regularCtxLen)
  }

  def resolveClosureTypes(
      bindInsts: List[Instantiation],
      parentTys: List[Type],
      ctxLength: Int,
      regularTypeVarIndices: List[Int]
  ): List[Instantiation] = {
    val closureInsts = bindInsts.filter(_.r == Resolution.Closure)
    closureInsts.map { cInst =>
      val specializedTys = specializeInstTys(
        cInst.tys,
        parentTys,
        ctxLength,
        regularTypeVarIndices
      )
      cInst.copy(tys = specializedTys)
    }
  }

  def specializeBody(
      term: TermTAbs,
      closureInsts: List[Instantiation],
      parentTys: List[Type],
      idx: Int
  ): Term = {
    val termWithClosureTypes = TermFold.applyClosureTypes(
      term,
      closureInsts
    )
    parentTys.foldLeft(termWithClosureTypes: Term) { case (t, ty) =>
      specializeTerm(t, idx, ty)
    }
  }

  def resolveDataConstructors(
      bindInsts: List[Instantiation],
      parentTys: List[Type],
      ctxLength: Int,
      typeVarInfo: TypeVarInfo
  ): Map[Instantiation, List[Type]] = {
    val deferredDataConstrInsts =
      bindInsts.filter(_.r == Resolution.DeferredDataConstr)
    val dataConstrCtx = DataConstrContext(
      typeVarInfo.regularTypeVarIndices,
      typeVarInfo.regularCtxLen,
      parentTys.length
    )
    deferredDataConstrInsts.map { dataConstrInst =>
      dataConstrInst -> specializeDataConstrInstTys(
        dataConstrInst,
        parentTys,
        ctxLength,
        dataConstrCtx
      )
    }.toMap
  }
}
