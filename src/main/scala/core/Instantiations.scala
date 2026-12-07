package core

import cats.data.EitherT
import cats.data.OptionT
import cats.data.State
import cats.data.StateT
import cats.implicits.*
import core.Context.*
import core.Bindings.*
import core.Types.Type
import core.Terms.*
import core.TypeChecker.*
import core.Types.*
import parser.Info.Info
import core.Desugar.{
  MethodNamePrefix,
  RecursiveFunctionParamPrefix,
  SelfTypeName
}
import parser.Info.ShowInfo.ShowInfoOps
import scala.annotation.tailrec
import parser.Info.UnknownInfo
import code.GrinUtils.getNameFromType

object Instantiations {
  val BindTypeSeparator = "#"
  val BindTypeSeparatorChar = '#'

  def isDataConstrName(name: String): Boolean =
    name.headOption.exists(_.isUpper) && !name.contains(BindTypeSeparator)

  def getTypeArrity(ty: Type): Int = ty match {
    case TypeAll(_, _, _, _, a: TypeAll) => 1 + getTypeArrity(a)
    case TypeAll(_, _, _, _, _)          => 1
    case _                               => 0
  }

  def getValueArity(ty: Type): Int = ty match {
    case TypeAll(_, _, _, _, t) => getValueArity(t)
    case TypeArrow(_, _, t2)    => 1 + getValueArity(t2)
    case _                      => 0
  }

  def isAllPureTypeVars(tys: List[Type]): Boolean = tys.forall {
    case _: TypeVar => true
    case _          => false
  }

  /** Find the trait instance whose method set contains `method` for the
    * concrete type `typeName`, if any. An instance that defines the method
    * itself is preferred to one that gets it from the trait, as it is when the
    * type of the method is inferred.
    */
  def findMethodTrait(
      typeName: String,
      method: String
  ): StateEither[Option[TypeClass]] = for {
    typeInstances <- EitherT.liftF(getTypeInstances(typeName))
    matching <- EitherT.liftF(
      typeInstances.filterA(instance =>
        getAllTypeClassMethods(instance.name).map(_.exists(_ == method))
      )
    )
    defining <- EitherT.liftF(
      State.inspect { (ctx: Context) =>
        matching.find(instance =>
          nameToIndex(
            ctx,
            Desugar.toTypeInstanceMethodID(method, typeName, instance.name)
          ).isDefined
        )
      }
    )
  } yield defining.orElse(matching.headOption)

  /** Resolve `typeName.method` to a concrete method id. When `traitOpt` is
    * given, prefer a type-specific override and fall back to the trait default.
    * Returns `(methodID, isTraitDefault)` — the second field is true when we
    * fell back to the trait default, which requires Self-prepending later.
    */
  def resolveMethodId(
      typeName: String,
      method: String,
      traitOpt: Option[TypeClass]
  ): StateEither[(String, Boolean)] = traitOpt match {
    case Some(traitInstance) =>
      val typeSpecificID =
        Desugar.toTypeInstanceMethodID(method, typeName, traitInstance.name)
      val traitDefaultID = Desugar.toMethodID(method, traitInstance.name)
      EitherT.liftF(State.inspect { (ctx: Context) =>
        nameToIndex(ctx, typeSpecificID)
          .map(_ => (typeSpecificID, false))
          .getOrElse((traitDefaultID, true))
      })
    case None =>
      (Desugar.toMethodID(method, typeName), false).pure[StateEither]
  }

  enum Resolution {
    case Unresolved
    case Closure
    case DeferredDataConstr
    case Resolved(index: Int)
    // Synthesized marker for bare TermVars that resolve (via ctx lookup) to
    // an already-specialized data-constructor bind. The inst carries the
    // generic base name and the DataConstr's concrete tys so that
    // `bindName()` reconstructs the specialized target. Only the list-based
    // rewrite path in `replaceInstantiations` is valid for these — there is
    // no meaningful ctx-based index to fall back to, so the inst is dropped
    // when list-based lookup fails.
    case BareSpecializedDataConstr
  }

  case class Instantiation(
      i: String,
      term: Term,
      tys: List[Type],
      cls: List[TypeClass] = List(),
      r: Resolution = Resolution.Unresolved
  ) {
    def isTypeResolved(): StateEither[Boolean] =
      for {
        idx <- EitherT.liftF(State.inspect { (ctx: Context) =>
          nameToIndex(ctx, i)
        })
        ty <- idx match {
          case Some(x) => getType(UnknownInfo, x).map(Some(_))
          case _       => None.pure[StateEither]
        }
      } yield ty.map(getTypeArrity(_) == tys.length).getOrElse(false)

    def bindName(): StateEither[String] =
      for {
        typeNames <- tys
          .traverse(Representation.typeToString(_))
          .map(_.mkString(BindTypeSeparator))
        baseName = tys.isEmpty match {
          // Empty `tys` => no specialization suffix. Without this guard the
          // renderer emitted `$i#` (trailing separator), producing names
          // like `!exec#IO#` that GRIN rejects with "non-defined function".
          // The bare `$i` form aligns with the original impl-method id from
          // `Desugar.toMethodID`, so the call resolves to that bind.
          case true  => i
          case false => s"$i$BindTypeSeparator$typeNames"
        }
        name = cls match {
          // NOTE: When class is set on the instantiation it points to a type
          // instances's method. Hence we need to add a method prefix.
          case v if v.length > 0 =>
            val cls = v.map(_.name).mkString(BindTypeSeparator)
            s"$MethodNamePrefix$baseName$BindTypeSeparator$cls"
          case _ => baseName
        }
      } yield name
  }

  def build(
      t: Term,
      solutions: List[TypeESolutionBind],
      acc: List[Instantiation],
      peeled: List[TypeEVar] = List()
  ): StateEither[List[Instantiation]] = {
    val tys = solutions.map(_.t)
    val cls = solutions.map(_.cls).flatten
    val rootTerm = findRootTerm(t)
    (t, rootTerm, solutions) match {
      case (app: TermApp, assocProj @ TermAssocProj(_, ty, method), Nil) =>
        // Static method calls without type solutions - no instantiation needed
        acc.pure[StateEither]
      // Explicit type application carries its inst ty directly — handle before
      // the generic Nil-solutions early return so phantom-only type params
      // (generic functions whose type parameter does not flow through any
      // value argument) still get collected when value-arg unification
      // yields no solutions.
      case (TermTApp(info, termVar @ TermVar(_, idx, c), typ), _, _) =>
        for {
          optionName <- EitherT.liftF(State.inspect(indexToName(_, idx)))
          name <- optionName match {
            case Some(name) => name.pure[StateEither]
            case None       => TypeError.format(NotFoundTypeError(info))
          }
        } yield acc :+ Instantiation(name, termVar, List(typ), cls)
      case (_, _, Nil) =>
        acc.pure[StateEither]
      case (assocProj @ TermAssocProj(_, ty, method), _, _) if tys.nonEmpty =>
        // Direct static method term (not yet wrapped in TermApp)
        // Captures type solutions from innermost TypeAll unwrapping.
        // See the comment on the `(_: TermApp, assocProj, _)` case below for
        // why trait resolution is required here.
        for {
          typeName <- EitherT.liftF(getNameFromType(ty))
          traitOpt <- findMethodTrait(typeName, method)
          (methodID, _) <- resolveMethodId(typeName, method, traitOpt)
          resolvedTys <- tys.traverse(resolveTypeConstructorsInType(_))
        } yield acc :+ Instantiation(methodID, assocProj, resolvedTys, cls)
      case (
            methodTerm @ TermMethodProj(_, obj, method),
            _: TermMethodProj,
            _
          ) if tys.nonEmpty =>
        // Direct method projection with type solutions (not wrapped in
        // TermApp). For trait methods the arity-1 guard avoids
        // double-collection with downstream trait-method paths; for
        // non-trait impl methods no other path collects, so the guard
        // is relaxed there. Without the relaxation, multi-arg impl
        // methods would produce a missing specialized bind at GRIN-gen.
        for {
          objType <- inferReceiverType(obj)
          typeName <- EitherT.liftF(getNameFromType(objType))
          traitOpt <- findMethodTrait(typeName, method)
          (methodID, isTraitDefault) <- resolveMethodId(
            typeName,
            method,
            traitOpt
          )
          methodIdx <- EitherT.liftF(
            State.inspect { (ctx: Context) => nameToIndex(ctx, methodID) }
          )
          methodType <- methodIdx match {
            // The receiver is a type variable bound by a trait, so the
            // method is the one of the instance the variable stands for.
            case None      => boundedMethodType(objType, method)
            case Some(idx) => getType(UnknownInfo, idx).map(Option(_))
          }
          arityOk = (methodType.map(getValueArity), traitOpt) match {
            // Non-trait impl method: any non-zero arity collects
            // (Loophole M).
            case (Some(a), None) if methodIdx.isDefined => a >= 1
            // Trait method: collect when this is the only application, or
            // when the receiver fixes every type parameter of the method.
            // A method with one type parameter is otherwise collected by
            // the outer applications, and collecting here too would
            // instantiate the method twice.
            case (Some(a), _) =>
              a == 1 || methodType.map(getTypeArrity).contains(tys.length)
            case _ => false
          }
          // The type arguments of a method with several type parameters,
          // one for every parameter and in their order. The receiver
          // doesn't solve all of them most of the time. The others are left
          // as existential variables, and are solved in place by the
          // applications that follow.
          typeParamTys <- (
            peeled.length > 1 && methodType
              .map(getTypeArrity)
              .contains(peeled.length)
          ) match {
            case true =>
              peeled.traverse(toTypeParamSolution(_)).map(Option(_))
            case false => Option.empty[List[Type]].pure[StateEither]
          }
          result <- (typeParamTys, arityOk) match {
            case (Some(paramTys), _) =>
              toSelfType(objType, typeName, traitOpt).map { selfTy =>
                val finalTys = (isTraitDefault, methodIdx) match {
                  case (true, _) => selfTy +: paramTys.drop(1)
                  // The type variable of the receiver stands for the
                  // instance, it isn't a type argument of the method.
                  case (false, None) => paramTys.drop(1)
                  case (false, _)    => paramTys
                }
                // The type classes are the ones of the application that
                // completes the type arguments.
                val finalCls = arityOk match {
                  case true  => cls
                  case false => List()
                }
                acc :+ Instantiation(methodID, methodTerm, finalTys, finalCls)
              }
            case (None, false) => acc.pure[StateEither]
            case (None, true)  =>
              for {
                resolvedTys <- tys.traverse(resolveTypeConstructorsInType(_))
                selfTy <- toSelfType(objType, typeName, traitOpt)
                receiverVar = findRootTypeVar(objType).map(_.index)
                finalTys = (isTraitDefault, methodIdx) match {
                  case (true, _)     => selfTy +: resolvedTys
                  case (false, None) =>
                    resolvedTys.filterNot {
                      case TypeVar(_, index, _, _) =>
                        receiverVar.contains(index)
                      case _ => false
                    }
                  case (false, _) => resolvedTys
                }
              } yield acc :+ Instantiation(methodID, methodTerm, finalTys, cls)
          }
        } yield result
      case (_: TermApp, methodTerm @ TermMethodProj(_, obj, method), _)
          if tys.nonEmpty =>
        for {
          objType <- inferReceiverType(obj)
          typeName <- EitherT.liftF(getNameFromType(objType))
          traitOpt <- findMethodTrait(typeName, method)
          (methodID, isTraitDefault) <- resolveMethodId(
            typeName,
            method,
            traitOpt
          )
          // For method calls whose receiver has a bounded-generic type
          // (a type variable constrained by a type class), extract the
          // type argument from the object type to include in the inst
          // types. Without this, the inst would only capture the outer
          // application's type solution and miss the inner application's
          // solution. Skip when a trait matched (handled by the
          // isTraitDefault path) or when the object type name is the
          // trait receiver placeholder.
          objTypeArg <- (traitOpt, typeName) match {
            case (None, name) if name != SelfTypeName =>
              findRootTypeVar(objType) match {
                case Some(tv) =>
                  EitherT.liftF(getTypeBounds(tv)).map { bounds =>
                    bounds.nonEmpty match {
                      case true =>
                        objType match {
                          case TypeApp(_, _, arg) => Some(arg)
                          case _                  => None
                        }
                      case false => None
                    }
                  }
                case None => None.pure[StateEither]
              }
            case _ => None.pure[StateEither]
          }
          // For trait default methods, prepend the receiver's concrete
          // type because the trait default has an extra outermost TermTAbs
          // for the receiver-type parameter.
          selfTy <- toSelfType(objType, typeName, traitOpt)
          finalTys = isTraitDefault match {
            case true  => selfTy +: tys
            case false =>
              objTypeArg match {
                case Some(arg) => arg +: tys
                case None      => tys
              }
          }
          // The method projection has collected the type arguments of the
          // method already. This application solves the ones it left open,
          // and it doesn't instantiate a trait method again.
          collected = acc.find(i => i.i == methodID && i.term == methodTerm)
          isTraitMethod <- EitherT.liftF(
            State.inspect { (ctx: Context) =>
              traitOpt.isDefined || nameToIndex(ctx, methodID).isEmpty
            }
          )
          result <- (collected, isTraitMethod) match {
            case (Some(inst), true) if !hasEVarPlaceholder(inst.tys) =>
              acc.pure[StateEither]
            case (Some(inst), _) if hasEVarPlaceholder(inst.tys) =>
              inst.tys
                .traverse {
                  case eV: TypeEVar => toTypeParamSolution(eV)
                  case ty           => ty.pure[StateEither]
                }
                .map(completedTys =>
                  acc.map {
                    case i if i == inst =>
                      Instantiation(
                        i.i,
                        i.term,
                        completedTys,
                        i.cls ::: cls,
                        i.r
                      )
                    case i => i
                  }
                )
            case _ =>
              (acc :+ Instantiation(methodID, methodTerm, finalTys, cls))
                .pure[StateEither]
          }
        } yield result
      case (_: TermApp, assocProj @ TermAssocProj(_, ty, method), _)
          if tys.nonEmpty =>
        // Handle static method calls with type solutions
        // Type solutions preserve their full structure (including TypeApp wrappers)
        // so that distinct specializations get distinct monomorphized names.
        //
        // Trait-method resolution: when `Type::method` refers to a method
        // provided via a `impl Trait for Type` block, the bind id is
        // `toTypeInstanceMethodID(method, typeName, traitName) =
        // "!method#Type#Trait"`, not `toMethodID(method, typeName) =
        // "!method#Type"`. Without consulting `findMethodTrait`, the AssocProj
        // path produces an inst whose `i` lacks the trait qualifier, and
        // `bindName()` then resolves to a non-existent bind. The closure
        // calling that bind in GRIN renders e.g. `unitIO' p143` instead of
        // `unitIOMonadi32' p143`, which the GRIN linker rejects as
        // "illegal code".
        for {
          typeName <- EitherT.liftF(getNameFromType(ty))
          traitOpt <- findMethodTrait(typeName, method)
          (methodID, _) <- resolveMethodId(typeName, method, traitOpt)
          resolvedTys <- tys.traverse(resolveTypeConstructorsInType(_))
          existingInst = acc.find(_.i == methodID)
          // Look up the method's type arity to limit accumulation
          typeArity <- existingInst match {
            case Some(_) =>
              for {
                idx <- EitherT.liftF(State.inspect { (ctx: Context) =>
                  nameToIndex(ctx, methodID)
                })
                arity <- idx match {
                  case Some(i) =>
                    getType(UnknownInfo, i).map(getTypeArrity).recover {
                      case _ => 0
                    }
                  case None => 0.pure[StateEither]
                }
              } yield arity
            case None => 0.pure[StateEither]
          }
        } yield existingInst match {
          // If an inst already exists (from direct TermAssocProj case or prior TermApp layer),
          // append new types only if we haven't reached the type arity yet
          case Some(existing) if existing.tys.length < typeArity =>
            acc.map {
              case i if i.i == methodID =>
                val remaining = typeArity - i.tys.length
                Instantiation(
                  i.i,
                  i.term,
                  i.tys ::: resolvedTys.take(remaining),
                  i.cls
                )
              case e => e
            }
          case Some(_) => acc // Already has enough types
          case None    =>
            acc :+ Instantiation(methodID, assocProj, resolvedTys, cls)
        }

      case (app: TermApp, _, _) =>
        for {
          isFormedSolution <- EitherT.liftF(
            tys
              .traverse(isWellFormed(_))
              .map(_.reduce(_ && _))
          )
          // Resolve bare TypeVars that point to top-level TypeAbbBinds into
          // stable TypeId references. Without this, types captured here
          // (e.g. the `T = List` solution of a trait-bounded generic like
          // `fmap[A, B, T: Functor]`) carry De Bruijn indices that become
          // invalid once monomorphization reshapes the binding context,
          // producing names like `fmap#i32#i32#_T125` and dropping the
          // inst from `discoverItems` because the stale TypeVar fails
          // `isTypeFullyResolved`.
          resolvedTys <- tys.traverse(resolveTypeConstructorsInType(_))
          // A padded inst (under-applied generic head) is full-length but
          // carries EVar placeholders in its tail; the outer application
          // layer must still complete it eagerly with concrete solutions,
          // because an EVar solved inside a checked closure does not
          // survive the closure's `peel`, so the boundary `applyInst`
          // substitution cannot be relied on there.
          fInsts <- acc.filterA(i =>
            i.isTypeResolved()
              .map(resolved => !resolved || hasEVarPlaceholder(i.tys))
          )
          r = fInsts.find(_.term == rootTerm) match {
            case Some(existing) =>
              // Don't accumulate types onto TermAssocProj instantiations -
              // they already have their types managed by the TermAssocProj case above
              existing.term match {
                case _: TermAssocProj => acc
                case _                =>
                  acc.map {
                    case i if i.term == rootTerm && isFormedSolution =>
                      val (filledTys, harvestedCls) =
                        fillEVarSlots(i.tys, resolvedTys)
                      Instantiation(
                        i.i,
                        i.term,
                        filledTys,
                        i.cls ::: harvestedCls
                      )
                    case e => e
                  }
              }
            case _ => acc
          }
        } yield r
      case (termVar @ TermVar(info, idx, c), _, _) =>
        for {
          optionName <- EitherT.liftF(State.inspect(indexToName(_, idx)))
          rawName <- optionName match {
            case Some(name) => name.pure[StateEither]
            case None       => TypeError.format(NotFoundTypeError(info))
          }
          // Strip the recursion-combinator parameter prefix so the inst names
          // the top-level generic bind (which is what gets specialized), not
          // the inner synthetic ^foo parameter from
          // `Desugar.withFixCombinator`. Without this, `bindName()` would
          // yield "^foo#i32" while the actual spec bind is "foo#i32",
          // leaving the recursive self-call unrewritten by MonoRewrite.
          name = rawName.stripPrefix(RecursiveFunctionParamPrefix)
          // Data constructors are uppercase and don't contain specialized suffix
          isDataConstructor = isDataConstrName(name)
          // Skip closure parameters - these are runtime values, not generic functions
          // Use semantic binding-based check instead of name pattern matching
          isClosureParam <- EitherT.liftF(
            State.inspect(Context.isClosureParameter(_, idx))
          )
          resolvedTys <- tys.traverse(resolveTypeConstructorsInType(_))
          // Limit collected types to the binding's actual type arity.
          //
          // When a closure is passed directly as an argument to a
          // constructor or generic function, the type checker's closure-
          // check rule prepends the closure's argument type as an extra
          // `TypeESolutionBind`. The consumer's declared type arity is
          // unchanged, so `resolvedTys.length` can exceed the arity.
          //
          // Those prepended solutions carry `fromClosurePrepend = true`,
          // so we drop them structurally (front-first, up to the surplus)
          // instead of positionally with `takeRight`. The invariant lives
          // in the data rather than in ordering arithmetic.
          arity <- getType(info, idx)
            .map(getTypeArrity)
            .recover { case _ => resolvedTys.length }
          arityLimitedTys = dropClosurePrependSurplus(
            resolvedTys,
            solutions,
            arity
          )
          // Under-applied generic head: fewer solutions than quantifiers.
          // Pad the tail with the EVars `inferApp` peeled for the missing
          // quantifiers (outermost first). Later applications of the
          // partial result solve those same EVars in place, and the
          // `applyInst` boundary substitution completes the inst. The
          // `peeled.length == arity` latch skips padding when the peel
          // list doesn't correspond to this head; data constructors keep
          // the DeferredDataConstr flow untouched.
          // Padding is a definitional no-op for saturated calls.
          // Placeholders are cls-stripped copies (EVar identity is by name,
          // so in-place solutions still resolve): only solution-derived
          // EVar slots harvest their `cls` (the `!name#tys#Cls` mangling),
          // matching what the saturated path produces for the same call.
          isUnderApplied =
            arityLimitedTys.length < arity && peeled.length == arity
          paddedTys <- (
            isUnderApplied,
            isDataConstructor,
            name.startsWith(Desugar.RecordConstrPrefix)
          ) match {
            // A data constructor doesn't have to mention every type
            // parameter of its type, e.g. `Ok(a)` of `Result[E, A]` leaves
            // `E` open. Its type arguments are taken per type parameter,
            // and the open ones are solved by the type that's expected.
            case (true, true, _)      => peeled.traverse(toTypeParamSolution(_))
            case (true, false, false) =>
              (arityLimitedTys ::: peeled
                .drop(arityLimitedTys.length)
                .map(ev => TypeEVar(ev.info, ev.name, List())))
                .pure[StateEither]
            case _ => arityLimitedTys.pure[StateEither]
          }
          result <- (
            isClosureParam,
            isAllPureTypeVars(arityLimitedTys) && isDataConstructor
          ) match {
            case (true, _) => acc.pure[StateEither]
            case (_, true) =>
              // Deferred data constructor instantiation - these will be specialized
              // during buildSpecializedBind with concrete types
              (acc :+ Instantiation(
                name,
                termVar,
                paddedTys,
                cls,
                Resolution.DeferredDataConstr
              )).pure[StateEither]
            case _ =>
              (acc :+ Instantiation(name, termVar, paddedTys, cls))
                .pure[StateEither]
          }
        } yield result
      case _ => acc.pure[StateEither]
    }
  }

  /** True when the collected type list still contains a padded, unsolved EVar
    * placeholder (top-level only; padding adds bare EVars).
    */
  def hasEVarPlaceholder(tys: List[Type]): Boolean =
    tys.exists {
      case _: TypeEVar => true
      case _           => false
    }

  /** Fill EVar placeholders with the outer application layer's solutions, left
    * to right, appending any leftover solutions. With no placeholders present
    * this reduces to a plain append (`existing ::: incoming`), the behavior for
    * saturated spines. Also harvests the replaced EVars' type classes: on the
    * non-fill path `applyInst`/`applyC` collects an EVar's `cls` when
    * substituting its solution (e.g. `Add` for `!+#i32#Add`); filling the slot
    * with a concrete type here would silently lose it.
    */
  def fillEVarSlots(
      existing: List[Type],
      incoming: List[Type]
  ): (List[Type], List[TypeClass]) = {
    val (filled, rest, harvested) = existing.foldLeft(
      (List.empty[Type], incoming, List.empty[TypeClass])
    ) { case ((done, inc, cls), t) =>
      (t, inc) match {
        case (ev: TypeEVar, next :: more) =>
          (done :+ next, more, cls ::: ev.cls)
        case _ => (done :+ t, inc, cls)
      }
    }
    (filled ::: rest, harvested)
  }

  /** Drop closure-prepended solutions from `resolvedTys` so the collected type
    * list matches the bind's declared `arity`.
    *
    * `resolvedTys(i)` corresponds to `solutions(i)` (both produced in the same
    * order by `build`). When `solutions.length > arity`, the checker has added
    * more entries than the consumer expects — those extras are the
    * closure-prepends (`sol.fromClosurePrepend = true`) emitted when a closure
    * is type-checked against an expected type. We drop exactly the surplus
    * worth of closure prepends from the front. If the surplus cannot be
    * explained by closure prepends (e.g. a future codepath adds another kind of
    * prepend), we fall back to the positional `takeRight` so behavior is never
    * worse than before.
    */
  def dropClosurePrependSurplus(
      resolvedTys: List[Type],
      solutions: List[TypeESolutionBind],
      arity: Int
  ): List[Type] = (arity > 0 && resolvedTys.length > arity) match {
    case false => resolvedTys
    case true  =>
      val surplus = resolvedTys.length - arity
      val closurePrependIdxs = solutions.zipWithIndex.collect {
        case (sol, i) if sol.fromClosurePrepend => i
      }
      closurePrependIdxs.length >= surplus match {
        case true =>
          val toDrop = closurePrependIdxs.take(surplus).toSet
          resolvedTys.zipWithIndex.collect {
            case (t, i) if !toDrop.contains(i) => t
          }
        case false => resolvedTys.takeRight(arity)
      }
  }

  /** The type of the receiver of a method call. The type of a variable bound by
    * `let` can refer to the context it was inferred in, e.g. the result of
    * `l.map(f)`, so it's shifted to the current one before its name is looked
    * up.
    */
  def inferReceiverType(obj: Term): StateEither[Type] =
    pureInfer(obj).flatMap { case (objType, _) =>
      EitherT.liftF(typeShiftOnContextDiff(objType))
    }

  /** The solution of the existential variable introduced for a type parameter,
    * or the variable itself as long as it isn't solved.
    */
  def toTypeParamSolution(eV: TypeEVar): StateEither[Type] =
    TypeChecker.apply(eV).flatMap {
      case unsolved: TypeEVar =>
        (TypeEVar(unsolved.info, unsolved.name, List()): Type).pure[StateEither]
      // NOTE: A solution found while checking a closure refers to the
      // context of the closure, which is gone by now.
      case solution =>
        EitherT
          .liftF(typeShiftOnContextDiff(solution))
          .flatMap(resolveTypeConstructorsInType(_))
    }

  /** Type of the trait method a receiver gets from the bounds of its type
    * variable, if the receiver is such a variable.
    */
  def boundedMethodType(
      objType: Type,
      method: String
  ): StateEither[Option[Type]] = findRootTypeVar(objType) match {
    case Some(tv) =>
      for {
        bounds <- EitherT.liftF(getTypeBounds(tv))
        methodTypes <- bounds.traverse(
          getTypeClassMethodType(_, method)
            .map(Option(_))
            .recover { case _ => None }
        )
      } yield methodTypes.flatten.headOption
    case None => Option.empty[Type].pure[StateEither]
  }

  /** The type `Self` stands for when a trait method is called on a receiver:
    * the receiver type without the type arguments the trait applies `Self` to,
    * e.g. `State[S]` for a `Monad` method called on `State[S, A]`.
    */
  def toSelfType(
      objType: Type,
      typeName: String,
      traitOpt: Option[TypeClass]
  ): StateEither[Type] = traitOpt match {
    case Some(cls) =>
      for {
        kind <- getTypeClassKind(cls)
        selfTy <- dropTypeArgs(objType, kindArity(kind)) match {
          case app: TypeApp => resolveTypeConstructorsInType(app)
          case _ => (TypeId(UnknownInfo, typeName): Type).pure[StateEither]
        }
      } yield selfTy
    case None => (TypeId(UnknownInfo, typeName): Type).pure[StateEither]
  }

  def kindArity(k: Kind): Int = k match {
    case KindArrow(_, k2) => 1 + kindArity(k2)
    case _                => 0
  }

  def dropTypeArgs(ty: Type, n: Int): Type = (ty, n) match {
    case (_, 0)                  => ty
    case (TypeApp(_, ty1, _), _) => dropTypeArgs(ty1, n - 1)
    case _                       => ty
  }

  /** The type arguments a type constructor is applied to. */
  def typeArgs(ty: Type): List[Type] = ty match {
    case TypeApp(_, ty1, ty2) => typeArgs(ty1) :+ ty2
    case _                    => Nil
  }

  /** Resolve TypeVar type constructors inside TypeApp to TypeId.
    *
    * Type solutions may contain TypeApp(TypeVar(List_idx), TypeVar(B)) where
    * the outer TypeVar points to a type constructor (TypeAbbBind). These are
    * resolved to TypeApp(TypeId("List"), TypeVar(B)) so that during
    * monomorphization the constructor name is stable across context changes.
    */
  def resolveTypeConstructorsInType(ty: Type): StateEither[Type] = ty match {
    case TypeApp(info, tv @ TypeVar(tvInfo, idx, _, _), ty2) =>
      for {
        binding <- getBinding(tvInfo, idx).recover { case _ =>
          TermAbbBind(TermUnit(UnknownInfo), None)
        }
        name <- EitherT.liftF(State.inspect(indexToName(_, idx)))
        resolvedCtor = (binding, name) match {
          case (TypeAbbBind(_, _), Some(n)) => TypeId(tvInfo, n)
          case _                            => tv
        }
        resolvedTy2 <- resolveTypeConstructorsInType(ty2)
      } yield TypeApp(info, resolvedCtor, resolvedTy2)
    case TypeApp(info, ty1, ty2) =>
      for {
        resolvedTy1 <- resolveTypeConstructorsInType(ty1)
        resolvedTy2 <- resolveTypeConstructorsInType(ty2)
      } yield TypeApp(info, resolvedTy1, resolvedTy2)
    case tv @ TypeVar(tvInfo, idx, _, _) =>
      // Resolve bare TypeVars pointing to concrete TypeAbbBind (user-defined ADTs)
      // to stable TypeId names so they survive context changes in monomorphization.
      for {
        binding <- getBinding(tvInfo, idx).recover { case _ =>
          TermAbbBind(TermUnit(UnknownInfo), None)
        }
        name <- EitherT.liftF(State.inspect(indexToName(_, idx)))
        resolved = (binding, name) match {
          case (TypeAbbBind(_, _), Some(n)) => TypeId(tvInfo, n)
          case _                            => tv
        }
      } yield resolved
    case _ => ty.pure[StateEither]
  }

  @tailrec
  def findRootTerm(t: Term): Term = t match {
    case v @ TermVar(_, _, _) => v
    case TermApp(_, t1, t2)   => findRootTerm(t1)
    case _                    => t
  }

  /** Deduplicate instantiations after monomorphization-related collection.
    *
    * Always groups by method id and keeps only entries with the maximum
    * type-arg count (drops partial instantiations from incremental solving).
    *
    * `byTerm = true` keeps distinct call sites (different `term.info`) for the
    * same `(i, tys)` — required when `replaceInstantiations` matches by info.
    * `byTerm = false` collapses them into one — the default for callers that
    * only need one entry per `(method, types)` pair.
    */
  def distinct(
      insts: List[Instantiation],
      byTerm: Boolean = false
  ): List[Instantiation] = {
    val maxByMethod = insts
      .groupBy(_.i)
      .flatMap { case (_, group) =>
        val maxTypeCount = group.map(_.tys.length).maxOption.getOrElse(0)
        group.filter(_.tys.length == maxTypeCount)
      }
      .toList
    byTerm match {
      case true => maxByMethod.distinctBy(inst => (inst.i, inst.tys, inst.term))
      case false => maxByMethod.distinctBy(inst => (inst.i, inst.tys))
    }
  }

}
