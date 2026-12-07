package core

import cats.data.EitherT
import cats.data.OptionT
import cats.data.State
import cats.data.StateT
import cats.implicits.*
import core.Bindings.*
import core.Context.*
import core.Shifting.*
import core.Terms.*
import core.Types.*
import parser.FuseParser.*
import parser.Info.*
import parser.Info.ShowInfo.*

import scala.annotation.tailrec
import scala.util.*
import fuse.Utils.*
import fuse.SpecializedMethodUtils
import core.Instantiations.Resolution
import core.Instantiations.Instantiation

object TypeChecker {
  val MainFunction = "main"

  def run(binds: List[Bind]): Either[Error, List[Bind]] =
    checkBindings(binds).value.runEmptyA.value

  def checkBindings(
      binds: List[Bind]
  ): StateEither[List[Bind]] =
    binds
      .traverse(bind =>
        for {
          (binding, insts) <- checkBinding(bind.b)
          _ <- checkTypeInstanceMethodBinding(bind.i, binding)
          _ <- checkTypeInstance(bind.i, binding)
          id <- EitherT.liftF(addBinding(bind.i, binding))
        } yield Bind(id, binding, insts, closureTypesFromInsts(insts))
      )
      .flatMap(binds =>
        binds.exists { bind => bind.i == MainFunction } match {
          case true  => binds.pure[StateEither]
          case false => TypeError.format(MainFunctionNotFoundTypeError())
        }
      )

  /** Build `Bind.closureTypes` from `Resolution.Closure` insts.
    *
    * Without this seed, monomorphic binds reach GRIN-gen with
    * `closureTypesFromBind = Map.empty`, and the closure-type lookup falls
    * through to `pureInfer`. Two failure modes surface there:
    *
    *   1. **Identity-shape closures** (`λr. r`): the `TermClosure(_, _, None,
    *      _)` infer arm mints two fresh EVars and the body's `check (TermVar
    *      0)` only unifies them with each other. Neither side gets pinned to a
    *      concrete base, producing a fully-EVar arrow as the apply-dispatch
    *      key.
    *   2. **Body-uses-stale-context closures**: `pureInfer` errors out when the
    *      body references identifiers whose De-Bruijn indices don't resolve in
    *      the GRIN-gen Context. The closure's `typeKey` ends up empty,
    *      `closureMap` lacks an entry, and the dispatch site falls back to the
    *      all-arity bucket producing a heterogeneous dispatch.
    *
    * Both cases are addressed by seeding `Bind.closureTypes` with the concrete
    * arrow types that the bidirectional `check` already produced for every
    * closure inst. The seed is keyed by `inst.i` (the closure parameter name).
    * Multiple closures within the same bind that share a parameter name cannot
    * be distinguished by name alone — those are filtered out and left to
    * `pureInfer`, which is sufficient for the closures it can type.
    *
    * Only `TypeArrow` heads with no unsolved EVars are kept; partial/EVar
    * arrows fall through to the `pureInfer` path which still has the existing
    * structure-extraction recovery on top.
    */
  def closureTypesFromInsts(
      insts: List[Instantiation]
  ): Map[String, Type] =
    insts
      .filter(_.r == Resolution.Closure)
      .filter(isIdentityClosureInst)
      .flatMap(cInst =>
        cInst.tys.headOption.collect {
          case ty: TypeArrow if !containsUnsolvedEVar(ty) => cInst.i -> ty
        }
      )
      .toMap

  def isIdentityClosureInst(inst: Instantiation): Boolean = inst.term match {
    case TermClosure(_, _, None, TermVar(_, 0, _)) => true
    case _                                         => false
  }

  def containsUnsolvedEVar(ty: Type): Boolean = ty match {
    case TypeEVar(_, _, _)    => true
    case TypeArrow(_, t1, t2) =>
      containsUnsolvedEVar(t1) || containsUnsolvedEVar(t2)
    case TypeApp(_, t1, t2) =>
      containsUnsolvedEVar(t1) || containsUnsolvedEVar(t2)
    case TypeAll(_, _, _, _, t) => containsUnsolvedEVar(t)
    case TypeRec(_, _, _, t)    => containsUnsolvedEVar(t)
    case _                      => false
  }

  /** Structural test for raw generic TypeVars (referent = None). A TypeVar with
    * `Some(name)` is a referent-encoded reference (Loophole K Option 1) to a
    * type identifier (e.g. `List`) and is treated as resolved — its `typeToKey`
    * produces the referent name. A `None` referent indicates a generic
    * parameter without a fixed identifier; treat as unresolved. Used in
    * `Grin.buildEnv` to filter `closureTypesGlobal` entries.
    */
  def hasUnresolvedTypeVar(ty: Type): Boolean = ty match {
    case TypeVar(_, _, _, None)    => true
    case TypeVar(_, _, _, Some(_)) => false
    case TypeArrow(_, t1, t2)      =>
      hasUnresolvedTypeVar(t1) || hasUnresolvedTypeVar(t2)
    case TypeApp(_, t1, t2) =>
      hasUnresolvedTypeVar(t1) || hasUnresolvedTypeVar(t2)
    case TypeAll(_, _, _, _, t) => hasUnresolvedTypeVar(t)
    case TypeRec(_, _, _, t)    => hasUnresolvedTypeVar(t)
    case _                      => false
  }

  /** Structural test for an already-monomorphized ADT shape. Used by the
    * `TermTApp` infer arm to recognize that `tyT1 = TypeRec(TypeVariant)` with
    * no free type variables and no unsolved EVars is a residual
    * type-application on a concrete constructor (e.g. `Nil[Node]` after `Nil`
    * was already specialized to `List[Node]`). The `[T]` is then a no-op rather
    * than an error.
    */
  def isMonomorphicAdt(ty: Type): Boolean = ty match {
    case _: TypeRec => !containsUnsolvedEVar(ty) && !hasUnresolvedTypeVar(ty)
    case _          => false
  }

  /** True iff `ty` is an arrow whose param AND return are both unsolved EVars
    * (the `λr. r` identity-closure pattern that produces the pathological
    * `"TypeEVar->TypeEVar"` typeKey). Used in `Grin.scala`'s closure-type
    * resolution to detect when `pureInfer`'s result is the "fully unsolved"
    * shape and the bidirectionally-checked seed should be preferred.
    *
    * Does *not* match arrows with one concrete side (e.g. `EVar -> i32`),
    * preserving pre-existing dispatch behavior for `λ_. concrete_body` closures
    * whose parameter stays unsolved because it's unused.
    */
  def isFullyEVarArrow(ty: Type): Boolean = ty match {
    case TypeArrow(_, _: TypeEVar, _: TypeEVar) => true
    case _                                      => false
  }

  def checkBinding(
      b: Binding
  ): StateEither[(Binding, List[Instantiation])] = b match {
    case NameBind              => EitherT.rightT((NameBind, Nil))
    case t @ TypeVarBind(_, _) => EitherT.rightT((t, Nil))
    case v @ VarBind(_)        => EitherT.rightT((v, Nil))
    case TypeAbbBind(ty, None) =>
      pureKindOf(ty).map(k => (TypeAbbBind(ty, Some(k)), Nil))
    case TermAbbBind(term, None) =>
      pureInfer(term).map { case (ty, insts) =>
        (TermAbbBind(term, Some(ty)), insts)
      }
    case _ => EitherT.rightT(b, Nil)
  }

  def pureInfer(t: Term)(implicit
      checking: Boolean = true
  ): StateEither[(Type, List[Instantiation])] = {
    val body: StateEither[(Type, List[Instantiation])] = for {
      (iT, insts) <- infer(t)
      aT <- apply(iT)(shift = false)
      aI <- insts.traverse(applyInst(_)(shift = false))
    } yield (aT, aI)
    for {
      m <- EitherT.liftF(addMark("p"))
      result <- EitherT(body.value.flatMap(r => peel(m).map(_ => r)))
    } yield result
  }

  /** Infers a type for `exp` with input context `ctx`.
    * @return
    *   the inferred type and the output context.
    */
  def infer(exp: Term)(implicit
      checking: Boolean = true
  ): StateEither[(Type, List[Instantiation])] =
    exp match {
      case TermAscribe(info, t1, typeToAscribe) =>
        for {
          _ <- checkKindStar(typeToAscribe)
          (tyT1, insts) <- pureInfer(t1)
          t <- isSubtypeWithTypeError(
            tyT1,
            typeToAscribe,
            AscribeWrongTypeError(
              info,
              tyT1,
              typeToAscribe
            )
          )
        } yield (t, insts)
      case TermVar(info, idx, _) => Context.getType(info, idx).map((_, Nil))
      case TermClosure(info, variable, Some(variableType), expr) =>
        for {
          _ <- checkKindStar(variableType)
          b <- EitherT.liftF(
            Context.addBinding(variable, VarBind(variableType))
          )
          (tyT2, insts) <- pureInfer(expr)
          // NOTE: The parameter is in scope of the body only. Left in the
          // context, it shifts every binding the terms after the closure
          // refer to, e.g. when the closure is passed as an argument.
          _ <- EitherT.liftF(peel(b))
        } yield (TypeArrow(info, variableType, typeShift(-1, tyT2)), insts)
      case TermClosure(info, variable, None, expr) =>
        for {
          eA <- EitherT.liftF(addEVar("a", info, TypeEFreeBind))
          eC <- EitherT.liftF(addEVar("c", info, TypeEFreeBind))
          b <- EitherT.liftF(addBinding(variable, VarBind(eA)))
          (insts, sol1) <- check(expr, eC)
          eAS <- apply(eA)(shift = true)
          _ <- EitherT.liftF(peel(b))
          eAS1 <- EitherT.liftF(typeShiftOnContextDiff(eAS))
          eCS <- apply(eC)(shift = true)
          aI <- insts.traverse(applyInst(_)(shift = true))
          // Build closure instantiation to have its parameter type
          // available in monomorphization and code-gen phases.
          // Resolve type constructors to TypeIds while context is valid
          resolvedType <- EitherT.liftF(State.inspect { (ctx: Context) =>
            resolveTypeConstructors(eAS1, ctx)
          })
          // Store the closure's full arrow type (param + return) in the
          // instantiation's `tys`. Storing only the param type loses the
          // return-type witness, which downstream `closureTypesMap` builds
          // and the GRIN-side `closureTypesFromBind` consumer need to
          // compute a concrete-arrow typeKey. Without it, the lookup query
          // falls through to the all-arity branch and the GRIN HPT analyzer
          // rejects the merged type-env on shared closure bodies. Existing
          // consumers already match on `TypeArrow` and extract what they
          // need, so the broader form is structurally backward-compatible.
          closureInst = Instantiation(
            i = variable, // Use variable name as identifier
            term = TermClosure(info, variable, None, expr),
            tys = List(
              TypeArrow(info, resolvedType, typeShift(-1, eCS))
            ),
            cls = List(),
            r = Resolution.Closure
          )
        } yield (TypeArrow(info, eAS1, typeShift(-1, eCS)), closureInst :: aI)
      case TermAbs(info, variable, variableType, expr, returnType) =>
        for {
          _ <- checkKindStar(variableType)
          _ <- EitherT.liftF(
            Context.addBinding(variable, VarBind(variableType))
          )
          (inferredType, inferredInsts) <- pureInfer(expr)
          // NOTE: A constructor that doesn't mention every type parameter
          // of its type, e.g. `Err(e)` of `Result[E, A]`, leaves the others
          // open. They're solved by the return type, when the result is
          // checked against it.
          (exprType, insts) <- (
            returnType,
            containsUnsolvedEVar(inferredType)
          ) match {
            case (Some(ty), true) => pureCheckResult(expr, ty).map((ty, _))
            case _ => (inferredType, inferredInsts).pure[StateEither]
          }
          shiftedExprType <- EitherT.liftF(typeShiftOnContextDiff(exprType))
          _ <- returnType match {
            case Some(ty) =>
              isSubtypeWithTypeError(
                ty,
                shiftedExprType,
                WrongReturnTypeError(ty.info, shiftedExprType, ty)
              )
            case _ => ().pure[StateEither]
          }
        } yield (
          TypeArrow(info, variableType, typeShift(-1, shiftedExprType)),
          insts
        )
      case TermApp(info, fun, arg) =>
        for {
          (funType, insts) <- infer(fun)
          simplifiedFun <- EitherT.liftF(simplifyType(funType))
          (ty, (appInsts, solutions, peeled)) <- inferApp(simplifiedFun, arg)
          buildInsts <- Instantiations.build(
            fun,
            solutions,
            insts ::: appInsts,
            peeled
          )
        } yield (ty, buildInsts)
      case TermProj(info, ty, label) =>
        for {
          (tyT1, insts) <- pureInfer(ty)
          tyT1S <- EitherT.liftF(simplifyType(tyT1))
          fieldType <- tyT1S match {
            case TypeRec(_, _, _, TypeRecord(_, fields)) =>
              fields
                .find { case (f, _) => f == label }
                .map { case (_, ty) => typeShift(-1, ty).pure[StateEither] }
                .getOrElse(
                  TypeError.format(
                    FieldNotFoundTypeError(info, tyT1, label)
                  )
                )
            case _ => TypeError.format(NoFieldsOnTypeError(info, tyT1))
          }
        } yield (fieldType, insts)
      case TermMethodProj(info, term, method) =>
        for {
          (tyT1, insts) <- pureInfer(term)
          tyT1S <- EitherT.liftF(simplifyType(tyT1))
          specializedType <- SpecializedMethodUtils.isSpecializedMethod(
            method
          ) match {
            case false =>
              EitherT.rightT[ContextState, Error](Option.empty[Type])
            case true =>
              for {
                idxOpt <- EitherT.liftF(
                  State.inspect((ctx: Context) => nameToIndex(ctx, method))
                )
                ty <- idxOpt.traverse(getType(info, _))
              } yield ty
          }
          methodType <- specializedType match {
            case Some(ty) => ty.pure[StateEither]
            case None     =>
              for {
                rootTypeVarOption <- EitherT.rightT[ContextState, Error](
                  findRootTypeVar(tyT1)
                )
                typeBounds <- EitherT.liftF(
                  getTypeBounds(rootTypeVarOption.getOrElse(tyT1S))
                )
                baseMethod =
                  SpecializedMethodUtils.extractBaseMethodName(method)
                ty <- inferMethod(tyT1, tyT1S, typeBounds, baseMethod, info)
              } yield ty
          }
        } yield (methodType, insts)
      case TermAssocProj(info, ty, method) =>
        for {
          tyS <- EitherT.liftF(simplifyType(ty))
          specializedType <- SpecializedMethodUtils.isSpecializedMethod(
            method
          ) match {
            case false =>
              EitherT.rightT[ContextState, Error](Option.empty[Type])
            case true =>
              for {
                idxOpt <- EitherT.liftF(
                  State.inspect((ctx: Context) => nameToIndex(ctx, method))
                )
                ty <- idxOpt.traverse(getType(info, _))
              } yield ty
          }
          assocMethodType <- specializedType match {
            case Some(ty) => ty.pure[StateEither]
            case None     =>
              for {
                rootTypeVarOption <- EitherT.rightT[ContextState, Error](
                  findRootTypeVar(ty)
                )
                typeBounds <- EitherT.liftF(
                  getTypeBounds(rootTypeVarOption.getOrElse(tyS))
                )
                baseMethod =
                  SpecializedMethodUtils.extractBaseMethodName(method)
                ty <- inferMethod(ty, tyS, typeBounds, baseMethod, info)
              } yield ty
          }
        } yield (assocMethodType, Nil)
      case TermFix(info, t1) =>
        for {
          (tyT1, insts) <- infer(t1)
          tyT1S <- EitherT.liftF(simplifyType(tyT1))
          bodyType <- tyT1S match {
            case TypeArrow(_, tyT11, tyT12) => tyT12.pure[StateEither]
            case _                          =>
              TypeError.format(InvalidFunctionTypeError(info, tyT1S))
          }
        } yield (bodyType, insts)
      case TermRecord(info, fields) =>
        fields
          .traverse { case (v, term) =>
            pureInfer(term).map { case (t, insts) => ((v, t), insts) }
          }
          .map(v =>
            val (r, insts) = v.unzip
            (TypeRecord(info, r), insts.flatten)
          )
      case TermFold(info, tyS) =>
        EitherT
          .liftF(simplifyType(tyS))
          .flatMap(_ match {
            case TypeRec(_, _, _, tyT) =>
              (
                TypeArrow(info, typeSubstituteTop(tyS, tyT), tyS): Type,
                Nil
              ).pure
            case _ =>
              TypeError.format(InvalidFoldForRecursiveTypeError(info, tyS))
          })
      case TermLet(_, variable, t1, t2) =>
        for {
          (tyT1, sol1) <- infer(t1)
          _ <- EitherT.liftF(addBinding(variable, VarBind(tyT1)))
          (tyT2, sol2) <- pureInfer(t2)
        } yield (typeShift(-1, tyT2), sol1 ::: sol2)
      case TermTAbs(info, v, cls, t) =>
        for {
          typeClassKinds <- cls.traverse(getTypeClassKind(_))
          kind = typeClassKinds.headOption.getOrElse(KindStar)
          _ <- EitherT.liftF(addBinding(v, TypeVarBind(kind, cls)))
          _ <- typeClassKinds.forall(_ == kind) match {
            case false =>
              TypeError.format(KindTypeClassMismatchTypeError(info, cls))
            case true => ().pure[StateEither]
          }
          ty <- pureInfer(t).map { case (t, insts) =>
            (TypeAll(info, v, kind, cls, t), insts)
          }
        } yield ty
      case t @ TermTApp(info, expr, ty2) =>
        for {
          k2 <- kindOf(ty2)
          (ty1, insts) <- pureInfer(expr)
          tyT1 <- EitherT.liftF(simplifyType(ty1))
          ty <- tyT1 match {
            case TypeAll(_, _, k1, _, tyT2) =>
              typeErrorEitherCond(
                k1 == k2,
                typeSubstituteTop(ty2, tyT2),
                InvalidTypeArgumentTypeError(ty2.info, ty2)
              )
            // After monomorphization, a `TermTApp(TermVar(f), T)` may
            // reference an already-specialized bind whose type has already
            // had the TypeAll unwrapped — the TermTApp wrapper is residual.
            // Return the un-simplified `ty1` so a recursive ADT type stays
            // in compact `TypeApp(TypeId, T)` form rather than the unfolded
            // `TypeRec(TypeVariant(...))` produced by `simplifyType`. The
            // unfolded form would propagate up and fail subtyping against
            // declared compact-form types.
            case _ if !checking =>
              ty1.pure[StateEither]
            // A monomorphized constructor reaches here with `tyT1` =
            // `TypeRec(TypeVariant(...))` rather than a `TypeAll`. The
            // TermTApp wrapper is residual — passing `ty1` through preserves
            // the concrete type. Guarded on `isMonomorphicAdt` so a
            // type-applied primitive (e.g. `tyT1 = TypeInt`) still errors.
            case _ if isMonomorphicAdt(tyT1) =>
              ty1.pure[StateEither]
            case _ =>
              TypeError.format(
                TypeArgumentsNotAllowedTypeError(
                  ty2.info,
                  tyT1
                )
              )
          }
          // A bare `TermTApp(TermVar, T)` in argument or value position
          // carries no inst by default — `infer` for application sites only
          // calls `Instantiations.build` on the function position, so a
          // TermTApp elsewhere falls through. Without an inst,
          // `replaceInstantiations` cannot redirect the TermVar to its
          // specialised bind, leaving its De Bruijn index stale. As the
          // bind list grows (insertions from other specialisations), the
          // stale index resolves to an unrelated binding.
          //
          // Calling `Instantiations.build` directly on the TermTApp here
          // generates the inst. Build is a no-op for non-TermVar heads so
          // this is safe in all callsites.
          buildInsts <- Instantiations.build(t, Nil, insts)
        } yield (ty, buildInsts)
      case TermMatch(info, exprTerm, cases) =>
        for {
          // Get the type of the expression to match.
          (exprType, exprInsts) <- pureInfer(exprTerm)
          caseType <- cases.foldRight(
            (None: Option[Type], List[Instantiation]()).pure[StateEither]
          ) { case ((pattern, term), acc) =>
            for {
              (a, accInsts) <- acc
              mark <- EitherT.liftF(addMark("m"))
              appExprType <- exprType match {
                case TypeEVar(_, _, _) => apply(exprType)(shift = false)
                case _                 => exprType.pure[StateEither]
              }
              (patternType, variables, patternInsts) <- inferPattern(
                pattern,
                appExprType
              )(checking)
              (caseExprType, caseExprInsts) <- pureInfer(term)
              _ <- a match {
                case None    => true.pure[StateEither]
                case Some(t) => subtype(caseExprType, t)
              }
              _ <- patternType
                .map(subtype(appExprType, _))
                .getOrElse(EitherT.pure[ContextState, Error](()))
              cT <- caseExprType match {
                case TypeEVar(_, _, _) => apply(caseExprType)(shift = false)
                case _                 =>
                  typeShift(-variables.length, caseExprType)
                    .pure[StateEither]
              }
              _ <- EitherT.liftF(peel(mark))
            } yield (Some(cT), accInsts ::: patternInsts ::: caseExprInsts)
          }
        } yield caseType match {
          case (t, insts) => (t.getOrElse(TypeUnit(info)), exprInsts ::: insts)
        }
      case TermTag(info, tag, t1, ty1) =>
        for {
          tyS <- EitherT.liftF(simplifyType(ty1))
          tySVar <- tyS match {
            case TypeRec(_, _, _, v @ TypeVariant(_, _)) => v.pure[StateEither]
            case _                                       =>
              TypeError.format(TagNotVariantTypeError(info, ty1))
          }
          tyTiExpected <- tySVar.v
            .find(_._1 == tag)
            .map { case (_, ty) =>
              typeSubstituteTop(findRootType(ty1), ty).pure[StateEither]
            }
            .getOrElse(
              TypeError.format(
                TagVariantFieldNotFoundTypeError(info, ty1, tag)
              )
            )
          (tyTi, insts) <- pureInfer(t1)
          _ <- isTypeEqualWithTypeError(
            tyTi,
            tyTiExpected,
            TagFieldMismatchTypeError(info, tyTi, tyTiExpected)
          )
        } yield (typeSubstituteTop(ty1, tySVar), insts)
      case TermTrue(info)               => (TypeBool(info), Nil).pure
      case TermFalse(info)              => (TypeBool(info), Nil).pure
      case TermInt(info, _)             => (TypeInt(info), Nil).pure
      case TermFloat(info, _)           => (TypeFloat(info), Nil).pure
      case TermString(info, _)          => (TypeString(info), Nil).pure
      case TermUnit(info)               => (TypeUnit(info), Nil).pure
      case TermBuiltin(ty)              => (ty, Nil).pure
      case TermClassMethod(info, ty, _) => (ty, Nil).pure
    }

  /** Infers the application of one argument `exp` to a function of type
    * `funType`. Besides the collected instantiations and solutions, returns the
    * fresh existential variables introduced for every peeled `TypeAll`
    * quantifier (outermost first). An under-applied generic call produces fewer
    * solutions than quantifiers; `Instantiations.build` pads the collected type
    * list with these peeled EVars so the instantiation stays completable in
    * place by later applications of the partial result.
    */
  def inferApp(
      funType: Type,
      exp: Term
  ): StateEither[
    (Type, (List[Instantiation], List[TypeESolutionBind], List[TypeEVar]))
  ] =
    def iter(
        funType: Type,
        exp: Term,
        acc: (List[Instantiation], List[TypeESolutionBind])
    ): StateEither[
      (Type, (List[Instantiation], List[TypeESolutionBind], List[TypeEVar]))
    ] =
      funType match {
        case TypeAll(info, _, _, cls, tpe) =>
          for {
            eV <- EitherT.liftF(addEVar("a", exp.info, TypeEFreeBind, cls))
            reduced = typeSubstituteTop(eV, tpe)
            (ty, (insts, solutions, peeled)) <- iter(reduced, exp, acc)
          } yield (ty, (acc._1 ::: insts, acc._2 ::: solutions, eV :: peeled))
        case eA: TypeEVar =>
          for {
            (a1, a2, s1) <- insertEArrow(eA)
            (insts, solutions) <- check(exp, a1)
          } yield (a2, (acc._1 ::: insts, acc._2 ::: (s1 :: solutions), List()))
        case TypeArrow(_, argT, restT) =>
          check(exp, argT).map { case (insts, solutions) =>
            (restT, (acc._1 ::: insts, acc._2 ::: solutions, List()))
          }
        case _ =>
          TypeError.format(VariableNotFunctionTypeError(exp.info, funType))
      }
    iter(funType, exp, (List(), List()))

  def inferMethod(
      ty: Type,
      simplifiedType: Type,
      typeBounds: List[TypeClass],
      method: String,
      info: Info
  ): StateEither[Type] = {
    (simplifiedType, findRootTypeVar(ty), typeBounds) match {
      case (rec: TypeRec, Some(rootTypeVar), _) =>
        getTypeMethod(
          info,
          ty,
          rootTypeVar,
          method,
          Some(rec.v.stripPrefix("@"))
        )
      case (_: TypeAbs, Some(rootTypeVar), _) =>
        getTypeMethod(info, ty, rootTypeVar, method)
      case (_: TypeVar | _: TypeApp, _, cls) =>
        inferTypeClassMethod(info, method, cls, simplifiedType)
      case (TypeAll(_, _, _, _, tpe), _, _) =>
        TypeError.format(
          MissingTypeAnnotation(info, typeShift(-1, simplifiedType))
        )
      case _ =>
        TypeError.format(NoMethodsOnTypeError(info, simplifiedType))
    }
  }

  def inferTypeClassMethod(
      info: Info,
      method: String,
      cls: List[TypeClass],
      simplifiedType: Type
  ): StateEither[Type] =
    for {
      methodTypes <- cls.traverse(getTypeClassMethodType(_, method))
      ty <- methodTypes match {
        case h :: Nil => h.pure[StateEither]
        case Nil      =>
          TypeError.format(NoMethodsOnTypeError(info, simplifiedType))
        case _ =>
          TypeError.format(
            MultipleTypeClassMethodsFound(info, cls, method)
          )
      }
    } yield ty

  def typeErrorEitherCond[T](
      cond: Boolean,
      value: T,
      error: TypeError
  ): StateEither[T] =
    cond match {
      case true  => value.pure[StateEither]
      case false => TypeError.format(error)
    }

  def inferPattern(
      p: Pattern,
      matchExprType: Type
  )(implicit
      checking: Boolean = true
  ): StateEither[(Option[Type], List[String], List[Instantiation])] =
    p match {
      case t: Term => infer(t).map { (ty, insts) => (Some(ty), List(), insts) }
      case PatternDefault(_)        => EitherT.pure((None, List(), List()))
      case n @ PatternNode(_, _, _) =>
        inferNodePattern(n, matchExprType)(checking)
    }

  def inferNodePattern(
      p: PatternNode,
      matchExprType: Type
  )(implicit
      checking: Boolean
  ): StateEither[(Option[Type], List[String], List[Instantiation])] = for {
    unfoldedExprType <- EitherT.liftF(unfoldType(matchExprType))
    v <- unfoldedExprType match {
      case TypeVariant(_, fields) =>
        for {
          ty <- fields
            .find(_._1 == p.tag)
            .map { case (_, v) => v.pure[StateEither] }
            .getOrElse(
              TypeError.format(
                MatchVariantPatternMismatchTypeError(
                  p.info,
                  matchExprType,
                  p.tag
                )
              )
            )
          variables <- ty match {
            case tyR @ TypeRecord(_, _) =>
              inferPattern(p, tyR)(checking).map(_._2)
            case _ => List().pure[StateEither]
          }
        } yield (Some(matchExprType), variables, List())
      case TypeRecord(_, fields) =>
        for {
          // NOTE: In case we're not in process of type checking, there's no
          // need to do additional type fetching/checking on the pattern tag
          // type. Useful during code generation as we can escape further
          // monomorphization for specialized type patterns.
          _ <- checking match {
            case true =>
              val idx = EitherT.liftF(
                State.inspect((ctx: Context) => Context.nameToIndex(ctx, p.tag))
              )
              idx.flatMap(i =>
                i.map(getType(p.info, _))
                  .getOrElse(
                    TypeError.format(
                      MatchRecordPatternMismatchTypeError(
                        p.info,
                        matchExprType,
                        p.tag
                      )
                    )
                  )
              )
            case false => ().pure[StateEither]
          }
          variables <- bindFieldsToVars(
            p.info,
            fields,
            p.vars,
            matchExprType
          )
        } yield (Some(matchExprType), variables, List())
      case TypeEVar(info, _, _) => inferNodePatternWithEVar(info, p)
      case _                    =>
        TypeError.format(
          MatchExprNotDataTypeError(p.info, matchExprType, p.tag)
        )
    }
  } yield v

  def inferNodePatternWithEVar(
      info: Info,
      p: PatternNode
  )(implicit
      checking: Boolean = true
  ): StateEither[(Option[Type], List[String], List[Instantiation])] = for {
    optionType <- EitherT.liftF(getAlgebraicDataTypeVar(info, p.tag))
    v <- optionType match {
      case Some(ty) =>
        for {
          tyS <- EitherT.liftF(simplifyType(ty))
          eVars <- EitherT.liftF(extractEVarsFromTypeAbs(tyS))
          tyA = eVars.foldLeft(ty: Type)((acc, eA) => TypeApp(eA.info, acc, eA))
          (tP, vars, insts) <- inferPattern(p, tyA)(checking)
        } yield (tP, vars, insts)
      case _ => TypeError.format(MatchNodePatternNotFound(p.info, p))
    }
  } yield v

  def extractEVarsFromTypeAbs(ty: Type): ContextState[List[TypeEVar]] = {
    def iter(t: Type, acc: List[TypeEVar]) = t match {
      case TypeAbs(info, i, tyB) =>
        for {
          eA <- addEVar(i, info, TypeEFreeBind)
          a <- extractEVarsFromTypeAbs(tyB)
        } yield eA :: a
      case _ => acc.pure[ContextState]
    }
    iter(ty, List())
  }

  def bindFieldsToVars(
      info: Info,
      fields: List[(String, Type)],
      vars: List[String],
      exprType: Type
  ): StateEither[List[String]] =
    fields.length == vars.length match {
      case true =>
        val t = fields.zipWithIndex.zip(vars).traverse { case ((f, i), v) =>
          isRecursiveType(f._2).map(isRecType => {
            val variableName = isRecType match {
              case true  => s"$v'"
              case false => v
            }
            (variableName, f._2, i)
          })
        }
        EitherT.right(
          t.flatMap(v =>
            v.traverse { case (v, ty, idx) =>
              Context.addBinding(v, VarBind(typeShift(idx, ty)))
            }
          )
        )
      case false =>
        TypeError.format(
          MatchPatternWrongVarsTypeError(
            info,
            exprType,
            fields.length,
            vars.length
          )
        )
    }

  def unfoldType(tyS: Type): ContextState[Type] =
    simplifyType(tyS).map(_ match {
      case TypeRec(_, _, _, tyT) =>
        typeSubstituteTop(findRootType(tyS), tyT)
      case ty => ty
    })

  def simplifyType(ty: Type): ContextState[Type] =
    for {
      tyA <- apply(ty)(shift = false).getOrElse(ty)
      tyT <- tyA match {
        case TypeApp(info, tyT1, tyT2) =>
          simplifyType(tyT1).map(TypeApp(info, _, tyT2))
        // NOTE: Here we return the original type, not the one ewe tried to apply.
        // Since we wanna extract type application only for applied types.
        case _ => ty.pure[ContextState]
      }
      tyT1 <- computeType(tyT).semiflatMap(simplifyType(_)).getOrElse(tyT)
    } yield tyT1

  /** Recover a `TypeAbb` for a `TypeVar` whose stored `ctxLen` no longer
    * matches the live context length (typically because a `Context.run` scope
    * exited and shifted indices). Recomputes the index relative to the current
    * notes and retries the lookup.
    *
    * Triggered when a monadic bind over a non-unit continuation re-checks the
    * method body at a smaller context than the one that originally stamped the
    * type variables.
    */
  def recoverStaleTypeVar(idx: Int, ctxLen: Int): StateOption[Type] =
    OptionT
      .liftF[ContextState, Int](State.inspect { (ctx: Context) =>
        getNotes(ctx).toList.length
      })
      .flatMap { filteredLen =>
        val adjustedIdx = idx - ctxLen + filteredLen
        (adjustedIdx != idx && adjustedIdx >= 0) match {
          case true  => getTypeAbb(adjustedIdx)
          case false => OptionT.none
        }
      }

  def computeType(ty: Type): StateOption[Type] = ty match {
    case TypeVar(_, idx, ctxLen, referent) =>
      // Loophole K Option 1: prefer name-based recovery via referent before
      // falling back to uniform-shift `recoverStaleTypeVar`. The referent is
      // the original top-level type name stamped at desugar time. After
      // mid-list bind inserts (monomorphization specs), the stored idx may
      // point to a wrong slot — name lookup recovers the current idx.
      val nameRecovered: StateOption[Type] = referent match {
        case Some(name) =>
          OptionT
            .liftF[ContextState, Option[Int]](State.inspect { (ctx: Context) =>
              nameToIndex(ctx, name)
            })
            .flatMap {
              case Some(newIdx) if newIdx != idx => getTypeAbb(newIdx)
              case _                             => OptionT.none
            }
        case None => OptionT.none
      }
      getTypeAbb(idx)
        .orElse(nameRecovered)
        .orElse(recoverStaleTypeVar(idx, ctxLen))
    case TypeApp(info, TypeAbs(_, _, tyT12), tyT2) =>
      OptionT.some[ContextState](typeSubstituteTop(tyT2, tyT12))
    case TypeApp(info, TypeId(_, name), tyT2) =>
      // Handle TypeApp(TypeId, arg) by looking up the TypeId and applying the argument
      for {
        idx <- OptionT.liftF[ContextState, Option[Int]](State.inspect {
          (ctx: Context) =>
            Context.nameToIndex(ctx, name)
        })
        index <- OptionT.fromOption[ContextState](idx)
        typeAbb <- getTypeAbb(index)
        // The type abbreviation should be a TypeAbs, apply tyT2 to it
        result <- typeAbb match {
          case TypeAbs(_, _, tyT12) =>
            OptionT.some[ContextState](typeSubstituteTop(tyT2, tyT12))
          case _ =>
            OptionT.none[ContextState, Type] // Not a type abstraction
        }
      } yield result
    case _ => OptionT.none[ContextState, Type]
  }

  @tailrec
  def findRootType(ty: Type): Type = ty match {
    case v @ TypeVar(_, _, _, _) => v
    case TypeApp(_, ty1, ty2)    => findRootType(ty1)
    case _                       => ty
  }

  @tailrec
  def findRootTypeVar(ty: Type): Option[TypeVar] = ty match {
    case v: TypeVar           => Some(v)
    case TypeApp(_, ty1, ty2) => findRootTypeVar(ty1)
    case _                    => None
  }

  def getTypeAbb(index: Int): StateOption[Type] =
    Context
      .getBinding(UnknownInfo, index)
      .toOption
      .flatMap(_ match {
        case TypeAbbBind(ty, _) => OptionT.some(ty)
        case _                  => OptionT.none
      })

  def getTypeBounds(ty: Type): ContextState[List[TypeClass]] = ty match {
    case TypeVar(info, index, _, _) =>
      Context
        .getBinding(UnknownInfo, index)
        .getOrElse(List())
        .map(_ match {
          case TypeVarBind(_, cls) => cls
          case _                   => List()
        })
    case _ => List().pure
  }

  def isTypeEqualWithTypeError(
      ty1: Type,
      ty2: Type,
      error: TypeError
  ): StateEither[Type] = for {
    isEqual <- EitherT.liftF(isTypeEqual(ty1, ty2))
    t <- typeErrorEitherCond(
      isEqual,
      ty1,
      error
    )
  } yield t

  def isSubtypeWithTypeError(
      ty1: Type,
      ty2: Type,
      error: TypeError
  ): StateEither[Type] = for {
    (isEqual, _) <- subtype(ty1, ty2)
    t <- typeErrorEitherCond(
      isEqual,
      ty1,
      error
    )
  } yield t

  def isRecursiveType(ty: Type): ContextState[Boolean] =
    simplifyType(ty)
      .map(_ match {
        case _: TypeRec => true
        case v          => false
      })

  def pureKindOf(t: Type): StateEither[Kind] = Context.runE(kindOf(t))

  def kindOf(t: Type): StateEither[Kind] = t match {
    case TypeArrow(_, ty1, ty2) =>
      for {
        _ <- checkKindStar(ty1)
        _ <- checkKindStar(ty1)
      } yield KindStar
    case TypeVar(info, idx, _, _) => getKind(info, idx)
    case TypeId(info, name)       =>
      // TypeId might be a monomorphized type or a type constructor
      // Try to look it up in the context
      for {
        idxOpt <- EitherT.liftF(
          State.inspect[Context, Option[Int]](ctx =>
            Context.nameToIndex(ctx, name)
          )
        )
        kind <- idxOpt match {
          case Some(idx) => getKind(info, idx)
          case None      =>
            // Not found in context - might be a monomorphized name like "List#i32"
            // These are fully applied types, so they have kind *
            EitherT.rightT[ContextState, String](KindStar)
        }
      } yield kind
    case TypeRecord(_, fields) =>
      fields
        .traverse(f => checkKindStar(f._2))
        .map(_ => KindStar)
    case TypeAll(_, tyX, k1, cls, tyT2) =>
      for {
        _ <- EitherT.liftF(Context.addBinding(tyX, TypeVarBind(k1, cls)))
        _ <- checkKindStar(tyT2)
      } yield KindStar
    case TypeAbs(_, tyX, tyT2) =>
      for {
        _ <- EitherT.liftF(addBinding(tyX, TypeVarBind(KindStar)))
        k <- pureKindOf(tyT2)
      } yield KindArrow(KindStar, k)
    case TypeApp(info, tyT1, tyT2) =>
      for {
        k1 <- pureKindOf(tyT1)
        k2 <- pureKindOf(tyT2)
        k <- k1 match {
          case KindArrow(k11, k12) =>
            typeErrorEitherCond(
              k11 == k2,
              k12,
              KindParameterMismatchTypeError(
                info,
                tyT2,
                k2,
                k11
              )
            )
          case _ => TypeError.format(NoTypeArgumentsTypeError(info, tyT1))
        }
      } yield k
    case TypeRec(_, tyX, k1, tyT2) =>
      for {
        _ <- EitherT.liftF(addBinding(tyX, TypeVarBind(k1)))
        k <- pureKindOf(tyT2)
      } yield k
    case _ => EitherT.rightT(KindStar)
  }

  def checkKindStar(ty: Type): StateEither[Kind] =
    pureKindOf(ty).flatMap { k =>
      typeErrorEitherCond(
        k == KindStar,
        KindStar,
        InvalidTypeArgumentTypeError(ty.info, ty)
      )
    }

  def checkTypeInstance(name: String, b: Binding): StateEither[Unit] =
    (name, b) match {
      case (
            Desugar.TypeInstancePattern(cls, ty),
            TypeClassInstanceBind(instCls, instTy, m2, params)
          ) =>
        for {
          traitKind <- getTypeClassKind(TypeClass(instTy.info, instCls))
          tyKind <- pureKindOf(instTy)
          // NOTE: The instance is declared for the type applied to its type
          // variables, and that is the type that must have the trait's kind.
          instKind = kindOfApplied(tyKind, params.length)
          _ <- typeErrorEitherCond(
            instKind == Some(traitKind),
            (),
            TraitInstanceKindMismatchTypeError(
              instTy.info,
              instCls,
              ty,
              params,
              traitKind,
              tyKind,
              instKind
            )
          )
          m1 <- EitherT.liftF(getTypeClassMethods(cls))
          v <- difference(m1, m2) match {
            case Nil  => ().pure[StateEither]
            case diff =>
              TypeError.format(
                MissingTypeInstanceMethods(UnknownInfo, ty, cls, diff)
              )
          }
        } yield v
      case _ => ().pure
    }

  def checkTypeInstanceMethodBinding(
      name: String,
      b: Binding
  ): StateEither[Unit] = (name, b) match {
    case (
          Desugar.TypeInstanceMethodPattern(method, typeName, className),
          TermAbbBind(_, Some(ty))
        ) =>
      for {
        typeClassMethodType <- getTypeClassMethodType(
          TypeClass(ty.info, className),
          method
        )
        (instTy, params) <- getTypeInstance(ty.info, className, typeName)
        ctxLength <- EitherT.liftF(
          State.inspect((ctx: Context) => ctx._1.length)
        )
        expectedType = toTypeInstanceMethodType(
          typeClassMethodType,
          instTy,
          params,
          ctxLength
        )
        isEqual <- EitherT.liftF(isTypeEqual(expectedType, ty))
        v <- isEqual match {
          case true  => ().pure[StateEither]
          case false =>
            TypeError.format(
              InvalidTypeInstanceMethod(
                ty.info,
                ty,
                typeClassMethodType,
                method,
                typeName,
                className
              )
            )
        }
      } yield v
    case _ => ().pure
  }

  /** Returns the kind of a type of kind `k` applied to `args` types, if it can
    * take that many.
    */
  def kindOfApplied(k: Kind, args: Int): Option[Kind] = (k, args) match {
    case (_, 0)                => Some(k)
    case (KindArrow(_, k2), n) => kindOfApplied(k2, n - 1)
    case _                     => None
  }

  /** Retrieves the type and the type variables a type class instance is
    * declared for.
    */
  def getTypeInstance(
      info: Info,
      className: String,
      typeName: String
  ): StateEither[(Type, List[String])] =
    for {
      idx <- EitherT.liftF(
        State.inspect((ctx: Context) =>
          Context
            .nameToIndex(ctx, Desugar.toTypeInstanceBindID(className, typeName))
        )
      )
      binding <- idx match {
        case Some(i) => Context.getBinding(info, i)
        case None    => TypeError.format(BindingNotFoundTypeError(info))
      }
      instance <- binding match {
        case TypeClassInstanceBind(_, ty, _, params) =>
          (ty, params).pure[StateEither]
        case _ => TypeError.format(BindingNotFoundTypeError(info))
      }
    } yield instance

  /** Builds the type that an instance method must have: the type of the type
    * class method with `Self` replaced by the instance type applied to its type
    * variables, quantified over those variables.
    */
  def toTypeInstanceMethodType(
      methodType: Type,
      instTy: Type,
      params: List[String],
      ctxLength: Int
  ): Type = methodType match {
    case TypeAll(info, _, _, _, body) =>
      val arity = params.length
      val instance =
        params.indices.foldLeft(typeShift(arity, instTy))((acc, i) =>
          TypeApp(info, acc, TypeVar(info, arity - 1 - i, ctxLength + arity))
        )
      val instanceMethodType =
        typeSubstituteTop(instance, typeShiftAbove(arity, 1, body))
      params.foldRight(instanceMethodType)(
        TypeAll(info, _, KindStar, Nil, _)
      )
    case _ => methodType
  }

  def getTypeClassKind(cls: TypeClass): StateEither[Kind] =
    for {
      idx <- EitherT.liftF(
        State.inspect((ctx: Context) =>
          Context
            .nameToIndex(ctx, cls.name)
        )
      )
      k <- idx match {
        case Some(i) => getKind(cls.info, i)
        case None    => TypeError.format(TypeClassNotFound(cls.info, cls.name))
      }
    } yield k

  def getKind(info: Info, idx: Int): StateEither[Kind] =
    Context
      .getBinding(info, idx)
      .flatMap(_ match {
        case TypeVarBind(k, _)       => k.pure
        case TypeAbbBind(_, Some(k)) => k.pure
        case TypeAbbBind(_, None)    =>
          TypeError.format(NoKindForTypeError(info, idx))
        case TypeClassBind(k) => k.pure
        case _ => TypeError.format(BindingNotFoundTypeError(info))
      })

  /** Checks (solves exist vars) that `exp` has type `t` with input context
    * `ctx`.
    */
  def check(
      exp: Term,
      t: Type
  )(implicit
      checking: Boolean = true
  ): StateEither[(List[Instantiation], List[TypeESolutionBind])] =
    (exp, t) match {
      // 1I :: ((), 1)
      case (_, _: TypeAny)                   => (Nil, Nil).pure
      case (TermUnit(_), TypeUnit(_))        => (Nil, Nil).pure
      case (TermFloat(_, _), TypeFloat(_))   => (Nil, Nil).pure
      case (TermString(_, _), TypeString(_)) => (Nil, Nil).pure
      case (TermInt(_, _), TypeInt(_))       => (Nil, Nil).pure
      case (TermTrue(_), TypeBool(_))        => (Nil, Nil).pure
      case (TermFalse(_), TypeBool(_))       => (Nil, Nil).pure
      // ->I :: (λx.e, A→B)
      case (TermClosure(info, arg, None, exp), TypeArrow(_, argT, expT)) =>
        for {
          b <- EitherT.liftF(addBinding(arg, VarBind(argT)))
          (insts, sol) <- check(exp, expT) // Γ,α ⊢ e ⇐ A ⊣ ∆,α,Θ
          // NOTE: The `argT` parameter is reduced and included as
          // type solution, as its solution might be lost in the
          // inferring of a nested expression.
          redArgT <- apply(argT)
          redExpT <- apply(expT)
          _ <- EitherT.liftF(peel(b))
          // Resolve type constructors to TypeIds while context is valid
          resolvedArgType <- EitherT.liftF(State.inspect { (ctx: Context) =>
            resolveTypeConstructors(redArgT, ctx)
          })
          resolvedExpType <- EitherT.liftF(State.inspect { (ctx: Context) =>
            resolveTypeConstructors(redExpT, ctx)
          })
          // Build closure instantiation with full arrow type (needed for code gen).
          // The full type enables correct return type inference during code generation.
          // Normalize TypeVar ctxLens in the arrow type down to the enclosing
          // method's context. The `apply(redArgT/redExpT)` calls above ran
          // while the closure's arg was still bound, so any captured TypeVars
          // carry an inside-closure ctxLen. Unshifting here means downstream
          // phases see a consistent ctxLen across regular and closure insts.
          fullArrow = TypeArrow(info, resolvedArgType, resolvedExpType)
          normalizedArrow <- EitherT.liftF(typeShiftOnContextDiff(fullArrow))
          closureInst = Instantiation(
            i = arg,
            term = TermClosure(info, arg, None, exp),
            tys = List(normalizedArrow),
            cls = List(),
            r = Resolution.Closure
          )
        } yield (
          insts :+ closureInst,
          TypeESolutionBind(redArgT, fromClosurePrepend = true) +: sol
        )
      // ∀I :: (e, ∀α.A)
      case (exp, TypeAll(_, uA, k, cls, tpe)) =>
        for {
          b <- EitherT.liftF(addBinding(uA, TypeVarBind(k, cls)))
          insts <- check(exp, tpe)
          _ <- EitherT.liftF(peel(b))
        } yield insts
      // Sub :: (e, B)
      case (exp, tpe) =>
        for {
          (expType, insts) <- infer(exp) // Γ ⊢ e ⇒ A ⊣ Θ
          redExpType <- apply(expType)
          reducedType <- apply(tpe)
          (r, solutions) <- subtype(redExpType, reducedType)
          _ <- r match {
            case true  => ().pure[StateEither]
            case false =>
              TypeError.format(
                InvalidSubtypeTypeError(exp.info, redExpType, reducedType)
              )
          }
        } yield (insts, solutions)
    }

  /** Checks the result of `exp` against `tpe`, see `checkResult`. The context
    * is left as it was found.
    */
  def pureCheckResult(exp: Term, tpe: Type)(implicit
      checking: Boolean = true
  ): StateEither[List[Instantiation]] = {
    val body = for {
      insts <- checkResult(exp, tpe)
      appliedInsts <- insts.traverse(applyInst(_)(shift = false))
    } yield appliedInsts
    for {
      m <- EitherT.liftF(addMark("p"))
      result <- EitherT(body.value.flatMap(r => peel(m).map(_ => r)))
    } yield result
  }

  /** Checks that the result of `exp` has the type `tpe`: every branch of a
    * match and the body of a let are checked against it, any other term is
    * checked as a whole. Existential variables that the term leaves open are
    * solved by `tpe` that way, where inferring the type of the term first would
    * lose them at the end of the branch.
    */
  def checkResult(exp: Term, tpe: Type)(implicit
      checking: Boolean = true
  ): StateEither[List[Instantiation]] = exp match {
    case TermMatch(_, exprTerm, cases) =>
      for {
        (exprType, exprInsts) <- pureInfer(exprTerm)
        caseInsts <- cases.foldRight(
          List[Instantiation]().pure[StateEither]
        ) { case ((pattern, term), acc) =>
          for {
            accInsts <- acc
            mark <- EitherT.liftF(addMark("m"))
            appExprType <- exprType match {
              case TypeEVar(_, _, _) => apply(exprType)(shift = false)
              case _                 => exprType.pure[StateEither]
            }
            (patternType, variables, patternInsts) <- inferPattern(
              pattern,
              appExprType
            )(checking)
            termInsts <- checkResult(term, typeShift(variables.length, tpe))
            _ <- patternType
              .map(subtype(appExprType, _))
              .getOrElse(EitherT.pure[ContextState, Error](()))
            appliedInsts <- termInsts.traverse(applyInst(_)(shift = false))
            _ <- EitherT.liftF(peel(mark))
          } yield accInsts ::: patternInsts ::: appliedInsts
        }
      } yield exprInsts ::: caseInsts
    case TermLet(_, variable, t1, t2) =>
      for {
        (tyT1, insts1) <- infer(t1)
        _ <- EitherT.liftF(addBinding(variable, VarBind(tyT1)))
        insts2 <- checkResult(t2, typeShift(1, tpe))
      } yield insts1 ::: insts2
    case _ => check(exp, tpe).map(_._1)
  }

  /** Applies `ctx` to `inst` (substituting existential vars for their solutions
    * for instantation types).
    */
  def applyInst(
      inst: Instantiation
  )(implicit shift: Boolean = true): StateEither[Instantiation] =
    inst.tys
      .traverse(applyC(_)(shift = shift))
      .map(v => v.unzip)
      .map { case (tys, cls) =>
        Instantiation(inst.i, inst.term, tys, inst.cls ::: cls.flatten, inst.r)
      }

  /** Applies `ctx` to `tpe` (substituting existential vars for their
    * solutions).
    */
  def apply(t: Type)(implicit shift: Boolean = true): StateEither[Type] =
    applyC(t).map(_._1)

  def applyC(
      t: Type
  )(implicit shift: Boolean = true): StateEither[(Type, List[TypeClass])] =
    t match {
      case ev: TypeEVar =>
        EitherT
          .liftF(Context.solution(ev, shift))
          .flatMap(
            _.map { case (ty1, cls1) =>
              applyC(ty1).map { case (ty2, cls2) => (ty2, cls1 ::: cls2) }
            }.getOrElse((ev: Type, ev.cls).pure)
          )
      case TypeArrow(info, a, b) =>
        for {
          (t1, cls1) <- applyC(a)
          (t2, cls2) <- applyC(b)
        } yield (TypeArrow(info, t1, t2), cls1 ::: cls2)
      case TypeApp(info, a, b) =>
        for {
          (t1, cls1) <- applyC(a)
          (t2, cls2) <- applyC(b)
        } yield (TypeApp(info, t1, t2), cls1 ::: cls2)
      case TypeAll(info, i, k, cls, tpe) =>
        applyC(tpe).map { case (t, c) =>
          (TypeAll(info, i, k, cls, t), c)
        }
      case _ => (t, List[TypeClass]()).pure
    }

  /** Derives a subtyping relationship `tpeA <: tpeB` with input context `ctx`.
    * See Figure 9.
    * @return
    *   true value if `tpeA` is subtype of `typB`
    */
  def subtype(
      tpeA: Type,
      tpeB: Type
  ): StateEither[(Boolean, List[TypeESolutionBind])] =
    (tpeA, tpeB) match {
      // <:Exvar :: Γ[â] ⊢ â <: â ⊣ Γ[â]
      case (eA @ TypeEVar(info, n1, _), TypeEVar(_, n2, _)) if (n1 == n2) =>
        EitherT
          .liftF(containsFreeEVar(eA))
          .flatMap(_ match {
            case true  => (true, List()).pure
            case false =>
              TypeError.format(UnboundExistentialVariableTypeError(info, eA))
          })
      // <:→ :: Γ ⊢ A1→A2 <: B1→B2 ⊣ ∆
      case (TypeArrow(_, a1, a2), TypeArrow(_, b1, b2)) =>
        for {
          (s1, sol1) <- subtype(b1, a1)
          redA2 <- apply(a2)(shift = false)
          redB2 <- apply(b2)(shift = false)
          (s2, sol2) <- subtype(redA2, redB2)
        } yield (s1 && s2, sol1 ::: sol2)
      case (TypeApp(_, a1, a2), TypeApp(_, b1, b2)) =>
        for {
          // NOTE: When dealing with closures we could recieve type vars that
          // are not shifted properly after adding existential var bindings,
          // thus we need to resolve this by shifting the context.
          b1S <- EitherT.liftF(typeShiftOnContextDiff(b1))
          (s1, sol1) <- subtype(b1S, a1)
          redA2 <- apply(a2)(shift = false)
          redB2 <- apply(b2)(shift = false)
          (s2, sol2) <- subtype(redA2, redB2)
        } yield (s1 && s2, sol1 ::: sol2)
      // <:∀L :: Γ ⊢ ∀α.A <: B ⊣ ∆
      case (TypeAll(info, _, _, cls, a), b) =>
        for {
          eAMark <- EitherT.liftF(Context.addMark("a"))
          eA <- EitherT.liftF(Context.addEVar("a", info, TypeEFreeBind, cls))
          r <- subtype(typeSubstituteTop(eA, a), b)
          _ <- EitherT.liftF(peel(eAMark))
        } yield r
      // <:∀R :: Γ ⊢ A <: ∀α.B ⊣ ∆
      case (a, TypeAll(_, uB, k, cls, b)) =>
        for {
          n <- EitherT.liftF(Context.addBinding(uB, TypeVarBind(k, cls)))
          r <- subtype(a, b)
          _ <- EitherT.liftF(peel(n))
        } yield r
      // <:InstantiateL :: Γ[â] ⊢ â <: A ⊣ ∆
      case (eA: TypeEVar, a) =>
        for {
          isFree <- EitherT.liftF(Context.containsFreeEVar(eA))
          hasFree = a.containsEVar(eA)
          r <- isFree && !hasFree match {
            case false => (false, List()).pure[StateEither]
            case true  => instantiateL(eA, a).map((true, _))
          }
        } yield r
      // <:InstantiateR :: Γ[â] ⊢ A <: â ⊣ ∆
      case (a, eA: TypeEVar) =>
        for {
          isFree <- EitherT.liftF(Context.containsFreeEVar(eA))
          hasFree = a.containsEVar(eA)
          r <- isFree && !hasFree match {
            case false => (false, List()).pure[StateEither]
            case true  => instantiateR(a, eA).map((true, _))
          }
        } yield r
      case _ => EitherT.liftF(isTypeEqual(tpeA, tpeB)).map((_, List()))
    }

  /** Instantiates `eA` such that `eA <: a` in `ctx`. See Figure 10.
    * @return
    *   the output context.
    */
  def instantiateL(
      eA: TypeEVar,
      a: Type
  ): StateEither[List[TypeESolutionBind]] = {
    def instantiate(
        isSimple: Boolean,
        containsEVarWithPeel: Boolean,
        containsEVar: Boolean
    ): StateEither[List[TypeESolutionBind]] =
      (a, isSimple, containsEVarWithPeel, containsEVar) match {
        case (a, true, _, _) /* Γ ⊢ τ */ =>
          solve(eA, a).map(List(_)) // Γ,â=τ,Γ′
        case (eC: TypeEVar, _, true, _)       => solve(eC, eA).map(List(_))
        case (TypeApp(_, a1, a2), _, _, true) =>
          for {
            (eA1, eA2, sol1) <- insertEApp(eA)
            sR <- instantiateR(a1, eA1)
            redA2 <- apply(a2)(shift = false)
            sL <- instantiateL(eA2, redA2)
          } yield sol1 :: sR ::: sL
        // InstLArr :: Γ[â] ⊢ â :=< A1 → A2 ⊣ ∆
        case (TypeArrow(info, a1, a2), _, _, true) =>
          for {
            (eA1, eA2, sol1) <- insertEArrow(eA)
            sR <- instantiateR(a1, eA1)
            redA2 <- apply(a2)(shift = false)
            sL <- instantiateL(eA2, redA2)
          } yield sol1 :: sR ::: sL
        // InstLAllR :: Γ[â] ⊢ â :=< ∀β.B ⊣ ∆
        case (TypeAll(_, uB, k, cls, b), _, _, true) =>
          for {
            v <- EitherT.liftF(Context.addBinding(uB, TypeVarBind(k, cls)))
            // Γ[â],β ⊢ â :=< B ⊣ ∆,β,∆′
            r <- instantiateL(eA, b)
            _ <- EitherT.liftF(peel(v))
          } yield r
        case _ => TypeError.format(FailedToInstantiateTypeError(eA.info, eA, a))
      }
    for {
      b1 <- isMonoAndWellFormed(a, eA)
      b2 <- EitherT.liftF(containsEVarWithPeel(eA, a))
      b3 <- EitherT.liftF(containsFreeEVar(eA))
      v <- instantiate(b1, true, b3)
    } yield v
  }

  /** Instantiates `eA` such that `a <: eA` in `ctx`. See Figure 10.
    * @return
    *   the output context.
    */
  def instantiateR(
      a: Type,
      eA: TypeEVar
  ): StateEither[List[TypeESolutionBind]] = {
    def instantiate(
        isSimple: Boolean,
        containsEVarWithPeel: Boolean,
        containsEVar: Boolean
    ): StateEither[List[TypeESolutionBind]] =
      (a, isSimple, containsEVarWithPeel, containsEVar) match {
        case (a, true, _, _) /* Γ ⊢ τ */ =>
          solve(eA, a).map(List(_)) // Γ,â=τ,Γ′
        case (eC: TypeEVar, _, true, _)       => solve(eC, eA).map(List(_))
        case (TypeApp(_, a1, a2), _, _, true) =>
          for {
            (eA1, eA2, sol1) <- insertEApp(eA)
            sL <- instantiateL(eA1, a1)
            redA2 <- apply(a2)(shift = false)
            sR <- instantiateR(redA2, eA2)
          } yield sol1 :: sL ::: sR
        // InstRArr :: Γ[â] ⊢ A1 → A2 :=< â ⊣ ∆
        case (TypeArrow(info, a1, a2), _, _, true) =>
          for {
            (eA1, eA2, sol1) <- insertEArrow(eA)
            sL <- instantiateL(eA1, a1)
            redA2 <- apply(a2)(shift = false)
            sR <- instantiateR(redA2, eA2)
          } yield sol1 :: sL ::: sR
        // InstRAllL :: Γ[â],▶ĉ,ĉ ⊢ [ĉ/β]B :=< â ⊣ ∆,▶ĉ,∆′
        case (TypeAll(info, _, _, cls, b), _, _, true) =>
          for {
            eCMark <- EitherT.liftF(Context.addMark("c"))
            eC <- EitherT.liftF(Context.addEVar("c", info, TypeEFreeBind, cls))
            // Γic ⊢ [ĉ/β]B :=< â ⊣ ∆,▶ĉ,∆′
            r <- instantiateR(typeSubstituteTop(eC, b), eA)
            _ <- EitherT.liftF(peel(eCMark)) // ∆
          } yield r
        case _ => TypeError.format(FailedToInstantiateTypeError(eA.info, a, eA))
      }
    for {
      b1 <- isMonoAndWellFormed(a, eA)
      b2 <- EitherT.liftF(containsEVarWithPeel(eA, a))
      b3 <- EitherT.liftF(containsFreeEVar(eA))
      v <- instantiate(b1, b2, b3)
    } yield v
  }

  def isMonoAndWellFormed(a: Type, eA: TypeEVar): StateEither[Boolean] =
    a.isMono match {
      case true  => EitherT.liftF(isWellFormedWithPeel(a, eA))
      case false => false.pure
    }

  def solve(eA: TypeEVar, ty: Type): StateEither[TypeESolutionBind] = for {
    (idx, cls) <- getFreeEVarIndex(eA)
    z <- cls match {
      case Nil => EitherT.liftF(replaceEVar(idx, eA, TypeESolutionBind(ty)))
      // NOTE: In case there are type instances for to the existential
      // variable, we need to:
      // * augment the type instances in case of another existential variable
      // * solve the variable if type instances are equal to the type and
      // if the type bounds are met
      // * throw an error if there are no type instances found or type instances
      // are not bound to the type
      case l =>
        for {
          instances <- EitherT.liftF(
            l.traverse(c =>
              getClassIntances(c).map(_.zip(LazyList.continually(c)))
            ).map(_.flatten)
          )
          rootType = findRootType(ty)
          implCls <- instances
            .traverse { case (tyi, c) =>
              EitherT.liftF(isTypeEqual(tyi, rootType)).map((_, c))
            }
            .map(_.collect({ case (true, c) => c }))
          typeBounds <- EitherT.liftF(getTypeBounds(rootType))
          v <- (
            !implCls.isEmpty,
            ty,
            isTypeClassBound(l, typeBounds)
          ) match {
            case (false, TypeEVar(info, name, cls2), _) =>
              EitherT.liftF(
                replaceEVar(
                  idx,
                  eA,
                  TypeESolutionBind(TypeEVar(info, name, union(cls, cls2)))
                )
              )
            case (false, _, false) =>
              TypeError.format(
                TypeClassInstanceNotFound(
                  ty.info,
                  cls,
                  instances.unzip._1,
                  rootType
                )
              )
            case _ =>
              EitherT.liftF(
                replaceEVar(idx, eA, TypeESolutionBind(ty, union(implCls, cls)))
              )
          }
        } yield v
    }
  } yield z

  def isTypeClassBound(
      requiredTypeClasses: List[TypeClass],
      boundTypeClasess: List[TypeClass]
  ): Boolean = requiredTypeClasses.forall(c =>
    boundTypeClasess.exists { case TypeClass(_, n) => c.name == n }
  )

  def isTypeEqual(ty1: Type, ty2: Type): ContextState[Boolean] = Context.run {
    (ty1, ty2) match {
      case (TypeString(_), TypeString(_))   => true.pure
      case (TypeId(_, id1), TypeId(_, id2)) => (id1 == id2).pure
      case (TypeUnit(_), TypeUnit(_))       => true.pure
      case (TypeFloat(_), TypeFloat(_))     => true.pure
      case (TypeInt(_), TypeInt(_))         => true.pure
      case (TypeBool(_), TypeBool(_))       => true.pure
      case (TypeArrow(_, tyS1, tyS2), TypeArrow(_, tyT1, tyT2)) =>
        for {
          b1 <- isTypeEqual(tyS1, tyT1)
          b2 <- isTypeEqual(tyS2, tyT2)
        } yield b1 && b2
      case (TypeRec(_, x1, k1, tyS1), TypeRec(_, _, k2, tyT1)) if k1 == k2 =>
        Context.addName(x1).flatMap(_ => isTypeEqual(tyS1, tyT1))
      case (
            TypeVar(_, idx1, _, Some(name1)),
            TypeVar(_, idx2, _, Some(name2))
          ) if name1 == name2 =>
        // Loophole K Option 1: when both TypeVars carry the same referent
        // and resolve to a top-level type abbreviation in the current
        // context, treat them as equal regardless of idx drift. This
        // sidesteps mid-list-insert displacement that the uniform shift
        // can't compensate for. Local type-parameter binders
        // (TypeVarBind) still require idx match because their names can
        // shadow across nested scopes.
        State.inspect { ctx =>
          val notes = Context.getNotes(ctx).toList
          val resolvesToTypeAbb = (n: Int) =>
            (n >= 0 && n < notes.length) && (notes(n)._2 match {
              case _: TypeAbbBind => true
              case _              => false
            })
          (idx1 == idx2) || (resolvesToTypeAbb(idx1) && resolvesToTypeAbb(idx2))
        }
      case (TypeVar(_, idx1, _, _), TypeVar(_, idx2, _, _)) =>
        (idx1 == idx2).pure
      case (TypeVar(_, idx, _, _), TypeId(_, id)) =>
        State.inspect(ctx => Context.indexToName(ctx, idx).contains(id))
      case (TypeId(_, id), TypeVar(_, idx, _, _)) =>
        State.inspect(ctx => Context.indexToName(ctx, idx).contains(id))
      case (TypeRecord(_, f1), TypeRecord(_, f2)) if f1.length == f2.length =>
        f1.traverse { case (l1, tyT1) =>
          f2.find(_._1 == l1)
            .map(f => isTypeEqual(tyT1, f._2))
            .getOrElse(false.pure[ContextState])
        }.map(_.forall(identity))
      case (TypeVariant(_, f1), TypeVariant(_, f2)) if f1.length == f2.length =>
        f1.traverse { case (l1, tyT1) =>
          f2.find(_._1 == l1)
            .map(f => isTypeEqual(tyT1, f._2).map(_ && l1 == f._1))
            .getOrElse(false.pure[ContextState])
        }.map(_.forall(identity))
      case (TypeAll(_, tyX1, k1, cls1, tyS1), TypeAll(_, _, k2, cls2, tyT1))
          if k1 == k2 && cls1.map(_.name) == cls2.map(_.name) =>
        Context.addName(tyX1).flatMap(_ => isTypeEqual(tyS1, tyT1))
      case (TypeAbs(_, tyX1, tyS1), TypeAbs(_, _, tyT1)) =>
        Context.addName(tyX1).flatMap(_ => isTypeEqual(tyS1, tyT1))
      case (TypeApp(_, tyS1, tyS2), TypeApp(_, tyT1, tyT2)) =>
        for {
          b1 <- isTypeEqual(tyS1, tyT1)
          b2 <- isTypeEqual(tyS2, tyT2)
        } yield b1 && b2
      case (TypeClass(_, c1), TypeClass(_, c2)) => (c1 == c2).pure
      case _                                    => false.pure
    }
  }

  /** Resolve type constructor TypeVars to TypeIds while preserving type
    * parameter TypeVars.
    *
    * This is critical for closure types: type constructors (like "List") are
    * captured as TypeVars with De Bruijn indices during type checking. These
    * indices become invalid when the context changes during monomorphization.
    * By resolving them to TypeIds (names) during type checking when the context
    * is still valid, we preserve the type constructor information across
    * compilation phases.
    *
    * For TypeApp(TypeVar(9), TypeVar(6)) representing List[B]:
    *   - TypeVar(9) points to "List" (type constructor) → resolve to
    *     TypeId("List")
    *   - TypeVar(6) points to "B" (type parameter) → keep as TypeVar for
    *     specialization
    *
    * @param ty
    *   The type to process
    * @param ctx
    *   The current context (used to resolve TypeVar indices)
    * @return
    *   Type with constructor TypeVars resolved to TypeIds
    */
  private def resolveTypeConstructors(ty: Type, ctx: Context): Type = ty match {
    case TypeApp(info, ctor, param) =>
      // Resolve constructor if it's a TypeVar
      val resolvedCtor = ctor match {
        case TypeVar(_, idx, _, _) =>
          // Look up the binding at this index
          Context.indexToName(ctx, idx) match {
            case Some(name) =>
              // Check if this is a type constructor (starts with uppercase or is a known type)
              (name.headOption.exists(_.isUpper) && !name.contains("#")) match {
                case true  => TypeId(info, name)
                case false =>
                  ctor // Keep as TypeVar (it's a type parameter, not constructor)
              }
            case None =>
              ctor
          }
        case _ =>
          // Already resolved or not a TypeVar
          resolveTypeConstructors(ctor, ctx)
      }
      // Keep param as-is (it might be a type parameter that needs substitution later)
      TypeApp(info, resolvedCtor, param)

    case TypeArrow(info, t1, t2) =>
      TypeArrow(
        info,
        resolveTypeConstructors(t1, ctx),
        resolveTypeConstructors(t2, ctx)
      )

    case TypeAll(info, name, kind, cls, t) =>
      TypeAll(info, name, kind, cls, resolveTypeConstructors(t, ctx))

    case _ => ty // Other types remain unchanged
  }
}
