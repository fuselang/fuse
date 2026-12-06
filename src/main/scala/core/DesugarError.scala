package core

import cats.data.EitherT
import cats.data.State
import cats.implicits.*
import core.Context.*
import fuse.Utils.consoleError
import parser.Identifiers.*
import parser.Info.*
import parser.Types.*

sealed trait DesugarError

case class TypeNotSupportedDesugarError(info: Info) extends DesugarError
case class TypeBoundNotSupportedDesugarError(info: Info) extends DesugarError
case class ExpressionNotSupportedDesugarError(info: Info) extends DesugarError
case class TypeAnnotationRequiredDesugarError(info: Info) extends DesugarError
case class DeclarationNotSupportedDesugarError(info: Info) extends DesugarError
case class VariableNotFoundDesugarError(info: Info, variable: String)
    extends DesugarError
case class TypeVariableNotFoundDesugarError(info: Info, variable: String)
    extends DesugarError
case class FunctionOperatorNotFoundDesugarError(info: Info, func: String)
    extends DesugarError
case class CaseNotSupportedDesugarError(info: Info) extends DesugarError
case class NestedPatternNotSupportedDesugarError(info: Info)
    extends DesugarError
case class DoRequiresYieldExprDesugarError(info: Info) extends DesugarError
case class DoExpectsAssignmentDesugarError(info: Info) extends DesugarError
case class MainIONestedDesugarError(info: Info) extends DesugarError
case class TraitInstanceTraitParamsDesugarError(
    info: Info,
    traitName: String,
    typeName: String,
    params: Seq[String]
) extends DesugarError
case class InstanceTypeVarBoundDesugarError(
    info: Info,
    typeName: String,
    variable: String
) extends DesugarError
case class RepeatedInstanceTypeVarsDesugarError(
    info: Info,
    typeName: String,
    variables: Seq[String]
) extends DesugarError
case class SelfTypeMismatchDesugarError(
    info: Info,
    typeName: String,
    found: FType
) extends DesugarError
case class BareSelfArityDesugarError(
    info: Info,
    traitName: String,
    arity: Int
) extends DesugarError
case class TraitTypeParamsDesugarError(
    info: Info,
    traitName: String,
    params: Seq[String]
) extends DesugarError
case class InconsistentSelfArityDesugarError(
    info: Info,
    traitName: String,
    arities: List[Int]
) extends DesugarError

object DesugarError {
  def format[T](error: DesugarError): StateEither[T] =
    EitherT.leftT(error match {
      case TypeNotSupportedDesugarError(info) =>
        consoleError("type not supported", info)
      case TypeBoundNotSupportedDesugarError(info) =>
        consoleError("type bound not supported, use trait name", info)
      case ExpressionNotSupportedDesugarError(info) =>
        consoleError("expression not supported", info)
      case TypeAnnotationRequiredDesugarError(info) =>
        consoleError("type annotation required", info)
      case DeclarationNotSupportedDesugarError(info) =>
        consoleError("declaration not supported", info)
      case VariableNotFoundDesugarError(info, variable) =>
        consoleError(s"cannot find symbol `$variable` in this scope", info)
      case TypeVariableNotFoundDesugarError(info, variable) =>
        consoleError(
          s"cannot find type variable `$variable` in this scope",
          info
        )
      case FunctionOperatorNotFoundDesugarError(info, func) =>
        consoleError(s"function operator `$func` not found", info)
      case CaseNotSupportedDesugarError(info) =>
        consoleError("case not supported", info)
      case NestedPatternNotSupportedDesugarError(info) =>
        consoleError("nested pattern not supported", info)
      case DoRequiresYieldExprDesugarError(info) =>
        consoleError("yield expression not found", info)
      case DoExpectsAssignmentDesugarError(info) =>
        consoleError("assignment expression expected", info)
      case MainIONestedDesugarError(info) =>
        consoleError(
          "`main` cannot return a nested `IO` type; unwrap to a single `IO[T]`",
          info
        )
      case TraitInstanceTraitParamsDesugarError(
            info,
            traitName,
            typeName,
            params
          ) =>
        consoleError(
          s"trait `$traitName` cannot take type parameters `[${params.mkString(", ")}]` in an instance; write `impl $traitName for $typeName:`",
          info
        )
      case InstanceTypeVarBoundDesugarError(info, typeName, variable) =>
        consoleError(
          s"type variable `$variable` of `$typeName` in a trait instance cannot have bounds",
          info
        )
      case RepeatedInstanceTypeVarsDesugarError(info, typeName, variables) =>
        consoleError(
          s"type variables `[${variables.mkString(", ")}]` of `$typeName` in a trait instance must be distinct",
          info
        )
      case SelfTypeMismatchDesugarError(info, typeName, found) =>
        val foundName = found match {
          case FSimpleType(_, FIdentifier(i), _) => s", found `$i`"
          case _                                 => ""
        }
        consoleError(s"`self` must be of type `$typeName`$foundName", info)
      case BareSelfArityDesugarError(info, traitName, arity) =>
        val vars = List.tabulate(arity)(i => ('A' + i).toChar).mkString(", ")
        val args = arity match {
          case 1 => "1 type argument"
          case n => s"$n type arguments"
        }
        consoleError(
          s"`self` has type `Self`, but trait `$traitName` applies `Self` to $args; annotate it as `self: Self[$vars]`",
          info
        )
      case TraitTypeParamsDesugarError(info, traitName, params) =>
        consoleError(
          s"trait `$traitName` cannot take type parameters `[${params.mkString(", ")}]`; declare them on the methods and annotate `self: Self[${params.mkString(", ")}]`",
          info
        )
      case InconsistentSelfArityDesugarError(info, traitName, arities) =>
        consoleError(
          s"`Self` is applied to different numbers of type arguments (${arities.mkString(", ")}) in trait `$traitName`",
          info
        )
    })
}
