package h8io.xi.lib.std

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.{Kind2, Type}
import h8io.stages.Stage
import h8io.xi.core.{StageSpec, XiError}
import h8io.xi.util.Binary

/** The builder of `std.Coalesce`, from `Either[L, R]` to whichever of `L` and `R` is a supertype of the other.
  *
  * With neither, it is an error: their least upper bound is not computed, and `Any` in its place would only move the
  * mistake to a later stage.
  */
object Coalesce extends Binary(Kind2[Either]) {
  protected def buildOn[L, R](cfg: Node.Some, left: Type[L], right: Type[R])
      : ValidatedNec[XiError, StageSpec[Either[L, R], ?, Nothing]] =
    if (left <:< right) spec[L, R, R](right).validNec
    else if (right <:< left) spec[L, R, L](left).validNec
    else XiError.Invalid(cfg, s"${left.toString} and ${right.toString} are not one type").invalidNec

  // The cast is sound because of the checks: L <: T and R <: T, and Either is covariant
  private def spec[L, R, T](out: Type[T]): StageSpec[Either[L, R], T, Nothing] =
    StageSpec(out, h8io.stages.std.Coalesce[T].asInstanceOf[Stage[Either[L, R], T, Nothing]])
}
