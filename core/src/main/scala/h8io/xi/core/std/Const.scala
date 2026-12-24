package h8io.xi.core.std

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.xi.core.{Pipelines, StageBuilder, StageSpec, XiError}

/** The builder of `std.Const`, written `@const text`: a stage that ignores its input and yields the scalar.
  *
  * Its output is always a `String`, `@const 42` included: a cfg scalar is a string, and does not say what else it could
  * be.
  */
object Const extends StageBuilder {
  def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    cfg match {
      case scalar: Node.IScalar[?] => StageSpec(Type[String], h8io.stages.std.Const(scalar.value)).validNec
      case _ => XiError.Unexpected(cfg, "a scalar, the constant").invalidNec
    }
}
