package h8io.xi.util

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.xi.core.{Pipelines, StageBuilder, StageSpec, XiError}

/** A builder of a stage that raises errors of one type, `R`, whatever its input: it checks `R` against what the
  * pipeline allows, so that `build` does not have to.
  */
abstract class Raising[R](implicit raises: Type[R]) extends StageBuilder {

  /** Builds the stage on input `in`; `pipelines` builds the pipelines it takes as parameters. */
  protected def build[I](cfg: Node.Some, in: Type[I], pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, R]]

  final def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    // The cast is sound because of the check: R <: E, and StageSpec is covariant in its error type
    if (raises <:< err) build(cfg, in, pipelines).asInstanceOf[ValidatedNec[XiError, StageSpec[I, ?, E]]]
    else XiError.ErrorTypeMismatch(cfg, raises, err).invalidNec
}
