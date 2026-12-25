package h8io.xi.util

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.stages.Stage
import h8io.xi.core.{StageSpec, XiError}

/** Checks that a pipeline yields what the stage taking it needs. */
object Widen {

  /** The stage of `spec` as one that yields a `T`, or an error on `cfg` if it does not; `name` is what the error calls
    * the pipeline.
    */
  def apply[I, O, T, E](
      cfg: Node.Some,
      name: String,
      spec: StageSpec[I, O, E],
      to: Type[T]): ValidatedNec[XiError, Stage[I, T, E]] =
    // The cast is sound because of the check: O <: T, and Stage is covariant in its output type
    if (spec.out <:< to) spec.stage.asInstanceOf[Stage[I, T, E]].validNec
    else XiError.Invalid(cfg, s"$name yields ${spec.out.toString}, which is not a ${to.toString}").invalidNec
}
