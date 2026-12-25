package h8io.xi.lib.std

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.{Kind2, Type}
import h8io.stages.Stage
import h8io.xi.core.{Pipelines, StageBuilder, StageSpec, XiError}
import h8io.xi.util.Fields

/** The builder of `std.Scan`, written `@scan { op: … }`: a stage that folds its inputs, run after run, into a running
  * total, with the pipeline `op`.
  *
  * On an input `T`, `op` is built on `(T, T)`, the total and the new input, and has to yield a `T`.
  */
object Scan extends StageBuilder {
  def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    Fields(cfg, "op")(map => pipelines(map("op"), Kind2[Tuple2].apply(in, in), err).andThen(scan(cfg, in, _)))

  private def scan[I, O, E](
      cfg: Node.Some,
      in: Type[I],
      op: StageSpec[(I, I), O, E]): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    // The cast is sound because of the check: O <: I, and Stage is covariant in its output type
    if (op.out <:< in) StageSpec(in, h8io.stages.std.Scan(op.stage.asInstanceOf[Stage[(I, I), I, E]])).validNec
    else XiError.Invalid(cfg, s"op yields ${op.out.toString}, which is not a ${in.toString}").invalidNec
}
