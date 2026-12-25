package h8io.xi.lib.cycles

import cats.data.ValidatedNec
import h8io.cfg.Node
import h8io.reflect.{Kind2, Type}
import h8io.xi.core.{Pipelines, StageBuilder, StageSpec, XiError}
import h8io.xi.util.{Fields, Widen}

/** The builder of `cycles.Reduce`, written `@reduce { stage: …, op: … }`: a stage that runs the pipeline `stage` on the
  * same input until it completes, and folds what it yields with the pipeline `op`, the first output the initial total.
  *
  * With `stage` yielding an `O`, `op` is built on `(O, O)`, the total and the new output, and has to yield an `O`.
  */
object Reduce extends StageBuilder {
  def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    Fields(cfg, "stage", "op")(map =>
      pipelines(map("stage"), in, err).andThen(reduce(cfg, map("op"), _, err, pipelines)))

  private def reduce[I, O, E](
      cfg: Node.Some,
      op: Node,
      inner: StageSpec[I, O, E],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    pipelines(op, Kind2[Tuple2].apply(inner.out, inner.out), err)
      .andThen(Widen(cfg, "op", _, inner.out))
      .map(op => StageSpec(inner.out, h8io.stages.cycles.Reduce(inner.stage, op)))
}
