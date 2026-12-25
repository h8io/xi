package h8io.xi.lib.operators

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.xi.core.{Pipelines, StageBuilder, StageSpec, XiError}
import h8io.xi.lib.Durations
import h8io.xi.util.Fields

import scala.concurrent.duration.FiniteDuration

/** The builder of `operators.LocalSoftDeadline`, written `@local-soft-deadline { duration: 30s, stage: … }`: a stage
  * that runs the pipeline `stage` and completes the one it is in once the time is up.
  *
  * The duration is as for `@global-soft-deadline`, but the time runs from the first run of the stage, not from when the
  * pipeline is built, and starts anew after the pipeline completes.
  */
object LocalSoftDeadline extends StageBuilder {
  def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    Fields(cfg, "duration", "stage") { map =>
      (Durations(map("duration")), pipelines(map("stage"), in, err)).mapN[StageSpec[I, ?, E]](deadline(_, _))
    }

  private def deadline[I, O, E](duration: FiniteDuration, inner: StageSpec[I, O, E]): StageSpec[I, O, E] =
    StageSpec(inner.out, h8io.stages.operators.LocalSoftDeadline(duration, inner.stage))
}
