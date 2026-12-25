package h8io.xi.lib.std

import cats.data.ValidatedNec
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.xi.core.{Pipelines, StageBuilder, StageSpec, XiError}
import h8io.xi.lib.Durations

/** The builder of `std.GlobalSoftDeadline`, written `@global-soft-deadline 30s`: a stage that passes its input through
  * and completes the pipeline once the time is up.
  *
  * The duration is written as `scala.concurrent.duration.Duration` reads it, a number and a unit, and has to be finite
  * and positive. '''The time runs from the moment the pipeline is built''', not from its first run, since the stage
  * takes its start when it is created: a pipeline built ahead and run later has less of it left.
  */
object GlobalSoftDeadline extends StageBuilder {
  def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    Durations(cfg).map(duration => StageSpec(in, h8io.stages.std.GlobalSoftDeadline[I](duration)))
}
