package h8io.xi.core.std

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.xi.core.{Pipelines, StageBuilder, StageSpec, XiError}

import scala.concurrent.duration.{Duration, FiniteDuration}
import scala.util.Try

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
    (cfg match {
      case scalar: Node.IScalar[?] => parse(scalar.value)
      case _ => None
    }) match {
      case Some(duration) => StageSpec(in, h8io.stages.std.GlobalSoftDeadline[I](duration)).validNec
      case None => XiError.Unexpected(cfg, "a positive duration, such as 30s").invalidNec
    }

  private def parse(text: String): Option[FiniteDuration] =
    Try(Duration(text)).toOption.collect { case finite: FiniteDuration if finite > Duration.Zero => finite }
}
