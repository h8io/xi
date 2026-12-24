package h8io.xi.core.std

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.xi.core.{Pipelines, StageBuilder, StageSpec, XiError}

/** The builder of `std.Countdown`, written `@countdown 5`: a stage that passes its input through and completes the
  * pipeline on every fifth run.
  *
  * The number has to be positive. The stage's own factory makes a `DeadEnd` of any other, which in a config would turn
  * a mistake into a pipeline that silently yields nothing; `@dead-end` says that on purpose.
  */
object Countdown extends StageBuilder {
  def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    (cfg match {
      case scalar: Node.IScalar[?] => scalar.value.toLongOption.filter(_ > 0)
      case _ => None
    }) match {
      case Some(n) => StageSpec(in, h8io.stages.std.Countdown[I](n)).validNec
      case None => XiError.Unexpected(cfg, "a positive whole number").invalidNec
    }
}
