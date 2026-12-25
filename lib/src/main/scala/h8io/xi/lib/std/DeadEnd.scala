package h8io.xi.lib.std

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.xi.core.{StageSpec, XiError}
import h8io.xi.util.Parameterless

/** The builder of `std.DeadEnd`, a stage that yields nothing and completes the pipeline: its output type is `Nothing`,
  * on which any stage after it is built.
  */
object DeadEnd extends Parameterless {
  protected def build[I](cfg: Node.Some, in: Type[I]): ValidatedNec[XiError, StageSpec[I, ?, Nothing]] =
    StageSpec[I, Nothing, Nothing](Type[Nothing], h8io.stages.std.DeadEnd).validNec
}
