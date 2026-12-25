package h8io.xi.lib.std

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.xi.core.{StageSpec, XiError}
import h8io.xi.util.Parameterless

/** The builder of `std.Identity`, a stage that passes its input through: its output type is its input type. */
object Identity extends Parameterless {
  protected def build[I](cfg: Node.Some, in: Type[I]): ValidatedNec[XiError, StageSpec[I, ?, Nothing]] =
    StageSpec(in, h8io.stages.std.Identity[I]).validNec
}
