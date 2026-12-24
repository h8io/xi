package h8io.xi.core.std

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.xi.core.{StageBuilder, StageSpec, XiError}

/** The builder of `std.Complete`, a stage that passes its input through and completes the pipeline. */
object Complete extends StageBuilder.Parameterless {
  protected def build[I](cfg: Node.Some, in: Type[I]): ValidatedNec[XiError, StageSpec[I, ?, Nothing]] =
    StageSpec(in, h8io.stages.std.Complete[I]).validNec
}
