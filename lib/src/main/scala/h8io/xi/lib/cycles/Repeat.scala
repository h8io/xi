package h8io.xi.lib.cycles

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.xi.core.{StageSpec, XiError}
import h8io.xi.util.Wrapper

/** The builder of `cycles.Repeat`, written `@repeat [ … ]`: a stage that runs its pipeline on the same input until the
  * pipeline completes, and yields what the last run did.
  *
  * One that never completes, `@repeat []` among them, never returns, and is not reported.
  */
object Repeat extends Wrapper {
  protected def wrap[I, O, E](cfg: Node.Some, in: Type[I], inner: StageSpec[I, O, E])
      : ValidatedNec[XiError, StageSpec[I, ?, E]] =
    StageSpec(inner.out, h8io.stages.cycles.Repeat(inner.stage)).validNec
}
