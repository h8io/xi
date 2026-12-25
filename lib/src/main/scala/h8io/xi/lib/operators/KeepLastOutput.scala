package h8io.xi.lib.operators

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.xi.core.{StageSpec, XiError}
import h8io.xi.util.Wrapper

/** The builder of `operators.KeepLastOutput`, written `@keep-last-output [ … ]`: a stage that yields what its pipeline
  * yielded last when the pipeline yields nothing.
  */
object KeepLastOutput extends Wrapper {
  protected def wrap[I, O, E](cfg: Node.Some, in: Type[I], inner: StageSpec[I, O, E])
      : ValidatedNec[XiError, StageSpec[I, ?, E]] =
    StageSpec(inner.out, h8io.stages.operators.KeepLastOutput(inner.stage)).validNec
}
