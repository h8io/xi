package h8io.xi.lib.operators

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.{Kind1, Type}
import h8io.xi.core.{StageSpec, XiError}
import h8io.xi.util.Wrapper

/** The builder of `operators.Lift`, written `@lift [ … ]`: a stage that yields what its pipeline does in an `Option`,
  * `None` if that is nothing.
  */
object Lift extends Wrapper {
  protected def wrap[I, O, E](cfg: Node.Some, in: Type[I], inner: StageSpec[I, O, E])
      : ValidatedNec[XiError, StageSpec[I, ?, E]] =
    StageSpec(Kind1[Option].apply(inner.out), h8io.stages.operators.Lift(inner.stage)).validNec
}
