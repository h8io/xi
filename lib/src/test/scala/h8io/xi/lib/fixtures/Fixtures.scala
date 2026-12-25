package h8io.xi.lib.fixtures

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.stages.base.Fn
import h8io.xi.core.{StageSpec, XiError}
import h8io.xi.util.Parameterless

/** A stage that throws whatever its input. */
object Throws extends Parameterless {
  protected def build[I](cfg: Node.Some, in: Type[I]): ValidatedNec[XiError, StageSpec[I, ?, Nothing]] =
    StageSpec(in, new Fn[I, I] { protected def f(in: I): I = throw new IllegalStateException("boom") }).validNec
}
