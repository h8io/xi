package h8io.xi.lib.cycles

import cats.data.ValidatedNec
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.xi.core.{StageSpec, XiError}
import h8io.xi.util.{Widen, Wrapper}

/** The builder of `cycles.Loop`, written `@loop [ … ]`: a stage that feeds the output of its pipeline back to it until
  * the pipeline completes or yields nothing. On an input `T` the pipeline has to yield a `T`.
  *
  * One that does neither, `@loop []` among them, never returns, and is not reported.
  */
object Loop extends Wrapper {
  protected def wrap[I, O, E](cfg: Node.Some, in: Type[I], inner: StageSpec[I, O, E])
      : ValidatedNec[XiError, StageSpec[I, ?, E]] =
    Widen(cfg, "the loop", inner, in).map(stage => StageSpec(in, h8io.stages.cycles.Loop(stage)))
}
