package h8io.xi.lib.operators

import h8io.reflect.Kind2
import h8io.xi.core.StageSpec
import h8io.xi.util.Branches

/** The builder of `operators.And`, written `@and { left: …, right: … }`: a stage that yields the pair of what the two
  * pipelines yield on its input, `right` run only if `left` yields something.
  */
object And extends Branches {
  protected def join[I, L, R, E](left: StageSpec[I, L, E], right: StageSpec[I, R, E]): StageSpec[I, ?, E] =
    StageSpec(Kind2[Tuple2].apply(left.out, right.out), h8io.stages.operators.And(left.stage, right.stage))
}
