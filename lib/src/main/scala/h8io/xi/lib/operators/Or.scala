package h8io.xi.lib.operators

import h8io.reflect.Kind2
import h8io.xi.core.StageSpec
import h8io.xi.util.Branches

/** The builder of `operators.Or`, written `@or { left: …, right: … }`: a stage that yields what `left` yields on its
  * input, in a `Left`, or, if that is nothing, what `right` does, in a `Right`.
  */
object Or extends Branches {
  protected def join[I, L, R, E](left: StageSpec[I, L, E], right: StageSpec[I, R, E]): StageSpec[I, ?, E] =
    StageSpec(Kind2[Either].apply(left.out, right.out), h8io.stages.operators.Or(left.stage, right.stage))
}
