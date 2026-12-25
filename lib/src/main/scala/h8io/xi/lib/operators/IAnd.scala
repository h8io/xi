package h8io.xi.lib.operators

import h8io.reflect.Kind2
import h8io.xi.core.StageSpec
import h8io.xi.util.Branches

/** The builder of `operators.IAnd`, written `@iand { left: …, right: … }`: as [[And]], but both pipelines always run.
  */
object IAnd extends Branches {
  protected def join[I, L, R, E](left: StageSpec[I, L, E], right: StageSpec[I, R, E]): StageSpec[I, ?, E] =
    StageSpec(Kind2[Tuple2].apply(left.out, right.out), h8io.stages.operators.IAnd(left.stage, right.stage))
}
