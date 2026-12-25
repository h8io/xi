package h8io.xi.lib.cats

import cats.data.Ior
import h8io.reflect.Kind2
import h8io.xi.core.StageSpec
import h8io.xi.util.Branches

/** The builder of `cats.IOr`, written `@ior { left: …, right: … }`: a stage that runs both pipelines on its input and
  * yields an `Ior` of what they yield.
  */
object IOr extends Branches {
  protected def join[I, L, R, E](left: StageSpec[I, L, E], right: StageSpec[I, R, E]): StageSpec[I, ?, E] =
    StageSpec(Kind2[Ior].apply(left.out, right.out), h8io.stages.cats.IOr(left.stage, right.stage))
}
