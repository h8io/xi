package h8io.xi.util.fixtures

import cats.data.ValidatedNec
import h8io.cfg.Node
import h8io.reflect.{Kind2, Type}
import h8io.stages.operators.And
import h8io.xi.core.{StageSpec, XiError}
import h8io.xi.util.{Branches, Widen, Wrapper}

/** Its pipeline, which has to yield a `CharSequence`. */
object Text extends Wrapper {
  protected def wrap[I, O, E](cfg: Node.Some, in: Type[I], inner: StageSpec[I, O, E])
      : ValidatedNec[XiError, StageSpec[I, ?, E]] =
    Widen(cfg, "the text", inner, Type[CharSequence]).map(StageSpec(Type[CharSequence], _))
}

object Both extends Branches {
  protected def join[I, L, R, E](left: StageSpec[I, L, E], right: StageSpec[I, R, E]): StageSpec[I, ?, E] =
    StageSpec(Kind2[Tuple2].apply(left.out, right.out), And(left.stage, right.stage))
}
