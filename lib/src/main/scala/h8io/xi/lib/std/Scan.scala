package h8io.xi.lib.std

import cats.data.ValidatedNec
import h8io.cfg.Node
import h8io.reflect.{Kind2, Type}
import h8io.xi.core.{Pipelines, StageBuilder, StageSpec, XiError}
import h8io.xi.util.{Fields, Widen}

/** The builder of `std.Scan`, written `@scan { op: … }`: a stage that folds its inputs, run after run, into a running
  * total, with the pipeline `op`.
  *
  * On an input `T`, `op` is built on `(T, T)`, the total and the new input, and has to yield a `T`.
  */
object Scan extends StageBuilder {
  def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    Fields(cfg, "op")(map =>
      pipelines(map("op"), Kind2[Tuple2].apply(in, in), err).andThen { op =>
        Widen(cfg, "op", op, in).map(stage => StageSpec(in, h8io.stages.std.Scan(stage)))
      })
}
