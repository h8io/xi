package h8io.xi.util

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.xi.core.{Pipelines, StageBuilder, StageSpec, XiError}

/** A builder of a stage that takes two pipelines on its own input, written `@tag { left: …, right: … }`. The mistakes
  * of both are reported.
  */
abstract class Branches extends StageBuilder {

  /** Joins the two into the stage. */
  protected def join[I, L, R, E](left: StageSpec[I, L, E], right: StageSpec[I, R, E]): StageSpec[I, ?, E]

  final def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    Fields(cfg, "left", "right") { map =>
      (pipelines(map("left"), in, err), pipelines(map("right"), in, err)).mapN[StageSpec[I, ?, E]](join(_, _))
    }
}
