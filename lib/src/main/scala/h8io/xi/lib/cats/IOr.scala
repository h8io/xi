package h8io.xi.lib.cats

import cats.data.{Ior, ValidatedNec}
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.{Kind2, Type}
import h8io.xi.core.{Pipelines, StageBuilder, StageSpec, XiError}
import h8io.xi.util.Fields

/** The builder of `cats.IOr`, written `@ior { left: …, right: … }`: a stage that runs both pipelines on its input and
  * yields an `Ior` of what they yield. The mistakes of both are reported.
  */
object IOr extends StageBuilder {
  def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    Fields(cfg, "left", "right") { map =>
      (pipelines(map("left"), in, err), pipelines(map("right"), in, err)).mapN[StageSpec[I, ?, E]](ior(_, _))
    }

  private def ior[I, L, R, E](left: StageSpec[I, L, E], right: StageSpec[I, R, E]): StageSpec[I, Ior[L, R], E] =
    StageSpec(Kind2[Ior].apply(left.out, right.out), h8io.stages.cats.IOr(left.stage, right.stage))
}
