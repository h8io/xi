package h8io.xi.util.fixtures

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.{Kind2, Type}
import h8io.stages.std.Identity
import h8io.xi.core.{Pipelines, StageBuilder, StageSpec, XiError}
import h8io.xi.util.{Binary, Fields, Parameterless, Raising}

object Pass extends Parameterless {
  protected def build[I](cfg: Node.Some, in: Type[I]): ValidatedNec[XiError, StageSpec[I, ?, Nothing]] =
    StageSpec(in, Identity[I]).validNec
}

/** Passes a pair through, its output type rebuilt from the two it was taken apart into. */
object Pair extends Binary(Kind2[Tuple2]) {
  protected def buildOn[L, R](cfg: Node.Some, left: Type[L], right: Type[R])
      : ValidatedNec[XiError, StageSpec[(L, R), ?, Nothing]] =
    StageSpec(Kind2[Tuple2].apply(left, right), Identity[(L, R)]).validNec
}

object RaisesText extends Raising[String] {
  protected def build[I](cfg: Node.Some, in: Type[I], pipelines: Pipelines)
      : ValidatedNec[XiError, StageSpec[I, ?, String]] = StageSpec(in, Identity[I]).validNec
}

/** The pipeline in its field `first`; the one in `second` is built as well, and dropped. */
object First extends StageBuilder {
  def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    Fields(cfg, "first", "second")(map => pipelines(map("first"), in, err) <* pipelines(map("second"), in, err))
}
