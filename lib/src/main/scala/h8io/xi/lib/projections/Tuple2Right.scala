package h8io.xi.lib.projections

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.{Kind2, Type}
import h8io.xi.core.{StageSpec, XiError}
import h8io.xi.util.Binary

/** The builder of `projections.Tuple2.Right`, from `Tuple2[L, R]` to `R`: a stage that yields the second of the pair.
  * It is a top-level object, unlike the stage, because a builder is looked up by an FQN without nesting.
  */
object Tuple2Right extends Binary(Kind2[Tuple2]) {
  protected def buildOn[L, R](cfg: Node.Some, left: Type[L], right: Type[R])
      : ValidatedNec[XiError, StageSpec[Tuple2[L, R], ?, Nothing]] =
    StageSpec(right, h8io.stages.projections.Tuple2.Right[R]).validNec
}
