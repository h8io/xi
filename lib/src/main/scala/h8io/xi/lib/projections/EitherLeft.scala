package h8io.xi.lib.projections

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.{Kind2, Type}
import h8io.xi.core.{StageSpec, XiError}
import h8io.xi.util.Binary

/** The builder of `projections.Either.Left`, from `Either[L, R]` to `L`: a stage that yields the left value, and
  * nothing if there is none. It is a top-level object, unlike the stage, because a builder is looked up by an FQN
  * without nesting.
  */
object EitherLeft extends Binary(Kind2[Either]) {
  protected def buildOn[L, R](cfg: Node.Some, left: Type[L], right: Type[R])
      : ValidatedNec[XiError, StageSpec[Either[L, R], ?, Nothing]] =
    StageSpec(left, h8io.stages.projections.Either.Left[L]).validNec
}
