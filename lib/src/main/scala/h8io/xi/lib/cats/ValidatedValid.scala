package h8io.xi.lib.cats

import cats.data.{Validated, ValidatedNec}
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.{Kind2, Type}
import h8io.xi.core.{StageSpec, XiError}
import h8io.xi.util.Binary

/** The builder of `cats.Validated.Valid`, from `Validated[L, R]` to `R`: a stage that yields the valid value, and
  * nothing if there is none. It is a top-level object, unlike the stage, because a builder is looked up by an FQN
  * without nesting.
  */
object ValidatedValid extends Binary(Kind2[Validated]) {
  protected def buildOn[L, R](cfg: Node.Some, left: Type[L], right: Type[R])
      : ValidatedNec[XiError, StageSpec[Validated[L, R], ?, Nothing]] =
    StageSpec(right, h8io.stages.cats.Validated.Valid[R]).validNec
}
