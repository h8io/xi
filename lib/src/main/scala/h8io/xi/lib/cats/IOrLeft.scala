package h8io.xi.lib.cats

import cats.data.{Ior, ValidatedNec}
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.{Kind2, Type}
import h8io.xi.core.{StageSpec, XiError}
import h8io.xi.util.Binary

/** The builder of `cats.IOr.Left`, from `Ior[L, R]` to `L`: a stage that yields the left value, and nothing if there is
  * none. It is a top-level object, unlike the stage, because a builder is looked up by an FQN without nesting.
  */
object IOrLeft extends Binary(Kind2[Ior]) {
  protected def buildOn[L, R](cfg: Node.Some, left: Type[L], right: Type[R])
      : ValidatedNec[XiError, StageSpec[Ior[L, R], ?, Nothing]] =
    StageSpec(left, h8io.stages.cats.IOr.Left[L]).validNec
}
