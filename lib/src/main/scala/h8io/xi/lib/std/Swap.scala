package h8io.xi.lib.std

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.{Kind2, Type}
import h8io.xi.core.{StageSpec, XiError}
import h8io.xi.util.Binary

/** The builder of `std.Swap`, from `(L, R)` to `(R, L)`. */
object Swap extends Binary(Kind2[Tuple2]) {
  protected def buildOn[L, R](cfg: Node.Some, left: Type[L], right: Type[R])
      : ValidatedNec[XiError, StageSpec[(L, R), ?, Nothing]] =
    StageSpec(Kind2[Tuple2].apply(right, left), h8io.stages.std.Swap[L, R]).validNec
}
