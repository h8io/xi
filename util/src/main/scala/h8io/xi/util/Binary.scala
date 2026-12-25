package h8io.xi.util

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.{Kind2, Type}
import h8io.xi.core.{StageSpec, XiError}

/** A builder of a stage without parameters whose input is a `C` of two types, such as an `Either` or a pair, and whose
  * output type comes from those two.
  */
abstract class Binary[C[_, _]](kind: Kind2[C]) extends Parameterless {

  /** Builds the stage on a `C[L, R]`. */
  protected def buildOn[L, R](cfg: Node.Some, left: Type[L], right: Type[R])
      : ValidatedNec[XiError, StageSpec[C[L, R], ?, Nothing]]

  protected final def build[I](cfg: Node.Some, in: Type[I]): ValidatedNec[XiError, StageSpec[I, ?, Nothing]] =
    in match {
      // The cast is sound because of the match: I <: C[L, R], and StageSpec is contravariant in its input type
      case kind(left, right) => buildOn(cfg, left, right).asInstanceOf[ValidatedNec[XiError, StageSpec[I, ?, Nothing]]]
      case _ => XiError.Invalid(cfg, s"expects ${kind.toString}[?, ?], not ${in.toString}").invalidNec
    }
}
