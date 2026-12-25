package h8io.xi.lib.projections

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.{Kind1, Type}
import h8io.xi.core.{StageSpec, XiError}
import h8io.xi.util.Parameterless

/** The builder of `projections.Unlift`, from `Option[T]` to `T`: a stage that yields the value, and nothing if there is
  * none.
  */
object Unlift extends Parameterless {
  private val Optional = Kind1[Option]

  protected def build[I](cfg: Node.Some, in: Type[I]): ValidatedNec[XiError, StageSpec[I, ?, Nothing]] =
    in match {
      // The cast is sound because of the match: I <: Option[T], and StageSpec is contravariant in its input type
      case Optional(out) => unlift(out).asInstanceOf[StageSpec[I, ?, Nothing]].validNec
      case _ => XiError.Invalid(cfg, s"expects ${Optional.toString}[?], not ${in.toString}").invalidNec
    }

  private def unlift[T](out: Type[T]): StageSpec[Option[T], T, Nothing] =
    StageSpec(out, h8io.stages.projections.Unlift[T])
}
