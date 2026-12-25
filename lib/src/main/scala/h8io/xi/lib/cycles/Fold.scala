package h8io.xi.lib.cycles

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.{Kind2, Type}
import h8io.xi.core.{Pipelines, StageBuilder, StageSpec, XiError}
import h8io.xi.util.{Fields, Widen}

/** The builder of `cycles.Fold`, written `@fold { stage: …, op: … }`: a stage that takes a pair, the initial total and
  * an input, runs the pipeline `stage` on that input until it completes, and folds what it yields into the total with
  * the pipeline `op`.
  *
  * On an input `(R, I)`, with `stage` yielding an `O`, `op` is built on `(R, O)` and has to yield an `R`.
  */
object Fold extends StageBuilder {
  private val Pair = Kind2[Tuple2]

  def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    Fields(cfg, "stage", "op") { map =>
      in match {
        // The cast is sound because of the match: I <: (R, A), and StageSpec is contravariant in its input type
        case Pair(total, input) =>
          fold(cfg, map, total, input, err, pipelines).asInstanceOf[ValidatedNec[XiError, StageSpec[I, ?, E]]]
        case _ => XiError.Invalid(cfg, s"expects ${Pair.toString}[?, ?], not ${in.toString}").invalidNec
      }
    }

  private def fold[R, A, E](
      cfg: Node.Some,
      map: Node.Map,
      total: Type[R],
      input: Type[A],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[(R, A), ?, E]] =
    pipelines(map("stage"), input, err).andThen(foldWith(cfg, map("op"), total, _, err, pipelines))

  private def foldWith[R, A, O, E](
      cfg: Node.Some,
      op: Node,
      total: Type[R],
      inner: StageSpec[A, O, E],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[(R, A), ?, E]] =
    pipelines(op, Pair(total, inner.out), err)
      .andThen(Widen(cfg, "op", _, total))
      .map(op => StageSpec(total, h8io.stages.cycles.Fold(inner.stage, op)))
}
