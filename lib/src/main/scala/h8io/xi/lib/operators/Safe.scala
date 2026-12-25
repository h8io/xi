package h8io.xi.lib.operators

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.{Kind2, Type}
import h8io.xi.core.{Pipelines, StageBuilder, StageSpec, XiError}

/** The builder of `operators.Safe`, written `@safe [ … ]`: a stage that turns an exception its pipeline throws into an
  * error.
  *
  * It raises `Either[Throwable, E]`, a `Left` for an exception and a `Right` for an error of its pipeline, so the
  * pipeline it is in has to allow a `Left` of any `Throwable`. The `E` its own is allowed is then what the other allows
  * in a `Right`: `E` under `Either[Throwable, E]`, and anything under a supertype of `Either`, such as `Any`.
  */
object Safe extends StageBuilder {
  private val Raised = Kind2[Either]
  private val Least = Type[Either[Throwable, Nothing]]

  def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    cfg match {
      case _ if !(Least <:< err) => XiError.ErrorTypeMismatch(cfg, Least, err).invalidNec
      case stages: Node.ISeq[?] =>
        val built = err match {
          case Raised(_, inner) => pipelines.chain(stages, in, inner).map(safe(_))
          case _ => pipelines.chain(stages, in, Type[Any]).map(safe(_))
        }
        // The cast is sound because of the check: Either[Throwable, Nothing] <: E, so that E is either a supertype of
        // Either or an Either[L, R] with Throwable <: L, whose R is what the pipeline is allowed
        built.asInstanceOf[ValidatedNec[XiError, StageSpec[I, ?, E]]]
      case _ => XiError.Unexpected(cfg, "a sequence of stages").invalidNec
    }

  private def safe[I, O, E](inner: StageSpec[I, O, E]): StageSpec[I, ?, Either[Throwable, E]] =
    StageSpec(inner.out, h8io.stages.operators.Safe(inner.stage))
}
