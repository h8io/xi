package h8io.xi.core.fixtures

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.stages.Stage
import h8io.stages.base.Fn
import h8io.xi.core.*

/** A builder of a stage that maps an `A` to a `B`, buildable only on an input of type `A`. */
abstract class Mapping[A, B](g: A => B)(implicit a: Type[A], b: Type[B]) extends StageBuilder {
  def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    if (in =:= a)
      StageSpec(b, new Fn[A, B] { protected def f(in: A): B = g(in) }).asInstanceOf[StageSpec[I, B, E]].validNec
    else XiError.Invalid(cfg, s"expects ${a.toString}, not ${in.toString}").invalidNec
}

object Inc extends Mapping[Int, Int](_ + 1)

object Show extends Mapping[Int, String](_.toString)

object Sum extends Mapping[(Int, Int), Int]({ case (a, b) => a + b })

/** Runs the pipeline in its field `stage` twice in a row, which it can only if the pipeline is an endo. */
object Twice extends StageBuilder {
  def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    cfg match {
      case map: Node.IMap[?] => pipelines(map("stage"), in, err).andThen(twice(cfg, in, _))
      case _ => XiError.Invalid(cfg, "expects a map").invalidNec
    }

  private def twice[I, O, E](cfg: Node.Some, in: Type[I], spec: StageSpec[I, O, E]) =
    if (spec.out =:= in) StageSpec(in, spec.stage ~> spec.stage.asInstanceOf[Stage[O, I, E]]).validNec[XiError]
    else XiError.Invalid(cfg, "the stage is not an endo").invalidNec
}

/** The pipeline written as its cfg, a sequence. */
object Chain extends StageBuilder {
  def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    cfg match {
      case stages: Node.ISeq[?] => pipelines.chain(stages, in, err)
      case _ => XiError.Invalid(cfg, "expects a sequence").invalidNec
    }
}

/** A stage that passes its input through and may raise `String`s. */
object Raises extends StageBuilder {
  def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    if (Type[String] <:< err) StageSpec(in, new Fn[I, I] { protected def f(in: I): I = in }).validNec
    else XiError.ErrorTypeMismatch(cfg, Type[String], err).invalidNec
}

/** A class without a companion object. */
class Bare

/** An object that is not a builder. */
object NotBuilder

/** A builder whose initializer fails. */
object Exploding extends Mapping[Int, Int](identity) {
  require(false, "boom")
}

/** A class named as an object would be, but not one: it has no `MODULE$`. */
class `Impostor$` extends Mapping[Int, Int](identity)
