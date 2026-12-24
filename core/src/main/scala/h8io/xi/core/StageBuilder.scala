package h8io.xi.core

import _root_.cats.data.ValidatedNec
import _root_.cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type

/** What builds a stage from its cfg: an object, named in `xi.stages` by its FQN and found by reflection.
  *
  * It takes the input type and the error type the pipeline allows as `Type`s, because both are only known once the
  * config is read, checks that its stage can be built on them, and returns the stage with its output type. It has no
  * side effects: building is also a dry run.
  */
trait StageBuilder {

  /** Builds the stage written as `cfg`, the node that carries its tag, on input `in`, raising at most `err`.
    *
    * `pipelines` builds the pipelines the stage takes as parameters.
    */
  def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]]
}

object StageBuilder {

  /** A builder of a stage that raises errors of one type, `R`, whatever its input: it checks `R` against what the
    * pipeline allows, so that `build` does not have to.
    */
  abstract class Raising[R](implicit raises: Type[R]) extends StageBuilder {

    protected def build[I](cfg: Node.Some, in: Type[I], pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, R]]

    final def apply[I, E](
        cfg: Node.Some,
        in: Type[I],
        err: Type[E],
        pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
      // The cast is sound because of the check: R <: E, and StageSpec is covariant in its error type
      if (raises <:< err) build(cfg, in, pipelines).asInstanceOf[ValidatedNec[XiError, StageSpec[I, ?, E]]]
      else XiError.ErrorTypeMismatch(cfg, raises, err).invalidNec
  }

  /** A builder of a stage that takes no parameters and raises nothing, so that it fits any pipeline.
    *
    * No parameters is a node with nothing in it: `@tag null` in Psi and `!tag` in YAML, where an explicit tag makes the
    * node an empty scalar rather than a null, and also an empty map and an empty sequence: what an injected preset with
    * no fields leaves behind, say. Anything else is an error.
    */
  abstract class Parameterless extends StageBuilder {

    /** Builds the stage on input `in`; `cfg` is there only to report an input it cannot be built on. */
    protected def build[I](cfg: Node.Some, in: Type[I]): ValidatedNec[XiError, StageSpec[I, ?, Nothing]]

    final def apply[I, E](
        cfg: Node.Some,
        in: Type[I],
        err: Type[E],
        pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
      cfg match {
        case _: Node.INull[?] => build(cfg, in)
        case scalar: Node.IScalar[?] if scalar.value.isEmpty => build(cfg, in)
        case container: Node.IContainer[?, ?] if container.isEmpty => build(cfg, in)
        case _ => XiError.Invalid(cfg, "the stage takes no parameters").invalidNec
      }
  }
}
