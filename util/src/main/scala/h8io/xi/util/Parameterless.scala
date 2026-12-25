package h8io.xi.util

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.xi.core.{Pipelines, StageBuilder, StageSpec, XiError}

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
