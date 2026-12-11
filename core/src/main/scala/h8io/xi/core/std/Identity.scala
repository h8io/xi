package h8io.xi.core.std

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.xi.core.{Pipelines, StageBuilder, StageSpec, XiError}

/** The builder of `std.Identity`, a stage that passes its input through: its output type is its input type, and it
  * raises nothing, so it fits any pipeline.
  *
  * It takes no parameters, written `@identity null` in Psi and `!identity` in YAML, where an explicit tag makes the
  * node an empty scalar rather than a null. Both are accepted, and so are an empty map and an empty sequence, which
  * have nothing in them either: what an injected preset with no fields leaves behind, say. Anything else is an error.
  */
object Identity extends StageBuilder {
  def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    cfg match {
      case _: Node.INull[?] => spec(in)
      case scalar: Node.IScalar[?] if scalar.value.isEmpty => spec(in)
      case container: Node.IContainer[?, ?] if container.isEmpty => spec(in)
      case _ => XiError.Invalid(cfg, "identity takes no parameters").invalidNec
    }

  private def spec[I, E](in: Type[I]): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    StageSpec(in, h8io.stages.std.Identity[I]).validNec
}
