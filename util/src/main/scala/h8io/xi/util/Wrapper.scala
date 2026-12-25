package h8io.xi.util

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.reflect.Type
import h8io.xi.core.{Pipelines, StageBuilder, StageSpec, XiError}

/** A builder of a stage whose only parameter is one pipeline, on the same input and with the same errors, written as a
  * sequence of stages: `@loop [ @step null, @check null ]`. A pipeline of one stage is a sequence as well, since a node
  * has one tag.
  */
abstract class Wrapper extends StageBuilder {

  /** Builds the stage around `inner`. */
  protected def wrap[I, O, E](cfg: Node.Some, in: Type[I], inner: StageSpec[I, O, E])
      : ValidatedNec[XiError, StageSpec[I, ?, E]]

  final def apply[I, E](
      cfg: Node.Some,
      in: Type[I],
      err: Type[E],
      pipelines: Pipelines): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    cfg match {
      case stages: Node.ISeq[?] => pipelines.chain(stages, in, err).andThen(wrap(cfg, in, _))
      case _ => XiError.Unexpected(cfg, "a sequence of stages").invalidNec
    }
}
