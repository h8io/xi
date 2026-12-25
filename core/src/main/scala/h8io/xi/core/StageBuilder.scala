package h8io.xi.core

import cats.data.ValidatedNec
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
