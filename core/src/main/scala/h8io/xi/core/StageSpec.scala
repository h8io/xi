package h8io.xi.core

import h8io.reflect.Type
import h8io.stages.Stage

/** A stage built from config, with the witness of its output type.
  *
  * What `O` is was decided at run time, from the config, so a builder returns a `StageSpec[I, ?, E]` and nothing static
  * remains of it; `out` keeps it recoverable, and being in one value with the stage it cannot drift away from it.
  */
final case class StageSpec[-I, O, +E](out: Type[O], stage: Stage[I, O, E])
