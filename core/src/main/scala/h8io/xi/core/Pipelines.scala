package h8io.xi.core

import _root_.cats.data.ValidatedNec
import h8io.cfg.Node
import h8io.reflect.Type

/** What builds a pipeline from its node, given to a builder so that it can build the pipelines its stage takes.
  *
  * A pipeline is a stage written with its tag, or a sequence of those, untagged, folded with `~>` in order; an empty
  * sequence is `Identity`. The tags are looked up in the one `xi.stages` of the config.
  */
trait Pipelines {
  def apply[I, E](node: Node, in: Type[I], err: Type[E]): ValidatedNec[XiError, StageSpec[I, ?, E]]
}
