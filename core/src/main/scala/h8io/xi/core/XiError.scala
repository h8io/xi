package h8io.xi.core

import h8io.cfg.{Location, Node, Tag}
import h8io.reflect.Type

/** A mistake of configuration, found while a pipeline is built, with every location it is about: several when it is
  * about several nodes, none when it is about a node that is not there.
  */
sealed trait XiError {
  def message: String
  def locations: Seq[Location]
}

object XiError {

  /** A node that has to be there is not. A missing node has no location; its path says where it was looked for. */
  final case class Missing(node: Node.None) extends XiError {
    def message: String = s"${node.id.path} is missing"
    def locations: Seq[Location] = Nil
  }

  /** A node of the wrong kind: a scalar where a map is expected, say. */
  final case class Unexpected(node: Node.Some, expected: String) extends XiError {
    def message: String = s"${node.id.path}: expected $expected"
    def locations: Seq[Location] = node.location :: Nil
  }

  /** A field of `xi` that xi does not know, such as a misspelt `pipline`. */
  final case class UnknownField(node: Node.Some) extends XiError {
    def message: String = s"${node.id.path} is not a field of xi"
    def locations: Seq[Location] = node.location :: Nil
  }

  /** A tag where it means nothing, on `xi` or `stages`, say. */
  final case class StrayTag(node: Node.Some, tag: Tag) extends XiError {
    def message: String = s"${node.id.path}: the tag `${tag.name}` means nothing here"
    def locations: Seq[Location] = tag.location :: Nil
  }

  /** A node where a stage is expected, but with no tag to say which stage. */
  final case class Untagged(node: Node.Some) extends XiError {
    def message: String = s"${node.id.path}: a stage is written with a tag"
    def locations: Seq[Location] = node.location :: Nil
  }

  /** A tag that `xi.stages` has no entry for. */
  final case class UnknownTag(tag: Tag) extends XiError {
    def message: String = s"no stage `${tag.name}` in xi.stages"
    def locations: Seq[Location] = tag.location :: Nil
  }

  /** An entry of `xi.stages` that is not shaped as the FQN of a class. */
  final case class NotAnFqn(entry: Node.Scalar) extends XiError {
    def message: String = s"${entry.id.path}: `${entry.value}` is not the FQN of a builder"
    def locations: Seq[Location] = entry.location :: Nil
  }

  /** A tag whose entry in `xi.stages` does not lead to a builder: where the tag is written, and the entry. */
  final case class NoBuilder(tag: Tag, entry: Node.Scalar, reason: String) extends XiError {
    def message: String = s"`${tag.name}`: ${entry.value} $reason"
    def locations: Seq[Location] = tag.location :: entry.location :: Nil
  }

  /** A stage that raises errors the pipeline does not allow. */
  final case class ErrorTypeMismatch(node: Node.Some, raises: Type[?], allowed: Type[?]) extends XiError {
    def message: String = s"${node.id.path}: the stage raises ${raises.toString}, which is not a ${allowed.toString}"
    def locations: Seq[Location] = node.location :: Nil
  }

  /** A builder's own complaint: about the cfg of its stage, or the input it is asked to build on. */
  final case class Invalid(node: Node.Some, reason: String) extends XiError {
    def message: String = s"${node.id.path}: $reason"
    def locations: Seq[Location] = node.location :: Nil
  }
}
