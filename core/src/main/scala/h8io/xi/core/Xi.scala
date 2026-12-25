package h8io.xi.core

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.{Id, Node}
import h8io.reflect.Type
import h8io.stages.std.Identity

import scala.collection.mutable

/** Builds the pipeline of a config: its root field `xi`, a map of `stages`, the table of tags, and `pipeline`.
  *
  * The whole pipeline is built before anything runs, every mistake found reported at once; building it and not running
  * it is a dry run.
  */
object Xi {
  private val Fields = Set("stages", "pipeline")

  /** Builds the pipeline of `root` on input `in`, raising at most `err`, with builders found through `loader`. */
  def apply[I, E](
      root: Node.Map,
      in: Type[I],
      err: Type[E],
      loader: ClassLoader = Builders.contextClassLoader): ValidatedNec[XiError, StageSpec[I, ?, E]] =
    root("xi") match {
      case xi: Node.IMap[?] =>
        // The pipeline is built even when xi has a field too many or a stray tag, to report its mistakes as well
        untagged(xi) *> fields(xi) *> table(xi("stages")).andThen(new Decoder(_, loader)(xi("pipeline"), in, err))
      case none: Node.INone[?] => XiError.Missing(none).invalidNec
      case other: Node.ISome[?] => XiError.Unexpected(other, "a map of stages and pipeline").invalidNec
    }

  private def untagged(node: Node.Some): ValidatedNec[XiError, Unit] =
    node.tag match {
      case Some(tag) => XiError.StrayTag(node, tag).invalidNec
      case None => ().validNec
    }

  private def fields(xi: Node.Map): ValidatedNec[XiError, Unit] =
    xi.toList.traverse_ { field =>
      if (Fields(field.id.key)) ().validNec[XiError] else XiError.UnknownField(field).invalidNec[Unit]
    }

  /** The table of tags, checked for its shape only: which entries lead to a builder is found out for the tags in use.
    */
  private def table(stages: Node): ValidatedNec[XiError, Map[String, Node.Scalar]] =
    stages match {
      case map: Node.IMap[?] =>
        untagged(map) *> map.toList.traverse(entry).map(_.toMap)
      case _: Node.INone[?] => Map.empty[String, Node.Scalar].validNec
      case other: Node.ISome[?] => XiError.Unexpected(other, "a map of tags to builders").invalidNec
    }

  private def entry(node: Node.ISome[Id.Key]): ValidatedNec[XiError, (String, Node.Scalar)] =
    node match {
      case scalar: Node.IScalar[Id.Key] =>
        untagged(scalar) *>
          (if (Builders.isFqn(scalar.value)) (node.id.key -> (scalar: Node.Scalar)).validNec
           else XiError.NotAnFqn(scalar).invalidNec)
      case other => XiError.Unexpected(other, "the FQN of a builder").invalidNec
    }

  /** Builds pipelines with one table of tags, each tag resolved to its builder once, when a pipeline first uses it. */
  private final class Decoder(stages: Map[String, Node.Scalar], loader: ClassLoader) extends Pipelines {
    private val builders = mutable.HashMap.empty[String, Either[String, StageBuilder]]

    def apply[I, E](node: Node, in: Type[I], err: Type[E]): ValidatedNec[XiError, StageSpec[I, ?, E]] =
      node match {
        case none: Node.INone[?] => XiError.Missing(none).invalidNec
        case seq: Node.ISeq[?] if seq.tag.isEmpty => chain(seq, in, err)
        case stage: Node.ISome[?] => build(stage :: Nil, in, err)
      }

    def chain[I, E](stages: Node.ISeq[?], in: Type[I], err: Type[E]): ValidatedNec[XiError, StageSpec[I, ?, E]] =
      build(stages.toList, in, err)

    /** Resolves every tag first, so that all of their mistakes are reported, then builds the stages in order. A stage
      * that fails to build leaves the input of the next unknown, so the building stops there.
      */
    private def build[I, E](nodes: List[Node.Some], in: Type[I], err: Type[E])
        : ValidatedNec[XiError, StageSpec[I, ?, E]] =
      nodes.traverse(resolve).andThen {
        case Nil => StageSpec(in, Identity[I]).validNec
        case (node, builder) :: rest =>
          rest.foldLeft(builder(node, in, err, this)) { case (spec, (node, builder)) =>
            spec.andThen(append(_, node, builder, err))
          }
      }

    private def resolve(node: Node.Some): ValidatedNec[XiError, (Node.Some, StageBuilder)] =
      node.tag match {
        case Some(tag) =>
          stages.get(tag.name) match {
            case Some(entry) =>
              builders.getOrElseUpdate(tag.name, Builders.load(entry.value, loader)) match {
                case Right(builder) => (node, builder).validNec
                case Left(reason) => XiError.NoBuilder(tag, entry, reason).invalidNec
              }
            case None => XiError.UnknownTag(tag).invalidNec
          }
        case None => XiError.Untagged(node).invalidNec
      }

    /** The stage `node` built on the output of `spec`, after it. Both sides' output types are type variables here, so
      * the compiler checks the seam itself: the next stage is built on exactly the type the previous one reported.
      */
    private def append[I, O, E](
        spec: StageSpec[I, O, E],
        node: Node.Some,
        builder: StageBuilder,
        err: Type[E]): ValidatedNec[XiError, StageSpec[I, ?, E]] =
      builder(node, spec.out, err, this).map(compose(spec, _))

    private def compose[I, O, P, E](first: StageSpec[I, O, E], second: StageSpec[O, P, E]): StageSpec[I, P, E] =
      StageSpec(second.out, first.stage ~> second.stage)
  }
}
