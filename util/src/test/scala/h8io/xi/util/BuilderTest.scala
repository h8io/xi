package h8io.xi.util

import cats.data.{Validated, ValidatedNec}
import h8io.cfg.Node
import h8io.cfg.impl.psi.Psi
import h8io.reflect.Type
import h8io.stages.Yield
import h8io.xi.core.{StageSpec, Xi, XiError}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What tests of builders share, util's own and those of the modules with stages: pipelines built from a config. */
abstract class BuilderTest extends AnyFlatSpec with Matchers {

  /** The first line of the config, before `xi`, which names the builders under test: an include, say. */
  protected def header: String

  /** The config of a pipeline, which starts at 5:11, with core's fixtures `inc`, `show`, `sum` and `raises` as well. */
  protected def pipeline(stage: String): Node.Map = {
    val F = "h8io.xi.core.fixtures"
    parse(
      s"""$header
         |xi {
         |stages { inc: $F.Inc, show: $F.Show, sum: $F.Sum, raises: $F.Raises }
         |
         |pipeline: $stage
         |}
         |""".stripMargin)
  }

  protected def parse(text: String): Node.Map =
    Psi.parse("test.psi", text) match {
      case Right(root) => root
      case Left(errors) => fail(errors.toString)
    }

  protected def build[I](stage: String, in: Type[I]): StageSpec[I, ?, Any] = spec(Xi(pipeline(stage), in, Type[Any]))

  protected def spec[I, E](result: ValidatedNec[XiError, StageSpec[I, ?, E]]): StageSpec[I, ?, E] =
    result match {
      case Validated.Valid(spec) => spec
      case Validated.Invalid(errors) => fail(errors.toChain.toList.map(_.message).mkString("; "))
    }

  protected def run[I](spec: StageSpec[I, ?, ?], input: I): Option[Any] = spec.stage(input).outOption

  /** The outputs of `spec` over `inputs`, each run by the stage the one before evolved into, and whether it completed.
    */
  protected def runs[I](spec: StageSpec[I, ?, ?], inputs: I*): List[(Option[Any], Boolean)] = {
    def loop[O, E](stage: h8io.stages.Stage[I, O, E], inputs: List[I]): List[(Option[Any], Boolean)] =
      inputs match {
        case Nil => Nil
        case input :: rest =>
          val yld: Yield[I, O, E] = stage(input)
          (yld.outOption, yld.status != h8io.stages.Status.Success) :: loop(yld.evolve(), rest)
      }
    loop(spec.stage, inputs.toList)
  }

  /** The messages of the errors building `stage` on `in` gives, each with where it points. */
  protected def errors(stage: String, in: Type[?], err: Type[?] = Type[Any]): List[(String, String)] =
    Xi(pipeline(stage), in, err) match {
      case Validated.Invalid(errors) =>
        errors.toChain.toList.map(error => error.message -> error.locations.map(_.description).mkString(", "))
      case Validated.Valid(spec) => fail(s"built ${spec.toString}")
    }
}
