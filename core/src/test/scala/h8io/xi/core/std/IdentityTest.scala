package h8io.xi.core.std

import cats.data.{Validated, ValidatedNec}
import h8io.cfg.Node
import h8io.cfg.impl.psi.Psi
import h8io.reflect.Type
import h8io.xi.core.{StageSpec, Xi, XiError}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class IdentityTest extends AnyFlatSpec with Matchers {
  private def parse(text: String): Node.Map =
    Psi.parse("test.psi", text) match {
      case Right(root) => root
      case Left(errors) => fail(errors.toString)
    }

  private def pipeline(stage: String): Node.Map =
    parse(s"xi {\nstages { identity: h8io.xi.core.std.Identity }\npipeline: $stage\n}\n")

  private def spec[I, E](result: ValidatedNec[XiError, StageSpec[I, ?, E]]): StageSpec[I, ?, E] =
    result match {
      case Validated.Valid(spec) => spec
      case Validated.Invalid(errors) => fail(errors.toChain.toList.map(_.message).mkString("; "))
    }

  private def run[I](spec: StageSpec[I, ?, ?], input: I): Option[Any] = spec.stage(input).outOption

  private def error(result: ValidatedNec[XiError, ?]): XiError =
    result match {
      case Validated.Invalid(errors) if errors.length == 1 => errors.head
      case other => fail(s"not one error: ${other.toString}")
    }

  "Identity" should "pass its input through, with the input type as its output type" in {
    val built = spec(Xi(pipeline("@identity null"), Type[Int], Type[Any]))
    built.out shouldBe Type[Int]
    run(built, 5) shouldBe Some(5)
  }

  it should "accept an empty scalar, which is what YAML's !identity is" in {
    val built = spec(Xi(pipeline("@identity \"\""), Type[String], Type[Any]))
    built.out shouldBe Type[String]
    run(built, "a") shouldBe Some("a")
  }

  it should "accept an empty map and an empty sequence" in
    List("{}", "[]").foreach { cfg =>
      val built = spec(Xi(pipeline(s"@identity $cfg"), Type[Int], Type[Any]))
      built.out shouldBe Type[Int]
      run(built, 3) shouldBe Some(3)
    }

  it should "fit a pipeline that allows no errors" in {
    spec(Xi(pipeline("@identity null"), Type[Int], Type[Nothing])).out shouldBe Type[Int]
  }

  it should "reject parameters, pointing at them" in
    List("5", "\"x\"", "{ x: 1 }", "[1]").foreach { cfg =>
      val reported = error(Xi(pipeline(s"@identity $cfg"), Type[Int], Type[Any]))
      reported shouldBe a[XiError.Invalid]
      reported.message shouldBe "xi.pipeline: identity takes no parameters"
      reported.locations.map(_.description) shouldBe List("test.psi:3:21")
    }

  "core's reference.psi" should "name identity in xi.stages" in {
    val root = Psi.withReferences(getClass.getResource("identity.psi")) match {
      case Right(root) => root
      case Left(errors) => fail(errors.toString)
    }
    val built = spec(Xi(root, Type[Int], Type[Any]))
    built.out shouldBe Type[Int]
    run(built, 7) shouldBe Some(7)
  }
}
