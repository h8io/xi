package h8io.xi.lib.std

import h8io.cfg.impl.psi.Psi
import h8io.reflect.Type
import h8io.xi.core.Xi
import h8io.xi.lib.LibTest

class IdentityTest extends LibTest {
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
      errors(s"@identity $cfg", Type[Int]) shouldBe
        List("xi.pipeline: the stage takes no parameters" -> "test.psi:5:21")
    }

  "lib's reference.psi" should "name identity in xi.stages" in {
    val root = Psi.withReferences(getClass.getResource("identity.psi")) match {
      case Right(root) => root
      case Left(errors) => fail(errors.toString)
    }
    val built = spec(Xi(root, Type[Int], Type[Any]))
    built.out shouldBe Type[Int]
    run(built, 7) shouldBe Some(7)
  }
}
