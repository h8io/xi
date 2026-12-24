package h8io.xi.core.std

import h8io.reflect.Type
import h8io.xi.core.BuilderTest

class StdTest extends BuilderTest {
  "Complete" should "pass its input through and complete the pipeline" in {
    val built = build("@complete null", Type[Int])
    built.out shouldBe Type[Int]
    runs(built, 1, 2) shouldBe List(Some(1) -> true, Some(2) -> true)
  }

  "DeadEnd" should "yield nothing, of type Nothing, and complete the pipeline" in {
    val built = build("@dead-end null", Type[Int])
    built.out shouldBe Type[Nothing]
    runs(built, 1) shouldBe List(None -> true)
  }

  it should "let stages that take any input type apart follow it" in {
    val built = build("[ @dead-end null, @swap null ]", Type[Int])
    built.out shouldBe Type[(Nothing, Nothing)]
    run(built, 1) shouldBe None
  }

  "Swap" should "swap a pair and its types" in {
    val built = build("@swap null", Type[(Int, String)])
    built.out shouldBe Type[(String, Int)]
    run(built, (1, "a")) shouldBe Some(("a", 1))
  }

  it should "reject an input that is not a pair" in {
    errors("@swap null", Type[Int]) shouldBe
      List("xi.pipeline: expects scala.Tuple2[?, ?], not scala.Int" -> "test.psi:5:17")
  }

  it should "reject parameters" in {
    errors("@swap 1", Type[(Int, String)]) shouldBe
      List("xi.pipeline: the stage takes no parameters" -> "test.psi:5:17")
  }

  "Coalesce" should "take the value of either side, when both are of one type" in {
    val built = build("@coalesce null", Type[Either[Int, Int]])
    built.out shouldBe Type[Int]
    run(built, Left(1)) shouldBe Some(1)
    run(built, Right(2)) shouldBe Some(2)
  }

  it should "yield the wider of the two types, on whichever side it is" in {
    build("@coalesce null", Type[Either[String, CharSequence]]).out shouldBe Type[CharSequence]
    build("@coalesce null", Type[Either[CharSequence, String]]).out shouldBe Type[CharSequence]
  }

  it should "build on a subtype of Either" in {
    val built = build("@coalesce null", Type[Left[Int, Nothing]])
    built.out shouldBe Type[Int]
    run(built, Left(1)) shouldBe Some(1)
  }

  it should "reject sides of unrelated types" in {
    errors("@coalesce null", Type[Either[Int, String]]) shouldBe
      List("xi.pipeline: scala.Int and java.lang.String are not one type" -> "test.psi:5:21")
  }

  "Const" should "yield its scalar as a String, whatever the input" in {
    val built = build("@const 42", Type[Int])
    built.out shouldBe Type[String]
    run(built, 5) shouldBe Some("42")
  }

  it should "reject anything but a scalar" in
    List("null", "{ a: 1 }", "[1]").foreach { cfg =>
      errors(s"@const $cfg", Type[Int]) shouldBe
        List("xi.pipeline: expected a scalar, the constant" -> "test.psi:5:18")
    }

  "Countdown" should "pass its input through and complete the pipeline on every n-th run" in {
    val built = build("@countdown 2", Type[String])
    built.out shouldBe Type[String]
    runs(built, "a", "b", "c", "d") shouldBe
      List(Some("a") -> false, Some("b") -> true, Some("c") -> false, Some("d") -> true)
  }

  it should "reject anything but a positive whole number" in
    List("0", "-1", "1.5", "many", "null", "[1]").foreach { cfg =>
      errors(s"@countdown $cfg", Type[Int]) shouldBe
        List("xi.pipeline: expected a positive whole number" -> "test.psi:5:22")
    }

  "GlobalSoftDeadline" should "pass its input through while there is time" in {
    val built = build("@global-soft-deadline 1h", Type[Int])
    built.out shouldBe Type[Int]
    runs(built, 1, 2) shouldBe List(Some(1) -> false, Some(2) -> false)
  }

  it should "complete the pipeline when the time since it was built is up" in {
    val built = build("@global-soft-deadline 1ns", Type[Int])
    Thread.sleep(1)
    runs(built, 1) shouldBe List(Some(1) -> true)
  }

  it should "reject anything but a positive finite duration" in
    List("0s", "-1s", "Inf", "5", "soon", "null").foreach { cfg =>
      errors(s"@global-soft-deadline $cfg", Type[Int]) shouldBe
        List("xi.pipeline: expected a positive duration, such as 30s" -> "test.psi:5:33")
    }

  "Scan" should "fold its inputs into a running total" in {
    val built = build("@scan { op: @sum null }", Type[Int])
    built.out shouldBe Type[Int]
    runs(built, 1, 2, 3).map(_._1) shouldBe List(Some(1), Some(3), Some(6))
  }

  it should "take a chain as op" in {
    runs(build("@scan { op: [ @swap null, @sum null, @inc null ] }", Type[Int]), 1, 2).map(_._1) shouldBe
      List(Some(1), Some(4))
  }

  it should "accept an op that yields a subtype of its input" in {
    build("@scan { op: @dead-end null }", Type[Int]).out shouldBe Type[Int]
  }

  it should "reject an op that yields another type" in {
    errors("@scan { op: [ @sum null, @show null ] }", Type[Int]) shouldBe
      List("xi.pipeline: op yields java.lang.String, which is not a scala.Int" -> "test.psi:5:17")
  }

  it should "report a misspelt field with the missing one" in {
    errors("@scan { opp: @sum null }", Type[Int]) shouldBe
      List("xi.pipeline.opp: unknown field, expected op" -> "test.psi:5:29", "xi.pipeline.op is missing" -> "")
  }

  it should "reject a cfg that is not a map" in {
    errors("@scan null", Type[Int]) shouldBe List("xi.pipeline: expected a map of op" -> "test.psi:5:17")
  }

  it should "report the errors its op may raise and the pipeline does not allow" in {
    errors("@scan { op: @raises null }", Type[Int], Type[Int]) shouldBe
      List("xi.pipeline.op: the stage raises java.lang.String, which is not a scala.Int" -> "test.psi:5:31")
  }
}
