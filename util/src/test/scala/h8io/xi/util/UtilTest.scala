package h8io.xi.util

import h8io.reflect.Type
import h8io.xi.core.Xi

class UtilTest extends BuilderTest {
  private val F = "h8io.xi.util.fixtures"

  protected def header: String =
    s"xi.stages { pass: $F.Pass, pair: $F.Pair, raises-text: $F.RaisesText, first: $F.First, text: $F.Text, " +
      s"both: $F.Both }"

  "Parameterless" should "take a null, an empty scalar and an empty container for no parameters" in
    List("null", "\"\"", "{}", "[]").foreach { cfg =>
      val built = build(s"@pass $cfg", Type[Int])
      built.out shouldBe Type[Int]
      run(built, 5) shouldBe Some(5)
    }

  it should "reject anything else, pointing at it" in
    List("5", "{ x: 1 }", "[1]").foreach { cfg =>
      errors(s"@pass $cfg", Type[Int]) shouldBe List("xi.pipeline: the stage takes no parameters" -> "test.psi:5:17")
    }

  it should "fit a pipeline that allows no errors" in {
    spec(Xi(pipeline("@pass null"), Type[Int], Type[Nothing])).out shouldBe Type[Int]
  }

  "Binary" should "take the input type apart, a subtype's too" in {
    val built = build("@pair null", Type[(Int, String)])
    built.out shouldBe Type[(Int, String)]
    run(built, (1, "a")) shouldBe Some((1, "a"))
    build[Nothing]("@pair null", Type[Nothing]).out shouldBe Type[(Nothing, Nothing)]
  }

  it should "reject an input of another shape" in {
    errors("@pair null", Type[Int]) shouldBe
      List("xi.pipeline: expects scala.Tuple2[?, ?], not scala.Int" -> "test.psi:5:17")
  }

  "Raising" should "build in a pipeline that allows its errors" in {
    run(build("@raises-text null", Type[Int]), 5) shouldBe Some(5)
  }

  it should "reject a pipeline that does not" in {
    errors("@raises-text null", Type[Int], Type[Int]) shouldBe
      List("xi.pipeline: the stage raises java.lang.String, which is not a scala.Int" -> "test.psi:5:24")
  }

  "Wrapper" should "take its cfg, a sequence, for its pipeline" in {
    run(build("@text [ @inc null, @show null ]", Type[Int]), 1) shouldBe Some("2")
  }

  it should "reject anything else" in {
    errors("@text null", Type[Int]) shouldBe List("xi.pipeline: expected a sequence of stages" -> "test.psi:5:17")
  }

  "Widen" should "give the stage the wider type, and reject a type that is not wider" in {
    build("@text [ @show null ]", Type[Int]).out shouldBe Type[CharSequence]
    errors("@text [ @inc null ]", Type[Int]) shouldBe
      List("xi.pipeline: the text yields scala.Int, which is not a java.lang.CharSequence" -> "test.psi:5:17")
  }

  "Branches" should "build both pipelines on its input" in {
    val built = build("@both { left: @inc null, right: @show null }", Type[Int])
    built.out shouldBe Type[(Int, String)]
    run(built, 1) shouldBe Some((2, "1"))
  }

  it should "report the mistakes of both and an unknown field" in {
    errors("@both { left: @pair null, right: @pair null, middle: 1 }", Type[Int]).map(_._1) shouldBe List(
      "xi.pipeline.middle: unknown field, expected left or right",
      "xi.pipeline.left: expects scala.Tuple2[?, ?], not scala.Int",
      "xi.pipeline.right: expects scala.Tuple2[?, ?], not scala.Int"
    )
  }

  "Fields" should "read a map of the fields it is given" in {
    run(build("@first { first: @inc null, second: @show null }", Type[Int]), 1) shouldBe Some(2)
  }

  it should "report unknown fields together with the mistakes of the known ones" in {
    errors("@first { fist: @inc null, second: @show null }", Type[Int]) shouldBe List(
      "xi.pipeline.fist: unknown field, expected first or second" -> "test.psi:5:31",
      "xi.pipeline.first is missing" -> ""
    )
  }

  it should "reject a cfg that is not a map" in {
    errors("@first null", Type[Int]) shouldBe
      List("xi.pipeline: expected a map of first and second" -> "test.psi:5:18")
  }
}
