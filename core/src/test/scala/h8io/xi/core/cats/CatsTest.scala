package h8io.xi.core.cats

import cats.data.{Ior, Validated}
import h8io.reflect.Type
import h8io.xi.core.BuilderTest

class CatsTest extends BuilderTest {
  "IOr" should "run both pipelines on its input" in {
    val built = build("@ior { left: @inc null, right: [ @inc null, @show null ] }", Type[Int])
    built.out shouldBe Type[Ior[Int, String]]
    run(built, 1) shouldBe Some(Ior.Both(2, "2"))
  }

  it should "yield one side when the other yields nothing" in {
    val left = build("@ior { left: @inc null, right: @dead-end null }", Type[Int])
    left.out shouldBe Type[Ior[Int, Nothing]]
    run(left, 1) shouldBe Some(Ior.Left(2))
    run(build("@ior { left: @dead-end null, right: @inc null }", Type[Int]), 1) shouldBe Some(Ior.Right(2))
  }

  it should "report the mistakes of both pipelines and an unknown field" in {
    errors("@ior { left: @swap null, right: @coalesce null, middle: 1 }", Type[Int]).map(_._1) shouldBe List(
      "xi.pipeline.middle: unknown field, expected left or right",
      "xi.pipeline.left: expects scala.Tuple2[?, ?], not scala.Int",
      "xi.pipeline.right: expects scala.util.Either[?, ?], not scala.Int"
    )
  }

  "IOrLeft" should "yield the left value, if there is one" in {
    val built = build("@ior-left null", Type[Ior[Int, String]])
    built.out shouldBe Type[Int]
    run(built, Ior.Left(1)) shouldBe Some(1)
    run(built, Ior.Both(1, "a")) shouldBe Some(1)
    run(built, Ior.Right("a")) shouldBe None
  }

  "IOrRight" should "yield the right value, if there is one" in {
    val built = build("@ior-right null", Type[Ior[Int, String]])
    built.out shouldBe Type[String]
    run(built, Ior.Left(1)) shouldBe None
    run(built, Ior.Both(1, "a")) shouldBe Some("a")
    run(built, Ior.Right("a")) shouldBe Some("a")
  }

  "ValidatedInvalid" should "yield the invalid value, if there is one" in {
    val built = build("@invalid null", Type[Validated[String, Int]])
    built.out shouldBe Type[String]
    run(built, Validated.Invalid("a")) shouldBe Some("a")
    run(built, Validated.Valid(1)) shouldBe None
  }

  "ValidatedValid" should "yield the valid value, if there is one" in {
    val built = build("@valid null", Type[Validated[String, Int]])
    built.out shouldBe Type[Int]
    run(built, Validated.Invalid("a")) shouldBe None
    run(built, Validated.Valid(1)) shouldBe Some(1)
  }
}
