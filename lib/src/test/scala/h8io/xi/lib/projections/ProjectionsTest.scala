package h8io.xi.lib.projections

import h8io.reflect.Type
import h8io.xi.lib.LibTest

class ProjectionsTest extends LibTest {
  "EitherLeft" should "yield the left value, if there is one" in {
    val built = build("@either-left null", Type[Either[Int, String]])
    built.out shouldBe Type[Int]
    runs(built, Left(1), Right("a")).map(_._1) shouldBe List(Some(1), None)
  }

  "EitherRight" should "yield the right value, if there is one" in {
    val built = build("@either-right null", Type[Either[Int, String]])
    built.out shouldBe Type[String]
    runs(built, Left(1), Right("a")).map(_._1) shouldBe List(None, Some("a"))
  }

  "Tuple2Left and Tuple2Right" should "yield the first and the second of a pair" in {
    val left = build("@tuple2-left null", Type[(Int, String)])
    left.out shouldBe Type[Int]
    run(left, (1, "a")) shouldBe Some(1)
    val right = build("@tuple2-right null", Type[(Int, String)])
    right.out shouldBe Type[String]
    run(right, (1, "a")) shouldBe Some("a")
  }

  "Unlift" should "yield the value of an Option, if there is one" in {
    val built = build("@unlift null", Type[Option[Int]])
    built.out shouldBe Type[Int]
    runs(built, Some(1), None).map(_._1) shouldBe List(Some(1), None)
  }

  it should "undo Lift" in {
    build("[ @lift [ @show null ], @unlift null ]", Type[Int]).out shouldBe Type[String]
  }

  it should "reject an input that is not an Option" in {
    errors("@unlift null", Type[Int]) shouldBe
      List("xi.pipeline: expects scala.Option[?], not scala.Int" -> "test.psi:5:19")
  }
}
