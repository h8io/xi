package h8io.xi.lib.cycles

import h8io.reflect.Type
import h8io.xi.lib.LibTest

class CyclesTest extends LibTest {
  "Loop" should "feed its output back until its pipeline completes, on every run" in {
    val built = build("@loop [ @inc null, @countdown 3 ]", Type[Int])
    built.out shouldBe Type[Int]
    runs(built, 0, 10) shouldBe List(Some(3) -> false, Some(13) -> false)
  }

  it should "accept a pipeline that yields a subtype of its input" in {
    build("@loop [ @dead-end null ]", Type[Int]).out shouldBe Type[Int]
  }

  it should "reject a pipeline that yields another type" in {
    errors("@loop [ @show null ]", Type[Int]) shouldBe
      List("xi.pipeline: the loop yields java.lang.String, which is not a scala.Int" -> "test.psi:5:17")
  }

  "Repeat" should "run its pipeline on the same input until it completes" in {
    val built = build("@repeat [ @scan { op: @sum null }, @countdown 3, @show null ]", Type[Int])
    built.out shouldBe Type[String]
    runs(built, 2) shouldBe List(Some("6") -> false)
  }

  "Reduce" should "fold what its pipeline yields until it completes" in {
    val built = build("@reduce { stage: [ @inc null, @countdown 3 ], op: @sum null }", Type[Int])
    built.out shouldBe Type[Int]
    runs(built, 1, 2) shouldBe List(Some(6) -> false, Some(9) -> false)
  }

  it should "build op on what stage yields, and reject one that yields another type" in {
    errors("@reduce { stage: @show null, op: @sum null }", Type[Int]).map(_._1) shouldBe
      List("xi.pipeline.op: expects scala.Tuple2[scala.Int, scala.Int], not " +
        "scala.Tuple2[java.lang.String, java.lang.String]")
    errors("@reduce { stage: @inc null, op: [ @sum null, @show null ] }", Type[Int]).map(_._1) shouldBe
      List("xi.pipeline: op yields java.lang.String, which is not a scala.Int")
  }

  "Fold" should "fold what its pipeline yields into the total it is given" in {
    val built = build("@fold { stage: [ @inc null, @countdown 3 ], op: @sum null }", Type[(Int, Int)])
    built.out shouldBe Type[Int]
    runs(built, (10, 1), (0, 2)) shouldBe List(Some(16) -> false, Some(9) -> false)
  }

  it should "keep the type of the total apart from that of the outputs" in {
    val built =
      build("@fold { stage: [ @show null, @complete null ], op: @tuple2-right null }", Type[(CharSequence, Int)])
    built.out shouldBe Type[CharSequence]
    run(built, ("a", 1)) shouldBe Some("1")
  }

  it should "reject an input that is not a pair" in {
    errors("@fold { stage: @inc null, op: @sum null }", Type[Int]) shouldBe
      List("xi.pipeline: expects scala.Tuple2[?, ?], not scala.Int" -> "test.psi:5:17")
  }

  it should "reject an op that yields another type than the total's" in {
    errors("@fold { stage: @show null, op: @tuple2-right null }", Type[(Int, Int)]) shouldBe
      List("xi.pipeline: op yields java.lang.String, which is not a scala.Int" -> "test.psi:5:17")
  }
}
