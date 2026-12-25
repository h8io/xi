package h8io.xi.lib.operators

import h8io.reflect.Type
import h8io.xi.core.Xi
import h8io.xi.lib.LibTest
import h8io.stages.Status

class OperatorsTest extends LibTest {
  private type Text = Either[Int, String]

  override protected def header: String =
    s"${super.header}, xi.stages.throws: h8io.xi.lib.fixtures.Throws"

  "And" should "yield the pair of both outputs" in {
    val built = build("@and { left: @inc null, right: @show null }", Type[Int])
    built.out shouldBe Type[(Int, String)]
    run(built, 1) shouldBe Some((2, "1"))
  }

  it should "not run right when left yields nothing" in {
    runs(build("@and { left: @either-left null, right: @complete null }", Type[Text]), Right("a")) shouldBe
      List(None -> false)
  }

  "IAnd" should "yield the pair of both outputs, and run right in any case" in {
    val built = build("@iand { left: @either-left null, right: @complete null }", Type[Text])
    built.out shouldBe Type[(Int, Text)]
    runs(built, Left(1), Right("a")) shouldBe List(Some((1, Left(1))) -> true, None -> true)
  }

  "Or" should "yield the left output, or the right one if there is none" in {
    val built = build("@or { left: @either-left null, right: @either-right null }", Type[Text])
    built.out shouldBe Type[Either[Int, String]]
    runs(built, Left(1), Right("a")).map(_._1) shouldBe List(Some(Left(1)), Some(Right("a")))
  }

  "Lift" should "yield an Option of what its pipeline yields" in {
    val built = build("@lift [ @either-left null ]", Type[Text])
    built.out shouldBe Type[Option[Int]]
    runs(built, Left(1), Right("a")).map(_._1) shouldBe List(Some(Some(1)), Some(None))
  }

  "KeepLastOutput" should "yield the last output again when there is none" in {
    val built = build("@keep-last-output [ @either-left null ]", Type[Text])
    built.out shouldBe Type[Int]
    runs(built, Right("a"), Left(1), Right("b")).map(_._1) shouldBe List(None, Some(1), Some(1))
  }

  "CompleteIfNone" should "complete when its pipeline yields nothing" in {
    val built = build("@complete-if-none [ @either-left null ]", Type[Text])
    built.out shouldBe Type[Int]
    runs(built, Left(1), Right("a")) shouldBe List(Some(1) -> false, None -> true)
  }

  "CompleteIfSome" should "complete when its pipeline yields something" in {
    val built = build("@complete-if-some [ @either-left null ]", Type[Text])
    built.out shouldBe Type[Int]
    runs(built, Right("a"), Left(1)) shouldBe List(None -> false, Some(1) -> true)
  }

  "LocalSoftDeadline" should "complete once the time is up, and only then" in {
    val long = build("@local-soft-deadline { duration: 1h, stage: @show null }", Type[Int])
    long.out shouldBe Type[String]
    runs(long, 1, 2) shouldBe List(Some("1") -> false, Some("2") -> false)
    val short = build("[ @local-soft-deadline { duration: 1ns, stage: @inc null } ]", Type[Int])
    runs(short, 1) shouldBe List(Some(2) -> true)
  }

  it should "report the mistakes of the duration and of the pipeline together" in {
    errors("@local-soft-deadline { duration: soon, stage: @swap null }", Type[Int]).map(_._1) shouldBe List(
      "xi.pipeline.duration: expected a positive duration, such as 30s",
      "xi.pipeline.stage: expects scala.Tuple2[?, ?], not scala.Int")
    errors("@local-soft-deadline { stage: @inc null }", Type[Int]) shouldBe
      List("xi.pipeline.duration is missing" -> "")
  }

  "Safe" should "turn an exception into an error, and go on" in {
    val built = build("@safe [ @throws null ]", Type[Int])
    built.out shouldBe Type[Int]
    val yld = built.stage(1)
    yld.outOption shouldBe None
    yld.status match {
      case Status.Complete(errors) =>
        errors.toList match {
          case Left(e: IllegalStateException) :: Nil => e.getMessage shouldBe "boom"
          case other => fail(other.toString)
        }
      case Status.Success => fail("no error")
    }
    run(build("@safe [ @inc null ]", Type[Int]), 1) shouldBe Some(2)
  }

  it should "allow its pipeline what the outer one allows in a Right" in {
    spec(Xi(pipeline("@safe [ @raises null ]"), Type[Int], Type[Either[Throwable, String]])).out shouldBe Type[Int]
    errors("@safe [ @raises null ]", Type[Int], Type[Either[Throwable, Int]]) shouldBe
      List("xi.pipeline[0]: the stage raises java.lang.String, which is not a scala.Int" -> "test.psi:5:27")
  }

  it should "nest, each one a level of Either" in {
    val err = Type[Either[Throwable, Either[Throwable, Nothing]]]
    spec(Xi(pipeline("@safe [ @safe [ @inc null ] ]"), Type[Int], err)).out shouldBe Type[Int]
  }

  it should "reject a pipeline that does not allow any Throwable in a Left" in
    List[Type[?]](Type[Nothing], Type[String], Type[Either[String, Any]], Type[Right[Throwable, Any]]).foreach { err =>
      errors("@safe [ @inc null ]", Type[Int], err) shouldBe List(
        "xi.pipeline: the stage raises scala.util.Either[java.lang.Throwable, Nothing], " +
          s"which is not a ${err.toString}" -> "test.psi:5:17")
    }

  it should "reject anything but a sequence" in {
    errors("@safe null", Type[Int]) shouldBe List("xi.pipeline: expected a sequence of stages" -> "test.psi:5:17")
  }
}
