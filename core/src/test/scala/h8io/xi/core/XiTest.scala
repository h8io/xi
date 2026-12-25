package h8io.xi.core

import cats.data.{Validated, ValidatedNec}
import h8io.cfg.Node
import h8io.cfg.impl.psi.Psi
import h8io.reflect.Type
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class XiTest extends AnyFlatSpec with Matchers {
  private val F = "h8io.xi.core.fixtures"

  private def parse(text: String): Node.Map =
    Psi.parse("test.psi", text) match {
      case Right(root) => root
      case Left(errors) => fail(errors.toString)
    }

  private def stages(entries: (String, String)*): String =
    entries.map { case (tag, fqn) => s"$tag: $fqn" }.mkString("stages {\n", "\n", "\n}\n")

  private val Standard =
    stages("inc" -> s"$F.Inc", "show" -> s"$F.Show", "twice" -> s"$F.Twice", "raises" -> s"$F.Raises")

  private def xi(body: String): Node.Map = parse(s"xi {\n$body\n}\n")

  private def build[I](root: Node.Map, in: Type[I]): ValidatedNec[XiError, StageSpec[I, ?, Any]] =
    Xi(root, in, Type[Any])

  private def run[I](root: Node.Map, in: Type[I], input: I): (Type[?], Option[Any]) =
    build(root, in) match {
      case Validated.Valid(spec) => (spec.out, spec.stage(input).outOption)
      case Validated.Invalid(errors) => fail(errors.toChain.toList.map(_.message).mkString("; "))
    }

  private def errors(result: ValidatedNec[XiError, ?]): List[XiError] =
    result match {
      case Validated.Invalid(errors) => errors.toChain.toList
      case Validated.Valid(spec) => fail(s"built ${spec.toString}")
    }

  private def single(result: ValidatedNec[XiError, ?]): XiError =
    errors(result) match {
      case error :: Nil => error
      case all => fail(s"not one error: ${all.toString}")
    }

  private def messages(result: ValidatedNec[XiError, ?]): List[String] = errors(result).map(_.message)

  private def where(error: XiError): List[String] = error.locations.map(_.description).toList

  "Xi" should "build an empty pipeline as Identity of the input type" in {
    val (out, result) = run(xi(s"${Standard}pipeline: []"), Type[Int], 5)
    out shouldBe Type[Int]
    result shouldBe Some(5)
  }

  it should "build a single tagged stage, not in a sequence" in {
    val (out, result) = run(xi(s"${Standard}pipeline: @inc null"), Type[Int], 5)
    out shouldBe Type[Int]
    result shouldBe Some(6)
  }

  it should "fold a chain in order, each stage built on the output of the one before" in {
    val (out, result) = run(xi(s"${Standard}pipeline: [ @inc null, @inc null, @show null ]"), Type[Int], 5)
    out shouldBe Type[String]
    result shouldBe Some("7")
  }

  it should "build the pipelines a stage takes, with the same table" in {
    val (out, result) = run(xi(s"${Standard}pipeline: @twice { stage: [ @inc null, @inc null ] }"), Type[Int], 5)
    out shouldBe Type[Int]
    result shouldBe Some(9)
  }

  it should "build the pipeline a stage takes as its cfg, whose tag is the stage's" in {
    val table = stages("inc" -> s"$F.Inc", "show" -> s"$F.Show", "chain" -> s"$F.Chain")
    val (out, result) = run(xi(s"${table}pipeline: @chain [ @inc null, @chain [ @show null ] ]"), Type[Int], 5)
    out shouldBe Type[String]
    result shouldBe Some("6")
  }

  it should "build with no stages at all, for a pipeline that names none" in {
    run(xi("pipeline: []"), Type[String], "x") shouldBe (Type[String] -> Some("x"))
  }

  it should "take a sequence with a tag as one stage, whose cfg is the sequence" in {
    messages(build(xi(s"${Standard}pipeline: @twice [ @inc null ]"), Type[Int])) shouldBe
      List("xi.pipeline: expects a map")
  }

  it should "report a missing xi with its path and no location" in {
    val error = single(build(parse("other: 1"), Type[Int]))
    error.message shouldBe "xi is missing"
    error.locations shouldBe empty
  }

  it should "report an xi that is not a map" in {
    val error = single(build(parse("xi: [ ]"), Type[Int]))
    error.message shouldBe "xi: expected a map of stages and pipeline"
    where(error) shouldBe List("test.psi:1:5")
  }

  it should "report a missing pipeline" in {
    messages(build(xi(Standard), Type[Int])) shouldBe List("xi.pipeline is missing")
  }

  it should "report an unknown field of xi together with the mistakes of the pipeline" in {
    val result = build(xi(s"${Standard}pipline: []"), Type[Int])
    messages(result) shouldBe List("xi.pipline is not a field of xi", "xi.pipeline is missing")
    errors(result).map(where) shouldBe List(List("test.psi:8:10"), Nil)
  }

  it should "report a tag on xi or on stages, where the tag is written" in {
    val result = build(parse(s"xi: @x {\nstages: @y {}\npipeline: []\n}\n"), Type[Int])
    errors(result).map(e => e.message -> where(e)) shouldBe List(
      "xi: the tag `x` means nothing here" -> List("test.psi:1:5"),
      "xi.stages: the tag `y` means nothing here" -> List("test.psi:2:9")
    )
  }

  it should "report stages that is not a map" in {
    messages(build(xi("stages: [ ]\npipeline: []"), Type[Int])) shouldBe
      List("xi.stages: expected a map of tags to builders")
  }

  it should "report every bad entry of stages, used or not" in {
    val result = build(xi(s"stages { a: [ ], b: @t $F.Inc, c: \"not an fqn\", d: \"a..b\" }\npipeline: []"), Type[Int])
    messages(result) shouldBe List(
      "xi.stages.a: expected the FQN of a builder",
      "xi.stages.b: the tag `t` means nothing here",
      "xi.stages.c: `not an fqn` is not the FQN of a builder",
      "xi.stages.d: `a..b` is not the FQN of a builder"
    )
    errors(result).drop(2).map(where) shouldBe List(List("test.psi:2:54"), List("test.psi:2:71"))
  }

  it should "report a stage without a tag, alone or in a chain" in {
    val alone = single(build(xi(s"${Standard}pipeline: 5"), Type[Int]))
    alone.message shouldBe "xi.pipeline: a stage is written with a tag"
    where(alone) shouldBe List("test.psi:8:11")
    val inChain = single(build(xi(s"${Standard}pipeline: [ @inc null, { a: 1 } ]"), Type[Int]))
    inChain.message shouldBe "xi.pipeline[1]: a stage is written with a tag"
    where(inChain) shouldBe List("test.psi:8:24")
  }

  it should "report a tag missing from stages where the tag is written, not where its value is" in {
    val error = single(build(parse(s"xi {\npipeline:\n  @nope\n    a: 1\n}\n"), Type[Int]))
    error.message shouldBe "no stage `nope` in xi.stages"
    where(error) shouldBe List("test.psi:3:3")
  }

  it should "report an entry that leads to no builder, at the tag and at the entry" in {
    val result = build(
      xi(
        stages(
          "absent" -> s"$F.Absent",
          "bare" -> s"$F.Bare",
          "plain" -> s"$F.NotBuilder",
          "impostor" -> s"$F.Impostor"
        ) + "pipeline: [ @absent null, @bare null, @plain null, @impostor null ]"),
      Type[Int]
    )
    val all = errors(result)
    all.map(_.message) shouldBe List(
      s"`absent`: $F.Absent is not on the class path",
      s"`bare`: $F.Bare is a class without a companion object",
      s"`plain`: $F.NotBuilder is not a StageBuilder",
      s"`impostor`: $F.Impostor is not an object: java.lang.NoSuchFieldException: MODULE$$"
    )
    where(all.head) shouldBe List("test.psi:8:13", "test.psi:3:9")
  }

  it should "report a builder whose initializer fails" in {
    val error = single(build(xi(stages("x" -> s"$F.Exploding") + "pipeline: @x null"), Type[Int]))
    error.message should startWith(s"`x`: $F.Exploding cannot be loaded: java.lang.IllegalArgumentException")
  }

  it should "report every tag of a chain, and each use of a bad one, at once" in {
    val result =
      build(xi(stages("bare" -> s"$F.Bare") + "pipeline: [ @nope null, @bare null, 5, @bare null ]"), Type[Int])
    messages(result) shouldBe List(
      "no stage `nope` in xi.stages",
      s"`bare`: $F.Bare is a class without a companion object",
      "xi.pipeline[2]: a stage is written with a tag",
      s"`bare`: $F.Bare is a class without a companion object"
    )
  }

  it should "stop at the first stage that fails to build, since the next one's input is unknown" in {
    messages(build(xi(s"${Standard}pipeline: [ @show null, @inc null, @inc null ]"), Type[Int])) shouldBe
      List("xi.pipeline[1]: expects scala.Int, not java.lang.String")
  }

  it should "report a missing pipeline a stage takes by its path" in {
    messages(build(xi(s"${Standard}pipeline: [ @twice { } ]"), Type[Int])) shouldBe
      List("xi.pipeline[0].stage is missing")
  }

  it should "let a stage raise what the pipeline allows, and only that" in {
    Xi(xi(s"${Standard}pipeline: @raises null"), Type[Int], Type[CharSequence]).isValid shouldBe true
    val error = single(Xi(xi(s"${Standard}pipeline: @raises null"), Type[Int], Type[Nothing]))
    error shouldBe a[XiError.ErrorTypeMismatch]
    error.message shouldBe "xi.pipeline: the stage raises java.lang.String, which is not a Nothing"
    where(error) shouldBe List("test.psi:8:19")
  }

  it should "find builders through the classloader it is given" in {
    val empty = new ClassLoader(null) {}
    messages(Xi(xi(s"${Standard}pipeline: @inc null"), Type[Int], Type[Any], empty)) shouldBe
      List(s"`inc`: $F.Inc is not on the class path")
  }

  "XiError.Invalid" should "say what a builder complained about, at the node" in {
    val root = parse("a: 1")
    val node = root("a").asInstanceOf[Node.Some]
    val error = XiError.Invalid(node, "no")
    error.message shouldBe "a: no"
    where(error) shouldBe List("test.psi:1:4")
  }

  "Builders.contextClassLoader" should "fall back to the one that loaded xi when the thread has none" in {
    val thread = Thread.currentThread
    val saved = thread.getContextClassLoader
    thread.setContextClassLoader(null)
    try Builders.contextClassLoader shouldBe Builders.getClass.getClassLoader
    finally thread.setContextClassLoader(saved)
    Builders.contextClassLoader shouldBe saved
  }

  "Builders.isFqn" should "take dotted Java identifiers, and nothing else" in {
    Builders.isFqn("Top") shouldBe true
    Builders.isFqn("h8io.xi.spark.Filter") shouldBe true
    Builders.isFqn("пакет.Этап") shouldBe true
    Builders.isFqn("") shouldBe false
    Builders.isFqn("a.") shouldBe false
    Builders.isFqn("1a.B") shouldBe false
    Builders.isFqn("a b") shouldBe false
  }
}
