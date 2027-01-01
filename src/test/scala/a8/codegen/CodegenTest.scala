package a8.codegen

import cats.effect.ExitCode
import cats.effect.unsafe.implicits.global
import org.scalatest.funsuite.AnyFunSuite

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}

/**
  * Runs the generator on a directory, as the command does.
  */
class CodegenTest extends AnyFunSuite {

  val scala3Config = """{"template":"template1","defaults":[{"anno":{"scala3":true,"jsonFormat":false,"typeHandler":true}}]}"""
  val scala2Config = """{"template":"template1","defaults":[]}"""

  case class Fixture(dir: Path) {
    def write(name: String, content: String): Unit = Files.write(dir.resolve(name), content.getBytes(UTF_8))
    def read(name: String): String = new String(Files.readAllBytes(dir.resolve(name)), UTF_8)
    def exists(name: String): Boolean = Files.exists(dir.resolve(name))
    def generate(): ExitCode = Codegen.run(List(dir.toString)).unsafeRunSync()
    def check(): ExitCode = Codegen.run(List("--check", dir.toString)).unsafeRunSync()
    def lines(name: String): List[String] = read(name).linesIterator.map(_.trim).filter(_.startsWith(".")).toList
  }

  def fixture(config: String)(files: (String, String)*): Fixture = {
    val f = Fixture(Files.createTempDirectory("codegen-test"))
    f.write("codegen.json", config)
    files.foreach { case (name, content) => f.write(name, content) }
    f
  }

  def source(caseClass: String): String =
    s"package foo\n\n@CompanionGen\n${caseClass}\n"

  test("annotations are passed on as they are, and the generator knows none of them") {
    val f = fixture(scala3Config.replace("\"defaults\"", "\"ignoredAnnotations\":[\"Inject\"],\"defaults\""))(
      "A.scala" -> source("""@Foo("x,y", other = 3) case class A(@PrimaryKey(seq=0, auto = true) @bar.Baz id: Long, @Inject @Any("n") b: String = "d", c: C)""")
    )
    assert(f.generate() == ExitCode.Success)
    val text = f.read("MxA.scala")
    assert(text.contains("""lenses.id, None, 0, annotations = Vector(new PrimaryKey(seq = 0, auto = true), new bar.Baz()))"""))
    assert(text.contains("""Some(()=> "d"), 1, annotations = Vector(new Any("n")))"""))
    assert(text.contains("""lenses.c, None, 2)"""))
    assert(text.contains("""Generator(constructors, parameters, annotations = Vector(new Foo("x,y", other = 3)))"""))
    assert(f.lines("MxA.scala") == List(".addField(_.id)", ".addField(_.b)", ".addField(_.c)", ".build"))
  }

  test("a transient field needs no json, and names that are keywords are in backticks") {
    val f = fixture(scala3Config)("A.scala" -> source("""case class A(a: Int, @transient b: String, `type`: Int, `given`: Int)"""))
    assert(f.generate() == ExitCode.Success)
    assert(f.lines("MxA.scala") == List(".addField(_.a)", ".transientField(_.b)", ".addField(_.`type`)", ".addField(_.`given`)", ".build"))
  }

  test("a part of the package that is a keyword is in backticks") {
    val f = fixture(scala3Config)("A.scala" -> source("case class A(a: Int)").replace("package foo", "package foo.`export`.bar"))
    assert(f.generate() == ExitCode.Success)
    assert(f.read("MxA.scala").startsWith("package foo.`export`.bar\n"))
  }

  test("scala 2 has no annotations in the generated code") {
    val f = fixture(scala2Config)("A.scala" -> source("""@Foo("x") case class A(@PrimaryKey id: Long)"""))
    assert(f.generate() == ExitCode.Success)
    assert(!f.read("MxA.scala").contains("annotations"))
  }

  test("scala 3 has no shapeless and no unlift, scala 2 has both") {
    val a = source("@CompanionGen(jsonFormat = true) case class A(a: Int, b: Int)").replace("@CompanionGen\n", "")
    val three = fixture(scala3Config)("A.scala" -> a)
    val two = fixture(scala2Config)("A.scala" -> a)
    assert(three.generate() == ExitCode.Success)
    assert(two.generate() == ExitCode.Success)
    assert(three.read("MxA.scala").contains("(v: A) => Tuple.fromProductTyped(v)"))
    assert(!three.read("MxA.scala").contains("shapeless") && !three.read("MxA.scala").contains("unlift"))
    assert(two.read("MxA.scala").contains("unlift(A.unapply)") && two.read("MxA.scala").contains("shapeless.HNil"))
  }

  test("--check writes nothing and fails on a stale, a missing and an obsolete file") {
    val f = fixture(scala3Config)("A.scala" -> source("case class A(a: Int)"))
    assert(f.check() == ExitCode.Error)
    assert(!f.exists("MxA.scala"))
    assert(f.generate() == ExitCode.Success)
    assert(f.check() == ExitCode.Success)
    f.write("A.scala", source("case class A(a: Int = 5)"))
    val before = f.read("MxA.scala")
    assert(f.check() == ExitCode.Error)
    assert(f.read("MxA.scala") == before)
    assert(f.generate() == ExitCode.Success)
    assert(f.check() == ExitCode.Success)
    f.write("MxGone.scala", "package foo\n")
    assert(f.check() == ExitCode.Error)
    assert(f.exists("MxGone.scala"))
  }

  test("the imports that were written by hand are kept") {
    val f = fixture(scala3Config)("A.scala" -> source("case class A(a: Int)"))
    f.generate()
    f.write("MxA.scala", f.read("MxA.scala").replace("import _root_.scala", "import foo.bar._"))
    f.generate()
    assert(f.read("MxA.scala").contains("import foo.bar._"))
  }

  List(
    "several parameter lists" -> "case class A(a: Int)(b: Int)",
    "type parameters" -> "case class A[T](a: T)",
    "does not parse" -> "case class A(a: Int",
  ).foreach { case (name, broken) =>
    test(s"a source that cannot be generated is an error, and keeps the file it had: ${name}") {
      val f = fixture(scala3Config)("A.scala" -> source("case class A(a: Int)"), "B.scala" -> source("case class B(b: Int)"))
      assert(f.generate() == ExitCode.Success)
      val before = f.read("MxA.scala")
      f.write("A.scala", source(broken))
      assert(f.generate() == ExitCode.Error)
      assert(f.read("MxA.scala") == before)
      assert(f.exists("MxB.scala"))
      assert(f.check() == ExitCode.Error)
    }
  }

  val sbeanConfig = """{"template":"template1","ignoredAnnotations":["Inject"],"defaults":[{"anno":{"scala3":true,"typeHandler":true}}]}"""

  def sbean(caseClass: String): String =
    s"package foo\n\n@CompanionGen(sbean = true)\n${caseClass}\n"

  test("an sbean reads what has @Parm and injects the rest, over several parameter lists") {
    val f = fixture(sbeanConfig)(
      "A.scala" -> sbean("""@ServletBean(ignoreExtraParms = true) case class A @Inject() (user: User, @Parm("js") json: JValue = JNull)(@Parm n: Int, c: C = C())(implicit val conn: Conn, e: E) { def service(): String = "" }""")
    )
    assert(f.generate() == ExitCode.Success)
    val text = f.read("MxA.scala")
    assert(text.contains("m3.servlet.beans.SBeanBuilder[A](annotations = Vector(new ServletBean(ignoreExtraParms = true)))"))
    assert(f.lines("MxA.scala") == List(
      """.inject[User]("user")""",
      """.parm[JValue]("json", default = Some(() => JNull), annotations = Vector(new Parm("js")))""",
      """.parm[Int]("n", annotations = Vector(new Parm()))""",
      """.inject[C]("c")""",
      """.inject[Conn]("conn")""",
      """.inject[E]("e")""",
      """.construct((user, json, n, c, conn, e) => A(user, json)(n, c)(using conn, e))""",
      """.service(_.service())""",
      ".build",
    ))
    assert(List("lenses", "typeHandler", "JsPath", "CaseClassParm").forall(!text.contains(_)))
    assert(f.check() == ExitCode.Success)
  }

  test("an sbean with one parameter, and with none") {
    val f = fixture(sbeanConfig)("A.scala" -> (sbean("case class A(@Parm a: Int) { def service = 1 }") + "\n@CompanionGen(sbean = true) case class B() { def service = 1 }\n"))
    assert(f.generate() == ExitCode.Success)
    assert(f.lines("MxA.scala") == List(
      """.parm[Int]("a", annotations = Vector(new Parm()))""", ".construct(parms => A(parms._1))", ".service(_.service)", ".build",
      ".construct(_ => B())", ".service(_.service)", ".build",
    ))
  }

  test("an sbean answers an http method with the method of that name, before the one with do") {
    val f = fixture(sbeanConfig)("A.scala" -> sbean("""case class A() { def get = 1; def doPost() = 1; def PUT = 1; def doPut = 1; private def delete = 1; def head(a: Int) = 1 }"""))
    assert(f.generate() == ExitCode.Success)
    assert(f.lines("MxA.scala") == List(".construct(_ => A())", """.method("GET", _.get)""", """.method("POST", _.doPost())""", """.method("PUT", _.PUT)""", ".build"))
  }

  test("an sbean without a method to call is an error") {
    assert(fixture(sbeanConfig)("A.scala" -> sbean("case class A(a: Int) { def other = 1 }")).generate() == ExitCode.Error)
  }

  test("a generic sbean is an error") {
    assert(fixture(sbeanConfig)("A.scala" -> sbean("case class A[T](a: T) { def service = 1 }")).generate() == ExitCode.Error)
  }

  test("typeHandler without scala3 is an error") {
    val f = fixture("""{"template":"template1","defaults":[{"anno":{"typeHandler":true}}]}""")("A.scala" -> source("case class A(a: Int)"))
    assert(f.generate() == ExitCode.Error)
  }

}
