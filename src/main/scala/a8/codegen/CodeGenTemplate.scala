package a8.codegen


import java.io.File
import CommonOpsCopy._
import a8.codegen.CaseClassAst.{CaseClassName, SourceFile}
import a8.codegen.Codegen.{CodeGenFailure, CodeGenResult, CodeGenStale, CodeGenSuccess}
import a8.codegen.CompanionGen.CompanionGenResolver
import cats.effect.IO
import MoreOps._
import a8.codegen.ProjectConfig.Anno

import scala.util.control.NonFatal

object CodegenTemplate {

  def apply(name: String): TemplateFactory =
    name.toLowerCase match {
      case "template1" =>
        CodegenTemplate1
      case "template2" =>
        CodegenTemplate2
      case "template3" | "scala3" =>
        scala3.CodegenTemplate3
    }

  trait TemplateFactory {
    def apply(file: java.io.File, project: Project): CodegenTemplate
  }

}


trait CodegenTemplate {

  val project: Project
  val companionGenDefault: CompanionGen
  val generatedCaseClassCode: String
  val header: String
  val file: File
  lazy val sourceContent = file.readText


  lazy val codeGenAnno: Anno = {
    val codeGenLine =
      sourceContent
        .linesIterator
        .map(_.trim)
        .filter(l => l.startsWith("@CodeGen(") || l.startsWith("//@CodeGen("))
        .toList
        .headOption
        .getOrElse("")

    val annoValues =
      codeGenLine
        .replaceAll("//@CodeGen\\(", "")
        .replaceAll("@CodeGen\\(", "")
        .replaceAll("\\)", "")
        .splitList(",")
        .map(_.splitList("=", 2))
        .map {
          case List(k,v @("true" | "false")) =>
            k.trim -> v.toBoolean
          case _ =>
            sys.error("invalid @CodeGen annotation: " + codeGenLine)
        }
        .toMap

    Anno(annoValues)

  }

  lazy val generatedFile = new java.io.File(file.getParentFile, "Mx" + file.getName)

  val manualImports = {
    val mi =
      previousGeneratedSourceCode
        .linesIterator
        .toList
        .dropWhile(!_.startsWith("//===="))
        .drop(1)
        .takeWhile(!_.startsWith("//===="))
        .filter(_.trim.length > 0)

    if (mi.isEmpty) {
      List(
        "// noop import so IDE generated imports get put inside the comments block, this can be removed once you have at least one other import",
        "import _root_.scala",
      )
    } else {
      mi
    }

  }
  lazy val previousGeneratedSourceCode = generatedFile.readTextOpt.getOrElse("")

  lazy val sourceFile: SourceFile = ScalaMetaParser.parseSourceFile(file, Some(sourceContent), project.scala3, resolveCompanionGen)

  def resolveCompanionGen(caseClassName: CaseClassName, sourceAnno: a8.codegen.ProjectConfig.Anno): CompanionGen =
    project
      .companionGenResolver
      .resolve(caseClassName, file, sourceAnno, companionGenDefault, codeGenAnno)

  def run(): IO[CodeGenResult] = {
    IO.blocking {
      try {
        Codegen.printToFile(generatedFile)(writeSource)
        CodeGenSuccess(file, generatedFile)
      } catch {
        case NonFatal(th) =>
          CodeGenFailure(Some(file), th)
      }
    }
  }

  /** writes nothing, says whether the generated file is what run() would write */
  def check(): IO[CodeGenResult] = {
    IO.blocking {
      try {
        // readText has no newline at the end
        if ( Codegen.printToString(writeSource).linesIterator.mkString("\n") == previousGeneratedSourceCode )
          CodeGenSuccess(file, generatedFile)
        else
          CodeGenStale(file, generatedFile)
      } catch {
        case NonFatal(th) =>
          CodeGenFailure(Some(file), th)
      }
    }
  }

  lazy val objectName: String = "Mx" + file.getName.split("\\.").take(1).head

  def writeSource(out: java.io.PrintWriter): Unit = {
    out.println(header)
    out.println(s"object ${objectName} {")
    out.println(generatedCaseClassCode.indent("  "))
    out.println("}")
  }

}
