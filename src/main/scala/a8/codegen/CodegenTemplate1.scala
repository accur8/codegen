package a8.codegen


import a8.codegen.CaseClassAst.CaseClass
import a8.codegen.CodegenTemplate.TemplateFactory
import a8.codegen.CommonOpsCopy._
import a8.codegen.MoreOps._
import a8.codegen.scala3.{M3BuilderTemplate, SBeanTemplate}

import scala.language.postfixOps

object CodegenTemplate1 extends TemplateFactory {
}

case class CodegenTemplate1(file: java.io.File, project: Project)
  extends CodegenTemplate
{

  override val companionGenDefault: CompanionGen = CompanionGen.empty.copy(jsonFormat = true)

//  val sourceCode = scala.io.Source.fromFile("model/shared/src/main/scala/a8/manna/model/Tester2.scala").mkString
  lazy val sourceCode = {
    val s = scala.io.Source.fromFile(file)
    val sc = s.getLines().mkString("\n")
    s.close()
    sc
  }
  //====

  lazy val sf = sourceFile

  lazy val ignoredAnnotations: Set[String] =
    project.config.ignoredAnnotations.getOrElse(Nil).toSet + "CompanionGen"

  /** scala 2 files get all of these, as they always have */
  lazy val usesPlayJson: Boolean =
    sf.caseClasses.isEmpty || sf.caseClasses.exists(cc => !cc.companionGen.scala3 || (!isSBean(cc) && (cc.companionGen.jsonFormat || cc.companionGen.rpcHandler)))

  /** it has its SBean and nothing else: its parameters are requests and connections, and lenses or json of those make no sense */
  def isSBean(cc: CaseClass): Boolean = cc.companionGen.sbean

  lazy val usesGenerator: Boolean =
    sf.caseClasses.exists(builderTemplates(_).nonEmpty)

  lazy val imports: String = {
    val playJson =
      List(
        "import play.api.libs.json.{JsPath, Reads, OWrites}",
        "import play.api.libs.json._",
        "import play.api.libs.json.Reads._",
        "import play.api.libs.functional.syntax._",
        "import a8.common.CommonOps._",
        "import a8.common.JsonAssist",
      )
    (
      (if ( hasOnlySBeans ) Nil else List("import a8.common.Lenser.{Lens, LensImpl}"))
        ++ (if ( usesPlayJson ) playJson else Nil)
        ++ (if ( hasOnlySBeans ) Nil else List("import a8.common.CaseClassParm"))
        ++ (if ( usesGenerator ) List("import a8.common.Meta.{Constructors, Generator}") else Nil)
    ).mkString("\n")
  }

  lazy val hasOnlySBeans: Boolean =
    sf.caseClasses.nonEmpty && sf.caseClasses.forall(isSBean)

  def checkSBean(cc: CaseClass): Unit = {
    if ( !cc.companionGen.scala3 )
      sys.error(s"${cc.name} in ${file}: sbean needs scala3 = true")
    if ( cc.typeParms.nonEmpty )
      sys.error(s"${cc.name} in ${file} has type parameters, an sbean cannot be generated for a generic class")
  }

  def builderTemplates(cc: CaseClass): List[BuilderTemplate] = {
    val templates = if ( isSBean(cc) ) Nil else M3BuilderTemplate.templates.filter(_.generateFor(cc.companionGen))
    if ( templates.nonEmpty && !cc.companionGen.scala3 )
      sys.error(s"${cc.name} in ${file}: ${templates.map(_.valName).mkString(", ")} needs scala3 = true")
    if ( templates.nonEmpty && cc.parmLists.size > 1 )
      sys.error(s"${cc.name} in ${file} has several parameter lists: scala makes only the first one readable, so ${templates.map(_.valName).mkString(", ")} cannot be generated")
    if ( templates.nonEmpty && cc.typeParms.nonEmpty )
      sys.error(s"${cc.name} in ${file} has type parameters, ${templates.map(_.valName).mkString(", ")} cannot be generated for a generic class")
    templates
  }

  lazy val header = s"""package ${sourceFile.pakkage}

${imports}

/**

  THIS FILE IS ENTIRELY GENERATED CODE -- DO NOT EDIT
  It will be overwritten the next time code generation runs.

  To regenerate, run `a8-codegen` from the project root.

  The only manually maintained code is the code between the //==== (normally where you add your imports)

*/

//====
${manualImports.mkString("\n")}
//====

"""

  case class CaseClassGen(cc: CaseClass) extends ResolvedCaseClass {

    override val caseClass: CaseClass = cc
    override val model: CaseClassAst.SourceFile = sf
    lazy val scala3: Boolean = cc.companionGen.scala3
    lazy val builders: List[BuilderTemplate] = builderTemplates(cc)

    lazy val props = cc.properties

    lazy val nonEmptyProps: Option[Iterable[CaseClassAst.Property]] = {
      props.isEmpty match {
        case true =>
          None
        case false =>
          Some(props)
      }
    }

    lazy val jsonFieldReads: String =
      props
        .map { prop =>
          val (verb, typeName) =
            if ( prop.typeName.isOption ) "readNullable" -> prop.typeName.args.head
            else "read" -> prop.typeName
          val readCall: String =
            prop
              .defaultExpr
              .map(defaultVal => s"x${verb}WithDefault[${typeName}](${defaultVal})")
              .getOrElse(s"${verb}[${typeName}]")
          s"""(JsPath \\ ${prop.nameAsStringLit}).${readCall}"""
        }
        .toList
        .mkString(" and\n")

    lazy val jsonFieldWrites: String =
      props
        .map { prop =>
          val (verb, typeName) =
            if ( prop.typeName.isOption && !cc.companionGen.writeNones ) "writeNullable" -> prop.typeName.args.head
            else "write" -> prop.typeName
          s"""(JsPath \\ ${prop.nameAsStringLit}).${verb}[${typeName}]"""
        }
        .toList
        .mkString(" and\n")

    /** unapply of a case class gives the value itself in scala 3, and not an option of a tuple */
    lazy val toTuple: String =
      if ( scala3 ) s"(v: ${cc.name}) => Tuple.fromProductTyped(v)"
      else s"unlift(${cc.name}.unapply)"

    /** shapeless has no scala 3 version */
    lazy val hlists: String =
      if ( scala3 ) ""
      else s"""
lazy val allLensesHList = ${nonEmptyProps.map(_.map(p => s"lenses.${p.nameAsVal}").mkString("", " :: ", " :: ")).getOrElse("") + "shapeless.HNil"}

lazy val allParametersHList = ${nonEmptyProps.map(_.map(p => s"parameters.${p.nameAsVal}").mkString("", " :: ", " :: ")).getOrElse("") + "shapeless.HNil"}
"""

    lazy val buildersBody: String =
      if ( builders.isEmpty ) ""
      else s"""
${builders.flatMap(_.build(this)).mkString("\n\n")}

lazy val generator: Generator[${cc.name},parameters.type] = {
  val constructors = Constructors[${cc.name}](${props.size}, unsafe.iterRawConstruct)
  Generator(constructors, parameters${annotations(cc.annotations)})
}
"""

    /** none for scala 2, whose annotations are java ones */
    def annotations(annotations: Iterable[CaseClassAst.Annotation]): String = {
      val passed = annotations.filterNot(a => ignoredAnnotations(a.name.split('.').last))
      if ( !scala3 || passed.isEmpty ) ""
      else passed.map(_.newExpr).mkString(", annotations = Vector(", ", ", ")")
    }

    lazy val jsonReadsWritesBody: String =
      props.size match {
        case 0 =>
          s"""
implicit lazy val jsonReads: Reads[${cc.name}] = JsonAssist.utils.lazyReads(json.emptyObjectReader(${cc.name}()))
implicit lazy val jsonWrites: OWrites[${cc.name}] = JsonAssist.utils.lazyOWrites(json.emptyObjectWriter[${cc.name}])
        """

        case 1 =>
          s"""
implicit lazy val jsonReads: Reads[${cc.name}] =
  JsonAssist.utils.lazyReads(
    ${jsonFieldReads}.map(${cc.name}.apply)
  )

implicit lazy val jsonWrites: OWrites[${cc.name}] =
  JsonAssist.utils.lazyOWrites(
    ${jsonFieldWrites}.contramap { v => v.${props.head.nameAsVal} }
  )
        """

        case _ =>
          s"""
implicit lazy val jsonReads: Reads[${cc.name}] =
  JsonAssist.utils.lazyReads((
${jsonFieldReads.indent("    ")}
  )(${cc.name}.apply _))

implicit lazy val jsonWrites: OWrites[${cc.name}] =
  JsonAssist.utils.lazyOWrites((
${jsonFieldWrites.indent("    ")}
  )(${toTuple}))
        """
      }

    lazy val lensesBody: String =
      props
        .map { prop =>
          s"lazy val ${prop.nameAsVal}: Lens[${cc.name},${prop.typeName}] = LensImpl[${cc.name},${prop.typeName}](${prop.nameAsStringLit}, _.${prop.nameAsVal}, (d,v) => d.copy(${prop.nameAsVal} = v))"
        }
        .mkString("\n")

    lazy val parametersBody: String =
      props
        .zipWithIndex
        .map { case (prop, ordinal) =>
          s"lazy val ${prop.nameAsVal}: CaseClassParm[${cc.name},${prop.typeName}] = CaseClassParm[${cc.name},${prop.typeName}](${prop.nameAsStringLit}, lenses.${prop.nameAsVal}, ${prop.defaultExpr.map("()=> " + _)}, ${ordinal}${annotations(prop.annotations)})"
        }
        .mkString("\n")

    lazy val unsafeBody: String =
      s"""
object unsafe {

  def rawConstruct(values: IndexedSeq[Any]): ${cc.name} = {
    ${cc.name}(
${
        props
          .zipWithIndex
          .map { case (prop,i) =>
            s"${prop.nameAsVal} = values(${i}).asInstanceOf[${prop.typeName}],"
          }
          .mkString("\n")
          .indent("      ")
}
    )
  }
  def iterRawConstruct(values: Iterator[Any]): ${cc.name} = {
    val value =
      ${cc.name}(
${
        props
          .map { prop =>
            s"${prop.nameAsVal} = values.next().asInstanceOf[${prop.typeName}],"
          }
          .mkString("\n")
          .indent("        ")
}
      )
    if ( values.hasNext )
       sys.error("")
    value
  }
  def typedConstruct(${props.map(p => s"${p.nameAsVal}: ${p.typeName}").mkString(", ")}): ${cc.name} =
    ${cc.name}(${props.map(_.nameAsVal).mkString(", ")})

}
"""
    lazy val rpcHandler =
      s"""
  implicit val rpcHandler: a8.remoteapi.RpcHandler[${cc.name}] = {
    import a8.remoteapi.RpcHandler.RpcParm
    a8.remoteapi.RpcHandler(
      Vector(
${cc.properties.map(p => s"          RpcParm(parameters.${p.nameAsVal}),").mkString("        \n")}
      ),
      unsafe.rawConstruct,
    )
  }

"""

    lazy val bareBody = s"""
${
    if ( cc.companionGen.jsonFormat )
s"""
${jsonReadsWritesBody.trim}

lazy val jsonFormat = JsonAssist.utils.lazyFormat(Format(jsonReads, jsonWrites))
"""
    else
      ""
}
${
      if (cc.companionGen.rpcHandler)
        rpcHandler.trim
      else
        ""
}${buildersBody}
object lenses {
${lensesBody.indent("  ")}
}

object parameters {
${parametersBody.indent("  ")}
}
${unsafeBody}

lazy val allLenses = List(${props.map(p => s"lenses.${p.nameAsVal}").mkString(",")})
${hlists}
lazy val typeName = "${cc.name}"

"""

      lazy val sbeanBody: String = {
        checkSBean(cc)
        SBeanTemplate.body(cc, annotations)
      }

      lazy val body = s"""
trait Mx${cc.name} {

${(if ( isSBean(cc) ) sbeanBody else bareBody.trim).indent("  ")}

}
"""

  }

  lazy val generatedCaseClassCode = sf.caseClasses.map(CaseClassGen).map(_.body).mkString("\n\n\n")

}
