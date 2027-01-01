package a8.codegen.scala3

import a8.codegen.CaseClassAst
import a8.codegen.CaseClassAst.{CaseClass, Property}

/**
  * Writes m3.servlet.beans.SBean of model3: how a web service is made from a request, and what it answers.
  *
  * A parameter with the annotation @Parm is read from the request, every other one is injected. Those are
  * different calls, as they ask for a different type class of the type. Nothing else about @Parm is known here,
  * it is passed on with the other annotations.
  *
  * A method with the name of an http method, such as put or doPut, answers that one, and service the others.
  *
  * The constructor is called in the generated code, so that a case class can have several parameter lists,
  * and implicit ones.
  */
object SBeanTemplate {

  def body(cc: CaseClass, annotations: Iterable[CaseClassAst.Annotation] => String): String = {

    val parmCalls =
      cc.properties.map { prop =>
        val verb = if ( M3BuilderTemplate.hasAnnotation(prop, "Parm") ) "parm" else "inject"
        // what is injected comes from guice also when the class has a default for it
        val default = prop.defaultExpr.filter(_ => verb == "parm").map(e => s", default = Some(() => ${e})").getOrElse("")
        s".${verb}[${prop.typeName}](${prop.nameAsStringLit}${default}${annotations(prop.annotations)})"
      }

    val calls = parmCalls ++ List(s".construct(${construct(cc)})") ++ serviceCalls(cc) ++ List(".build")

    (
      List(
        s"implicit lazy val sbean: m3.servlet.beans.SBean[${cc.name}] =",
        s"  m3.servlet.beans.SBeanBuilder[${cc.name}]${annotations(cc.annotations).stripPrefix(", ") match { case "" => ""; case a => s"(${a})" }}",
      ) ++ calls.map("    " + _)
    ).mkString("\n")

  }

  private val httpMethods = List("GET", "HEAD", "POST", "PUT", "PATCH", "DELETE", "OPTIONS")

  private def serviceCalls(cc: CaseClass): List[String] = {
    def call(m: CaseClassAst.Method): String = s"_.${m.name}${if ( m.isNullary ) "" else "()"}"
    def named(name: String) = cc.methods.find(_.name.equalsIgnoreCase(name))
    val ofHttpMethods =
      for {
        httpMethod <- httpMethods
        method <- named(httpMethod).orElse(named("do" + httpMethod))
      } yield s""".method("${httpMethod}", ${call(method)})"""
    val service = cc.methods.find(_.name == "service").map(m => s".service(${call(m)})")
    if ( ofHttpMethods.isEmpty && service.isEmpty )
      sys.error(s"${cc.name} in ${cc.file} has no method service, nor one with the name of an http method, an sbean needs one that is written in the class itself")
    ofHttpMethods ++ service
  }

  private def construct(cc: CaseClass): String = {
    def call(valueOf: Property => String): String =
      cc.propertiesByList
        .map { case (parmList, props) => props.map(valueOf).mkString(if ( parmList.isImplicit ) "(using " else "(", ", ", ")") }
        .mkString(cc.name.value, "", if ( cc.propertiesByList.isEmpty ) "()" else "")
    cc.properties.toList match {
      case Nil => s"_ => ${call(_.nameAsVal)}"
      case List(_) => s"parms => ${call(_ => "parms._1")}"   // a function of one value does not take a tuple of one
      case props => s"${props.map(_.nameAsVal).mkString("(", ", ", ")")} => ${call(_.nameAsVal)}"
    }
  }

}
