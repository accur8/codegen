package a8.codegen.scala3


import a8.codegen.BuilderTemplate
import a8.codegen.CaseClassAst.{Annotation, Property, TypeName}

/**
  * The typeclasses of model3, which CodegenTemplate1 writes for scala 3.
  */
object M3BuilderTemplate {

  lazy val caseClassTemplate =
    new BuilderTemplate(
      "caseClass",
      TypeName("m3.CaseClass"),
      TypeName("m3.CaseClassBuilder"),
      generateFor = _.caseClass,
    ) {
      override def fieldCalls(prop: Property): Iterable[String] =
        super.fieldCalls(prop) ++ transientCall(prop)
    }

  lazy val typeHandlerTemplate =
    new BuilderTemplate(
      "typeHandler",
      TypeName("m3.json.TypeHandler"),
      TypeName("m3.json.TypeHandlerBuilder"),
      generateFor = _.typeHandler,
    ) {
      override def fieldCalls(prop: Property): Iterable[String] =
        transientCall(prop) match {
          case Some(transientCall) =>
            List(transientCall)   // not in the json, so its type needs no TypeHandler
          case None =>
            super.fieldCalls(prop) ++ jsonName(prop).map(name => s".jsonName(_.${prop.nameAsVal}, ${name})")
        }
    }

  lazy val templates: List[BuilderTemplate] = List(caseClassTemplate, typeHandlerTemplate)

  private def find(prop: Property, name: String): Option[Annotation] =
    prop.annotations.find(a => a.name == name || a.name.endsWith("." + name))

  private def transientCall(prop: Property): Option[String] =
    find(prop, "transient").map(_ => s".transientField(_.${prop.nameAsVal})")

  /** the expression for the name in @Json("x"), @Json(value = "x") or @Json(name = "x"), name wins */
  private def jsonName(prop: Property): Option[String] =
    find(prop, "Json").flatMap { json =>
      val parms = json.parms.filterNot(p => p.value.stripPrefix("\"").stripSuffix("\"").trim.isEmpty)
      parms.find(_.name == "name")
        .orElse(parms.find(p => p.name == "value" || p.name == ""))
        .map(_.value)
    }

}
