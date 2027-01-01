package a8.codegen.scala3


import a8.codegen.BuilderTemplate
import a8.codegen.CaseClassAst.{Annotation, CaseClass, Property, TypeName}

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

  lazy val jdbcMapperTemplate =
    new BuilderTemplate(
      "jdbcMapper",
      TypeName("m3.jdbc.managed_mapper.MapperModel"),
      TypeName("m3.jdbc.managed_mapper.MapperBuilder"),
      generateFor = _.jdbcMapper,
    ) {

      override def classCalls(caseClass: CaseClass): Iterable[String] =
        find(caseClass.annotations, "SqlName").flatMap(parm(_, "value")).map(name => s".tableName(${name})")

      override def fieldCalls(prop: Property): Iterable[String] = {
        val field = s"_.${prop.nameAsVal}"
        val primaryKey =
          find(prop, "PrimaryKey").map { pk =>
            val options = List("seq", "autoIncrement").flatMap(n => pk.parms.find(_.name == n).map(p => s"${n} = ${p.value}"))
            s".primaryKey(${(field :: options).mkString(", ")})"
          }
        super.fieldCalls(prop) ++
          find(prop, "SqlName").flatMap(parm(_, "value")).map(name => s".sqlName(${field}, ${name})") ++
          primaryKey ++
          find(prop, "ReadOnly").map(_ => s".readOnly(${field})")
      }

    }

  lazy val templates: List[BuilderTemplate] = List(caseClassTemplate, typeHandlerTemplate, jdbcMapperTemplate)

  private def find(annotations: Iterable[Annotation], name: String): Option[Annotation] =
    annotations.find(a => a.name == name || a.name.endsWith("." + name))

  private def find(prop: Property, name: String): Option[Annotation] =
    find(prop.annotations, name)

  /** the one parameter of an annotation that can be written without its name */
  private def parm(annotation: Annotation, name: String): Option[String] =
    annotation.parms.find(p => p.name == name || p.name == "").map(_.value)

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
