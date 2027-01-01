package a8.codegen.scala3


import a8.codegen.BuilderTemplate
import a8.codegen.CaseClassAst.{Property, TypeName}

/**
  * The typeclasses of model3, which CodegenTemplate1 writes for scala 3.
  *
  * Annotations are not handled here: they are in the parameters and the generator that a builder gets, and the
  * builder knows what they mean. An annotation shows up below only when it changes which type classes the type
  * of a field has to have, as that is up to the method that is called.
  */
object M3BuilderTemplate {

  lazy val caseClassTemplate =
    new BuilderTemplate(
      "caseClass",
      TypeName("m3.CaseClass"),
      TypeName("m3.CaseClassBuilder"),
      generateFor = _.caseClass,
    )

  lazy val typeHandlerTemplate =
    new BuilderTemplate(
      "typeHandler",
      TypeName("m3.json.TypeHandler"),
      TypeName("m3.json.TypeHandlerBuilder"),
      generateFor = _.typeHandler,
    ) {
      override def fieldCalls(prop: Property): Iterable[String] =
        if ( hasAnnotation(prop, "transient") ) List(s".transientField(_.${prop.nameAsVal})")   // its type needs no json
        else super.fieldCalls(prop)
    }

  lazy val jdbcMapperTemplate =
    new BuilderTemplate(
      "jdbcMapper",
      TypeName("m3.jdbc.managed_mapper.MapperModel"),
      TypeName("m3.jdbc.managed_mapper.MapperBuilder"),
      generateFor = _.jdbcMapper,
    )

  lazy val templates: List[BuilderTemplate] = List(caseClassTemplate, typeHandlerTemplate, jdbcMapperTemplate)

  def hasAnnotation(prop: Property, name: String): Boolean =
    prop.annotations.exists(a => a.name == name || a.name.endsWith("." + name))

}
