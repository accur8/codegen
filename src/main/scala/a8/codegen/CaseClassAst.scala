package a8.codegen

import a8.codegen.BuilderTemplate.QubesAnno

object CaseClassAst {

  /** keywords that scala 2 does not have, in backticks they are names in both */
  val scala3Keywords: Set[String] = Set("enum", "export", "given", "then")

  /** in backticks when it is a keyword or no identifier */
  def quoteName(rawName: String): String =
    if ( rawName.startsWith("`") ) rawName
    else if ( scala3Keywords(rawName) ) "`" + rawName + "`"
    else scala.meta.Term.Name(rawName).syntax

  case class PackageName(value: String) {
    override def toString: String = value
  }
  case class CaseClassName(value: String) {
    override def toString: String = value
  }

  case class SourceFile(
    pakkage: PackageName,
    caseClasses: Iterable[CaseClass],
  ) {
    lazy val caseClassesByName =
      caseClasses
        .map(cc => cc.name.value -> cc)
        .toMap
  }

  case class CaseClass(
    file: java.io.File,
    name: CaseClassName,
    properties: Iterable[Property],
    companionGen: CompanionGen,
    annotations: Iterable[Annotation],
    parmLists: List[ParmList] = Nil,
    typeParms: Iterable[String] = Iterable.empty,
    methods: Iterable[Method] = Iterable.empty,
  ) {

    /** the parameters of each list, properties has those of all lists */
    lazy val propertiesByList: List[(ParmList, List[Property])] =
      parmLists
        .foldLeft((properties.toList, List.empty[(ParmList, List[Property])])) { case ((remaining, result), parmList) =>
          val (ofList, rest) = remaining.splitAt(parmList.size)
          (rest, result :+ (parmList -> ofList))
        }
        ._2

    lazy val qualifiedName = file.getCanonicalPath

    lazy val primaryKey: Option[Property] =
      properties
        .find(_.annotations.exists(_.name == "PK"))

    lazy val sqlTableAnno: Option[CaseClassAst.Annotation] =
      annotations
        .find(_.name == "SqlTable")

    lazy val sqlTableAnnoValue: Option[String] =
      sqlTableAnno
        .flatMap(_.parms.headOption.map(_.value))

    lazy val primaryKeys: List[Property] =
      properties
        .filter(_.annotations.exists(_.name == "PK"))
        .toList

    lazy val hasSqlTable = primaryKeys.nonEmpty || sqlTableAnno.nonEmpty

    lazy val qubesAnno: QubesAnno =
      annotations
        .find(_.name == "QubesAnno")
        .map { anno =>
          QubesAnno(
            cube = anno.parms.find(_.name == "cube").map(_.value).getOrElse('"'.toString + name + '"'.toString),
            appSpace = anno.parms.find(_.name == "appSpace").map(_.value).getOrElse(sys.error("""must supply @QubesAnno(appSpace = "foo") i.e. appSpace annotation field is required""")),
          )
        }
        .getOrElse(sys.error(s"""for qubesMapper minimally the @QubesAnno(appSpace = "foo") is required for every class marked with @CompanionGen() on ${qualifiedName}"""))

    lazy val primaryKeyTypeName = {
      primaryKeys match {
        case Nil =>
          None
        case List(e) =>
          Some(e.typeName.toString)
        case list =>
          Some(list.map(_.typeName.toString).mkString("(", ",", ")"))
      }
    }


  }

  /** isImplicit for a list that is implicit or using */
  case class ParmList(size: Int, isImplicit: Boolean)

  /** a def without parameters. isNullary when it has no parameter list at all, which scala 3 does not let you call with one */
  case class Method(name: String, isNullary: Boolean)

  case class Annotation(
    name: String,
    parms: Iterable[AnnotationParm] = Iterable.empty
  ) {
    def append(parm: AnnotationParm): Annotation =
      copy(parms = parms ++ Some(parm))

    /**
      * The annotation as a value, which the generated code hands to the builders as it is written in the
      * source. The generator does not know what it means.
      */
    def newExpr: String =
      s"new ${name}(${parms.map(p => if ( p.name.isEmpty ) p.value else s"${p.name} = ${p.value}").mkString(", ")})"
  }

  case class AnnotationParm(
    name: String,
    value: String,
  )

  case class Property(
    rawName: String,
    typeName: TypeName,
    defaultExpr: Option[String],
    annotations: Iterable[Annotation],
  ) {
    val nameAsVal: String = quoteName(rawName)
    val nameAsStringLit: String = {
      val s =
        if ( rawName.startsWith("`") )
          rawName.substring(1, rawName.length-1)
        else
          rawName
      '"'.toString + s + '"'.toString
    }

    override def toString =
      nameAsVal + ": " + typeName + defaultExpr.map(" = " + _).getOrElse("")
  }

  object TypeName {

    def apply(rawTypeName: String): TypeName =
      parse(rawTypeName)

    def parse(rawTypeName: String): TypeName = {
      TypeNameParser.parser.parseAll(rawTypeName) match {
        case Left(error) =>
          sys.error(s"error parsing type name ${rawTypeName} -- ${error}")
        case Right(tn) =>
          tn
      }
    }

    case class TupleTypeName(args: Iterable[TypeName]) extends TypeName {
      override def isOption: Boolean = false
      override def fullName: String =
        args.mkString("(", ",", ")")
    }

    case class RegularTypeName(name: String, args: Iterable[TypeName]) extends TypeName {
      override def isOption: Boolean = name == "Option"
      override def fullName: String = {
        args.isEmpty match {
          case true =>
            name
          case false =>
            name + args.mkString("[", ",", "]")
        }
      }
    }

  }

  sealed trait TypeName {
    def args: Iterable[TypeName]
    def fullName: String
    def isOption: Boolean
    override def toString: String = fullName
  }


}
