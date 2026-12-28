package org.simplemodeling.SimpleModeler.generator.scala.model

import scalaz._, Scalaz._
import org.goldenport.RAISE
import org.goldenport.context.Showable
import org.goldenport.context.Consequence
import org.goldenport.datatype
import org.goldenport.collection.VectorMap
import org.goldenport.tree.Tree
import org.goldenport.values.PathName
import org.goldenport.record.v2._
import org.goldenport.util.StringUtils
import org.simplemodeling.model._
import org.simplemodeling.SimpleModeler.transformer.maker.PConstraint
import org.simplemodeling.SimpleModeler.transformer.scala.ScalaModelTransformer.Purpose
import org.simplemodeling.SimpleModeler.generator.scala.Generator.GenM
import org.simplemodeling.SimpleModeler.generator.scala.Scala3ClassGeneratorBase.ClassKind

/*
 * @since   May. 13, 2025
 *  version May. 17, 2025
 *  version Sep. 30, 2025
 *  version Oct.  7, 2025
 *  version Nov. 18, 2025
 *  version Feb. 28, 2026
 *  version Mar. 31, 2026
 *  version Apr. 30, 2026
 *  version May.  8, 2026
 *  version Jul. 25, 2026
 *  version Aug. 30, 2026
 *  version Sep.  2, 2026
 *  version Oct. 31, 2026
 * @version Dec. 28, 2026
 * @author  ASAMI, Tomoharu
 */
case class ScalaModel(
  packages: Tree[SPackage]
) {
  import ScalaModel._
}

object ScalaModel {
  final val MAX_GENERATED_NAME_LENGTH = 256
  final val MAX_GENERATED_FQN_LENGTH = 1024

  /** Selects the attribute-description projection independently of authored Web help. */
  sealed trait DocumentationMode
  object DocumentationMode {
    case object LegacyWebHelp extends DocumentationMode
    case object SemanticScaladoc extends DocumentationMode
  }

  abstract class Context() {
    def documentationMode: DocumentationMode = DocumentationMode.LegacyWebHelp
    def componentNamespace: Option[String] = None
    def componentLocalId: Option[String] = None
    def componentDisplayName: Option[String] = None
    def declaredTypeRegistry: DeclaredTypeRegistry = DeclaredTypeRegistry.empty
    def resolveObject(ref: MObjectRef, scope: MObject): Option[MObject] =
      declaredTypeRegistry.resolveObject(ref, scope)
    def resolveDeclaredType(ref: MObjectRef, scopePackage: String): Option[MObject] =
      declaredTypeRegistry.resolveDeclaredType(ref, scopePackage)
    def resolveDeclaredType(name: String, scopePackage: String): Option[MObject] =
      declaredTypeRegistry.resolveDeclaredType(name, scopePackage)
    def optionType(p: TypeName): TypeName = TypeName.Container.option(p)
    def stringType: TypeName = TypeName.Primitive.string
    def optionParameter(p: Parameter): Parameter = p.typeName match {
      case m: TypeName.Container => p
      case _ => Parameter(p.name, optionType(p.typeName))
    }
    def stringParameter(p: Parameter): Parameter = p.typeName match {
      case m: TypeName.Container => Parameter(p.name, m.withContainee(TypeName.Primitive.string))
      case _ => Parameter(p.name, TypeName.Primitive.string)
    }
    def shortParameter(p: Parameter): Parameter = p.typeName match {
      case m: TypeName.Container => Parameter(p.name, m.withContainee(TypeName.Primitive.short))
      case _ => Parameter(p.name, TypeName.Primitive.short)
    }
    def intParameter(p: Parameter): Parameter = p.typeName match {
      case m: TypeName.Container => Parameter(p.name, m.withContainee(TypeName.Primitive.int))
      case _ => Parameter(p.name, TypeName.Primitive.int)
    }
    def longParameter(p: Parameter): Parameter = p.typeName match {
      case m: TypeName.Container => Parameter(p.name, m.withContainee(TypeName.Primitive.long))
      case _ => Parameter(p.name, TypeName.Primitive.long)
    }
    def floatParameter(p: Parameter): Parameter = p.typeName match {
      case m: TypeName.Container => Parameter(p.name, m.withContainee(TypeName.Primitive.float))
      case _ => Parameter(p.name, TypeName.Primitive.float)
    }
    def doubleParameter(p: Parameter): Parameter = p.typeName match {
      case m: TypeName.Container => Parameter(p.name, m.withContainee(TypeName.Primitive.double))
      case _ => Parameter(p.name, TypeName.Primitive.double)
    }
    def bigintParameter(p: Parameter): Parameter = p.typeName match {
      case m: TypeName.Container => Parameter(p.name, m.withContainee(TypeName.Primitive.bigint))
      case _ => Parameter(p.name, TypeName.Primitive.bigint)
    }
    def bigdecimalParameter(p: Parameter): Parameter = p.typeName match {
      case m: TypeName.Container => Parameter(p.name, m.withContainee(TypeName.Primitive.bigdecimal))
      case _ => Parameter(p.name, TypeName.Primitive.bigdecimal)
    }
  }
  object Context {
    val default = Default()
    private val _context_scope = new ThreadLocal[List[Context]] {
      override def initialValue(): List[Context] = Nil
    }

    def current: Context =
      _context_scope.get().headOption.getOrElse(default)

    def fromModel(model: SimpleModel): Context =
      fromObjects(model.elements.collect { case m: MObject => m })

    def fromObjects(objects: Iterable[MObject]): Context = {
      val context = current
      Default(
        componentNamespace = context.componentNamespace,
        componentLocalId = context.componentLocalId,
        componentDisplayName = context.componentDisplayName,
        declaredTypeRegistry = DeclaredTypeRegistry(objects),
        documentationMode = context.documentationMode
      )
    }

    def withContext[A](context: Context)(body: => A): A = {
      val stack = _context_scope.get()
      _context_scope.set(context :: stack)
      try body
      finally _context_scope.set(stack)
    }

    def withDocumentationMode[A](mode: DocumentationMode)(body: => A): A = {
      val context = current
      withContext(Default(context.componentNamespace, context.componentLocalId,
        context.componentDisplayName, context.declaredTypeRegistry, mode))(body)
    }

    def withComponentIdentity[A](
      namespace: String,
      localId: String,
      displayName: Option[String]
    )(body: => A): A = {
      val context = current
      withContext(
        Default(
          Some(namespace),
          Some(localId),
          displayName,
          context.declaredTypeRegistry,
          context.documentationMode
        )
      )(body)
    }

    case class Default(
      override val componentNamespace: Option[String] = None,
      override val componentLocalId: Option[String] = None,
      override val componentDisplayName: Option[String] = None,
      override val declaredTypeRegistry: DeclaredTypeRegistry = DeclaredTypeRegistry.empty,
      override val documentationMode: DocumentationMode = DocumentationMode.LegacyWebHelp
    ) extends Context() {
    }
  }

  final class DeclaredTypeRegistry private (
    private val _object_by_qualified_name: Map[String, MObject],
    private val _object_by_name: Map[String, Vector[MObject]]
  ) {
    def containsQualifiedObject(qualifiedName: String): Boolean =
      _object_by_qualified_name.contains(qualifiedName)

    private lazy val _independent_composition_children = _object_by_qualified_name.valuesIterator
      .collect { case entity: MEntity => entity }
      .flatMap { entity =>
        entity.associations.iterator.filter { association =>
          association.kind == MAssociation.AggregateComposition && !association.multiplicity.isRequired
        }.flatMap { association =>
          val ref = association.objectRef
          val pkg = if (ref.packageName.isEmpty) entity.packageName else ref.packageName
          _resolve_by_qualified_name(pkg, ref.objectName)
            .orElse(if (ref.packageName.isEmpty) _resolve_short_name(ref.objectName) else None)
            .collect { case child: MEntity => child.qualifiedName }
        }
      }.toSet

    def isIndependentCompositionChild(qualifiedName: String): Boolean =
      _independent_composition_children(qualifiedName)

    def resolveObject(ref: MObjectRef, scope: MObject): Option[MObject] =
      _resolve_by_qualified_name(scope.packageName, ref.objectName).
        orElse(_resolve_by_qualified_name(ref.packageName, ref.objectName)).
        orElse(_resolve_short_name(ref.objectName))

    def resolveDeclaredType(name: String, scopePackage: String): Option[MObject] =
      resolveDeclaredType(MObjectRef.create(name), scopePackage)

    def resolveDeclaredType(ref: MObjectRef, scopePackage: String): Option[MObject] =
      _resolve_powertype(ref, scopePackage).orElse {
        _resolve_by_qualified_name(scopePackage, ref.objectName).
          orElse(_resolve_by_qualified_name(ref.packageName, ref.objectName)).
          orElse(_resolve_short_name(ref.objectName)).
          orElse(_resolve_default_model_declared_type(ref)).
          filter(_is_declared_type)
      }

    private def _resolve_powertype(ref: MObjectRef, scopepackage: String): Option[MPowertype] = {
      val declaration =
        if (ref.packageName.nonEmpty)
          _resolve_by_qualified_name(ref.packageName, ref.objectName)
        else
          _resolve_by_qualified_name(scopepackage, ref.objectName).orElse {
            _object_by_name.get(ref.objectName).collect {
              case Vector(single) => single
            }
          }
      declaration.collect { case powertype: MPowertype => powertype }
    }

    private def _resolve_by_qualified_name(
      pkg: String,
      name: String
    ): Option[MObject] =
      _object_by_qualified_name.get(_qualified_name(pkg, name))

    private def _resolve_short_name(name: String): Option[MObject] =
      _object_by_name.get(name).flatMap(_.headOption)

    private def _resolve_default_model_declared_type(ref: MObjectRef): Option[MObject] =
      if (ref.packageName.nonEmpty)
        None
      else {
        _resolve_by_qualified_name(
          "org.simplemodeling.model.value",
          ref.objectName
        ).orElse(
          _resolve_by_qualified_name(
            "org.simplemodeling.model.datatype",
            ref.objectName
          )
        ).orElse(Some(_default_declared_type_stub(ref.objectName)))
      }

    private def _is_declared_type(p: MObject): Boolean = p match {
      case _: MEntity => true
      case _: MValue => true
      case _: MDataType => true
      case _ => false
    }

    private def _default_declared_type_stub(name: String): MObject =
      org.simplemodeling.model.domain.MDomainValue(
        description = org.smartdox.Description.name(name),
        affiliation = MPackageRef("org.simplemodeling.model.value"),
        stereotypes = Nil,
        base = None,
        traits = Nil,
        powertypes = Nil,
        attributes = Nil,
        operations = Nil
      )

    private def _qualified_name(pkg: String, name: String): String =
      if (pkg == null || pkg.isEmpty)
        name
      else
        s"$pkg.$name"
  }
  object DeclaredTypeRegistry {
    val empty = new DeclaredTypeRegistry(Map.empty, Map.empty)

    def apply(objects: Iterable[MObject]): DeclaredTypeRegistry = {
      val objectvector = objects.toVector
      val objectbyqualifiedname = objectvector.foldLeft(Map.empty[String, MObject]) {
        case (z, x) => z.updated(x.qualifiedName, x)
      }
      val objectbyname = objectvector.foldLeft(Map.empty[String, Vector[MObject]]) {
        case (z, x) =>
          val xs = z.getOrElse(x.name, Vector.empty).filterNot(
            _.qualifiedName == x.qualifiedName
          )
          z.updated(x.name, xs :+ x)
      }
      new DeclaredTypeRegistry(objectbyqualifiedname, objectbyname)
    }
  }
}

case class SPackage(
  traits: Vector[STrait] = Vector.empty,
  caseClasses: Vector[SCaseClass] = Vector.empty,
  enums: Vector[SEnum] = Vector.empty,
  controlClasses: Vector[SControlClass] = Vector.empty
)

case class PackageName(name: String) {
  def moveToSubPackage(subpkg: String): PackageName = PackageName(s"$name.$subpkg")

  def toPathName: PathName = PathName(name.replace('.', '/'))

  def isPlatform = name.startsWith("org.goldenport.")
}
object PackageName {
  val orgSimplemodeling = PackageName("org.goldenport")
  val orgSimplemodelingRecord = PackageName("org.goldenport.record")

  def apply(pn: PackageName, name: String): PackageName =
    PackageName(pn.name + "." + name)
}

case class ClassName(name: String) extends datatype.Name

case class ParameterName(name: String) extends datatype.Name

case class FieldName(name: String) extends datatype.Name

case class AttributeName(name: String) extends datatype.Name

sealed trait ClassDeclaration extends Showable.Value {
}
object ClassDeclaration {
  object CaseClass extends ClassDeclaration {
    protected def print_String = "case class"
  }
  object Service extends ClassDeclaration {
    protected def print_String = "class"
  }
  object Control extends ClassDeclaration {
    protected def print_String = "class"
  }
}

sealed abstract class TypeName {
  def fullName: String
  def name: String
  def contentType: TypeName = this
  def isRequired: Boolean
  def isPrimitive: Boolean = false
  def isString: Boolean = false
  def isNumber: Boolean = false
  def isNumberOrigin: Boolean = false
  def isPlatform: Boolean = false

  def toRawType: TypeName = this
  def toOptionType: TypeName = TypeName.option(this)
  def toListType: TypeName = TypeName.list(this)
  def toVectorType: TypeName = TypeName.vector(this)
  def toSetType: TypeName = TypeName.set(this)
}
object TypeName {
  val datatypePkg = PackageName("org.goldenport.datatype")
  val modelDatatypePkg = PackageName("org.simplemodeling.model.datatype")

  case class Unit() extends TypeName {
    val name = "unit"
    val fullName = name
    def isRequired = true
  }

  case class Primitive(
    datatype: DataType,
    override val isString: Boolean = false,
    override val isNumber: Boolean = false
  ) extends TypeName {
    val name = datatype match {
      case XInteger => "BigInt"
      case XDecimal => "BigDecimal"
      case _ => StringUtils.makeTitle(datatype.name)
    }
    def fullName = name
    def isRequired = true
    override def isPrimitive: Boolean = true
    override def isPlatform: Boolean = true
  }
  object Primitive {
    val boolean = Primitive(XBoolean)
    val string = Primitive(XString, isString = true)
    val short = Primitive(XShort, isNumber = true)
    val int = Primitive(XInt, isNumber = true)
    val long = Primitive(XLong, isNumber = true)
    val float = Primitive(XFloat, isNumber = true)
    val double = Primitive(XDouble, isNumber = true)
    val bigint = Primitive(XInteger, isNumber = true)
    val bigdecimal = Primitive(XDecimal, isNumber = true)

    def create(p: DataType): Primitive = createOption(p).get

    def createOption(p: DataType): Option[Primitive] = Option(p).collect {
      case XBoolean => boolean
      case XString => string
      case XShort => short
      case XInt => int
      case XLong => long
      case XFloat => float
      case XDouble => double
      case XInteger => bigint
      case XDecimal => bigdecimal
    }

    def createMarshalling(p: MDataType): Primitive = createMarshalling(p.datatype)

    def createMarshalling(p: DataType): Primitive = p match {
      case XBoolean => boolean
      case XString => string
      case XShort => short
      case XInt => int
      case XLong => long
      case XFloat => float
      case XDouble => double
      case XInteger => bigint
      case XDecimal => bigdecimal
      case XAge => int
      case _ => RAISE.syntaxErrorFault(s"Unsupported scalar marshalling datatype: ${p.name}")
    }

    def create(name: String): Primitive = ???
  }

  case class Structured(datatype: MBuiltinStructuredDataType) extends TypeName {
    def name: String = {
      datatype.runtimeClassName
    }
    def fullName: String = {
      s"${datatype.runtimePackageName}.${datatype.runtimeClassName}"
    }
    def isRequired: Boolean = {
      true
    }
    override def isPlatform: Boolean = {
      true
    }
  }

  case class Plain(
    packageName: PackageName,
    name: String,
    override val isNumberOrigin: Boolean = false
  ) extends TypeName {
  def fullName =
    if (packageName.name.isEmpty)
      name
    else
      packageName.name + "." + name

    def isRequired = true
    override def isPlatform: Boolean = packageName.isPlatform
  }
  object Plain {
    def apply(p: SClassBase): Plain = Plain(p.packageName, p.className.name)

    def create(pkgname: String, name: String): Plain = Plain(PackageName(pkgname), name)
  }

  case class Container(
    container: TypeName,
    containee: TypeName
  ) extends TypeName {
    def fullName = s"${container.fullName}[${containee.fullName}]"
    def name = s"${container.name}[${containee.name}]"
    override def contentType: TypeName = containee
    def isRequired = false

    def isOption: Boolean = container.name == "Option"
    def isList: Boolean = container.name == "List"
    def isVector: Boolean = container.name == "Vector"
    def isSet: Boolean = container.name == "Set"
    def isNonEmptyVector: Boolean = container.fullName == "cats.data.NonEmptyVector"
    def isCollection: Boolean = isList || isVector || isSet || isNonEmptyVector

    def withContainee(p: TypeName) = copy(containee = p)

    override def toRawType: TypeName = containee

    override def toOptionType: TypeName =
      if (isOption)
        this
      else
        Container.option(containee)

    override def toListType: TypeName =
      if (isList)
        this
      else
        Container.list(containee)

    override def toVectorType: TypeName =
      if (isVector)
        this
      else
        Container.vector(containee)

    override def toSetType: TypeName =
      if (isSet)
        this
      else
        Container.set(containee)
  }
  object Container {
    val option = Plain(PackageName("scala"), "Option")
    val list = Plain(PackageName("scala"), "List")
    val vector = Plain(PackageName("scala"), "Vector")
    val set = Plain(PackageName("scala"), "Set")
    val consequence = Plain(PackageName("org.simplemodeling"), "Consequence")
    val consequenceFailure = Plain(PackageName("org.simplemodeling"), "Consequence.Failure[_]")

    def option(p: TypeName): Container = Container(option, p)
    def list(p: TypeName): Container = Container(list, p)
    def vector(p: TypeName): Container = Container(vector, p)
    def set(p: TypeName): Container = Container(set, p)
  }

  case class Function(
    in: TypeName,
    out: TypeName
  ) extends TypeName {
    def fullName = s"${in.fullName} => ${out.fullName}]"
    def name = s"${in.name}[${out.name}]"
    def isRequired = true
  }

  def option = Container.option
  def consequence = Container.consequence
  def consequenceFailure = Container.consequenceFailure

  def failureVector = Container.vector(consequenceFailure)

  val record = Structured(MBuiltinStructuredDataType.SemiStructuredData)

//  def apply(name: String): TypeName = Primitive(name)

  def apply(pkg: PackageName, name: String): TypeName = Plain(pkg, name)

  def create(pkg: String, name: String): TypeName = Plain(PackageName(pkg), name)
  def create(p: SClassBase): TypeName = Plain(p)

  def create(p: MBuiltinStructuredDataType): TypeName = {
    Structured(p)
  }

  def create(p: DataType): TypeName = Primitive.createOption(p).getOrElse {
    val key = Option(p.name).getOrElse("").trim.toLowerCase(java.util.Locale.ROOT)
    key match {
      case "record" | "recordinstance" | "record-instance" => record
      case "date-time" => RAISE.syntaxErrorFault("Unsupported datatype: date-time; use instant for absolute lifecycle timestamps or datetime for zoned datetime values.")
      case "datetime" | "date_time" | "zoneddatetime" => Plain.create("java.time", "ZonedDateTime")
      case "instant" => Plain.create("java.time", "Instant")
      case "localdate" | "local_date" => Plain.create("java.time", "LocalDate")
      case "localtime" | "local_time" => Plain.create("java.time", "LocalTime")
      case "localdatetime" | "local_datetime" => Plain.create("java.time", "LocalDateTime")
      case "yearmonth" | "year_month" => Plain.create("java.time", "YearMonth")
      case "charset" => Plain.create("java.nio.charset", "Charset")
      case "mimetype" | "mime_type" => Plain(datatypePkg, "MimeType")
      case "contentbody" | "content_body" => Plain.create("org.simplemodeling.model.value", "ContentBody")
      case "contentmarkup" | "content_markup" => Plain.create("org.simplemodeling.model.value", "ContentMarkup")
      case _ =>
        p match {
          case XEntityId => Plain(modelDatatypePkg, "EntityId")
          case _ => Plain(datatypePkg, StringUtils.makeTitle(p.name))
        }
    }
  }

  def option(p: TypeName): Container = Container.option(p)
  def list(p: TypeName): Container = Container.list(p)
  def vector(p: TypeName): Container = Container.vector(p)
  def set(p: TypeName): Container = Container.set(p)
  def consequence(p: SClassBase): Container = consequence(TypeName.create(p))
  def consequence(p: TypeName): Container = Container(consequence, p)

  def parseC(p: String): Consequence[TypeName] = Consequence(parse(p))

  def parse(s: String): TypeName = _parse_type(s.trim, inParam = false)

  private def _parse_type(s: String, inParam: Boolean): TypeName = {
    val (base, paramOpt) = _split_top_level_param(s)
    paramOpt match {
      case Some(paramStr) =>
        val outer = _to_plain(base.trim)
        val inner = _parse_type(paramStr.trim, inParam = true)
        Container(outer, inner)
      case None => _parse_leaf(base.trim, inParam)
    }
  }

  // Splits "A.B.C[X[Y]]" => ("A.B.C", Some("X[Y]"))
  // If no param => (s, None)
  private def _split_top_level_param(s: String): (String, Option[String]) = {
    val i = s.indexOf('[')
    if (i < 0) (s, None)
    else {
      var level = 0
      var j = i
      while (j < s.length) {
        s.charAt(j) match {
          case '[' => level += 1
          case ']' =>
            level -= 1
            if (level == 0) {
              val base   = s.substring(0, i)
              val inside = s.substring(i + 1, j)
              return (base, Some(inside))
            }
          case _ => ()
        }
        j += 1
      }
      // 不正（']'が無い）でも無理せずそのまま扱う
      (s, None)
    }
  }

  private val _primitive_names: Set[String] =
    Set("String", "Boolean", "Int", "Long", "Short", "Byte", "Double", "Float",
        "Char", "Unit", "BigInt", "BigDecimal")

  private def _parse_leaf(token: String, inParam: Boolean): TypeName = {
    if (token.isEmpty)
      ???

    // qualified?
    val lastdot = token.lastIndexOf('.')
    if (lastdot >= 0) {
      val pkg  = token.substring(0, lastdot)
      val name = token.substring(lastdot + 1)
      // scala.String は Primitive とみなす
      if ((pkg == "scala" || pkg.isEmpty) && _primitive_names(name))
        Primitive.create(name)
      else
        Plain.create(pkg, name)
    } else {
      // unqualified
      if (_primitive_names(token)) {
        if (inParam) Plain.create("scala", token)
        else Primitive.create(token)
      } else {
        // パッケージ不明の標準コンテナは scala とみなす
        token match {
          case "Option" | "List" | "Seq" | "Vector" | "Set" | "Either" | "Try" | "Array" =>
            Plain.create("scala", token)
          case _ =>
            // それ以外は（必要なら）デフォルトパッケージ扱い
            Plain.create("", token)
        }
      }
    }
  }

  private def _to_plain(base: String): Plain = {
    val t = base.trim
    val i = t.lastIndexOf('.')
    if (i >= 0) Plain.create(t.substring(0, i), t.substring(i + 1))
    else Plain.create("scala", t) // パッケージ未指定のコンテナは scala 名前空間想定
  }
}

case class EntityStoreDeclaration(
  typeName: TypeName,
  multiplicity: org.simplemodeling.model.MMultiplicity
)

case class Parameter(
  name: ParameterName,
  typeName: TypeName,
  isAttribute: Boolean = false,
  isDefault: Boolean = false,
  value: Option[SClassBase] = None,
  constraints: Vector[PConstraint] = Vector.empty,
  label: Option[String] = None,
  dbColumnName: Option[String] = None,
  dbColumnType: Option[String] = None,
  externalName: Option[String] = None,
  derived: Option[String] = None,
  web: WebAttribute = WebAttribute.empty,
  confidentiality: Option[String] = None,
  typeConstraints: Vector[PConstraint] = Vector.empty,
  storeDeclaration: Option[EntityStoreDeclaration] = None,
  documentation: Option[String] = None
) {
  def isRequired: Boolean = typeName.isRequired
  def titleName = name.toTitle

  def toRawType: Parameter = copy(typeName = typeName.toRawType)
  def toOptionType: Parameter = copy(typeName = typeName.toOptionType)
  def toListType: Parameter = copy(typeName = typeName.toListType)
  def toVectorType: Parameter = copy(typeName = typeName.toVectorType)
  def toSetType: Parameter = copy(typeName = typeName.toSetType)
}
object Parameter {
  val record = create("record", TypeName.record)

  def create(name: String, typename: String): Parameter =
    create(name, TypeName.parse(typename))

  def create(name: String, typename: TypeName): Parameter =
    Parameter(ParameterName(name), typename)

  def create(name: String, value: SClassBase): Parameter =
    Parameter(ParameterName(name), TypeName.create(value), value = Some(value))
}

case class ParameterSequence(
  parameters: Vector[Parameter] = Vector.empty
) {
  def distillAttributes: AttributeSequence = AttributeSequence(
    parameters.flatMap {
      case m if (m.isAttribute) => Some(
        Attribute(
          AttributeName(m.name.name),
          m.typeName,
          m.label,
          m.dbColumnName,
          m.dbColumnType,
          m.externalName,
          m.derived,
          m.web,
          m.constraints,
          m.web.confidentiality,
          m.typeConstraints,
          m.storeDeclaration,
          m.documentation
        )
      )
      case _ => None
    }
  )

  def requiredPatameters: Vector[Parameter] = parameters.filter(_.isRequired)
}
object ParameterSequence {
  val empty = ParameterSequence()
}

case class Attribute(
  name: AttributeName,
  typeName: TypeName,
  label: Option[String] = None,
  dbColumnName: Option[String] = None,
  dbColumnType: Option[String] = None,
  externalName: Option[String] = None,
  derived: Option[String] = None,
  web: WebAttribute = WebAttribute.empty,
  constraints: Vector[PConstraint] = Vector.empty,
  confidentiality: Option[String] = None,
  typeConstraints: Vector[PConstraint] = Vector.empty,
  storeDeclaration: Option[EntityStoreDeclaration] = None,
  documentation: Option[String] = None
) {
  def isDerived: Boolean = derived.nonEmpty

  // A refinement of the framework lifetime, never a second ordinary lifetime.
  def isRequiredSharedExpiry: Boolean = {
    val declaration = storeDeclaration.map(_.typeName).getOrElse(typeName)
    name.name == "expiresAt" && declaration.fullName == "java.time.Instant" &&
      storeDeclaration.forall(_.multiplicity == org.simplemodeling.model.MOne) &&
      dbColumnName.forall(x => x == "expiresAt" || x == "expires_at") && !isDerived
  }
}

case class WebAttribute(
  controlType: Option[String] = None,
  required: Option[Boolean] = None,
  hidden: Boolean = false,
  system: Boolean = false,
  readonly: Boolean = false,
  values: Vector[String] = Vector.empty,
  multiple: Boolean = false,
  placeholder: Option[String] = None,
  help: Option[String] = None,
  confidentiality: Option[String] = None
) {
  def isEmpty: Boolean =
    this == WebAttribute.empty
}

object WebAttribute {
  val empty: WebAttribute = WebAttribute()
}

object Attribute {
  def apply(name: String, typeName: TypeName): Attribute = Attribute(
    AttributeName(name), typeName
  )

  def apply(
    name: String,
    typeName: TypeName,
    dbColumnName: Option[String],
    dbColumnType: Option[String]
  ): Attribute = Attribute(
    AttributeName(name),
    typeName,
    None,
    dbColumnName,
    dbColumnType,
    None
  )

  def apply(
    name: String,
    typeName: TypeName,
    dbColumnName: Option[String],
    dbColumnType: Option[String],
    externalName: Option[String]
  ): Attribute = Attribute(
    AttributeName(name),
    typeName,
    None,
    dbColumnName,
    dbColumnType,
    externalName
  )

  def apply(
    name: String,
    typeName: TypeName,
    dbColumnName: Option[String],
    dbColumnType: Option[String],
    externalName: Option[String],
    web: WebAttribute
  ): Attribute = Attribute(
    AttributeName(name),
    typeName,
    None,
    dbColumnName,
    dbColumnType,
    externalName,
    web = web
  )
}

case class AttributeSequence(
  attributes: Vector[Attribute] = Vector.empty
) {
  def +(rhs: AttributeSequence) = copy(attributes ++ rhs.attributes)
}
object AttributeSequence {
  val empty = AttributeSequence()

  implicit val attributeSequenceMonoid = new Monoid[AttributeSequence] {
    def zero = empty
    def append(lhs: AttributeSequence, rhs: => AttributeSequence) = lhs + rhs
  }
}

case class Field(
  name: FieldName,
  typeName: TypeName
)

case class FieldCompartment(
  fields: Vector[Field] = Vector.empty
) {
  def distillAttributes: AttributeSequence = AttributeSequence.empty // TODO
}
object FieldCompartment {
  val empty = FieldCompartment()
}

case class MethodName(name: String)

case class SMethod(
  name: MethodName,
  descriptor: SMethod.Descriptor,
  parameters: ParameterSequence,
  returnType: TypeName,
  body: Option[() => GenM[Unit]] = None,
  description: Option[String] = None,
  access: Option[SComponent.OperationAccess] = None,
  serviceName: Option[String] = None
) {
}
object SMethod {
  sealed trait Kind
  object Kind {
    case object Command extends Kind
    case object Query extends Kind
  }

  case class Descriptor(
    kind: Kind
  )
  object Descriptor {
    val command = Descriptor(Kind.Command)
    val query = Descriptor(Kind.Query)
  }

  def query(name: String, params: ParameterSequence, rtype: TypeName)(body: () => GenM[Unit]): SMethod =
    SMethod(MethodName(name), Descriptor.query, params, rtype, Some(body))

  def query(name: String, rtype: TypeName, param: Parameter, params: Parameter*)(body: => GenM[Unit]): SMethod =
    query(name, rtype, param +: params)(body)

  def query(name: String, rtype: TypeName, params: Seq[Parameter])(body: => GenM[Unit]): SMethod = {
    val ps = ParameterSequence(params.toVector)
    SMethod(MethodName(name), Descriptor.query, ps, rtype, Some(() => body))
  }

  def query(name: String, rtype: TypeName)(body: => GenM[Unit]): SMethod = {
    val ps = ParameterSequence.empty
    SMethod(MethodName(name), Descriptor.query, ps, rtype, Some(() => body))
  }
}

case class MethodCompartment(
  methods: Vector[SMethod] = Vector.empty
)
object MethodCompartment {
  val empty = MethodCompartment()
}

case class Receptor()

case class ReceptionCompartment(
  receptors: Vector[Receptor] = Vector.empty
)
object ReceptionCompartment {
  val empty = ReceptionCompartment()
}

case class Directive(
  classKind: Option[ClassKind] = None,
  purpose: Option[Purpose] = None,
  canonicalSchemaOwner: Option[TypeName.Plain] = None,
  schemaAttributes: Vector[Attribute] = Vector.empty,
  derivedAttributes: Vector[Attribute] = Vector.empty,
  enumerationValues: Vector[Directive.EnumerationValue] = Vector.empty,
  nominalScalar: Boolean = false,
  compositionMemberNames: Set[String] = Set.empty
) {
  def isPlain: Boolean = purpose.fold(true)(_ == Purpose.Plain)
  def isCreate: Boolean = purpose.fold(false)(_ == Purpose.Create)
  def isQuery: Boolean = purpose.fold(false)(_ == Purpose.Query)
  def isUpdate: Boolean = purpose.fold(false)(_ == Purpose.Update)
  def isAggregate: Boolean = purpose.fold(false)(_ == Purpose.Aggregate)
  def isNominalScalar: Boolean = nominalScalar

  def withEntityValue = copy(classKind = Some(ClassKind.EntityValue))
  def withPurpose(purpose: Purpose) = copy(purpose = Some(purpose))
  def withCanonicalSchemaOwner(owner: TypeName.Plain) = copy(canonicalSchemaOwner = Some(owner))
  def withSchemaAttributes(attributes: Vector[Attribute]) = copy(schemaAttributes = attributes)
  def withDerivedAttributes(attributes: Vector[Attribute]) = copy(derivedAttributes = attributes)
  def withEnumerationValues(values: Vector[Directive.EnumerationValue]) = copy(enumerationValues = values)
  def withNominalScalar = copy(nominalScalar = true)
}
object Directive {
  final case class EnumerationValue(
    name: String,
    value: String,
    dbValue: Option[Int] = None,
    label: String
  )

  val default = Directive()
}

sealed trait SClassBase {
  def packageName: PackageName
  def importNames: Vector[TypeName]
  def declaration: ClassDeclaration
  def className: ClassName
  def parentClass: Option[TypeName]
  def traitList: List[TypeName]
  def parameterSequence: ParameterSequence
//  def attributeSequence: AttributeSequence
  def fieldCompartment: FieldCompartment
  def methodCompartment: MethodCompartment
  def receptionCompartment: ReceptionCompartment

  def attributeSequence: AttributeSequence = parameterSequence.distillAttributes + fieldCompartment.distillAttributes

  def fullName: String = {
    val r = s"${packageName.name}.${className.name}"
    if (r.length <= ScalaModel.MAX_GENERATED_FQN_LENGTH)
      r
    else
      RAISE.syntaxErrorFault(s"Generated Scala FQN exceeds ${ScalaModel.MAX_GENERATED_FQN_LENGTH} characters: ${r.length}")
  }

  def directive: Directive
}

case class ClassCore(
  packageName: PackageName,
  declaration: ClassDeclaration,
  className: ClassName,
  parentClass: Option[TypeName] = None,
  traitList: List[TypeName] = Nil,
  parameterSequence: ParameterSequence = ParameterSequence.empty,
  fieldCompartment: FieldCompartment = FieldCompartment.empty,
  methodCompartment: MethodCompartment = MethodCompartment.empty,
  receptionCompartment: ReceptionCompartment = ReceptionCompartment.empty,
  directive: Directive = Directive.default,
  documentation: Option[String] = None
) {
  import ClassCore._

  def moveToSubPackage(subpkg: String): ClassCore =
    copy(packageName = packageName.moveToSubPackage(subpkg))

  def withClassName(name: String): ClassCore = copy(className = ClassName(name))

  def withEntityValue: ClassCore = copy(directive = directive.withEntityValue)

  def withPurpose(purpose: Purpose): ClassCore = copy(directive = directive.withPurpose(purpose))

  def withNominalScalar: ClassCore = copy(directive = directive.withNominalScalar)

  def importNames: Vector[TypeName.Plain] = {
    case class Z(
      pkgs: VectorMap[PackageName, Set[TypeName.Plain]] = VectorMap.empty
    ) {
      def r: Vector[TypeName.Plain] = {
        val ps = pkgs.keys.toVector.sortBy(_.name)
        val xs = ps.foldLeft(Vector.empty[TypeName.Plain])((z, x) =>
          pkgs.get(x).fold(z) { xs =>
            z ++ xs.toVector.sortBy(_.name).distinct
          }
        )
        xs.map(_normalize)
      }

      private def _normalize(p: TypeName.Plain) =
        if (p.name.contains("."))
          p.copy(name = p.name.takeWhile(_ != '.'))
        else
          p

      def add(p: Seq[TypeName]): Z = p.foldLeft(this)(_ add _)

      def add(p: Option[TypeName]): Z = p.fold(this)(add)

      def add(p: TypeName): Z = {
        p match {
        case m: TypeName.Primitive => _add(_fqname_primitive(m.name))
        case m: TypeName.Structured => {
          add(TypeName.Plain.create(m.datatype.runtimePackageName, m.datatype.runtimeClassName))
        }
        case m: TypeName.Plain => _add(VectorMap(m.packageName -> Set(m)))
        case m: TypeName.Container => add(m.container).add(m.containee)
        case m: TypeName.Function => add(m.in).add(m.out)
        case m: TypeName.Unit => this
        }
      }

      def add(p: ParameterSequence): Z =
        p.parameters.foldLeft(this)((z, x) => z.add(x.typeName))

      def add(p: MethodCompartment): Z = 
        p.methods.foldLeft(this)((z, x) => z.add(x.parameters).add(x.returnType))

      def add(p: ReceptionCompartment): Z = this // TODO

      private def _add(p: VectorMap[PackageName, Set[TypeName.Plain]]) =
        copy(pkgs = pkgs |+| p)

      private def _fqname_primitive(name: String): VectorMap[PackageName, Set[TypeName.Plain]] =
        if (builtInTypes.contains(name))
          VectorMap.empty
        else
          _pkg_simplemodeling_datatype(name)

      private def _pkg_simplemodeling_datatype(name: String): VectorMap[PackageName, Set[TypeName.Plain]] = {
        val pkg = PackageName("org.simplemodeling.datatype")
        VectorMap(pkg -> Set(TypeName.Plain(pkg, name)))
      }
    }
    Z().add(parentClass).
      add(traitList).
      add(parameterSequence).
      add(methodCompartment).
      add(receptionCompartment).r
  }
}
object ClassCore {
  val builtInTypes = Set("String", "Int", "Long", "Boolean", "Double", "Float", "Short", "Byte", "Char", "BigInt", "BigDecimal")

  trait Holder {
    def core: ClassCore

    def packageName = core.packageName
    def declaration = core.declaration
    def className = core.className
    def parentClass = core.parentClass
    def traitList = core.traitList
    def parameterSequence = core.parameterSequence
//    def attributeSequence = core.attributeSequence
    def fieldCompartment = core.fieldCompartment
    def methodCompartment = core.methodCompartment
    def receptionCompartment = core.receptionCompartment
    def importNames = core.importNames
    def directive = core.directive
  }

  def service(
    pkg: String,
    name: String,
    methods: MethodCompartment
  ): ClassCore = ClassCore(
    PackageName(pkg),
    ClassDeclaration.Service,
    ClassName(s"${StringUtils.makeTitle(name)}Service"),
    methodCompartment = methods
  )
}

trait SClassBaseWithCore extends SClassBase with ClassCore.Holder

case class STrait(core: ClassCore) extends SClassBaseWithCore {
}

case class SCaseClass(core: ClassCore) extends SClassBaseWithCore {
}

case class SStateMachine(
  core: ClassCore,
  stateMachineCore: SStateMachine.StateMachineCore
) extends SClassBaseWithCore with SStateMachine.StateMachineCore.Holder {
}
object SStateMachine {
  case class State(
    name: String,
    value: Either[String, Int]
  )

  case class Transition(
    from: String,
    event: Option[String],
    to: String
  )

  case class StateMachineCore(
    states: Vector[State],
    transitions: Vector[Transition]
  )
  object StateMachineCore {
    trait Holder {
      def stateMachineCore: StateMachineCore

      def states: Vector[State] = stateMachineCore.states
      def transitions: Vector[Transition] = stateMachineCore.transitions
    }
  }
}

case class SEnum(core: ClassCore) extends SClassBaseWithCore {
}

case class SControlClass(core: ClassCore) extends SClassBaseWithCore {
}

case class STypedClass(
  container: SClassBaseWithCore,
  containee: SClassBaseWithCore
) extends SClassBaseWithCore {
  def core = container.core
}

case class SEntityClass(core: ClassCore) extends SClassBaseWithCore {
}

sealed trait SSlot {
}

case class SAttribute() extends SSlot {
}

case class SAbstractMethod() extends SSlot {
}

case class SConcreteMethod() extends SSlot {
}

case class SService(
  core: ClassCore,
  serviceCore: SService.ServiceCore
) extends SClassBaseWithCore with SService.ServiceCore.Holder {
  def methods: Vector[SMethod] = methodCompartment.methods
}
object SService {
  case class ServiceCore(
    serviceName: String,
    actions: Vector[SCaseClass],
    description: Option[String] = None,
    useCases: Vector[SComponent.UseCaseDefinition] = Vector.empty
  )
  object ServiceCore {
    trait Holder {
      def serviceCore: ServiceCore

      def serviceName = serviceCore.serviceName
      def actions = serviceCore.actions
      def description = serviceCore.description
      def useCases = serviceCore.useCases
    }
  }

  def apply(
    pkg: String,
    name: String,
    methods: MethodCompartment,
    actions: Seq[SCaseClass],
    description: Option[String] = None,
    useCases: Vector[SComponent.UseCaseDefinition] = Vector.empty
  ): SService = {
    SService(
      ClassCore.service(pkg, name, methods),
      ServiceCore(name, actions.toVector, description, useCases)
    )
  }
}

case class SComponent(
  core: ClassCore,
  componentCore: SComponent.ComponentCore
) extends SClassBaseWithCore with SComponent.ComponentCore.Holder {
}
object SComponent {
  sealed trait TransitionTrigger
  object TransitionTrigger {
    case object Save extends TransitionTrigger
    case object Update extends TransitionTrigger
    case object Operation extends TransitionTrigger
  }

  sealed trait RuleGuard
  object RuleGuard {
    final case class Ref(name: String) extends RuleGuard
    final case class Expression(expr: String) extends RuleGuard
  }

  final case class RuleAction(
    script: String
  )

  final case class RulePlan(
    exit: Vector[RuleAction] = Vector.empty,
    transition: Option[RuleAction] = None,
    entry: Vector[RuleAction] = Vector.empty
  )

  final case class StateMachineHistoryRecordWrite(
    compositeName: String,
    leafName: String
  )

  final case class StateMachineHistoryComposite(
    name: String,
    directLeaves: Vector[String] = Vector.empty,
    fallbackLeaf: Option[String] = None
  )

  final case class StateMachineTransitionRule(
    collectionName: String,
    trigger: TransitionTrigger,
    eventName: String,
    machineName: Option[String] = None,
    stateFieldName: Option[String] = None,
    fromState: Option[String] = None,
    fromStateValue: Option[Int] = None,
    toState: Option[String] = None,
    toStateValue: Option[Int] = None,
    priority: Int = 0,
    declarationOrder: Int = 0,
    guard: Option[RuleGuard] = None,
    plan: RulePlan = RulePlan(),
    historyCompositeName: Option[String] = None,
    historyFieldName: Option[String] = None,
    historyDirectLeaves: Vector[String] = Vector.empty,
    historyDirectLeafValues: Map[String, Int] = Map.empty,
    historyFallbackLeaf: Option[String] = None,
    expectedHistoryRecordWrites: Vector[StateMachineHistoryRecordWrite] = Vector.empty,
    binding: Option[MComponent.StateMachineTransitionBinding] = None
  )

  final case class StateMachineDefinition(
    name: String,
    states: Vector[String] = Vector.empty,
    events: Vector[String] = Vector.empty,
    historyFieldName: Option[String] = None,
    historyComposites: Vector[StateMachineHistoryComposite] = Vector.empty,
    normalization: Option[MComponent.StateMachineNormalization] = None
  )

  final case class EventReceptionDefinition(
    name: String,
    category: String = "NonActionEvent",
    kind: Option[String] = None,
    selectors: Map[String, String] = Map.empty,
    actionName: Option[String] = None,
    priority: Int = 0
  )

  final case class EventRoutingDefinition(
    name: String,
    when: Option[String] = None,
    topic: Option[String] = None,
    service: Option[String] = None,
    partition: Option[String] = None
  )

  final case class EventSubscriptionDefinition(
    name: String,
    eventName: String,
    route: String = "Unicast",
    entityName: Option[String] = None,
    target: Option[String] = None,
    targets: Vector[String] = Vector.empty,
    selector: Option[String] = None,
    actionName: String,
    declaredTargetUpperBound: Int = 1,
    activation: Option[String] = None
  )

  final case class AggregateDefinition(
    name: String,
    entityName: String,
    members: Vector[AggregateMemberDefinition] = Vector.empty,
    creates: Vector[AggregateCreateDefinition] = Vector.empty,
    commands: Vector[AggregateCommandDefinition] = Vector.empty,
    state: Vector[AggregateStateDefinition] = Vector.empty,
    invariants: Vector[AggregateInvariantDefinition] = Vector.empty
  )

  final case class AggregateMemberDefinition(
    name: String,
    entityName: String,
    kind: Option[String] = None,
    boundary: Option[String] = None,
    join: Option[String] = None,
    joinFieldName: Option[String] = None,
    multiplicity: Option[String] = None
  )

  final case class AggregateCommandDefinition(
    name: String,
    input: Map[String, String] = Map.empty,
    validations: Vector[String] = Vector.empty,
    events: Vector[String] = Vector.empty,
    newState: Option[String] = None,
    implementation: Option[String] = None
  )

  final case class AggregateCreateDefinition(
    name: String,
    input: Map[String, String] = Map.empty,
    validations: Vector[String] = Vector.empty,
    events: Vector[String] = Vector.empty,
    initialState: Option[String] = None,
    implementation: Option[String] = None
  )

  final case class AggregateStateDefinition(
    name: String,
    datatype: Option[String] = None,
    multiplicity: Option[String] = None
  )

  final case class AggregateInvariantDefinition(
    name: String,
    expression: Option[String] = None
  )

  final case class ViewQueryDefinition(
    name: String,
    expression: Option[String] = None
  )

  final case class ViewDefinition(
    name: String,
    entityName: String,
    viewNames: Vector[String] = Vector.empty,
    viewFields: Map[String, Vector[String]] = Map.empty,
    queries: Vector[ViewQueryDefinition] = Vector.empty,
    sourceEvents: Vector[String] = Vector.empty,
    rebuildable: Option[Boolean] = None
  )

  final case class RelationshipDefinition(
    name: String,
    kind: String,
    sourceEntityName: String,
    targetEntityName: String,
    targetModelKind: String = "entity",
    sourceRole: Option[String] = None,
    targetRole: Option[String] = None,
    multiplicity: Option[String] = None,
    storageMode: String = "association-record",
    parentIdField: Option[String] = None,
    valueField: Option[String] = None,
    sortOrderField: Option[String] = None,
    associationDomain: Option[String] = None,
    targetKind: Option[String] = None,
    lifecyclePolicy: Option[String] = None
  )

  final case class OperationAssociationBinding(
    domain: String,
    targetKind: String,
    createsAssociation: Boolean = false,
    detachesAssociation: Boolean = false,
    roles: Vector[String] = Vector.empty,
    parameters: Vector[String] = Vector.empty,
    sourceEntityIdMode: String = "none",
    sourceEntityIdParameters: Vector[String] = Vector.empty,
    sourceEntityIdResultFields: Vector[String] = Vector("entity_id", "entityId", "id"),
    targetIdParameters: Vector[String] = Vector.empty,
    sortOrderParameters: Vector[String] = Vector.empty
  )

  final case class OperationChildEntityBinding(
    name: String,
    entityName: String,
    inputParameter: String,
    parentIdField: String,
    relationshipName: Option[String] = None,
    sourceEntityIdMode: String = "none",
    sourceEntityIdParameters: Vector[String] = Vector.empty,
    sourceEntityIdResultFields: Vector[String] = Vector("entity_id", "entityId", "id"),
    childIdField: Option[String] = Some("id"),
    sortOrderField: Option[String] = None,
    createsEntity: Boolean = false,
    failurePolicy: String = "compensate-parent-on-create"
  )

  final case class ComponentCoordinate(
    group: String,
    artifact: String,
    version: String
  ) {
    def asString: String = s"${group}:${artifact}:${version}"
  }

  final case class ComponentDefinition(
    name: String,
    actors: Vector[ActorDefinition] = Vector.empty,
    coordinates: Vector[ComponentCoordinate] = Vector.empty,
    componentlets: Vector[String] = Vector.empty,
    extensionPoints: Vector[String] = Vector.empty,
    extensionBindings: Map[String, String] = Map.empty,
    domainVisions: Vector[VisionDefinition] = Vector.empty,
    domainCapabilities: Vector[CapabilityDefinition] = Vector.empty,
    domainQualities: Vector[QualityDefinition] = Vector.empty,
    domainConstraints: Vector[ConstraintDefinition] = Vector.empty,
    domainUseCases: Vector[UseCaseDefinition] = Vector.empty,
    useCases: Vector[UseCaseDefinition] = Vector.empty,
    services: Vector[ComponentServiceDefinition] = Vector.empty
  )

  final case class ActorDefinition(
    name: String,
    kind: Option[String] = None,
    summary: Option[String] = None,
    description: Option[String] = None
  )

  final case class ActorReference(
    name: String,
    role: String,
    targetKind: String
  )

  final case class ComponentServiceDefinition(
    name: String,
    spiStandard: Option[String] = None,
    spiDirection: String = "provides",
    spiSocket: Boolean = false,
    spiMultiplicity: Option[String] = None,
    spiRequired: Boolean = false,
    spiApiName: Option[String] = None,
    spiComponentApi: Option[String] = None
  )

  final case class VisionDefinition(
    name: String,
    summary: Option[String] = None,
    description: Option[String] = None,
    goal: Option[String] = None,
    precondition: Option[String] = None,
    postcondition: Option[String] = None
  )

  final case class ContextDefinition(
    name: String,
    summary: Option[String] = None,
    description: Option[String] = None
  )

  final case class SystemContextDefinition(
    name: String,
    summary: Option[String] = None,
    description: Option[String] = None
  )

  final case class ContextMapDefinition(
    name: String,
    summary: Option[String] = None,
    description: Option[String] = None
  )

  final case class CapabilityDefinition(
    name: String,
    summary: Option[String] = None,
    description: Option[String] = None,
    actor: Option[String] = None,
    primaryActor: Option[String] = None,
    secondaryActor: Option[String] = None,
    supportingActor: Option[String] = None,
    stakeholder: Option[String] = None,
    goal: Option[String] = None,
    precondition: Option[String] = None,
    postcondition: Option[String] = None
  )

  final case class QualityDefinition(
    name: String,
    summary: Option[String] = None,
    description: Option[String] = None,
    goal: Option[String] = None,
    precondition: Option[String] = None,
    postcondition: Option[String] = None
  )

  final case class ConstraintDefinition(
    name: String,
    summary: Option[String] = None,
    description: Option[String] = None,
    goal: Option[String] = None,
    precondition: Option[String] = None,
    postcondition: Option[String] = None
  )

  final case class UseCaseDefinition(
    name: String,
    id: Option[String] = None,
    summary: Option[String] = None,
    description: Option[String] = None,
    actor: Option[String] = None,
    primaryActor: Option[String] = None,
    secondaryActor: Option[String] = None,
    supportingActor: Option[String] = None,
    stakeholder: Option[String] = None,
    goal: Option[String] = None,
    precondition: Option[String] = None,
    postcondition: Option[String] = None,
    trigger: Option[String] = None,
    priority: Option[String] = None,
    status: Option[String] = None,
    actorReferences: Vector[ActorReference] = Vector.empty,
    scenarios: Vector[UseCaseScenario] = Vector.empty
  )

  final case class UseCaseScenario(
    name: String,
    kind: String = "main",
    summary: Option[String] = None,
    description: Option[String] = None,
    steps: Vector[String] = Vector.empty,
    alternates: Vector[String] = Vector.empty,
    exceptions: Vector[String] = Vector.empty
  )

  final case class SubsystemDefinition(
    name: String,
    components: Vector[ComponentCoordinate] = Vector.empty,
    extensionBindings: Map[String, String] = Map.empty,
    config: Map[String, String] = Map.empty,
    domainVisions: Vector[VisionDefinition] = Vector.empty,
    domainContexts: Vector[ContextDefinition] = Vector.empty,
    domainSystemContexts: Vector[SystemContextDefinition] = Vector.empty,
    domainContextMaps: Vector[ContextMapDefinition] = Vector.empty,
    domainCapabilities: Vector[CapabilityDefinition] = Vector.empty,
    domainQualities: Vector[QualityDefinition] = Vector.empty,
    domainConstraints: Vector[ConstraintDefinition] = Vector.empty,
    domainUseCases: Vector[UseCaseDefinition] = Vector.empty
  )

  final case class OperationDefinition(
    name: String,
    kind: String,
    summary: Option[String] = None,
    execution: Option[String] = None,
    commandKind: Option[String] = None,
    commandExecutionProperties: Map[String, String] = Map.empty,
    commandExecutionPolicy: Option[String] = None,
    implementation: Option[String] = None,
    entityName: Option[String] = None,
    entityNames: Vector[String] = Vector.empty,
    inputType: String,
    inputSummary: Option[String] = None,
    inputDescription: Option[String] = None,
    outputType: String,
    outputSummary: Option[String] = None,
    outputDescription: Option[String] = None,
    inputValueKind: String,
    visibility: Option[String] = None,
    access: Option[OperationAccess] = None,
    parameters: Vector[OperationField] = Vector.empty,
    resultFields: Vector[OperationField] = Vector.empty,
    operationAuthorization: Option[OperationAuthorization] = None,
    childEntityBindings: Vector[OperationChildEntityBinding] = Vector.empty,
    associationBinding: Option[OperationAssociationBinding] = None,
    evaluation: Option[OperationEvaluation] = None,
    serviceName: Option[String] = None
  )

  final case class OperationAuthorization(
    operationModes: Vector[String] = Vector.empty,
    allowAnonymous: Option[Boolean] = None,
    anonymousOperationModes: Vector[String] = Vector.empty
  )

  final case class OperationEvaluation(
    corpus: Option[CorpusOperationEvaluation] = None,
    experiment: Option[ExperimentOperationEvaluation] = None
  )

  final case class CorpusOperationEvaluation(
    capture: String,
    profile: String,
    admission: String = "optional",
    outcomes: Vector[String] = Vector.empty,
    sampling: Option[String] = None,
    redaction: Option[String] = None
  )

  final case class ExperimentOperationEvaluation(
    eligible: Boolean,
    purpose: String,
    admission: String = "optional",
    variantProfile: Option[String] = None
  )

  final case class OperationAccess(
    policy: String,
    resource: Option[String] = None,
    target: Option[String] = None,
    mode: Option[String] = None,
    relation: Option[String] = None,
    operationModel: Option[String] = None,
    entityUsage: Option[String] = None,
    entityOperationKind: Option[String] = None,
    entityApplicationDomain: Option[String] = None,
    condition: Option[String] = None
  )

  final case class OperationUpdateField(
    sourceMultiplicity: String,
    nullAllowed: Boolean
  )

  final case class OperationField(
    name: String,
    datatype: String,
    multiplicity: String = "1",
    label: Option[String] = None,
    controlType: Option[String] = None,
    placeholder: Option[String] = None,
    help: Option[String] = None,
    required: Option[Boolean] = None,
    confidentiality: Option[String] = None,
    constraints: Vector[PConstraint] = Vector.empty,
    typeConstraints: Vector[PConstraint] = Vector.empty,
    update: Option[OperationUpdateField] = None
  )

  final case class EntityRuntimeDescriptor(
    entityName: String,
    packageName: PackageName,
    entityKind: Option[String] = None,
    usageKind: Option[String] = None,
    operationKind: Option[String] = None,
    applicationDomain: Option[String] = None,
    viewNames: Vector[String] = Vector.empty,
    revisionModelKind: Option[String] = None,
    revisionRepresentation: Option[String] = None
  ) {
    def entityObjectName: String =
      if (packageName.name.isEmpty)
        entityName
      else
        s"${packageName.name}.${entityName}"
  }

  case class ComponentCore(
    componentName: String,
    services: List[SService],
    entityRuntimeDescriptors: Vector[EntityRuntimeDescriptor] = Vector.empty,
    stateMachineTransitionRules: Vector[StateMachineTransitionRule] = Vector.empty,
    stateMachineDefinitions: Vector[StateMachineDefinition] = Vector.empty,
    eventReceptionDefinitions: Vector[EventReceptionDefinition] = Vector.empty,
    eventRoutingDefinitions: Vector[EventRoutingDefinition] = Vector.empty,
    eventSubscriptionDefinitions: Vector[EventSubscriptionDefinition] = Vector.empty,
    aggregateDefinitions: Vector[AggregateDefinition] = Vector.empty,
    viewDefinitions: Vector[ViewDefinition] = Vector.empty,
    relationshipDefinitions: Vector[RelationshipDefinition] = Vector.empty,
    operationDefinitions: Vector[OperationDefinition] = Vector.empty,
    componentDefinitions: Vector[ComponentDefinition] = Vector.empty,
    subsystemDefinitions: Vector[SubsystemDefinition] = Vector.empty,
    description: Option[String] = None
  )
  object ComponentCore {
    trait Holder {
      def componentCore: ComponentCore

      def componentName = componentCore.componentName
      def services = componentCore.services
      def entityRuntimeDescriptors = componentCore.entityRuntimeDescriptors
      def stateMachineTransitionRules = componentCore.stateMachineTransitionRules
      def stateMachineDefinitions = componentCore.stateMachineDefinitions
      def eventReceptionDefinitions = componentCore.eventReceptionDefinitions
      def eventRoutingDefinitions = componentCore.eventRoutingDefinitions
      def eventSubscriptionDefinitions = componentCore.eventSubscriptionDefinitions
      def aggregateDefinitions = componentCore.aggregateDefinitions
      def viewDefinitions = componentCore.viewDefinitions
      def relationshipDefinitions = componentCore.relationshipDefinitions
      def operationDefinitions = componentCore.operationDefinitions
      def componentDefinitions = componentCore.componentDefinitions
      def subsystemDefinitions = componentCore.subsystemDefinitions
      def description = componentCore.description
    }
  }

  abstract class Processor() {
    def component: SComponent

    final protected def component_name: String = component.componentName

    final protected def component_class_name: String = component.className.name

    final protected def component_packagename: PackageName = component.packageName

    final protected def component_factory_class_name: String = s"$component_class_name.Factory"

    final protected def component_factory_typename: TypeName =
      TypeName(component_packagename, component_factory_class_name)

    final protected def services: List[SService] = component.services

    final protected def service_name(service: SService) = service.serviceName

    final protected def service_object_name(service: SService): String =
      make_title(service.serviceName) + "Service"

    final protected def operation_name(op: SMethod): String = op.name.name

    final protected def operation_object_name(op: SMethod): String = make_title(operation_name(op)) + "Operation"

    final protected def action_class_name(op: SMethod): String = {
      val actionclass = op.descriptor.kind match {
        case SMethod.Kind.Query => "Query"
        case SMethod.Kind.Command => "Command"
      }
      make_title(operation_name(op)) + actionclass
    }

    final protected def action_call_class_name(op: SMethod): String =
      make_title(operation_name(op)) + "ActionCall"

    final protected def typename_relative_name(p: TypeName): String = {
      p match {
        case m: TypeName.Structured => {
          m.fullName
        }
        case TypeName.Plain(pkg, name, _) => _relative_plain_name(pkg, name)
        case TypeName.Container(container, containee) =>
          s"${typename_relative_name(container)}[${typename_relative_name(containee)}]"
        case TypeName.Function(in, out) =>
          s"${typename_relative_name(in)} => ${typename_relative_name(out)}"
        case _ => p.name
      }
    }

    private def _relative_plain_name(pkg: PackageName, name: String): String = {
      if (!_is_component_subpackage(pkg))
        if (_is_entity_family_package(pkg))
          s"_root_.${pkg.name}.$name"
        else
          name
      else {
        val relativesegments = _relative_package_segments(pkg)
        if (relativesegments.isEmpty)
          name
        // Keep entity-family references absolute to avoid collisions with
        // local parameter names such as `entity` and imported CNCF symbols.
        else if (
          relativesegments.head == "entity" ||
          relativesegments.head == "aggregate" ||
          relativesegments.head == "view"
        )
          s"_root_.${pkg.name}.$name"
        else
          s"${relativesegments.mkString(".")}.$name"
      }
    }

    private def _is_entity_family_package(pkg: PackageName): Boolean = {
      val segments = _package_segments(pkg)
      segments.contains("entity") || segments.contains("aggregate") || segments.contains("view")
    }

    private def _relative_package_segments(pkg: PackageName): Vector[String] = {
      val target = _package_segments(pkg)
      val base = _package_segments(component_packagename)
      val shared = target.zip(base).takeWhile { case (x, y) => x == y }.length
      target.drop(shared)
    }

    // true when `pkg` is equal to or lives below the component package
    private def _is_component_subpackage(pkg: PackageName): Boolean = {
      val target = _package_segments(pkg)
      val base = _package_segments(component_packagename)
      base.isEmpty || (
        target.length >= base.length && target.take(base.length) == base
      )
    }

    private def _package_segments(pkg: PackageName): Vector[String] =
      if (pkg.name.isEmpty) Vector.empty
      else pkg.name.split('.').toVector

    final protected def make_title(s: String) = {
      val raw = StringUtils.makeTitle(s)
      if (raw.length <= ScalaModel.MAX_GENERATED_NAME_LENGTH)
        raw
      else
        RAISE.syntaxErrorFault(s"Generated Scala name exceeds ${ScalaModel.MAX_GENERATED_NAME_LENGTH} characters: ${raw.length}")
    }
  }
}

/** Literal semantic prose for the ordinary ScalaDoc renderer, never executable source. */
object SemanticScaladoc {
  def text(description: org.smartdox.Description): Option[String] =
    Option(description.content.toText()).map(_.trim).filter(_.nonEmpty).
      orElse(Option(description.summary.toText()).map(_.trim).filter(_.nonEmpty))

  def lines(
    description: Option[String],
    parameters: Vector[(String, Option[String])] = Vector.empty,
    attributes: Vector[(String, Option[String])] = Vector.empty
  ): Vector[String] = {
    val prose = description.map(_.trim).filter(_.nonEmpty).toVector
    val params = parameters.flatMap { case (name, text) =>
      text.map(_.trim).filter(_.nonEmpty).map(name -> _)
    }
    val attrs = attributes.flatMap { case (name, text) =>
      text.map(_.trim).filter(_.nonEmpty).map(x => name + ": " + x)
    }
    if (prose.isEmpty && params.isEmpty && attrs.isEmpty) Vector.empty
    else {
      val body = (prose ++ attrs).flatMap(x => _literal(x).split("\n", -1).toVector)
      Vector("/**") ++ body.map(" * " + _) ++ params.flatMap { case (name, text) =>
        val ls = _literal(text).split("\n", -1).toVector
        Vector(" * @param " + name + " " + ls.head) ++ ls.tail.map(" * " + _)
      } ++ Vector(" */")
    }
  }

  private def _literal(text: String): String = "<pre>" + text.flatMap {
    case '&' => "&amp;"
    case '<' => "&lt;"
    case '>' => "&gt;"
    // Numeric entities protect comment delimiters, Unicode escapes and markup/tag syntax.
    case c if "/\\*@{}[]`".contains(c) => "&#" + c.toInt + ";"
    case c => c.toString
  }.replace("\r\n", "\n").replace("\r", "\n") + "</pre>"
}
