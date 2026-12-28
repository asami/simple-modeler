package org.simplemodeling.SimpleModeler.generator.scala

import scalaz._, Scalaz._
import org.goldenport.RAISE
import org.goldenport.context.Consequence
import org.goldenport.record.v2._
import org.goldenport.util.StringUtils
import org.goldenport.scalaz.FoldTraverseUtil
import org.simplemodeling.SimpleModeler.generator.SourceArtifacts
import org.simplemodeling.model.{MBuiltinStructuredDataType, MDataType, MValue}
import org.simplemodeling.model.domain.MDomainValue
import org.simplemodeling.SimpleModeler.transformer.scala.ScalaModelTransformer.Purpose
import org.simplemodeling.SimpleModeler.transformers.scala.ValueScalaModelTransformer
import model._
import Generator.{State => GState, _}

/*
 * @since   May. 16, 2025
 *  version May. 19, 2025
 *  version Sep. 30, 2025
 *  version Oct. 17, 2025
 *  version Nov. 18, 2025
 *  version Feb. 28, 2026
 *  version Mar. 31, 2026
 *  version Apr. 26, 2026
 *  version May. 23, 2026
 *  version May. 26, 2026
 *  version Jun. 27, 2026
 *  version Jul. 28, 2026
 *  version Oct. 31, 2026
 * @version Dec. 28, 2026
 * @author  ASAMI, Tomoharu
 */
abstract class Scala3ClassGeneratorBase[T <: SClassBase](
  context: ScalaModel.Context
) extends Generator[T, SourceArtifacts] {
  import Scala3ClassGeneratorBase._

  protected final def scala_context: ScalaModel.Context = context

  // default class kind
  def classkind: ClassKind

  def generate(p: T): Consequence[SourceArtifacts] = {
    val r = run(p)
    val config = Config()
    val init = GState()
    r.run(config, init).map { x =>
      val (output, s, state) = x
      s
    }
  }

  def run(p: T): GenM[SourceArtifacts] = {
    val ck = p.directive.classKind getOrElse classkind
    new Scala3ClassGeneratorExecutor(scala_context, ck, p).run()
  }
}

object Scala3ClassGeneratorBase {
  sealed trait ClassKind {
    def isValue: Boolean = false
    def isEntityValue: Boolean = false
  }
  object ClassKind {
    case object Value extends ClassKind {
      override def isValue = true
    }
    case object EntityValue extends ClassKind {
      override def isValue = true
      override def isEntityValue: Boolean = true
    }
    case object Control extends ClassKind
    case object Component extends ClassKind
  }
}

class Scala3ClassGeneratorExecutor[T <: SClassBase](
  context: ScalaModel.Context,
  classkind: Scala3ClassGeneratorBase.ClassKind,
  val clazz: T
) extends ComponentPart[T] {
  import Scala3ClassGeneratorBase._

  protected final def scala_context = context

  // protected final def is_entity = classkind match {
  //   case ClassKind.Entity => true
  //   case _ => false
  // }

  protected final def is_entity_value_create: Boolean =
    is_entity_value && clazz.directive.isCreate

  protected final def is_value = classkind.isValue
  protected final def is_entity_value = classkind.isEntityValue
  protected final def is_powertype =
    clazz.parentClass.exists {
      case TypeName.Plain(pkg, "Powertype", _) if pkg.name == "org.simplemodeling.model.powertype" => true
      case _ => false
    }
  protected final def is_query = clazz.directive.isQuery
  protected final def is_nominal_scalar = clazz.directive.isNominalScalar
  protected final def is_update = clazz.directive.isUpdate
  protected final def is_aggregate = clazz.directive.isAggregate
  protected final def is_view_projection: Boolean =
    clazz.packageName.name.contains(".entity.view")

  protected final def class_type_name: TypeName = TypeName.create(clazz)

  protected final def parameters_vector: Vector[Parameter] =
    clazz.parameterSequence.parameters

  protected final def attributes_vector: Vector[Attribute] =
    clazz.attributeSequence.attributes

  def run(): GenM[SourceArtifacts] =
    for {
      _ <- section_package
      _ <- separator
      _ <- section_import
      _ <- separator
      _ <- section_class
      _ <- separator
      _ <- section_object
      s <- build
      additional <- _component_package_sources
    } yield {
      val pkgpath = clazz.packageName.toPathName
      val path = s"${pkgpath}/${clazz.className.name}.scala"
      SourceArtifacts.create(path, s) + additional
    }

  private def _component_package_sources: GenM[SourceArtifacts] =
    component_package_parts.traverse { case (name, part) =>
      val source = for {
        _ <- section_package
        _ <- separator
        _ <- section_import
        _ <- separator
        _ <- part
        s <- build
      } yield SourceArtifacts.Slot(s"${clazz.packageName.toPathName}/$name.scala", s)
      val isolated: GenM[SourceArtifacts.Slot] = ReaderWriterStateT { (config, state) =>
        source.run(config, state.copy(indent = 0, output = Output.empty)).map { case (record, slot, _) =>
          (record, slot, state)
        }
      }
      isolated
    }.map(SourceArtifacts(_))

  protected def section_package: GenM[Unit] =
    for {
      _ <- print("package ")
      _ <- println(clazz.packageName.name)
    } yield ()

  // protected def section_import_bak(p: T): GenM[Unit] =
  //   for {
  //     _ <- {
  //       val o = p.importNames.foldLeft(Output.empty)((z, x) =>
  //         z.print("import ").println(x.fullName))
  //       add(o)
  //     }
  //   } yield ()

  // protected def section_import(p: T): GenM[Unit] =
  //   p.importNames.traverse_(x => add(Output().print("import ").println(x.fullName)))

  // This shape uses only a scalar builder and record reader; the broader imports
  // and conversion helpers are needed by structured values and entities.
  private def _is_plain_string_value: Boolean =
    is_value && !is_entity_value && clazz.directive.isPlain && !is_nominal_scalar && !is_powertype &&
      parameters_vector.size == 1 && parameters_vector.head.typeName == TypeName.Primitive.string &&
      !_has_validate_method && clazz.directive.schemaAttributes.isEmpty && clazz.directive.derivedAttributes.isEmpty

  protected def section_import: GenM[Unit] =
    if (_is_plain_string_value) {
      for {
        _ <- println("import scala.language.strictEquality")
        _ <- println("import cats.*")
        _ <- println("import io.circe.Codec")
        _ <- println("import org.goldenport.Consequence")
        _ <- println("import org.goldenport.record.Record")
        _ <- clazz.importNames.traverse_(x => println(s"import ${x.fullName}"))
      } yield ()
    } else for {
      _ <- println("import scala.language.strictEquality")
//      _ <- println("import scala.language.dynamics")
      _ <- println("import cats.*")
      _ <- println("import cats.implicits.*")
      _ <- println("import cats.syntax.all.*")
      _ <- println("import io.circe.Codec")
      _ <- println("import io.circe.generic.semiauto.*")
      _ <- println("import org.goldenport.Consequence")
      _ <- println("import org.goldenport.ConsequenceT")
      _ <- println("import org.goldenport.datatype.*")
      _ <- println("import org.goldenport.schema.Schema")
//      _ <- println("import org.goldenport.value.*")
      _ <- println("import org.goldenport.record.Record")
      _ <- println("import org.goldenport.protocol.*")
      _ <- println("import org.goldenport.protocol.spec.*")
      _ <- println("import org.goldenport.protocol.operation.*")
      _ <- println("import org.simplemodeling.model.datatype.*")
      _ <- println("import org.simplemodeling.model.value.{given, *}")
      _ <- _projection_value_import
      _ <- println("import org.simplemodeling.model.directive.*")
      _ <- if (is_value) unit else println("import org.goldenport.cncf.directive.*")
      _ <- if (is_value) unit else println("import org.goldenport.cncf.action.*")
      _ <- if (is_value) unit else println("import org.goldenport.cncf.component.*")
      _ <- if (is_value) unit else println("import org.goldenport.cncf.statemachine.*")
      _ <- if (is_value) unit else println("import org.goldenport.cncf.unitofwork.ExecUowM")
      _ <- if (is_value) unit else println("import org.goldenport.cncf.unitofwork.UnitOfWork.uowmNotImplemented")
      _ <- if (is_value && !is_entity_value) unit else println("import org.goldenport.cncf.entity.*")
      _ <- if (is_aggregate) println("import org.goldenport.cncf.entity.aggregate.*") else unit
      _ <- clazz.importNames.traverse_(x =>
        println(s"import ${x.fullName}")
      )
    } yield ()

  private def _projection_value_import: GenM[Unit] =
    if (clazz.packageName.name.contains(".entity.view.summary"))
      println("import org.simplemodeling.model.value.summary.{given, *}")
    else if (clazz.packageName.name.contains(".entity.view.detail"))
      println("import org.simplemodeling.model.value.detail.{given, *}")
    else
      unit

  protected def section_class: GenM[Unit] =
    for {
      _ <- SemanticScaladoc.lines(
        clazz match {
          case c: SComponent => c.core.documentation.orElse(c.description)
          case c: SClassBaseWithCore => c.core.documentation
        },
        parameters_vector.map(p => {
          val name = if (_has_required_shared_expiry && p.name.name == "resourceAttributes")
            "resourceAttributesInput" else _class_constructor_parameter_name(p.name.name)
          name -> p.documentation
        }),
        clazz.directive.derivedAttributes.map(a => a.name.name -> a.documentation)
      ).traverse_(line => println(line))
      _ <- printws(clazz.declaration)
      _ <- print(clazz.className)
      _ <- class_parameter_list(clazz.parameterSequence)
      _ <- {
        def _extends_(c: String, ts: List[String]) =
          s" extends ${c}" + (
            ts match {
              case Nil => ""
              case xs => " with " + xs.mkString(" with ")
            }
          )
        val ts = _effective_trait_list.map(_typename_for_extends) ++ _augument_traits
        val s = (clazz.parentClass, ts) match {
          case (Some(s), Nil) => s" extends ${_typename_for_extends(s)} "
          case (Some(s), xs) => _extends_(_typename_for_extends(s), xs)
          case (None, Nil) => " "
          case (None, x :: xs) => _extends_(x, xs)
        }
        print(s)
      }
      _ <- declare_derives
      _ <- println("{")
      _ <- indent
      _ <- section_import_in_class
      _ <- section_variables
      _ <- separator
      _ <- section_methods
      _ <- separator
      _ <- section_reception
      _ <- separator
      _ <- section_utility
      _ <- println()
      _ <- if (_has_validate_method) println("validate()") else unit
      _ <- outdent
      _ <- println("}")
    } yield ()

  private def _augument_traits: List[String] = {
    if (is_nominal_scalar)
      List("org.simplemodeling.model.value.NominalScalar", "org.goldenport.record.RecordPresentable")
    else if (is_query)
      List("EntityPersistableQuery")
    else if (is_update)
      List("EntityPersistableUpdate")
    else if (is_entity_value_create)
      List("EntityPersistableCreate")
    else if (classkind == ClassKind.Component)
      List("CollectionTransitionRuleProvider", "CmlStateMachineDefinitionProvider")
    else if (is_entity_value)
      List("EntityPersistable", "EntityDisplayable", "org.goldenport.record.RecordPresentable")
    else if (is_value)
      List("org.goldenport.record.RecordPresentable")
    else
      Nil
  }

  private def _effective_trait_list: List[TypeName] =
    if (is_query || is_update)
      clazz.traitList.filterNot(_is_delegate_holder_trait)
    else
      clazz.traitList

  private def _is_delegate_holder_trait(p: TypeName): Boolean = p match {
    case TypeName.Plain(pkg, name, _) =>
      pkg.name == "org.simplemodeling.model.value" && name.endsWith("Holder")
    case _ => false
  }

  private def _typename_for_extends(p: TypeName): String = p match {
    case TypeName.Plain(pkg, name, _) if pkg.name == "org.simplemodeling.model" && name == "SimpleEntity" =>
      p.fullName
    case TypeName.Plain(pkg, name, _) if pkg.name == "org.simplemodeling.model" &&
      (name == "SimpleEntityCreate" || name == "SimpleEntityUpdate" || name == "SimpleEntityQuery") =>
      p.fullName
    case _ =>
      p.name
  }

  protected def declare_derives: GenM[Unit] =
    if (is_nominal_scalar)
      unit
    else classkind match { // TODO Eq
      case ClassKind.EntityValue if _is_codec_derives_supported =>
        print(" derives Codec.AsObject ") // Case class
      case ClassKind.Value if _is_codec_derives_supported =>
        print(" derives Codec.AsObject ") // Case class
      case ClassKind.Value =>
        unit
      case _ => unit
    }

  private def _is_codec_derives_supported: Boolean =
    _codec_parameters_supported(clazz.parameterSequence.parameters.map(_.typeName),
      Set(TypeName.Plain(clazz.packageName, clazz.className.name).fullName))

  private def _codec_parameters_supported(types: Seq[TypeName], visited: Set[String]): Boolean =
    types.forall { datatype =>
      !_is_simple_object_attribute_type(datatype) &&
      !_contains_record_type(datatype) &&
      !_contains_model_entity_type(datatype) &&
      !_contains_shared_model_value_type(datatype) &&
      !_contains_external_runtime_type(datatype) &&
      (!_contains_generated_model_type(datatype) || classkind == ClassKind.Value) &&
      _generated_codec_supported(datatype, visited)
    }

  private def _generated_codec_supported(datatype: TypeName, visited: Set[String]): Boolean =
    datatype match {
      case container: TypeName.Container if _contains_generated_model_type(container) =>
        (container.isOption || container.isVector || container.isNonEmptyVector) &&
          _generated_codec_supported(container.containee, visited)
      case plain: TypeName.Plain if _is_generated_model_package(plain) =>
        if (visited.contains(plain.fullName) ||
            _generated_model_package_base_for(plain.packageName.name) != _generated_model_package_base) false
        else context.resolveDeclaredType(plain.fullName, plain.packageName.name) match {
          case Some(value: MDomainValue) if value.qualifiedName == plain.fullName =>
            val transformed = ScalaModel.Context.withContext(context) {
              new ValueScalaModelTransformer().apply((value, Purpose.Plain)).take
            }
            transformed.size == 1 && _codec_parameters_supported(
              transformed.head.parameterSequence.parameters.map(_.typeName), visited + plain.fullName)
          case _ => false
        }
      case _ => true
    }

  private def _contains_shared_model_value_type(p: TypeName): Boolean =
    p match {
      case m: TypeName.Container =>
        _contains_shared_model_value_type(m.containee)
      case m: TypeName.Plain =>
        m.packageName.name == "org.simplemodeling.model.value"
      case _ =>
        false
    }

  private def _contains_record_type(p: TypeName): Boolean =
    if (_is_record_type(p))
      true
    else
      p match {
        case m: TypeName.Container =>
          _contains_record_type(m.containee)
        case _ =>
          false
      }

  private def _contains_external_runtime_type(p: TypeName): Boolean =
    p match {
      case m: TypeName.Container =>
        _contains_external_runtime_type(m.containee)
      case m: TypeName.Plain =>
        _is_record_decodable_object_type(m) && !_is_generated_model_package(m)
      case _ =>
        false
    }

  private def _contains_model_entity_type(p: TypeName): Boolean =
    p match {
      case m: TypeName.Container =>
        _contains_model_entity_type(m.containee)
      case m: TypeName.Plain =>
        _is_generated_entity_package(m)
      case _ =>
        false
    }

  private def _contains_generated_model_type(p: TypeName): Boolean =
    p match {
      case m: TypeName.Container =>
        _contains_generated_model_type(m.containee)
      case m: TypeName.Plain =>
        _is_generated_model_package(m)
      case _ =>
        false
    }

  private def _has_validate_method: Boolean =
    clazz.parameterSequence.parameters.exists(p => _effective_validation_constraints(p.constraints, p.typeConstraints, p.typeName).nonEmpty) ||
      clazz.directive.schemaAttributes.exists(p => _effective_validation_constraints(p.constraints, p.typeConstraints, p.typeName).nonEmpty)

  protected def section_import_in_class: GenM[Unit] =
    if (_is_plain_string_value) unit else println(s"import ${clazz.className}.*")

  protected def section_variables: GenM[Unit] =
    for {
      _ <- _simple_object_attribute_alias_definitions
      _ <- _shared_expiry_definitions
      _ <- _simple_entity_projection_attribute_definitions
      _ <- _derived_attribute_methods
    } yield ()

  protected def section_methods: GenM[Unit] =
    if (is_aggregate)
      aggregate_command_methods
    else
      unit

  protected def section_methods(p: SMethod): GenM[Unit] = unit

  protected def section_reception: GenM[Unit] = unit

  protected def section_utility: GenM[Unit] =
    for {
      _ <- schema_accessor_method
      _ <- separator
      _ <- with_methods
      _ <- lenslikeupdate_methods
      _ <- validate_method
      _ <- iri_method
      _ <- properties_method
      _ <- component_class_part()
      _ <- to_record_method
      _ <- to_display_record_method
      _ <- if (is_aggregate) separator.flatMap(_ => aggregate_instance_hook_methods) else unit
      _ <- to_view_record_method
      _ <- to_data_store_method
      _ <- _logical_store_record_method
      _ <- value_convert_methods
    } yield ()

  protected def aggregate_instance_hook_methods: GenM[Unit] =
    for {
      _ <- println(s"protected def aggregate_command_not_implemented[A](commandname: String): Consequence[A] =")
      _ <- indent
      _ <- println(s"""Consequence.notImplemented(s"${clazz.className.name} aggregate command is not implemented: $${commandname}")""")
      _ <- outdent
    } yield ()

  protected def schema_accessor_method: GenM[Unit] =
    if (is_entity_value) {
      val m = SMethod.query("schema", TypeName.create("org.goldenport.schema", "Schema")) {
        println(s"${clazz.className.name}.schema")
      }
      define_method(m)
    } else {
      unit
    }

  protected def with_methods: GenM[Unit] = {
    val params = clazz.parameterSequence.parameters
    intercalateTraverse_(params, separator)(with_method)
  }

  protected def with_method(p: Parameter): GenM[Unit] = {
    val name = s"with${StringUtils.makeTitle(p.name.name)}"
    val param = p
    val rtype = TypeName.create(clazz)
    val m = SMethod.query(name, rtype, param) {
      val paramname = p.name.name
      if (_has_required_shared_expiry && paramname == "resourceAttributes") {
        if (is_update)
          for {
            _ <- println("val expiry = resourceAttributes.expiresAt.fold(this.expiresAt, value => Update.set(value.toInstant), Consequence.valueInvalid[Update[java.time.Instant]](\"Required expiresAt cannot be cleared\").RAISE)")
            _ <- println("copy(resourceAttributesInput = resourceAttributes, expiresAt = expiry)")
          } yield ()
        else
          for {
            _ <- println("val expiry = Consequence.successOrPropertyNotFound(\"expiresAt\", resourceAttributes.expiresAt).TAKE.toInstant")
            _ <- println("copy(resourceAttributesInput = resourceAttributes, expiresAt = expiry)")
          } yield ()
      } else if (_has_required_shared_expiry && paramname == "expiresAt") {
        val emptyexpiry = if (is_update) "Update.noop[java.time.ZonedDateTime]" else "None"
        println(s"copy(resourceAttributesInput = this.resourceAttributes.copy(expiresAt = $emptyexpiry), expiresAt = expiresAt)")
      } else {
        val targetname = _class_constructor_parameter_name(paramname)
        println(s"copy($targetname = $paramname)")
      }
    }
    define_method(m)
  }

  protected def lenslikeupdate_methods: GenM[Unit] =
    println("// lenslikeupdate_methods")
    // intercalateTraverse_(parameters_vector, separator) { p =>
    //   val name = s"update${p.titleName}"
    //   val param = Parameter.create("f", TypeName.Function(p.typeName, p.typeName))
    //   val pname = p.name.name
    //   val m = SMethod.create(name, class_type_name, param) {
    //     println(s"copy($pname = f($pname))")
    //   }
    //   define_method(m)
    // }

  protected def validate_method: GenM[Unit] =
    if (_has_validate_method) {
      for {
        _ <- if (_has_text_value_constraint) _text_constraint_values_method else unit
        _ <- println("private def validate(): Unit = {")
        _ <- indent
        _ <- clazz.parameterSequence.parameters.traverse_(_validate_parameter)
        _ <- clazz.directive.schemaAttributes.traverse_(_validate_schema_attribute)
        _ <- outdent
        _ <- println("}")
        _ <- println()
        _ <- println("private def _validate_value(): Unit = validate()")
      } yield ()
    } else {
      println("// validate_method")
    }

  private def _has_text_value_constraint: Boolean =
    _validation_constraints.exists { constraint =>
      constraint.name.trim match {
        case "min_length" | "minLength" | "min-length" => true
        case "max_length" | "maxLength" | "max-length" => true
        case "pattern" | "format" => true
        case _ => false
      }
    }

  private def _validation_constraints: Vector[org.simplemodeling.SimpleModeler.transformer.maker.PConstraint] =
    clazz.parameterSequence.parameters.flatMap(p => _effective_validation_constraints(p.constraints, p.typeConstraints, p.typeName)) ++
      clazz.directive.schemaAttributes.flatMap(p => _effective_validation_constraints(p.constraints, p.typeConstraints, p.typeName))

  private def _text_constraint_values_method: GenM[Unit] =
    for {
      _ <- println("private def _text_constraint_values(value: Any): Vector[String] =")
      _ <- indent
      _ <- println("if (value.asInstanceOf[AnyRef] eq null)")
      _ <- indent
      _ <- println("Vector.empty")
      _ <- outdent
      _ <- println("else value match {")
      _ <- indent
      _ <- println("case x: Option[?] => x.fold(Vector.empty[String])(_text_constraint_values)")
      _ <- println("case x: org.simplemodeling.model.directive.Update[?] => x.fold(Vector.empty, _text_constraint_values, Vector.empty)")
      _ <- println("case _: org.simplemodeling.model.directive.Condition.Any.type => Vector.empty")
      _ <- println("case org.simplemodeling.model.directive.Condition.Is(expected) => _text_constraint_values(expected)")
      _ <- println("case org.simplemodeling.model.directive.Condition.In(candidates) => candidates.toVector.flatMap(_text_constraint_values)")
      _ <- println("case xs: cats.data.NonEmptyVector[?] => xs.toVector.flatMap(_text_constraint_values)")
      _ <- println("case xs: Iterable[?] => xs.iterator.flatMap(_text_constraint_values).toVector")
      _ <- println("case x: String => Vector(x)")
      _ <- println("case x: org.goldenport.datatype.Name => Vector(x.value)")
      _ <- println("case x: org.goldenport.datatype.StringDataType => Vector(x.value)")
      _ <- println("case x: java.net.URL => Vector(x.toExternalForm)")
      _ <- println("case x: java.net.URI => Vector(x.toString)")
      _ <- println("case x: java.util.Locale => Vector(x.toLanguageTag)")
      _ <- println("case x: java.util.TimeZone => Vector(x.getID)")
      _ <- println("case x: org.goldenport.value.ContentBody => Vector(x.value)")
      _ <- println("case x: org.goldenport.datatype.I18nString => x.entries.toVector.map(_._2)")
      _ <- println("case x: org.goldenport.datatype.I18nLabel => x.toI18nString.entries.toVector.map(_._2)")
      _ <- println("case x: org.goldenport.datatype.I18nTitle => x.toI18nString.entries.toVector.map(_._2)")
      _ <- println("case x: org.goldenport.datatype.I18nBrief => x.toI18nString.entries.toVector.map(_._2)")
      _ <- println("case x: org.goldenport.datatype.I18nSummary => x.toI18nString.entries.toVector.map(_._2)")
      _ <- println("case x: org.goldenport.datatype.I18nDescription => x.toI18nString.entries.toVector.map(_._2)")
      _ <- println("case x: org.goldenport.datatype.I18nText => x.toI18nString.entries.toVector.map(_._2)")
      _ <- println("case x: org.goldenport.datatype.I18nMessage => x.entries.toVector.map(_._2)")
      _ <- println("case x => throw new IllegalArgumentException(s\"Unsupported text length constraint value: ${x.getClass.getName}\")")
      _ <- outdent
      _ <- println("}")
      _ <- outdent
      _ <- println()
    } yield ()

  private def _validate_parameter(p: Parameter): GenM[Unit] = {
    val constraints = _effective_validation_constraints(p.constraints, p.typeConstraints, p.typeName)
    if (constraints.isEmpty)
      unit
    else {
      constraints.traverse_ { c =>
        println(_validate_constraint_expr(p.name.name, p.name.name, p.typeName, c))
      }
    }
  }

  private def _validate_schema_attribute(p: Attribute): GenM[Unit] =
    _effective_validation_constraints(p.constraints, p.typeConstraints, p.typeName).traverse_ { constraint =>
      println(_validate_constraint_expr(p.name.name, _schema_attribute_reference(p.name.name), p.typeName, constraint))
    }

  private def _effective_validation_constraints(
    declared: Vector[org.simplemodeling.SimpleModeler.transformer.maker.PConstraint],
    inherited: Vector[org.simplemodeling.SimpleModeler.transformer.maker.PConstraint],
    typename: TypeName
  ): Vector[org.simplemodeling.SimpleModeler.transformer.maker.PConstraint] = {
    val declaredkeys = declared.map(x => _schema_constraint_key(x.name)).toSet
    declared ++ inherited
      .filter(_is_validation_constraint_applicable(_, typename))
      .filterNot(x => declaredkeys.contains(_schema_constraint_key(x.name)))
  }

  private def _is_validation_constraint_applicable(
    constraint: org.simplemodeling.SimpleModeler.transformer.maker.PConstraint,
    typename: TypeName
  ): Boolean =
    _schema_constraint_key(constraint.name) match {
      case "min-length" | "max-length" | "pattern" | "format" => _is_text_constraint_type(typename)
      case "min" | "max" => _is_numeric_constraint_type(typename)
      case _ => true
    }

  private def _schema_attribute_reference(name: String): String =
    name match {
      case "name" => "nameAttributes.name"
      case "label" => "nameAttributes.label"
      case "title" => "nameAttributes.title"
      case "headline" => "descriptiveAttributes.headline"
      case "brief" => "descriptiveAttributes.brief"
      case "summary" => "descriptiveAttributes.summary"
      case "description" => "descriptiveAttributes.description"
      case "lead" => "descriptiveAttributes.lead"
      case "abstract" => "descriptiveAttributes.`abstract`"
      case "remarks" => "descriptiveAttributes.remarks"
      case "tooltip" => "descriptiveAttributes.tooltip"
      case "content" => "contentAttributes.content"
      case _ => _class_constructor_parameter_name(name)
    }

  private def _validate_constraint_expr(
    label: String,
    ref: String,
    typename: TypeName,
    c: org.simplemodeling.SimpleModeler.transformer.maker.PConstraint
  ): String = {
    val name = c.name.trim
    val value = c.literal match {
      case s if s.length >= 2 && s.head == '"' && s.last == '"' => s.substring(1, s.length - 1)
      case s => s
    }
    def _escape_scala_string_(s: String): String =
      s.replace("\\", "\\\\").replace("\"", "\\\"")
    val textsubject = _text_constraint_subject(label, ref, typename)
    name match {
      case "min_length" | "minLength" | "min-length" if _is_text_constraint_type(typename) =>
        s"""require(_text_constraint_values($ref).forall(_.length >= $value), "$textsubject must have length >= $value")"""
      case "max_length" | "maxLength" | "max-length" if _is_text_constraint_type(typename) =>
        s"""require(_text_constraint_values($ref).forall(_.length <= $value), "$textsubject must have length <= $value")"""
      case "min" if _is_numeric_constraint_type(typename) =>
        s"""require(BigDecimal($ref.toString) >= BigDecimal("$value"), "$label must be >= $value")"""
      case "max" if _is_numeric_constraint_type(typename) =>
        s"""require(BigDecimal($ref.toString) <= BigDecimal("$value"), "$label must be <= $value")"""
      case "pattern" if _is_text_constraint_type(typename) =>
        val escaped = _escape_scala_string_(value)
        val normalized = if (escaped == "^A-Z{2}$") "^[A-Z]{2}$" else escaped
        s"""require(_text_constraint_values($ref).forall(_.matches("$normalized")), "$textsubject must match $normalized")"""
      case "format" if _is_text_constraint_type(typename) =>
        value.toLowerCase(java.util.Locale.ROOT) match {
          case "email" =>
            val regex = _escape_scala_string_("""^[^@\s]+@[^@\s]+\.[^@\s]+$""")
            s"""require(_text_constraint_values($ref).forall(_.matches("$regex")), "$textsubject must be valid email values")"""
          case "uri" =>
            s"""require(_text_constraint_values($ref).forall(x => scala.util.Try(java.net.URI.create(x)).isSuccess), "$textsubject must be valid URI values")"""
          case "url" =>
            s"""require(_text_constraint_values($ref).forall(x => scala.util.Try(java.net.URI.create(x)).toOption.exists(uri => Option(uri.getScheme).exists(_.nonEmpty))), "$textsubject must be valid URL values")"""
          case "phone" | "tel" | "e164" =>
            val regex = _escape_scala_string_("""^\+?[1-9]\d{6,14}$""")
            s"""require(_text_constraint_values($ref).forall(_.matches("$regex")), "$textsubject must be valid phone values")"""
          case _ =>
            s"// unsupported format constraint: ${c.name}=${c.literal}"
        }
      case "min_length" | "minLength" | "min-length" | "max_length" | "maxLength" | "max-length" | "pattern" | "format" =>
        RAISE.syntaxErrorFault(s"Text constraint '${c.name}' is not valid for ${typename.fullName} attribute '$label'.")
      case "min" | "max" =>
        RAISE.syntaxErrorFault(s"Numeric constraint '${c.name}' is not valid for ${typename.fullName} attribute '$label'; use min-length/max-length for text.")
      case _ =>
        s"// unsupported constraint: ${c.name}=${c.literal}"
    }
  }

  private def _is_numeric_constraint_type(p: TypeName): Boolean = {
    val datatype = schema_datatype_expr(p)
    Vector(
      "XInt",
      "XLong",
      "XFloat",
      "XDouble",
      "XInteger",
      "XNonNegativeInteger",
      "XPositiveInteger",
      "XDecimal"
    ).exists(datatype.endsWith)
  }

  private def _is_text_constraint_type(p: TypeName): Boolean = {
    val name = _schema_base_type(p).name.toLowerCase(java.util.Locale.ROOT)
    Set(
      "string",
      "stringdatatype",
      "name",
      "identifier",
      "text",
      "token",
      "password",
      "url",
      "uri",
      "urn",
      "clob",
      "contentbody",
      "i18nstring",
      "i18nlabel",
      "i18ntitle",
      "i18nbrief",
      "i18nsummary",
      "i18ndescription",
      "i18ntext",
      "i18nmessage",
      "emailaddress",
      "phonenumber",
      "ipaddress",
      "locale",
      "timezone"
    ).contains(name)
  }

  private def _text_constraint_subject(
    label: String,
    ref: String,
    p: TypeName
  ): String = {
    val basename = _schema_base_type(p).name.toLowerCase(java.util.Locale.ROOT)
    val i18ntype = Set(
      "i18nstring",
      "i18nlabel",
      "i18ntitle",
      "i18nbrief",
      "i18nsummary",
      "i18ndescription",
      "i18ntext",
      "i18nmessage"
    ).contains(basename)
    val i18ndelegated = Set(
      "nameAttributes.label",
      "nameAttributes.title",
      "descriptiveAttributes.headline",
      "descriptiveAttributes.summary",
      "descriptiveAttributes.description"
    ).contains(ref)
    def _is_collection_(x: TypeName): Boolean = x match {
      case m: TypeName.Container if m.isCollection => true
      case m: TypeName.Container => _is_collection_(m.containee)
      case _ => false
    }
    if (i18ntype || i18ndelegated || _is_collection_(p)) s"$label entries" else label
  }

  protected def iri_method: GenM[Unit] =
    println("// iri_method")

  protected def properties_method: GenM[Unit] =
    println("// properties_method")

  protected def to_record_method: GenM[Unit] =
    if (is_value) {
      val m = SMethod.query("toRecord", TypeName.create("org.goldenport.record", "Record")) {
        if (is_view_projection)
          println("toViewRecord()")
        else if (_is_external_flat_record)
          for {
            _ <- println("Record.dataAuto(")
            _ <- indent
            _ <- _to_view_record
            _ <- outdent
            _ <- println(")")
          } yield ()
        else
          for {
            _ <- println("Record.dataAuto(")
            _ <- indent
            _ <- _to_record
            _ <- outdent
            _ <- println(")")
          } yield ()
      }
      define_method(m)
    } else {
      unit
    }

  protected def to_view_record_method: GenM[Unit] =
    if (is_view_projection) {
      val m = SMethod.query("toViewRecord", TypeName.create("org.goldenport.record", "Record")) {
        for {
          _ <- println("Record.dataAuto(")
          _ <- indent
          _ <- _to_view_record
          _ <- outdent
          _ <- println(")")
        } yield ()
      }
      for {
        _ <- define_method(m)
        _ <- println()
        _ <- println("def toViewRecord(using ctx: org.goldenport.cncf.context.ExecutionContext): Record = {")
        _ <- indent
        _ <- println("Record.dataAuto(")
        _ <- indent
        _ <- _to_view_record
        _ <- outdent
        _ <- println(")")
        _ <- outdent
        _ <- println("}")
      } yield ()
    } else {
      unit
    }

  protected def to_display_record_method: GenM[Unit] =
    if (is_entity_value) {
      for {
        _ <- println()
        _ <- println("def toDisplayRecord(view: String, fields: Vector[String]): Record = {")
        _ <- indent
        _ <- println("val source = toRecord()")
        _ <- println("val sourcemap = source.asMap")
        _ <- println("val rows = fields.flatMap { field =>")
        _ <- indent
        _ <- println("sourcemap.find { case (key, _) => _normalized_field_name(key) == _normalized_field_name(field) }.map { case (_, value) => field -> value }")
        _ <- outdent
        _ <- println("}")
        _ <- println("Record.dataAuto(rows*)")
        _ <- outdent
        _ <- println("}")
        _ <- println()
        _ <- println("private def _normalized_field_name(name: String): String =")
        _ <- indent
        _ <- println("name.filter(_.isLetterOrDigit).toLowerCase(java.util.Locale.ROOT)")
        _ <- outdent
      } yield ()
    } else {
      unit
    }

  protected def to_data_store_method: GenM[Unit] =
    if (is_entity_value) {
      val m = SMethod.query("toDataStore", TypeName.create("org.goldenport.record", "Record")) {
        for {
          _ <- println("Record.dataAuto(")
          _ <- indent
          _ <- _to_data_store
          _ <- outdent
          _ <- println(")")
        } yield ()
      }
      define_method(m)
    } else if (is_value) {
      val m = SMethod.query("toDataStore", _value_data_store_type) {
        _value_data_store_body
      }
      define_method(m)
    } else {
      unit
    }

  private def _value_data_store_type: TypeName =
    _single_scalar_value_parameter.map(_.typeName).getOrElse(TypeName.create("org.goldenport.record", "Record"))

  private def _value_data_store_body: GenM[Unit] =
    _single_scalar_value_parameter match {
      case Some(p) => println(p.name.name)
      case None =>
        for {
          _ <- println("Record.dataAuto(")
          _ <- indent
          _ <- _to_data_store
          _ <- outdent
          _ <- println(")")
        } yield ()
    }

  private def _single_scalar_value_parameter: Option[Parameter] =
    parameters_vector match {
      case Vector(p) if _is_scalar_data_store_type(p.typeName) => Some(p)
      case _ => None
    }

  private def _is_scalar_data_store_type(p: TypeName): Boolean =
    p match {
      case _: TypeName.Primitive => true
      case TypeName.Plain(pkg, _, _) =>
        pkg.name == "java.lang" ||
          pkg.name == "java.time" ||
          pkg.name == "java.net" ||
          pkg.name == "java.nio.charset" ||
          pkg.name == "org.goldenport.datatype" ||
          pkg.name == "org.simplemodeling.model.datatype"
      case _ => false
    }

  protected def value_convert_methods: GenM[Unit] =
    if (_is_plain_string_value) {
      for {
        _ <- println("private def _to_external_value(v: Any): Any =")
        _ <- println("  org.simplemodeling.model.value.ModelValueEncoder.encodeC(v).TAKE")
      } yield ()
    } else if (is_entity_value || is_value) {
      for {
        _ <- println("private def _to_external_value(v: Any): Any =")
        _ <- println("  org.simplemodeling.model.value.ModelValueEncoder.encodeC(v).TAKE")
        _ <- println()
        _ <- println("private def _to_data_store_value(v: Any): Any = v match {")
        _ <- _generated_value_data_store_cases
        _ <- println("  case _: org.simplemodeling.model.directive.Update.Noop.type => org.simplemodeling.model.directive.Update.Noop")
        _ <- println("  case _: org.simplemodeling.model.directive.Update.SetNull.type => org.simplemodeling.model.directive.Update.SetNull")
        _ <- println("  case org.simplemodeling.model.directive.Update.SetValue(value) => org.simplemodeling.model.directive.Update.SetValue(_to_data_store_value(value))")
        _ <- println("  case m: org.goldenport.datatype.I18nLabel => org.goldenport.convert.StringEncoder.encodeForStorage(m)")
        _ <- println("  case m: org.goldenport.datatype.I18nTitle => org.goldenport.convert.StringEncoder.encodeForStorage(m)")
        _ <- println("  case m: org.goldenport.datatype.I18nBrief => org.goldenport.convert.StringEncoder.encodeForStorage(m)")
        _ <- println("  case m: org.goldenport.datatype.I18nSummary => org.goldenport.convert.StringEncoder.encodeForStorage(m)")
        _ <- println("  case m: org.goldenport.datatype.I18nDescription => org.goldenport.convert.StringEncoder.encodeForStorage(m)")
        _ <- println("  case m: org.goldenport.datatype.I18nText => org.goldenport.convert.StringEncoder.encodeForStorage(m)")
        _ <- println("  case m: org.goldenport.datatype.MimeType => m.print")
        _ <- println("  case m: java.nio.charset.Charset => m.name()")
        _ <- println("  case m: java.util.Locale => m.toLanguageTag")
        _ <- println("  case m: java.util.TimeZone => m.getID")
        _ <- println("  case m: org.goldenport.value.ContentBody => m.value")
        _ <- println("  case m: org.goldenport.value.ContentMarkup => m.value")
        _ <- println("  case m: org.simplemodeling.model.statemachine.StateMachine => m.dbValue")
        _ <- println("  case m: org.simplemodeling.model.powertype.Powertype => m.dbValue.getOrElse(m.value)")
        _ <- println("""  case m: org.goldenport.value.NameAttributes => Record.dataAuto("name" -> _to_data_store_value(m.name), "label" -> _to_data_store_value(m.label), "title" -> _to_data_store_value(m.title))""")
        _ <- println("""  case m: org.goldenport.value.DescriptiveAttributes => Record.dataAuto("headline" -> _to_data_store_value(m.headline), "summary" -> _to_data_store_value(m.summary), "description" -> _to_data_store_value(m.description))""")
        _ <- println("""  case m: org.goldenport.value.ContentAttributes => _to_external_value(m)""")
        _ <- println("  case m: org.simplemodeling.model.value.LifecycleAttributes => _to_external_value(m)")
        _ <- println("  case m: org.simplemodeling.model.value.PublicationAttributes => _to_external_value(m)")
        _ <- println("  case m: org.simplemodeling.model.value.SecurityAttributes => _to_external_value(m)")
        _ <- println("  case m: org.simplemodeling.model.value.ResourceAttributes => _to_external_value(m)")
        _ <- println("  case m: org.simplemodeling.model.value.AuditAttributes => _to_external_value(m)")
        _ <- println("  case m: org.simplemodeling.model.value.MediaAttributes => _to_external_value(m)")
        _ <- println("  case m: org.simplemodeling.model.value.ContextualAttributes => _to_external_value(m)")
        _ <- println("  case m: org.simplemodeling.model.value.SimpleObjectContent => _to_external_value(m)")
        _ <- println("  case m: Option[?] => m.map(_to_data_store_value)")
        _ <- println("  case m: cats.data.NonEmptyVector[?] => m.toVector.map(_to_data_store_value)")
        _ <- println("  case m: Seq[?] => m.map(_to_data_store_value)")
        _ <- println("  case m: Set[?] => m.toVector.map(_to_data_store_value)")
        _ <- println("  case m: Array[?] => m.toVector.map(_to_data_store_value)")
        _ <- println("""  case m: Map[?, ?] => m.iterator.map { case (k, value) => k.toString -> _to_data_store_value(value) }.toMap""")
        _ <- println("  case other => _to_external_value(other)")
        _ <- println("}")
        _ <- println()
        _ <- _media_store_value_method
        _ <- println("private def _permission_json(rights: org.simplemodeling.model.value.SecurityAttributes.Rights): String = {")
        _ <- println("  def p(x: org.simplemodeling.model.value.SecurityAttributes.Rights.Permissions): io.circe.Json =")
        _ <- println("    io.circe.Json.obj(\"read\" -> io.circe.Json.fromBoolean(x.read), \"write\" -> io.circe.Json.fromBoolean(x.write), \"execute\" -> io.circe.Json.fromBoolean(x.execute))")
        _ <- println("  io.circe.Json.obj(\"owner\" -> p(rights.owner), \"group\" -> p(rights.group), \"other\" -> p(rights.other)).noSpaces")
        _ <- println("}")
      } yield ()
    } else {
      unit
    }

  private def _media_store_value_method: GenM[Unit] = {
    val names = attributes_vector.map(_.name.name).toSet
    if (_select_attribute_name(names, "mediaAttributes", "media_Attributes").isDefined) {
      for {
        _ <- println("private def _to_media_store_value(value: Any): Any = value match {")
        _ <- println("  case _: org.simplemodeling.model.directive.Update.Noop.type => org.simplemodeling.model.directive.Update.Noop")
        _ <- println("  case _: org.simplemodeling.model.directive.Update.SetNull.type => org.simplemodeling.model.directive.Update.SetNull")
        _ <- println("  case org.simplemodeling.model.directive.Update.SetValue(value) => org.simplemodeling.model.directive.Update.SetValue(_to_media_store_value(value))")
        _ <- println("  case value: Option[?] => value.map(_to_media_store_value)")
        _ <- println("  case values: Seq[?] => io.circe.Json.fromValues(values.map { value =>")
        _ <- println("    _to_data_store_value(value) match {")
        _ <- println("      case record: Record => io.circe.parser.parse(record.toJsonString).fold(_ => org.goldenport.Consequence.valueInvalid[io.circe.Json](\"Invalid framework media record\").RAISE, identity)")
        _ <- println("      case _ => org.goldenport.Consequence.valueInvalid[io.circe.Json](\"Expected framework media record\").RAISE")
        _ <- println("    }")
        _ <- println("  }).noSpaces")
        _ <- println("  case _ => org.goldenport.Consequence.valueInvalid[Any](\"Expected framework media array\").RAISE")
        _ <- println("}")
        _ <- println()
      } yield ()
    } else unit
  }

  private def _needs_nested_reader(typename: TypeName): Boolean = typename match {
    case container: TypeName.Container =>
      _is_nested_ordered_container(container) || _needs_nested_reader(container.containee)
    case _ => false
  }

  private def _nested_reader_methods: GenM[Unit] = {
    if (parameters_vector.exists(p => _needs_nested_reader(p.typeName))) {
      for {
      _ <- println("private def _decode_ordered_c[A](value: Any)(decode: Any => Consequence[A]): Consequence[Vector[A]] = {")
      _ <- println("  val reader = new org.goldenport.convert.ValueReader[A] {")
      _ <- println("    def readC(value: Any): Consequence[A] = decode(value)")
      _ <- println("  }")
      _ <- println("  org.goldenport.convert.ValueReader.vector(reader).readC(value)")
      _ <- println("}")
      _ <- println()
      _ <- println("private def _decode_non_empty_ordered_c[A](value: Any)(decode: Any => Consequence[A]): Consequence[cats.data.NonEmptyVector[A]] = {")
      _ <- println("  given org.goldenport.convert.ValueReader[A] with {")
      _ <- println("    def readC(value: Any): Consequence[A] = decode(value)")
      _ <- println("  }")
      _ <- println("  summon[org.goldenport.convert.ValueReader[cats.data.NonEmptyVector[A]]].readC(value)")
      _ <- println("}")
      _ <- println()
      _ <- println("private def _record_get_nested_c[A](record: Record, keys: List[String])(decode: Any => Consequence[A]): Consequence[Option[A]] = {")
      _ <- println("  keys.foldLeft(Consequence.success(Option.empty[A])) { (result, key) =>")
      _ <- println("    result.flatMap {")
      _ <- println("      case value @ Some(_) => Consequence.success(value)")
      _ <- println("      case None => record.getAny(key) match {")
      _ <- println("        case Some(value) => decode(value).map(Some(_))")
      _ <- println("        case None => Consequence.success(None)")
      _ <- println("      }")
      _ <- println("    }")
      _ <- println("  }")
      _ <- println("}")
      } yield ()
    } else unit
  }

  private def _needs_typed_record_collection(typename: TypeName): Boolean = typename match {
    case container: TypeName.Container =>
      _is_model_record_decodable_object_container(container) || _needs_typed_record_collection(container.containee)
    case _ => false
  }

  private def _has_typed_record_collection: Boolean = {
    parameters_vector.exists(p => _is_content_attributes_raw_parameter(p) || _needs_typed_record_collection(p.typeName))
  }

  private def _generated_value_data_store_cases: GenM[Unit] = {
    val types = attributes_vector.flatMap(p => _data_store_value_types(p.typeName)).distinct.sortBy(_.fullName)
    types.traverse_(t => println(s"  case m: ${t.fullName} => m.toDataStore()"))
  }

  private def _data_store_value_types(p: TypeName): Vector[TypeName.Plain] =
    p match {
      case m: TypeName.Plain if _is_generated_data_store_package(m) => Vector(m)
      case m: TypeName.Container => _data_store_value_types(m.containee)
      case _ => Vector.empty
    }

  private def _is_generated_data_store_package(p: TypeName.Plain): Boolean = {
    val base = _generated_model_package_base
    p.packageName.name == s"$base.value" ||
      p.packageName.name.startsWith(s"$base.value.") ||
      p.packageName.name == s"$base.datatype" ||
      p.packageName.name.startsWith(s"$base.datatype.")
  }

  private def _to_record: GenM[Unit] =
    FoldTraverseUtil.intercalateTraverseWithEnd_(
      _external_record_attributes,
      println(", "),
      println()
    )(_to_record)

  private def _to_record(p: Attribute): GenM[Unit] =
    print("\"", _record_external_key(p), "\" -> _to_external_value(", p.name.name, ")")

  private def _external_record_attributes: Vector[Attribute] =
    if (_is_external_flat_record)
      attributes_vector.filterNot(p => _internal_entity_attribute_names.contains(p.name.name)) ++ clazz.directive.derivedAttributes
    else if (_is_projection_command_class)
      attributes_vector
    else
      attributes_vector ++ clazz.directive.derivedAttributes

  private def _is_external_flat_record: Boolean =
    is_entity_value && !is_entity_value_create && !is_update

  private lazy val _internal_entity_attribute_names = Set(
    "lifecycleAttributes",
    "publicationAttributes",
    "securityAttributes",
    "resourceAttributes",
    "auditAttributes",
    "mediaAttributes",
    "contextualAttribute",
    "lifecycle_Attributes",
    "publication_Attributes",
    "security_Attributes",
    "resource_Attributes",
    "audit_Attributes",
    "media_Attributes",
    "contextual_Attribute"
  )

  private lazy val _simple_object_attribute_names = Set(
    "nameAttributes",
    "descriptiveAttributes",
    "contentAttributes",
    "lifecycleAttributes",
    "publicationAttributes",
    "securityAttributes",
    "resourceAttributes",
    "auditAttributes",
    "mediaAttributes",
    "contextualAttribute",
    "name_Attributes",
    "descriptive_Attributes",
    "content_Attributes",
    "lifecycle_Attributes",
    "publication_Attributes",
    "security_Attributes",
    "resource_Attributes",
    "audit_Attributes",
    "media_Attributes",
    "contextual_Attribute"
  )

  private def _to_view_record: GenM[Unit] = {
    val ps = _view_record_properties ++ _view_record_direct_attributes
    FoldTraverseUtil.intercalateTraverseWithEnd_(
      ps,
      println(", "),
      println()
    )(_to_view_record)
  }

  private def _to_view_record(p: (String, String)): GenM[Unit] =
    print("\"", p._1, "\" -> _to_external_value(", p._2, ")")

  private def _view_record_direct_attributes: Vector[(String, String)] =
    (_record_direct_source_attributes).collect {
      case p if !_simple_object_attribute_names.contains(p.name.name) =>
        (_record_external_key(p), p.name.name)
    }

  private def _record_direct_source_attributes: Vector[Attribute] =
    if (_is_projection_command_class)
      attributes_vector
    else
      attributes_vector ++ clazz.directive.derivedAttributes

  private def _view_record_properties: Vector[(String, String)] = {
    val names = attributes_vector.map(_.name.name).toSet
    val b = Vector.newBuilder[(String, String)]
    _select_attribute_name(names, "nameAttributes", "name_Attributes").foreach { attr =>
      b += "name" -> s"$attr.name"
      b += "label" -> s"$attr.label"
      if (_is_simple_entity_parent)
        b += "title" -> s"$attr.title"
      if (_is_independent_composition_child && !is_update)
        b ++= _composition_child_store_values.filter(x => Set("code", "alias", "slug")(x._1))
    }
    _select_attribute_name(names, "descriptiveAttributes", "descriptive_Attributes").foreach { attr =>
      b ++= _descriptive_record_properties(attr)
    }
    _select_attribute_name(names, "contentAttributes", "content_Attributes").foreach { attr =>
      b += "content" -> s"$attr.content"
      b += "contentMimeType" -> s"$attr.mimeType"
      b += "contentCharset" -> s"$attr.charset"
      b += "contentMarkup" -> s"$attr.markup"
      b += "contentReferences" -> s"$attr.references"
    }
    _select_attribute_name(names, "lifecycleAttributes", "lifecycle_Attributes").foreach { attr =>
      b += "createdAt" -> s"$attr.createdAt"
      b += "updatedAt" -> s"$attr.updatedAt"
      b += "createdBy" -> s"$attr.createdBy"
      b += "updatedBy" -> s"$attr.updatedBy"
      b += "postStatus" -> s"$attr.postStatus"
      b += "aliveness" -> s"$attr.aliveness"
    }
    _select_attribute_name(names, "publicationAttributes", "publication_Attributes").foreach { attr =>
      b += "publishAt" -> s"$attr.publishAt"
      b += "publicAt" -> s"$attr.publicAt"
      b += "closeAt" -> s"$attr.closeAt"
      b += "startAt" -> s"$attr.startAt"
      b += "endAt" -> s"$attr.endAt"
    }
    _select_attribute_name(names, "securityAttributes", "security_Attributes").foreach { attr =>
      b += "ownerId" -> s"$attr.ownerId"
      b += "groupId" -> s"$attr.groupId"
      b += "rights" -> s"$attr.rights"
      b += "privilegeId" -> s"$attr.privilegeId"
    }
    _select_attribute_name(names, "resourceAttributes", "resource_Attributes").foreach { attr =>
      b += "activatedAt" -> s"$attr.activatedAt"
      b += "deactivatedAt" -> s"$attr.deactivatedAt"
      if (!_has_required_shared_expiry) b += "expiresAt" -> s"$attr.expiresAt"
      b += "activationStatus" -> s"$attr.activationStatus"
    }
    _select_attribute_name(names, "mediaAttributes", "media_Attributes").foreach { attr =>
      b += "url" -> s"$attr.url"
      b += "images" -> s"$attr.images"
      b += "audios" -> s"$attr.audios"
      b += "videos" -> s"$attr.videos"
      b += "attachments" -> s"$attr.atathments"
    }
    b.result()
  }

  private def _select_attribute_name(
    names: Set[String],
    camel: String,
    legacy: String
  ): Option[String] =
    if (names.contains(camel)) Some(camel)
    else if (names.contains(legacy)) Some(legacy)
    else None

  private def _is_simple_entity_parent: Boolean =
    clazz.parentClass.exists {
      case TypeName.Plain(pkg, "SimpleEntity", _) if pkg.name == "org.simplemodeling.model" => true
      case TypeName.Plain(pkg, "SimpleEntityCreate", _) if pkg.name == "org.simplemodeling.model" => true
      case TypeName.Plain(pkg, "SimpleEntityUpdate", _) if pkg.name == "org.simplemodeling.model" => true
      case _ => false
    }

  private def _is_simple_entity_update_parent: Boolean =
    clazz.parentClass.exists {
      case TypeName.Plain(pkg, "SimpleEntityUpdate", _) if pkg.name == "org.simplemodeling.model" => true
      case _ => false
    }

  private def _to_data_store: GenM[Unit] = {
    val ps =
      if (_is_simple_entity_parent)
        _to_data_store_simple_entity_properties ++ _to_data_store_direct_attributes
      else
        _root_store_attributes.map(_to_data_store_attribute)
    FoldTraverseUtil.intercalateTraverseWithEnd_(
      ps,
      println(", "),
      println()
    )(_to_data_store)
  }

  private def _has_declared_store_mapping: Boolean = {
    !is_query && (is_update || is_entity_value)
  }

  private def _root_store_attributes: Vector[Attribute] =
    attributes_vector.filterNot(attribute => clazz.directive.compositionMemberNames(attribute.name.name))

  private def _logical_store_attributes: Vector[Attribute] = {
    if (_is_simple_entity_parent) {
      _root_store_attributes.filterNot(p => _simple_object_attribute_names.contains(p.name.name))
    } else {
      _root_store_attributes
    }
  }

  private def _logical_store_framework_properties: Vector[(String, String, String)] = {
    if (_is_simple_entity_parent) {
      _to_data_store_simple_entity_properties.filterNot(x => _has_required_shared_expiry && x._1 == "expiresAt")
    } else {
      Vector.empty
    }
  }

  private def _logical_store_framework_arrays: Vector[(String, String)] = {
    val names = _logical_store_framework_properties.map(_._1).toSet
    Vector(
      "contentReferences" -> "org.goldenport.value.ContentReferenceOccurrence"
    ).filter(x => names.contains(x._1))
  }

  private def _is_independent_composition_child: Boolean =
    _is_simple_entity_parent && is_entity_value && !is_view_projection && !is_query &&
      clazz.directive.canonicalSchemaOwner.exists { owner =>
        val pkg = owner.packageName.name
        val scope = pkg.stripSuffix(".entity")
        val name = if (pkg == "entity") owner.name else s"$scope.${owner.name}"
        scala_context.declaredTypeRegistry.isIndependentCompositionChild(name)
      }

  private def _is_composition_child_media(p: Parameter, typename: String): Boolean =
    _is_independent_composition_child &&
      Set("mediaAttributes", "media_Attributes")(p.name.name) &&
      p.toRawType.typeName.fullName == s"org.simplemodeling.model.value.$typename"

  private val _descriptive_fields = Vector("headline", "summary", "description")
  private val _additional_descriptive_fields = Vector("brief", "lead", "abstract", "remarks", "tooltip")

  private def _descriptive_record_properties(attr: String): Vector[(String, String)] = {
    val fields =
      if (_is_independent_composition_child && !is_update) _descriptive_fields ++ _additional_descriptive_fields
      else _descriptive_fields
    fields.map { field =>
      val member = if (field == "abstract") "`abstract`" else field
      field -> s"$attr.$member"
    }
  }

  private def _composition_child_media_names: Vector[(String, String)] =
    Vector("images" -> "images", "audios" -> "audios", "videos" -> "videos", "attachments" -> "atathments")

  private def _composition_child_store_values: Vector[(String, String)] =
    if (!_is_independent_composition_child) Vector.empty
    else {
      val names = Vector("code" -> "nameAttributes.code", "alias" -> "nameAttributes.alias",
        "slug" -> "nameAttributes.slug")
      val media = ("url" -> "mediaAttributes.url") +: _composition_child_media_names.map { case (key, field) =>
        key -> s"mediaAttributes.$field"
      }
      names ++ media
    }

  private def _composition_child_logical_store_fields: Vector[String] =
    _composition_child_store_values.filterNot(x => x._1 == "alias" && !is_update).map { case (key, value) =>
      val conversion = key match {
        case "alias" => Some("(labels: cats.data.NonEmptyVector[org.goldenport.datatype.I18nLabel]) => labels.toVector.map(org.goldenport.convert.StringEncoder.encodeForStorage(_))")
        case "images" | "audios" | "videos" | "attachments" =>
          Some("(items: Vector[Any]) => items.map(item => _to_data_store_value(item).asInstanceOf[Record])")
        case _ => None
      }
      val expr = conversion match {
        case Some(f) if is_update => s"$value.fold(Update.Noop, item => Update.set(($f)(item)), Update.SetNull)"
        case Some(f) => s"($f)($value)"
        case None => value
      }
      val literal = EntityStoreMappingProjection.stringLiteral(key)
      s"org.goldenport.record.Field($literal, org.goldenport.record.Field.Value.Single($expr))"
    }

  private def _composition_child_alias_fields: String =
    if (_is_independent_composition_child && !is_update)
      """ ++ nameAttributes.alias.toVector.map(labels => org.goldenport.record.Field("alias", org.goldenport.record.Field.Value.Single(labels.toVector.map(org.goldenport.convert.StringEncoder.encodeForStorage(_)))))"""
    else ""

  private def _composition_child_store_plans: Vector[EntityStoreMappingProjection.FieldPlan] = {
    import EntityStoreMappingProjection.{FieldPlan, stringLiteral}
    def _native_text_(key: String, classname: String, schema: String, print: String, read: String): FieldPlan = {
      val datatype = s"org.goldenport.schema.DataType.Named(${stringLiteral(schema)})"
      val encoder = s"io.circe.Encoder.encodeString.contramap[$classname]($print)"
      val decoder = s"io.circe.Decoder.decodeString.emap(text => $read)"
      val binding = s"EntityStoreFieldBinding.nativeScalar[$classname]($datatype, EntityStoreScalarRepresentation.Text, ${stringLiteral("framework:" + classname)})(using summon[scala.reflect.ClassTag[$classname]], $encoder, $decoder)"
      FieldPlan(key, key, datatype, "org.goldenport.schema.Multiplicity.ZeroOne", binding)
    }
    def _array_(key: String, datatype: String, binding: String): FieldPlan =
      FieldPlan(key, key, s"org.goldenport.schema.$datatype", "org.goldenport.schema.Multiplicity.ZeroMore",
        s"EntityStoreFieldBinding.array(EntityStoreFieldBinding.$binding)")
    if (!_is_independent_composition_child) Vector.empty
    else Vector(
      _native_text_("code", "org.goldenport.datatype.Identifier", "identifier", "_.value",
        """summon[io.circe.Decoder[org.goldenport.datatype.Identifier]].decodeJson(io.circe.Json.fromString(text)).left.map(_.message)"""),
      _array_("alias", "XString", "string"),
      _native_text_("slug", "org.goldenport.datatype.Slug", "slug", "_.value",
        """org.goldenport.datatype.Slug.create(text).toOption.toRight("Invalid Slug")"""),
      _native_text_("url", "java.net.URL", "url", "_.toExternalForm",
        """summon[org.goldenport.convert.ValueReader[java.net.URL]].readC(text).toOption.toRight("Invalid URL")""")
    ) ++ _composition_child_media_names.map { case (key, _) =>
      _array_(key, "XSemiStructuredData", "semiStructuredData")
    }
  }

  private def _logical_store_record_method: GenM[Unit] = {
    if (_has_declared_store_mapping) {
      val arrays = _logical_store_framework_arrays.map(_._1).toSet
      val ordinary = _logical_store_attributes.map { attribute =>
        val key = EntityStoreMappingProjection.stringLiteral(attribute.name.name)
        s"org.goldenport.record.Field($key, org.goldenport.record.Field.Value.Single(${attribute.name.name}))"
      }
      val declaredframework = _logical_store_framework_properties.filter(x => arrays.contains(x._1)).map {
        case (key, value, _) =>
          s"org.goldenport.record.Field(${EntityStoreMappingProjection.stringLiteral(key)}, org.goldenport.record.Field.Value.Single($value))"
      }
      val typedkeys = _composition_child_store_values.map(_._1).toSet
      val framework = _logical_store_framework_properties.filterNot(x => arrays.contains(x._1) || typedkeys(x._1)).map { case (key, value, converter) =>
        val converted = if (converter.isEmpty) { value } else { s"$converter($value)" }
        s"${EntityStoreMappingProjection.stringLiteral(key)} -> $converted"
      }
      for {
        _ <- println("private def _logical_store_record: Record = {")
        _ <- indent
        _ <- println("Record(Vector(")
        _ <- indent
        _ <- FoldTraverseUtil.intercalateTraverseWithEnd_(ordinary ++ declaredframework ++ _composition_child_logical_store_fields, println(","), println())(print(_))
        _ <- outdent
        _ <- if (framework.isEmpty) {
          println(s")${_composition_child_alias_fields})")
        } else {
          for {
            _ <- println(s")${_composition_child_alias_fields} ++ Record.dataAuto(")
            _ <- indent
            _ <- FoldTraverseUtil.intercalateTraverseWithEnd_(framework, println(","), println())(print(_))
            _ <- outdent
            _ <- println(").fields)")
          } yield ()
        }
        _ <- outdent
        _ <- println("}")
      } yield ()
    } else {
      unit
    }
  }

  private def _has_shared_expiry_declaration: Boolean =
    (_is_simple_entity_parent || clazz.parentClass.exists {
      case TypeName.Plain(pkg, "SimpleEntityQuery", _) => pkg.name == "org.simplemodeling.model"
      case _ => false
    }) && attributes_vector.exists(_.isRequiredSharedExpiry)

  private def _has_required_shared_expiry: Boolean =
    _is_simple_entity_parent && attributes_vector.exists(_.isRequiredSharedExpiry)

  private def _shared_expiry_definitions: GenM[Unit] =
    if (!_has_required_shared_expiry) unit
    else if (is_update)
      for {
        _ <- println("override val resourceAttributes: org.simplemodeling.model.value.ResourceAttributesUpdate = {")
        _ <- println("  val shared = expiresAt.fold(Update.noop[java.time.ZonedDateTime], value => Update.set(value.atZone(java.time.ZoneOffset.UTC)), Update.setNull[java.time.ZonedDateTime])")
        _ <- println("  if (!resourceAttributesInput.expiresAt.isNoop && !resourceAttributesInput.expiresAt.fold(shared.isNoop, value => shared.fold(false, _.toInstant.compareTo(value.toInstant) == 0, false), shared.isSetNull)) Consequence.valueInvalid[Unit](\"Conflicting shared expiry update\").RAISE")
        _ <- println("  if (expiresAt.isSetNull) Consequence.valueInvalid[Unit](\"Required expiresAt cannot be cleared\").RAISE")
        _ <- println("  resourceAttributesInput.copy(expiresAt = shared)")
        _ <- println("}")
      } yield ()
    else
      for {
        _ <- println("override val resourceAttributes: org.simplemodeling.model.value.ResourceAttributes = {")
        _ <- println("  if (expiresAt == null || resourceAttributesInput.expiresAt.exists(_.toInstant.compareTo(expiresAt) != 0)) Consequence.valueInvalid[Unit](\"Conflicting or missing required shared expiry\").RAISE")
        _ <- println("  resourceAttributesInput.copy(expiresAt = Some(expiresAt.atZone(java.time.ZoneOffset.UTC)))")
        _ <- println("}")
      } yield ()

  private def _shared_expiry_readers: GenM[Unit] =
    if (!_has_shared_expiry_declaration) unit
    else for {
      _ <- println("private def _same_resource_attributes(left: org.simplemodeling.model.value.ResourceAttributes, right: org.simplemodeling.model.value.ResourceAttributes): Boolean = {")
      _ <- println("  def _same_instant_(left: Option[java.time.ZonedDateTime], right: Option[java.time.ZonedDateTime]): Boolean =")
      _ <- println("    left.fold(right.isEmpty)(value => right.exists(_.toInstant.compareTo(value.toInstant) == 0))")
      _ <- println("  _same_instant_(left.activatedAt, right.activatedAt) && _same_instant_(left.deactivatedAt, right.deactivatedAt) &&")
      _ <- println("    _same_instant_(left.expiresAt, right.expiresAt) && left.activationStatus.dbValue == right.activationStatus.dbValue")
      _ <- println("}")
      _ <- println("private def _shared_resource_c(record: Record): Consequence[Option[org.simplemodeling.model.value.ResourceAttributes]] = {")
      _ <- println("  val values = Vector(\"resourceAttributes\", \"resource_attributes\").flatMap(record.getAny)")
      _ <- println("  values.foldLeft(Consequence.success(Option.empty[org.simplemodeling.model.value.ResourceAttributes])) { (result, value) =>")
      _ <- println("    val admitted = value match {")
      _ <- println("      case nested: Record => _shared_expiry_c(nested).flatMap(expiry => summon[org.goldenport.convert.ValueReader[org.simplemodeling.model.value.ResourceAttributes]].readC(nested).map(_.copy(expiresAt = expiry.map(_.atZone(java.time.ZoneOffset.UTC)))))")
      _ <- println("      case other => summon[org.goldenport.convert.ValueReader[org.simplemodeling.model.value.ResourceAttributes]].readC(other)")
      _ <- println("    }")
      _ <- println("    result.flatMap(previous => admitted.flatMap { current =>")
      _ <- println("      if (previous.exists(value => !_same_resource_attributes(value, current))) Consequence.valueInvalid(\"Conflicting resource attributes\") else Consequence.success(Some(current))")
      _ <- println("    })")
      _ <- println("  }")
      _ <- println("}")
      _ <- println("private def _shared_expiry_c(record: Record): Consequence[Option[java.time.Instant]] = {")
      _ <- println("  val values = Vector(\"expiresAt\", \"expires_at\").flatMap(record.getAny)")
      _ <- println("  val flat = values.foldLeft(Consequence.success(Option.empty[java.time.Instant])) { (result, value) =>")
      _ <- println("    val admitted = value match {")
      _ <- println("      case zoned: java.time.ZonedDateTime => Consequence.success(zoned.toInstant)")
      _ <- println("      case offset: java.time.OffsetDateTime => Consequence.success(offset.toInstant)")
      _ <- println("      case other => summon[org.goldenport.convert.ValueReader[java.time.Instant]].readC(other)")
      _ <- println("    }")
      _ <- println("    result.flatMap(previous => admitted.flatMap { current =>")
      _ <- println("      if (previous.exists(_.compareTo(current) != 0)) Consequence.valueInvalid(\"Conflicting expiresAt aliases\") else Consequence.success(Some(current))")
      _ <- println("    })")
      _ <- println("  }")
      _ <- println("  for { direct <- flat; resource <- _shared_resource_c(record); expiry <- {")
      _ <- println("    val nested = resource.flatMap(_.expiresAt).map(_.toInstant)")
      _ <- println("    if (direct.exists(value => nested.exists(_.compareTo(value) != 0))) Consequence.valueInvalid(\"Conflicting shared expiry representations\")")
      _ <- println("    else Consequence.success(direct.orElse(nested))")
      _ <- println("  } } yield expiry")
      _ <- println("}")
    } yield ()

  private def _declared_store_mapping: GenM[Unit] = {
    val frameworkarrays = _logical_store_framework_arrays.map { case (key, classname) =>
      val literal = EntityStoreMappingProjection.stringLiteral _
      val captures = s"(using summon[scala.reflect.ClassTag[$classname]], summon[io.circe.Encoder[$classname]], summon[io.circe.Decoder[$classname]])"
      EntityStoreMappingProjection.FieldPlan(key, key,
        s"org.goldenport.schema.DataType.Named(${literal(classname)})",
        "org.goldenport.schema.Multiplicity.ZeroMore",
        s"EntityStoreFieldBinding.array(EntityStoreFieldBinding.application[$classname](${literal("framework:" + classname)})$captures)")
    }
    val attributes = if (_has_required_shared_expiry)
      _logical_store_attributes.map(EntityStoreMappingProjection.refineSharedExpiry)
    else _logical_store_attributes
    if (_is_simple_entity_parent) {
      attributes.foreach { attribute =>
        val logical = attribute.name.name
        val storage = attribute.dbColumnName.getOrElse(logical)
        EntityStoreMappingProjection.managedColumnCollision(logical, storage).foreach { column =>
          RAISE.syntaxErrorFault(s"Entity store declaration ${clazz.className.name}: colliding framework field '$logical' (storage name '$storage', managed column '$column')")
        }
      }
    }
    val childplans = _composition_child_store_plans
    val ordinaryplans = EntityStoreMappingProjection.project(
      attributes,
      is_entity_value_create, is_update, schema_datatype_expr, scala_context
    )
    val plans = ordinaryplans ++ frameworkarrays ++ childplans
    val childkeys = childplans.map(_.logicalName)
    def _column_key_(name: String): String =
      name.flatMap { c =>
        if (c.isUpper) s"_${c.toLower}"
        else if (c == '-' || c == '.' || c == ' ') "_"
        else c.toString
      }.split("_+").filter(_.nonEmpty).mkString("_")
    val childfields = (childkeys ++ Vector("label") ++ _descriptive_fields ++ _additional_descriptive_fields).toSet
    val childcolumns = childfields.map(_column_key_)
    if (childplans.nonEmpty) attributes.foreach { attribute =>
      val storage = attribute.dbColumnName.getOrElse(attribute.name.name)
      if (childcolumns(_column_key_(storage)) || childfields(storage.toLowerCase(java.util.Locale.ROOT)) ||
        _record_input_keys(attribute).exists(childfields)) {
        RAISE.syntaxErrorFault(s"Entity store declaration ${clazz.className.name}: field '${attribute.name.name}' collides with composition child framework columns")
      }
    }
    val frameworkkeys = _logical_store_framework_properties.map(_._1).filterNot(key => frameworkarrays.exists(_.logicalName == key))
    val reservedkeys = frameworkkeys ++ childkeys
    if (frameworkkeys.distinct.size != frameworkkeys.size || ordinaryplans.exists { plan =>
      reservedkeys.contains(plan.logicalName) || reservedkeys.contains(plan.storageName)
    }) {
      RAISE.syntaxErrorFault(s"Entity store declaration ${clazz.className.name}: colliding framework field")
    }
    val physical = frameworkkeys.map(EntityStoreMappingProjection.stringLiteral).mkString("Set(", ", ", ")")
    val mappedkeys = plans.flatMap(plan => Vector(plan.logicalName, plan.storageName)).distinct
      .map(EntityStoreMappingProjection.stringLiteral).mkString("Set(", ", ", ")")
    val policy = "org.goldenport.cncf.entity.SimpleEntityStorageShapePolicy"
    val framework = s"""($policy.managementLogicalFields ++ $policy.securityIdentityLogicalFields ++ Vector("name", "permission", "revision")).flatMap(name => Vector(name, $policy.targetName(name))).toSet"""
    val bodykeys = Vector("content_byte_size", "content_digest", "content_charset", "content_storage", "content_ref",
      "contentByteSize", "contentDigest", "contentCharset", "contentStorage", "contentRef")
      .map(EntityStoreMappingProjection.stringLiteral).mkString("Set(", ", ", ")")

    for {
      _ <- _shared_expiry_readers
      _ <- _composition_child_record_readers
      _ <- println("import io.circe.generic.auto.*")
      _ <- println("private given _declared_record_json_codec: io.circe.Codec[org.goldenport.record.Record] = io.circe.Codec.from(")
      _ <- indent
      _ <- println("io.circe.Decoder.instance(cursor => org.goldenport.schema.XSemiStructuredData.fromJson(cursor.value) match {")
      _ <- indent
      _ <- println("case org.goldenport.Consequence.Success(record) => Right(record)")
      _ <- println("case org.goldenport.Consequence.Failure(_) => Left(io.circe.DecodingFailure(\"Invalid declared Record JSON\", cursor.history))")
      _ <- outdent
      _ <- println("}),")
      _ <- println("io.circe.Encoder.instance(record => org.goldenport.schema.XSemiStructuredData.toJson(record).TAKE)")
      _ <- outdent
      _ <- println(")")
      _ <- println("private val _store_row_mapping: EntityStoreRowMapping = EntityStoreRowMapping(")
      _ <- indent
      _ <- println("fields = Vector(")
      _ <- indent
      _ <- FoldTraverseUtil.intercalateTraverseWithEnd_(plans, println(","), println()) { plan =>
        print("EntityStoreField(", EntityStoreMappingProjection.stringLiteral(plan.logicalName), ", ",
          EntityStoreMappingProjection.stringLiteral(plan.storageName), ", org.goldenport.schema.ValueDomain(",
          plan.datatypeExpression, ", ", plan.multiplicityExpression, "), ", plan.bindingExpression, ")")
      }
      _ <- outdent
      _ <- println("),")
      _ <- println(s"physicalFields = ($physical ++ $framework ++ $bodykeys).diff($mappedkeys)")
      _ <- outdent
      _ <- println(")")
    } yield ()
  }

  private def _composition_child_record_readers: GenM[Unit] =
    if (!_is_independent_composition_child) unit
    else for {
      _ <- println("""private def _composition_child_media_c(record: Record): Consequence[MediaAttributes] =""")
      _ <- indent
      _ <- println("""Vector("images", "audios", "videos", "attachments").foldLeft(Consequence.success(record)) { (result, key) =>""")
      _ <- indent
      _ <- println("""result.flatMap { value => value.getAny(key) match {""")
      _ <- indent
      _ <- println("""case Some(text: String) => new org.goldenport.record.io.RecordDecoder().jsonRecords(text).map(value.upsertSingle(key, _))""")
      _ <- println("""case _ => Consequence.success(value)""")
      _ <- outdent
      _ <- println("""} }""")
      _ <- outdent
      _ <- println("""}.flatMap(MediaAttributes.fromRecordC)""")
      _ <- outdent
      _ <- if (!is_update) unit else for {
        _ <- println("""private def _composition_child_update_c[A](record: Record, nested: Record, key: String, aliases: List[String], base: Update[A])(read: Record => Consequence[Option[A]]): Consequence[Update[A]] = {""")
        _ <- indent
        _ <- println("""val qualified = if (Set("name", "title")(key)) List(s"nameAttributes.$key", s"name_attributes.$key") else Nil""")
        _ <- println("""val raw = (qualified ++ aliases).iterator.flatMap(record.getAny).toVector.headOption.orElse(nested.getAny(key))""")
        _ <- println("""raw match {""")
        _ <- indent
        _ <- println("""case None | Some(_: Update.Noop.type) => Consequence.success(base)""")
        _ <- println("""case Some(_: Update.SetNull.type) if key == "name" => Consequence.valueInvalid("The required name cannot be cleared")""")
        _ <- println("""case Some(_: Update.SetNull.type) => Consequence.success(Update.setNull[A])""")
        _ <- println("""case Some(Update.SetValue(value)) => read(Record(Vector(org.goldenport.record.Field(key, org.goldenport.record.Field.Value.Single(value))))).flatMap(Consequence.successOrPropertyNotFound(key, _)).map(Update.set(_))""")
        _ <- println("""case Some(value) => read(Record(Vector(org.goldenport.record.Field(key, org.goldenport.record.Field.Value.Single(value))))).flatMap(Consequence.successOrPropertyNotFound(key, _)).map(Update.set(_))""")
        _ <- outdent
        _ <- println("""}""")
        _ <- outdent
        _ <- println("""}""")
      } yield ()
    } yield ()

  private def _declared_store_hooks(name: String, persistent: Boolean): GenM[Unit] = {
    for {
      _ <- println("  override def storeRowMapping: Option[EntityStoreRowMapping] = { Some(_store_row_mapping) }")
      _ <- if (_is_independent_composition_child && is_update) for {
        _ <- println(s"  override def toLogicalStoreRecord(e: $name): Consequence[Record] =")
        _ <- println("""    if (e.nameAttributes.name.isSetNull) Consequence.valueInvalid("The required name cannot be cleared")""")
        _ <- println("    else Consequence.success(e._logical_store_record)")
      } yield ()
      else println(s"  override def toLogicalStoreRecord(e: $name): Consequence[Record] = { Consequence.success(e._logical_store_record) }")
      _ <- if (persistent) {
        for {
          _ <- println("  override def admitLogicalStoreRecord(r: Record): Consequence[Record] = { Consequence.success(r) }")
          _ <- println(s"  override def decodeAdmittedLogicalStoreRecord(r: Record): Consequence[$name] = { createC(r) }")
        } yield ()
      } else {
        unit
      }
    } yield ()
  }

  private def _to_data_store_attribute(p: Attribute): (String, String, String) = {
    val key = p.dbColumnName.getOrElse(p.name.name)
    (key, p.name.name, "_to_data_store_value")
  }

  private def _to_data_store(p: (String, String, String)): GenM[Unit] =
    if (p._3.isEmpty)
      print("\"", p._1, "\" -> ", p._2)
    else
      print("\"", p._1, "\" -> ", p._3, "(", p._2, ")")

  private def _to_data_store_direct_attributes: Vector[(String, String, String)] =
    _root_store_attributes.collect {
      case p if !_simple_object_attribute_names.contains(p.name.name) =>
        val key = p.dbColumnName.getOrElse(p.name.name)
        (key, p.name.name, "_to_data_store_value")
    }

  private def _to_data_store_simple_entity_properties: Vector[(String, String, String)] = {
    val valuefn = "_to_data_store_value"
    val names = attributes_vector.map(_.name.name).toSet
    val b = Vector.newBuilder[(String, String, String)]
    _select_attribute_name(names, "nameAttributes", "name_Attributes").foreach { attr =>
      b += (("name", s"$attr.name", valuefn))
      b += (("label", s"$attr.label", valuefn))
      if (_is_simple_entity_parent)
        b += (("title", s"$attr.title", valuefn))
    }
    _select_attribute_name(names, "descriptiveAttributes", "descriptive_Attributes").foreach { attr =>
      b ++= _descriptive_record_properties(attr).map { case (key, value) => (key, value, valuefn) }
    }
    _select_attribute_name(names, "contentAttributes", "content_Attributes").foreach { attr =>
      b += (("content", s"$attr.content", valuefn))
      b += (("contentMimeType", s"$attr.mimeType", valuefn))
      b += (("contentCharset", s"$attr.charset", valuefn))
      b += (("contentMarkup", s"$attr.markup", valuefn))
      b += (("contentReferences", s"$attr.references", valuefn))
    }
    _select_attribute_name(names, "lifecycleAttributes", "lifecycle_Attributes").foreach { attr =>
      b += (("createdAt", s"$attr.createdAt", valuefn))
      b += (("updatedAt", s"$attr.updatedAt", valuefn))
      b += (("createdBy", s"$attr.createdBy", valuefn))
      b += (("updatedBy", s"$attr.updatedBy", valuefn))
      b += (("postStatus", s"$attr.postStatus", valuefn))
      b += (("aliveness", s"$attr.aliveness", valuefn))
    }
    _select_attribute_name(names, "publicationAttributes", "publication_Attributes").foreach { attr =>
      b += (("publishAt", s"$attr.publishAt", valuefn))
      b += (("publicAt", s"$attr.publicAt", valuefn))
      b += (("closeAt", s"$attr.closeAt", valuefn))
      b += (("startAt", s"$attr.startAt", valuefn))
      b += (("endAt", s"$attr.endAt", valuefn))
    }
    _select_attribute_name(names, "securityAttributes", "security_Attributes").foreach { attr =>
      b += (("ownerId", s"$attr.ownerId", valuefn))
      b += (("groupId", s"$attr.groupId", valuefn))
      b += (("privilegeId", s"$attr.privilegeId", valuefn))
      if (!_is_simple_entity_update_parent)
        b += (("permission", s"_permission_json($attr.rights)", ""))
    }
    _select_attribute_name(names, "resourceAttributes", "resource_Attributes").foreach { attr =>
      b += (("activatedAt", s"$attr.activatedAt", valuefn))
      b += (("deactivatedAt", s"$attr.deactivatedAt", valuefn))
      if (!_has_required_shared_expiry) b += (("expiresAt", s"$attr.expiresAt", valuefn))
      b += (("activationStatus", s"$attr.activationStatus", valuefn))
    }
    _select_attribute_name(names, "mediaAttributes", "media_Attributes").foreach { attr =>
      b += (("url", s"$attr.url", valuefn))
      b += (("images", s"$attr.images", "_to_media_store_value"))
      b += (("audios", s"$attr.audios", "_to_media_store_value"))
      b += (("videos", s"$attr.videos", "_to_media_store_value"))
      b += (("attachments", s"$attr.atathments", "_to_media_store_value"))
    }
    b.result()
  }

  // protected final def traverse_with_separator[T](ps: Vector[T]): GenM[Unit] =
  //   ???

  // protected final def traverse_with_separator[T](ps: Vector[T], f: T => GenM[Unit]): GenM[Unit] =
  //   ps.lastOption match {
  //     case Some(s) => ps.init.traverse_(_x(f)).flatMap(_ => f(s))
  //     case None => unit
  //   }

  // private def _x[T](f: T => GenM[Unit])(p: T): GenM[Unit] =
  //   kleisli_with_post(f, p)(separator)

  // protected final def kleisli_with_post[T](f: T => GenM[Unit], p: T)(post: => GenM[Unit]): GenM[Unit] =
  //   f(p).flatMap(_ => post)

  protected def section_object: GenM[Unit] =
    for {
      _ <- print("object ")
      _ <- print(clazz.className)
      _ <- if (is_aggregate)
        println(s" extends AggregateAssembler[${clazz.className.name}] {")
      else
        println(" {")
      _ <- indent
      _ <- property_name_definitions
      _ <- if (is_powertype) separator.flatMap(_ => powertype_object_part) else unit
      _ <- separator
      _ <- schema
      _ <- separator
      _ <- given_typeclasses
      _ <- separator
      _ <- record_reader_methods
      _ <- builder_part
      _ <- if (is_aggregate) { separator.flatMap(_ => aggregate_assembler_methods) } else unit
      _ <- component_object_part
      _ <- outdent
      _ <- println("}")
    } yield ()

  protected def aggregate_assembler_methods: GenM[Unit] = {
    val members = attributes_vector.filter(_is_aggregate_member_attribute)
    for {
      _ <- println(s"override def create_from_record(record: Record): Consequence[${clazz.className.name}] = createC(record)")
      _ <- separator
      _ <- aggregate_object_hook_methods
      _ <- separator
      _ <- aggregate_create_methods
      _ <- if (clazz.methodCompartment.methods.exists(_is_aggregate_create_method)) separator else unit
      _ <- println(s"override def attach_member(aggregate: ${clazz.className.name}, member_name: String, members: Vector[Any]): Consequence[${clazz.className.name}] = member_name match {")
      _ <- indent
      _ <- if (members.isEmpty)
        println("""case _ => Consequence.valueInvalid(s"Unknown aggregate member: ${member_name}")""")
      else
        members.foldLeft(unit) { (z, p) =>
          z.flatMap(_ => _aggregate_attach_member_case(p))
        }.flatMap(_ => println("""case _ => Consequence.valueInvalid(s"Unknown aggregate member: ${member_name}")"""))
      _ <- outdent
      _ <- println("}")
    } yield ()
  }

  protected def aggregate_object_hook_methods: GenM[Unit] =
    for {
      _ <- println(s"def aggregate_create_not_implemented[A](commandname: String): Consequence[A] =")
      _ <- indent
      _ <- println(s"""Consequence.notImplemented(s"${clazz.className.name} aggregate create is not implemented: $${commandname}")""")
      _ <- outdent
    } yield ()

  protected def aggregate_create_methods: GenM[Unit] = {
    val methods = clazz.methodCompartment.methods.filter(_is_aggregate_create_method)
    intercalateTraverse_(methods, separator) { op =>
      val name = op.name.name
      for {
        _ <- println(s"def ${name}(input: Record)(using ctx: org.goldenport.cncf.context.ExecutionContext): Consequence[${clazz.className.name}] =")
        _ <- indent
        _ <- block("for") {
          for {
            _ <- println("r <- createC(input)")
          } yield ()
        }
        _ <- println("yield r")
        _ <- outdent
      } yield ()
    }
  }

  protected def aggregate_command_methods: GenM[Unit] = {
    val methods = clazz.methodCompartment.methods.filterNot(_is_aggregate_create_method)
    intercalateTraverse_(methods, separator) { op =>
      val name = op.name.name
      val isdefaultupdate = _is_aggregate_default_update_method(op)
      for {
        _ <- println(s"def ${name}(input: Record)(using ctx: org.goldenport.cncf.context.ExecutionContext): Consequence[${clazz.className.name}] =")
        _ <- indent
        _ <- block("for") {
          for {
            _ <- if (isdefaultupdate)
              for {
                _ <- println("r <- createC(input)")
                _ <- println(s"""_ <- if (r.id == id) Consequence.success(()) else Consequence.argumentInvalid(s"Aggregate id mismatch in ${name}: expected $${id}, actual $${r.id}")""")
              } yield ()
            else
              println(s"""r <- aggregate_command_not_implemented[${clazz.className.name}](${_scala_string_literal(name)})""")
          } yield ()
        }
        _ <- println("yield r")
        _ <- outdent
      } yield ()
    }
  }

  private def _is_aggregate_create_method(op: SMethod): Boolean =
    op.name.name.toLowerCase.startsWith("create")

  private def _is_aggregate_default_update_method(op: SMethod): Boolean =
    op.name.name == s"update${clazz.className.name}"

  private def _aggregate_name_literal: String =
    _scala_string_literal(_aggregate_name_token(clazz.className.name))

  private def _aggregate_name_token(name: String): String = {
    val b = new StringBuilder
    name.zipWithIndex.foreach { case (c, i) =>
      if (
        c.isUpper && i > 0 &&
        (name.charAt(i - 1).isLower || (i + 1 < name.length && name.charAt(i + 1).isLower))
      )
        b.append('_')
      b.append(c.toLower)
    }
    b.toString
  }

  private def _scala_string_literal(p: String): String =
    "\"" + p.flatMap {
      case '\\' => "\\\\"
      case '"' => "\\\""
      case '\n' => "\\n"
      case '\r' => "\\r"
      case '\t' => "\\t"
      case c => c.toString
    } + "\""

  private def _aggregate_attach_member_case(p: Attribute): GenM[Unit] = {
    val n = p.name.name
    val setter = s"with${n.head.toUpper}${n.drop(1)}"
    val casenames = _aggregate_member_case_names(n).map(x => "\"" + x + "\"").mkString(" | ")
    p.typeName match {
      case c: TypeName.Container if c.isOption =>
        val t = c.containee.name
        val body = _aggregate_member_option_body(t, c.containee)
        println(s"""case ${casenames} => ${body}.map(x => aggregate.${setter}(x))""")
      case c: TypeName.Container =>
        val t = c.containee.name
        val body = _aggregate_member_vector_body(t, c.containee)
        println(s"""case ${casenames} => ${body}.map(xs => aggregate.${setter}(xs))""")
      case _ =>
        val t = p.typeName.toRawType.name
        val body = _aggregate_member_option_body(t, p.typeName.toRawType)
        println(s"""case ${casenames} => ${body}.flatMap(_.map(x => Consequence.success(aggregate.${setter}(x))).getOrElse(Consequence.valueInvalid(s"Missing aggregate member: ${n}")))""")
    }
  }

  private def _aggregate_member_case_names(name: String): Vector[String] =
    Vector(name, _aggregate_name_token(name)).distinct

  private def _aggregate_member_option_body(
    t: String,
    membertype: TypeName
  ): String =
    _aggregate_member_runtime_type(membertype) match {
      case Some(aggregateType) =>
        s"members.collectFirst { case m: ${t} => Consequence.success(Some(m)); case m: ${aggregateType} => ${t}.createC(m.toRecord()).map(x => Some(x)) }.getOrElse(Consequence.success(None))"
      case None =>
        s"Consequence.success(members.collectFirst { case m: ${t} => m })"
    }

  private def _aggregate_member_vector_body(
    t: String,
    membertype: TypeName
  ): String =
    _aggregate_member_runtime_type(membertype) match {
      case Some(aggregateType) =>
        s"members.foldLeft(Consequence.success(Vector.empty[${t}])) { (z, member) => z.flatMap { acc => member match { case m: ${t} => Consequence.success(acc :+ m); case m: ${aggregateType} => ${t}.createC(m.toRecord()).map(x => acc :+ x); case _ => Consequence.success(acc) } } }"
      case None =>
        s"Consequence.success(members.collect { case m: ${t} => m })"
    }

  private def _aggregate_member_runtime_type(membertype: TypeName): Option[String] =
    membertype.toRawType match {
      case TypeName.Plain(pkg, name, _) =>
        _aggregate_member_runtime_package(pkg.name).map(x => s"${x}.${name}").filterNot(_ == membertype.fullName)
      case _ => None
    }

  private def _aggregate_member_runtime_package(pkg: String): Option[String] =
    if (pkg == "entity")
      Some("entity.aggregate")
    else if (pkg.endsWith(".entity"))
      Some(s"${pkg}.aggregate")
    else if (pkg.startsWith("entity.aggregate"))
      Some(pkg.replace("entity.aggregate", "entity"))
    else if (pkg.contains(".entity.aggregate"))
      Some(pkg.replace(".entity.aggregate", ".entity"))
    else if (pkg.contains(".entity."))
      Some(pkg.replace(".entity.", ".entity.aggregate."))
    else
      None

  private def _is_aggregate_member_attribute(p: Attribute): Boolean = {
    val raw = p.typeName.toRawType
    _is_collection_type(raw) || _is_object_parameter_type(raw)
  }

  private def _is_object_parameter_type(p: TypeName): Boolean =
    p.contentType match {
      case TypeName.Plain(pkg, _, _) =>
        _is_entity_package(pkg.name)
      case _ => false
    }

  private def _is_entity_package(pkg: String): Boolean =
    pkg == "entity" ||
      pkg.startsWith("entity.") ||
      pkg.contains(".entity")

  protected def property_name_definitions: GenM[Unit] = {
    val attrs = clazz.attributeSequence.attributes
    attrs.traverse_(property_name_definition)
  }

  // protected def property_name_definitions(p: T): GenM[Unit] = {
  //   val names = p.effectiveAttributeSequence.attributes.map(_.name.name)
  //   names.foldLeftM(()) { case (_, x) => property_name_definition(x) }
  // }

  // protected def property_name_definitions(p: T): GenM[Vector[Unit]] = {
  //   val names = p.effectiveAttributeSequence.attributes.map(_.name.name)
  //   names.traverse_ { x =>
  //     val output = Output().
  //     property_name_definition(x)
  //   }
  // }

  protected def property_name(p: String): String =
    s"PROP_${StringUtils.camelToUnderscore(p).toUpperCase}"

  protected def property_name_definition(p: Attribute): GenM[Unit] =
    for {
      _ <- println(s"""final val ${property_name(p.name.name)} = "${p.name.name}"""")
      _ <- property_input_keys_definition(p)
    } yield ()

  protected def input_keys_name(p: String): String =
    s"INPUT_KEYS_${StringUtils.camelToUnderscore(p).toUpperCase}"

  protected def property_input_keys_definition(p: Attribute): GenM[Unit] = {
    val xs = _record_input_keys(p).map(x => s""""$x"""").mkString(", ")
    println(s"final val ${input_keys_name(p.name.name)}: List[String] = List($xs).distinct")
  }

  private def _record_input_keys(p: Attribute): Vector[String] = {
    (p.externalName.toVector ++ Vector(p.name.name, StringUtils.camelToUnderscore(p.name.name))).filterNot(_.isEmpty).distinct
  }

  private def _record_external_key(p: Attribute): String =
    p.name.name

  protected def schema: GenM[Unit] =
    if (is_entity_value)
      if (clazz.directive.isPlain)
        schema_canonical
      else
        schema_delegate
    else
      println("// Schema")

  protected def schema_canonical: GenM[Unit] =
    for {
      _ <- println("val schema: org.goldenport.schema.Schema = org.goldenport.schema.Schema(")
      _ <- indent
      _ <- println("columns = Vector(")
      _ <- indent
      _ <- _schema_columns
      _ <- outdent
      _ <- println(")")
      _ <- outdent
      _ <- println(")")
    } yield ()

  protected def schema_delegate: GenM[Unit] =
    println(s"val schema: org.goldenport.schema.Schema = ${_canonical_schema_owner}.schema")

  private def _canonical_schema_owner: String =
    clazz.directive.canonicalSchemaOwner.map(_.fullName).getOrElse(clazz.className.name)

  private def _schema_columns: GenM[Unit] = {
    val xs = attributes_vector ++ clazz.directive.schemaAttributes ++ clazz.directive.derivedAttributes
    val n = xs.length
    xs.zipWithIndex.traverse_ { case (a, i) =>
      for {
        _ <- _schema_column(a)
        _ <- if (i + 1 < n) println(",") else println()
      } yield ()
    }
  }

  private def _schema_column(p: Attribute): GenM[Unit] =
    for {
      _ <- println("org.goldenport.schema.Column(")
      _ <- indent
      _ <- println(s"""baseContent = org.simplemodeling.model.value.BaseContent.simple("${p.name.name}"),""")
      _ <- println("domain = org.goldenport.schema.ValueDomain(")
      _ <- indent
      _ <- println(s"datatype = ${schema_datatype_expr(p.typeName)},")
      _ <- println(s"multiplicity = ${schema_multiplicity_expr(p.typeName)}")
      _ <- outdent
      _ <- println("),")
      _ <- p.label match {
        case Some(label) => println(s"label = Some(org.goldenport.datatype.I18nLabel(${_scala_string_literal(label)})),")
        case None => unit
      }
      _ <- println(s"web = ${_schema_web_column_expr(p)},")
      _ <- println(s"confidentiality = ${_schema_confidentiality_expr(p.confidentiality)}")
      _ <- outdent
      _ <- print(")")
    } yield ()

  private def _schema_web_column_expr(p: Attribute): String = {
    val web = _schema_effective_web_attribute(p)
    val validation = _schema_web_validation_hints_expr(p)
    if (web.isEmpty && validation.isEmpty)
      "org.goldenport.schema.WebColumn.empty"
    else {
      val args = Vector(
        web.controlType.map(x => s"controlType = Some(${_scala_string_literal(x)})"),
        web.required.map(x => s"required = Some(${x})"),
        _option_when(web.hidden, "hidden = true"),
        _option_when(web.system, "system = true"),
        _option_when(web.readonly, "readonly = true"),
        _option_when(web.values.nonEmpty, s"values = Vector(${web.values.map(_scala_string_literal).mkString(", ")})"),
        _option_when(web.multiple, "multiple = true"),
        web.placeholder.map(x => s"placeholder = Some(${_scala_string_literal(x)})"),
        web.help.map(x => s"help = Some(${_scala_string_literal(x)})"),
        validation.map(x => s"validation = ${x}"),
        web.confidentiality.map(x => s"confidentiality = ${_schema_confidentiality_expr(Some(x))}")
      ).flatten
      s"org.goldenport.schema.WebColumn(${args.mkString(", ")})"
    }
  }

  protected final def schema_web_column_expr(p: Parameter): String = {
    val required = schema_parameter_multiplicity_expr(p) match {
      case "org.goldenport.schema.Multiplicity.ZeroOne" | "org.goldenport.schema.Multiplicity.ZeroMore" => false
      case _ => true
    }
    val web = p.web.copy(
      required = Some(required),
      confidentiality = p.web.confidentiality.orElse(p.confidentiality)
    )
    _schema_web_column_expr(
      Attribute(
        name = AttributeName(p.name.name),
        typeName = p.typeName,
        label = p.label,
        dbColumnName = p.dbColumnName,
        dbColumnType = p.dbColumnType,
        externalName = p.externalName,
        derived = p.derived,
        web = web,
        constraints = p.constraints,
        confidentiality = p.confidentiality.orElse(p.web.confidentiality),
        typeConstraints = p.typeConstraints
      )
    )
  }

  private def _schema_confidentiality_expr(
    p: Option[String]
  ): String =
    p.map { x =>
      s"org.goldenport.schema.DataConfidentiality.getOrPublic(Some(${_scala_string_literal(x)}))"
    }.getOrElse("org.goldenport.schema.DataConfidentiality.Public")

  private def _schema_web_validation_hints_expr(p: Attribute): Option[String] = {
    val declared = p.constraints.flatMap { c =>
      c.name match {
        case "min_length" | "minLength" | "min-length" if _is_text_constraint_type(p.typeName) =>
          Some(s"minLength = Some(${c.literal})")
        case "max_length" | "maxLength" | "max-length" if _is_text_constraint_type(p.typeName) =>
          Some(s"maxLength = Some(${c.literal})")
        case "min" if _is_numeric_constraint_type(p.typeName) =>
          Some(s"min = Some(${_schema_web_decimal_expr(c.literal)})")
        case "max" if _is_numeric_constraint_type(p.typeName) =>
          Some(s"max = Some(${_schema_web_decimal_expr(c.literal)})")
        case "step" if _is_numeric_constraint_type(p.typeName) =>
          Some(s"step = Some(${_schema_web_decimal_expr(c.literal)})")
        case "pattern" | "regex" if _is_text_constraint_type(p.typeName) =>
          Some(s"pattern = Some(${_scala_string_literal(c.value.toString)})")
        case _ =>
          None
      }
    }
    val declaredkeys = p.constraints.map(x => _schema_constraint_key(x.name)).toSet
    val inherited = p.typeConstraints.filterNot(x => declaredkeys.contains(_schema_constraint_key(x.name))).flatMap { c =>
      c.name match {
        case "min_length" | "minLength" | "min-length" =>
          Some(s"minLength = Some(${c.literal})")
        case "max_length" | "maxLength" | "max-length" =>
          Some(s"maxLength = Some(${c.literal})")
        case "min" =>
          Some(s"min = Some(${_schema_web_decimal_expr(c.literal)})")
        case "max" =>
          Some(s"max = Some(${_schema_web_decimal_expr(c.literal)})")
        case "step" =>
          Some(s"step = Some(${_schema_web_decimal_expr(c.literal)})")
        case "pattern" | "regex" =>
          Some(s"pattern = Some(${_scala_string_literal(c.value.toString)})")
        case _ =>
          None
      }
    }
    val args = declared ++ inherited
    if (args.isEmpty)
      None
    else
      Some(s"org.goldenport.schema.WebValidationHints(${args.mkString(", ")})")
  }

  private def _schema_constraint_key(p: String): String =
    p.trim.toLowerCase(java.util.Locale.ROOT).replace("_", "-") match {
      case "minlength" => "min-length"
      case "maxlength" => "max-length"
      case "regex" => "pattern"
      case x => x
    }

  private def _schema_web_decimal_expr(p: String): String =
    s"BigDecimal(${_scala_string_literal(p)})"

  private def _option_when[A](condition: Boolean, value: => A): Option[A] =
    if (condition) Some(value) else None

  private def _schema_effective_web_attribute(p: Attribute): WebAttribute =
    p.web.copy(
      controlType = p.web.controlType.orElse(_schema_default_control_type(p)),
      required = p.web.required.orElse(Some(_schema_default_required(p.typeName)))
    )

  private def _schema_default_required(p: TypeName): Boolean =
    schema_multiplicity_expr(p) match {
      case "org.goldenport.schema.Multiplicity.ZeroOne" | "org.goldenport.schema.Multiplicity.ZeroMore" => false
      case _ => true
    }

  private def _schema_default_control_type(p: Attribute): Option[String] = {
    val datatype = schema_datatype_expr(p.typeName)
    val name = p.name.name.toLowerCase(java.util.Locale.ROOT)
    if (datatype.endsWith("XBoolean")) Some("checkbox")
    else if (datatype.endsWith("XInt") || datatype.endsWith("XLong") || datatype.endsWith("XFloat") || datatype.endsWith("XDouble") || datatype.endsWith("XInteger") || datatype.endsWith("XNonNegativeInteger") || datatype.endsWith("XPositiveInteger") || datatype.endsWith("XDecimal")) Some("number")
    else if (datatype.endsWith("XDateTime") || datatype.endsWith("XLocalDateTime")) Some("datetime-local")
    else if (datatype.endsWith("XDate")) Some("date")
    else if (datatype.endsWith("XText") || name.contains("body") || name.contains("content") || name.contains("description") || name.contains("comment") || name.contains("message")) Some("textarea")
    else None
  }

  protected final def schema_datatype_expr(p: TypeName): String = {
    val base = _schema_base_type(p)
    base match {
      case TypeName.Structured(MBuiltinStructuredDataType.Json) => {
        "org.goldenport.schema.XJson"
      }
      case TypeName.Structured(MBuiltinStructuredDataType.SemiStructuredData) => {
        "org.goldenport.schema.XSemiStructuredData"
      }
      case TypeName.Plain(pkg, "Record", _) if pkg.name == "org.goldenport.record" => {
        "org.goldenport.schema.XSemiStructuredData"
      }
      case m: TypeName.Primitive => _schema_datatype_expr_by_name(m.datatype.name)
      case m: TypeName.Plain => _schema_datatype_expr_by_name(m.name)
      case _ => "org.goldenport.schema.XString"
    }
  }

  private def _schema_datatype_expr_by_name(name: String): String = {
    val key = Option(name).getOrElse("").trim.toLowerCase(java.util.Locale.ROOT)
    val schema = "org.goldenport.schema."
    def _named_(p: String): String = schema + "DataType.Named(\"" + p + "\")"
    key match {
      case "date-time" => RAISE.syntaxErrorFault("Unsupported datatype: date-time; use instant for absolute lifecycle timestamps or datetime for zoned datetime values.")
      case "string" => s"${schema}XString"
      case "boolean" => s"${schema}XBoolean"
      case "byte" => s"${schema}XInt"
      case "short" => s"${schema}XShort"
      case "int" => s"${schema}XInt"
      case "long" => s"${schema}XLong"
      case "float" => s"${schema}XFloat"
      case "double" => s"${schema}XDouble"
      case "integer" => s"${schema}XInteger"
      case "nonnegativeinteger" => s"${schema}XNonNegativeInteger"
      case "positiveinteger" => s"${schema}XPositiveInteger"
      case "decimal" => s"${schema}XDecimal"
      case "datetime" | "zoneddatetime" | "offsetdatetime" | "instant" => s"${schema}XDateTime"
      case "localdatetime" => s"${schema}XLocalDateTime"
      case "yearmonth" => s"${schema}XYearMonth"
      case "locale" | "timezone" => s"${schema}XString"
      case "age" => s"${schema}XInt"
      case "name" => _named_("name")
      case "identifier" => _named_("identifier")
      case "text" => _named_("text")
      case "token" => _named_("token")
      case "password" => _named_("password")
      case "url" => _named_("url")
      case "uri" => _named_("uri")
      case "urn" => _named_("urn")
      case "blob" => _named_("blob")
      case "clob" => _named_("clob")
      case "mimetype" | "mime_type" => s"${schema}XMimeType"
      case "charset" => s"${schema}XCharset"
      case "contentbody" | "content_body" => s"${schema}XContentBody"
      case "contentmarkup" | "content_markup" => s"${schema}XContentMarkup"
      case "date" => _named_("date")
      case "localdate" => _named_("localDate")
      case "time" => _named_("time")
      case "localtime" => _named_("localTime")
      case "year" => _named_("year")
      case "month" => _named_("month")
      case "monthday" => _named_("monthDay")
      case "day" => _named_("day")
      case "duration" => _named_("duration")
      case _ => _named_(name)
    }
  }

  private def _schema_base_type(p: TypeName): TypeName = p match {
    case m: TypeName.Container => _schema_base_type(m.containee)
    case m => m
  }

  protected final def schema_multiplicity_expr(p: TypeName): String = p match {
    case m: TypeName.Container if m.isOption =>
      "org.goldenport.schema.Multiplicity.ZeroOne"
    case m: TypeName.Container if _is_non_empty_collection(m.container) =>
      "org.goldenport.schema.Multiplicity.OneMore"
    case m: TypeName.Container if _is_collection(m.container) =>
      "org.goldenport.schema.Multiplicity.ZeroMore"
    case _ =>
      "org.goldenport.schema.Multiplicity.One"
  }

  protected final def schema_parameter_multiplicity_expr(p: Parameter): String =
    p.typeName match {
      case m: TypeName.Container if m.isCollection || _is_seq_container(m) => {
        schema_multiplicity_expr(m)
      }
      case _ if !p.isRequired => "org.goldenport.schema.Multiplicity.ZeroOne"
      case _ => schema_multiplicity_expr(p.typeName)
    }

  private def _is_collection(p: TypeName): Boolean = p match {
    case m: TypeName.Plain =>
      m.fullName match {
        case "scala.List" => true
        case "scala.collection.immutable.List" => true
        case "scala.Vector" => true
        case "scala.collection.immutable.Vector" => true
        case "scala.Seq" => true
        case "scala.collection.Seq" => {
          true
        }
        case "scala.collection.immutable.Seq" => true
        case "scala.Set" => true
        case "scala.collection.immutable.Set" => true
        case "cats.data.NonEmptyVector" => true
        case _ => false
      }
    case _ => false
  }

  private def _is_non_empty_collection(p: TypeName): Boolean = p match {
    case m: TypeName.Plain =>
      m.fullName match {
        case "cats.data.NonEmptyVector" => true
        case _ => false
      }
    case _ => false
  }

  protected def record_reader_methods: GenM[Unit] =
    for {
      _ <- println("private def _record_get_as_c[A](")
      _ <- indent
      _ <- println("record: Record,")
      _ <- println("keys: List[String]")
      _ <- outdent
      _ <- println(")(using vr: org.goldenport.convert.ValueReader[A]): Consequence[Option[A]] = {")
      _ <- indent
      _ <- println("keys.foldLeft(Consequence.success(Option.empty[A])) { (z, key) =>")
      _ <- indent
      _ <- println("z.flatMap {")
      _ <- indent
      _ <- println("case s @ Some(_) => Consequence.success(s)")
      _ <- println("case None => record.getAsC[A](key)")
      _ <- outdent
      _ <- println("}")
      _ <- outdent
      _ <- println("}")
      _ <- outdent
      _ <- println("}")
      _ <- println()
      _ <- if (_is_plain_string_value) unit else for {
        _ <- println("private def _record_get_update_set_null[A](")
        _ <- indent
        _ <- println("record: Record,")
        _ <- println("keys: List[String]")
        _ <- outdent
        _ <- println("): Option[org.simplemodeling.model.directive.Update[A]] =")
        _ <- indent
        _ <- println("keys.iterator.flatMap(record.getAny).collectFirst {")
        _ <- indent
        _ <- println("case _: org.simplemodeling.model.directive.Update.SetNull.type => org.simplemodeling.model.directive.Update.setNull[A]")
        _ <- outdent
        _ <- println("}")
        _ <- outdent
        _ <- println()
        _ <- println("private def _record_get_as_context_c[A](")
        _ <- indent
        _ <- println("record: Record,")
        _ <- println("keys: List[String]")
        _ <- outdent
        _ <- println(")(using vr: org.goldenport.convert.ValueReader[A], ctx: org.goldenport.context.ExecutionContext): Consequence[Option[A]] = {")
        _ <- indent
        _ <- println("keys.foldLeft(Consequence.success(Option.empty[A])) { (z, key) =>")
        _ <- indent
        _ <- println("z.flatMap {")
        _ <- indent
        _ <- println("case s @ Some(_) => Consequence.success(s)")
        _ <- println("case None => record.getAsContextC[A](key)")
        _ <- outdent
        _ <- println("}")
        _ <- outdent
        _ <- println("}")
        _ <- outdent
        _ <- println("}")
        _ <- println()
        _ <- println("private def _record_with_derived_target_aliases(")
        _ <- indent
        _ <- println("record: Record,")
        _ <- println("target: String,")
        _ <- println("keys: List[String]")
        _ <- outdent
        _ <- println("): Record = {")
        _ <- indent
        _ <- println("val current = record.getAny(target)")
        _ <- println("val alias = keys.iterator.filterNot(_ == target).flatMap(record.getAny).nextOption()")
        _ <- println("if (current.isEmpty && alias.isDefined) record ++ Record.dataAuto(target -> alias.get) else record")
        _ <- outdent
        _ <- println("}")
        _ <- println()
        _ <- println("private def _record_get_record(record: Record, keys: List[String]): Consequence[Option[Record]] =")
        _ <- println("  _record_get_as_c[Record](record, keys)")
        _ <- println()
        _ <- _nested_reader_methods
        _ <- println("private def _record_get_vector_as_c[A](record: Record, keys: List[String])(using vr: org.goldenport.convert.ValueReader[A]): Consequence[Option[Vector[A]]] =")
        _ <- println("  _record_get_as_c[Vector[A]](record, keys)(using org.goldenport.convert.ValueReader.vector(vr, allowSingle = true))")
        _ <- println()
        _ <- println("private def _record_get_vector_as_context_c[A](record: Record, keys: List[String])(using vr: org.goldenport.convert.ValueReader[A], ctx: org.goldenport.context.ExecutionContext): Consequence[Option[Vector[A]]] =")
        _ <- println("  _record_get_as_context_c[Vector[A]](record, keys)(using org.goldenport.convert.ValueReader.vector(vr, allowSingle = true), ctx)")
        _ <- println()
      } yield ()
      _ <- if (_has_typed_record_collection) {
        for {
          _ <- println("private def _record_get_vector_of_record_c[A](record: Record, keys: List[String])(decode: Record => Consequence[A])(using classtag: scala.reflect.ClassTag[A]): Consequence[Option[Vector[A]]] =")
          _ <- println("  _record_get_as_c[Vector[A]](record, keys)(using org.goldenport.convert.ValueReader.vector(org.goldenport.convert.ValueReader.recordReader[A](decode)))")
        } yield ()
      } else unit
    } yield ()

  protected def builder_part: GenM[Unit] =
    if (is_value)
      for {
        _ <- separator
        _ <- builder
        _ <- separator
        _ <- createc_method_required
        _ <- separator
        _ <- createc_method_required_with_execution_context
        _ <- separator
        _ <- create_method
        _ <- separator
        _ <- create_method_with_execution_context
        _ <- separator
        _ <- create_recordc_method
        _ <- separator
        _ <- create_recordc_method_with_execution_context
        _ <- separator
        _ <- create_record_method
        _ <- separator
        _ <- create_record_method_with_execution_context
      } yield {}
    else
      unit

  protected def builder: GenM[Unit] =
    for {
      _ <- print("case class Builder")
      _ <- parameter_list(to_builder_parameters(clazz.attributeSequence))
      _ <- println(" {")
      _ <- indent
      _ <- builder_with_methods
      _ <- separator
      _ <- builder_buildc_method
      _ <- separator
      _ <- builder_buildc_with_execution_context_method
      _ <- separator
      _ <- builder_build_method
      _ <- separator
      _ <- builder_build_recordc_method
      _ <- separator
      _ <- builder_build_recordc_with_execution_context_method
      _ <- separator
      _ <- builder_build_record_method
      _ <- outdent
      _ <- println("}")
      _ <- separator
      _ <- println("object Builder {")
      _ <- indent
      _ <- outdent
      _ <- println("}")
    } yield ()

  protected def to_builder_parameters(p: AttributeSequence): ParameterSequence =
    ParameterSequence(p.attributes.map(to_builder_parameter) :+ Parameter(ParameterName("_failures"), TypeName.failureVector, true, true))

  protected def to_builder_parameter(p: Attribute): Parameter =
    Parameter(ParameterName(p.name.name), to_optionable_type(p.typeName), true, true)

  protected def to_optionable_type(p: TypeName): TypeName = {
    p match {
      case m: TypeName.Structured => {
        TypeName.option(m)
      }
      case m: TypeName.Primitive => TypeName.option(m)
      case m: TypeName.Plain => TypeName.option(m)
      case m: TypeName.Container if is_condition_type(m) => TypeName.option(m)
      case m: TypeName.Container if is_update_type(m) => TypeName.option(m)
      case m: TypeName.Container if m.isNonEmptyVector => TypeName.option(m)
      case m: TypeName.Container => m
      case m: TypeName.Function => RAISE.notImplementedYetDefect("Function")
      case m: TypeName.Unit => RAISE.notImplementedYetDefect("Unit")
    }
  }

  protected final def is_condition_type(p: TypeName): Boolean = p match {
    case m: TypeName.Container =>
      m.container.name == "Condition" ||
      m.container.fullName == "org.simplemodeling.model.directive.Condition"
    case _ => false
  }

  protected final def is_option_condition_type(p: TypeName): Boolean = p match {
    case m: TypeName.Container if m.isOption => is_condition_type(m.containee)
    case _ => false
  }

  protected final def is_update_type(p: TypeName): Boolean = p match {
    case m: TypeName.Container =>
      m.container.name == "Update" ||
      m.container.fullName == "org.simplemodeling.model.directive.Update"
    case _ => false
  }

  protected final def is_option_update_type(p: TypeName): Boolean = p match {
    case m: TypeName.Container if m.isOption => is_update_type(m.containee)
    case _ => false
  }

  protected def define_case_class(
    name: ClassName,
    params: ParameterSequence,
    methods: MethodCompartment
  ): GenM[Unit] =
    for {
      _ <- print("case class ")
      _ <- println(name.name)
      _ <- parameter_list(params)
      _ <- println(" {")
      _ <- indent
      _ <- define_methods(methods)
      _ <- outdent
      _ <- println("}")
      _ <- separator
      _ <- print("object ")
      _ <- print(name.name)
      _ <- println(" {")
      _ <- indent
      _ <- outdent
      _ <- println("}")
    } yield ()

  protected def define_methods(p: MethodCompartment): GenM[Unit] =
    p.methods.traverse_(define_method)

  protected def define_method(p: SMethod): GenM[Unit] =
    for {
      _ <- separator
      _ <- print("def ")
      _ <- print(p.name.name)
      _ <- parameter_list(p.parameters)
      _ <- print(": ")
      _ <- print(p.returnType.name)
      _ <- p.body match {
        case Some(s) => for {
          _ <- println(" = {")
          _ <- indent
          _ <- s()
          _ <- outdent
          _ <- println("}")
        } yield ()
        case None => unit
      }
    } yield ()

  protected def define_method(
    name: String,
    rtype: SClassBase,
    param: Parameter,
    params: Parameter*
  )(body: => GenM[Unit]): GenM[Unit] =
    define_method(name, rtype, (param +: params))(body)

  protected def define_method(
    name: String,
    rtype: TypeName,
    param: Parameter,
    params: Parameter*
  )(body: => GenM[Unit]): GenM[Unit] =
    define_method(name, rtype, (param +: params))(body)

  protected def define_method(
    name: String,
    rtype: SClassBase,
    params: Seq[Parameter]
  )(body: => GenM[Unit]): GenM[Unit] =
    define_method(name, TypeName.create(rtype), params)(body)

  protected def define_method(
    name: String,
    rtype: TypeName,
    params: Seq[Parameter]
  )(body: => GenM[Unit]): GenM[Unit] = {
    val m = SMethod.query(name, rtype, params)(body)
    define_method(m)
  }

  // protected def define_cmethods_force(
  //   name: String,
  //   rtype: TypeName,
  //   param: Parameter,
  //   params: Parameter*
  // )(body: => GenM[Unit]): GenM[Unit] =
  //   define_cmethods_force(name, rtype, param +: params)(body)

  // protected def define_cmethods_force(
  //   name: String,
  //   rtype: TypeName,
  //   params: Seq[Parameter]
  // )(body: => GenM[Unit]): GenM[Unit] = RAISE.notImplementedYetDefect

  protected def define_cmethods(
    name: String,
    rtype: TypeName,
    param: Parameter,
    params: Parameter*
  )(body: => GenM[Unit]): GenM[Unit] =
    define_cmethods(name, rtype, param +: params)(body)

  protected def define_cmethods(
    name: String,
    rtype: TypeName,
    params: Seq[Parameter]
  )(body: => GenM[Unit]): GenM[Unit] =
    define_cmethods_safe(name, rtype, params)(body)

  protected def define_cmethods_safe(
    name: String,
    rtype: TypeName,
    params: Seq[Parameter]
  )(body: => GenM[Unit]): GenM[Unit] = {
    val cname = name + "C"
    for {
      _ <- define_method_delegate(name, cname, type_consequence(rtype), params)
      _ <- define_method(cname, type_consequence(rtype), params)(body)
      _ <- define_method_unsafe_consequence_take(name, rtype, params)
    } yield ()
  }

  private def _derived_attribute_methods: GenM[Unit] =
    intercalateTraverse_(clazz.directive.derivedAttributes, separator)(_derived_attribute_methods)

  private def _derived_attribute_methods(p: Attribute): GenM[Unit] =
    if (_is_projection_command_class)
      unit
    else
      p.derived.map(_.trim).filterNot(_.isEmpty) match {
        case Some(target) if !target.contains(",") =>
          _derived_alias_methods(p, target)
        case Some(_) =>
          _derived_computed_placeholder(p)
        case None =>
          unit
      }

  private def _is_projection_command_class: Boolean = {
    val pkg = clazz.packageName.name
    pkg.endsWith(".query") || pkg.endsWith(".update")
  }

  private def _derived_alias_methods(
    p: Attribute,
    target: String
  ): GenM[Unit] = {
    val name = p.name.name
    val title = StringUtils.makeTitle(name)
    target match {
      case "title" =>
        for {
          _ <- println(s"def $name: String = title")
          _ <- println()
          _ <- println(s"def $name(locale: java.util.Locale): String = title(locale)")
          _ <- println()
          _ <- println(s"def with$title(value: String): ${clazz.className.name} =")
          _ <- indent
          _ <- println("withNameAttributes(org.simplemodeling.model.value.NameAttributes.Builder(nameAttributes).withTitle(value).build())")
          _ <- outdent
        } yield ()
      case "content" =>
        for {
          _ <- println(s"def $name: Option[org.simplemodeling.model.value.ContentBody] = content")
          _ <- println()
          _ <- println(s"def with$title(value: String): ${clazz.className.name} =")
          _ <- indent
          _ <- println("withContentAttributes(org.simplemodeling.model.value.ContentAttributes.Builder(contentAttributes).withContent(value).build())")
          _ <- outdent
        } yield ()
      case "ownerId" =>
        for {
          _ <- println(s"def $name: String = ownerId")
          _ <- println()
          _ <- println(s"def with$title(value: String): ${clazz.className.name} =")
          _ <- indent
          _ <- println("withSecurityAttributes(securityAttributes.copy(ownerId = org.goldenport.datatype.ObjectId(org.goldenport.datatype.Identifier(value))))")
          _ <- outdent
        } yield ()
      case other =>
        for {
          _ <- println(s"def $name = $other")
        } yield ()
    }
  }

  private def _derived_computed_placeholder(p: Attribute): GenM[Unit] =
    for {
      _ <- println(s"// derived computed attribute ${p.name.name}: ${p.derived.getOrElse("")}")
    } yield ()

  protected def define_cmethods_unsafe(
    name: String,
    rtype: TypeName,
    params: Seq[Parameter]
  )(body: => GenM[Unit]): GenM[Unit] = {
    val cname = name + "C"
    val uname = name + "U"
    for {
      _ <- define_method(cname, type_consequence(rtype), params)(body)
      _ <- define_method_consequence_take(name, rtype, params)
      _ <- define_method_consequence_take(uname, rtype, params)
    } yield ()
  }

  protected def define_method_delegate(
    name: String,
    target: String,
    rtype: SClassBase,
    param: Parameter,
    params: Parameter*
  ): GenM[Unit] = define_method_delegate(
    name,
    target,
    TypeName.create(rtype),
    param +: params
  )

  protected def define_method_delegate(
    name: String,
    target: String,
    rtype: TypeName,
    param: Parameter,
    params: Parameter*
  ): GenM[Unit] = define_method_delegate(name, target, rtype, param +: params)

  protected def define_method_delegate(
    name: String,
    target: String,
    rtype: TypeName,
    params: Seq[Parameter]
  ): GenM[Unit] = {
    val m = SMethod.query(s"${name}", rtype, params) {
      println(s"""${target}(${params.map(_.name.name).mkString(" ,")})""")
    }
    define_method(m)
  }

  protected def define_method_consequence_take(
    name: String,
    rtype: SClassBase,
    param: Parameter,
    params: Parameter*
  ): GenM[Unit] = define_method_consequence_take(
    name,
    TypeName.create(rtype),
    (param +: params)
  )

  protected def define_method_consequence_take(
    name: String,
    rtype: TypeName,
    param: Parameter,
    params: Parameter*
  ): GenM[Unit] = define_method_consequence_take(name, rtype, param +: params)

  protected def define_method_consequence_take(
    name: String,
    rtype: TypeName,
    params: Seq[Parameter]
  ): GenM[Unit] = {
    val m = SMethod.query(s"${name}", rtype, params) {
      println(s"""${name}C(${params.map(_.name.name).mkString(" ,")}).TAKE""")
    }
    define_method(m)
  }

  protected def define_method_unsafe_consequence_take(
    name: String,
    rtype: TypeName,
    params: Seq[Parameter]
  ): GenM[Unit] = {
    val m = SMethod.query(s"${name}U", rtype, params) {
      println(s"""${name}C(${params.map(_.name.name).mkString(" ,")}).TAKE""")
    }
    define_method(m)
  }

  protected def builder_with_methods: GenM[Unit] = {
    val params = clazz.parameterSequence.parameters
    FoldTraverseUtil.intercalateTraverse_(
      params,
      separator
    )(_builder_with_methods)
  }

  protected val package_type = clazz.packageName

  protected def consequence_type(p: TypeName): TypeName = TypeName.consequence(p)

  protected val builder_type = TypeName(clazz.packageName, s"${clazz.className.name}.Builder")

  protected val consequence_builder_type = consequence_type(builder_type)

  protected final def option_type(p: TypeName): TypeName = scala_context.optionType(p)

  protected final def string_type: TypeName = scala_context.stringType

  protected final def raw_parameter(p: Parameter): Parameter = {
    p.typeName match {
      case TypeName.Container(_, containee) => p.copy(typeName = containee)
      case _ => p
    }
  }

  protected final def option_parameter(p: Parameter): Parameter = scala_context.optionParameter(p)

  protected final def string_parameter(p: Parameter): Parameter = scala_context.stringParameter(p)

  protected final def short_parameter(p: Parameter): Parameter = scala_context.shortParameter(p)

  protected final def int_parameter(p: Parameter): Parameter = scala_context.intParameter(p)

  protected final def long_parameter(p: Parameter): Parameter = scala_context.longParameter(p)

  protected final def float_parameter(p: Parameter): Parameter = scala_context.floatParameter(p)

  protected final def double_parameter(p: Parameter): Parameter = scala_context.doubleParameter(p)

  protected final def bigint_parameter(p: Parameter): Parameter = scala_context.bigintParameter(p)

  protected final def bigdecimal_parameter(p: Parameter): Parameter = scala_context.bigdecimalParameter(p)


  protected final def type_consequence(p: TypeName): TypeName = TypeName.consequence(p)

  private def _builder_with_methods(p: Parameter): GenM[Unit] = {
    val propname = p.name.name
    def _method_name_ = "with" + StringUtils.makeTitle(propname)
    val optionp = Parameter(p.name, option_type(p.typeName))

    if (is_condition_type(p.typeName)) {
      for {
        _ <- define_method(_method_name_, builder_type, raw_parameter(p)) {
          println("copy(", propname, " = Some(Condition.is(", propname, ")), _failures = _failures)")
        }
        _ <- define_method(_method_name_, builder_type, p) {
          println("copy(", propname, " = Some(", propname, "), _failures = _failures)")
        }
      } yield ()
    } else if (is_update_type(p.typeName)) {
      for {
        _ <- define_method(_method_name_, builder_type, raw_parameter(p)) {
          println("copy(", propname, " = Some(Update.set(", propname, ")), _failures = _failures)")
        }
        _ <- define_method(_method_name_, builder_type, p) {
          println("copy(", propname, " = Some(", propname, "), _failures = _failures)")
        }
      } yield ()
    } else {
      p.typeName match {
        case m: TypeName.Container if m.isNonEmptyVector =>
          for {
            _ <- define_method(_method_name_, builder_type, raw_parameter(p)) {
              println("copy(", propname, " = Some(NonEmptyVector.one(", propname, ")), _failures = _failures)")
            }
            _ <- if (_is_nested_ordered_container(m))
              println(s"""@scala.annotation.targetName("${_method_name_}Collection")""")
            else unit
            _ <- define_method(_method_name_, builder_type, p) {
              println("copy(", propname, " = Some(", propname, "), _failures = _failures)")
            }
          } yield ()
        case m: TypeName.Container if m.isList || m.isVector || m.isSet || _is_seq_container(m) => {
          for {
            _ <- define_method(_method_name_, builder_type, raw_parameter(p)) {
              println("copy(", propname, " = ", _container_wrap_expression(propname, m), ", _failures = _failures)")
            }
            _ <- if (_is_nested_ordered_container(m))
              println(s"""@scala.annotation.targetName("${_method_name_}Collection")""")
            else unit
            _ <- define_method(_method_name_, builder_type, option_parameter(p)) {
              println("copy(", propname, " = ", propname, ", _failures = _failures)")
            }
          } yield ()
        }
        case _ =>
          for {
            _ <- define_method(_method_name_, builder_type, raw_parameter(p)) {
              println("copy(", propname, " = Some(", propname, "), _failures = _failures)")
            }
            _ <- define_method(_method_name_, builder_type, option_parameter(p)) {
              println("copy(", propname, " = ", propname, ", _failures = _failures)")
            }
            _ <- _builder_with_methods_parse(p)
          } yield ()
      }
    }
  }

  private def _builder_with_methods_parse(p: Parameter): GenM[Unit] =
    if (
      p.typeName.isString ||
      p.typeName.name == "String" ||
      _is_record_type(p.typeName) ||
      _is_option_string_type(p.typeName) ||
      _is_collection_type(p.typeName) ||
      _is_simple_object_attribute_type(p.typeName) ||
      _is_object_parameter_type(p.typeName) ||
      is_condition_type(p.typeName) ||
      is_option_condition_type(p.typeName) ||
      is_update_type(p.typeName) ||
      is_option_update_type(p.typeName)
    ) {
      unit
    } else {
      for {
        _ <- _builder_with_method_parse(p.name.name, p.typeName, string_parameter(p))
        _ <- _builder_with_methods_parse_number(p)
      } yield ()
    }

  private def _is_option_string_type(p: TypeName): Boolean = p match {
    case m: TypeName.Container if m.isOption =>
      m.containee.isString || m.containee.name == "String"
    case _ =>
      false
  }

  private def _is_record_type(p: TypeName): Boolean =
    p.toRawType.fullName == "org.goldenport.record.Record"

  private val _simple_object_attribute_type_names: Set[String] = Set(
    "NameAttributes",
    "DescriptiveAttributes",
    "LifecycleAttributes",
    "PublicationAttributes",
    "SecurityAttributes",
    "ResourceAttributes",
    "AuditAttributes",
    "MediaAttributes",
    "ContextualAttributes",
    "NameAttributesUpdate",
    "DescriptiveAttributesUpdate",
    "LifecycleAttributesUpdate",
    "PublicationAttributesUpdate",
    "SecurityAttributesUpdate",
    "ResourceAttributesUpdate",
    "AuditAttributesUpdate",
    "MediaAttributesUpdate",
    "ContextualAttributesUpdate",
    "NameAttributesQuery",
    "DescriptiveAttributesQuery",
    "LifecycleAttributesQuery",
    "PublicationAttributesQuery",
    "SecurityAttributesQuery",
    "ResourceAttributesQuery",
    "AuditAttributesQuery",
    "MediaAttributesQuery",
    "ContextualAttributesQuery"
  )

  private def _is_simple_object_attribute_type(p: TypeName): Boolean =
    p.contentType match {
      case TypeName.Plain(pkg, name, _) =>
        pkg.name == "org.simplemodeling.model.value" && _simple_object_attribute_type_names.contains(name)
      case _ =>
        false
    }

  private def _is_collection_type(p: TypeName): Boolean = p match {
    case m: TypeName.Container => {
      m.isCollection || _is_seq_container(m)
    }
    case _ => false
  }

  private def _container_wrap_expression(name: String, p: TypeName.Container): String =
    if (p.isList)
      s"List($name)"
    else if (p.isVector)
      s"Vector($name)"
    else if (p.isSet)
      s"Set($name)"
    else if (p.isNonEmptyVector)
      s"NonEmptyVector.one($name)"
    else if (_is_seq_container(p)) {
      p.container.fullName + "(" + name + ")"
    }
    else
      name

  private def _builder_with_methods_parse_number(p: Parameter): GenM[Unit] =
    if (p.typeName.isNumberOrigin) {
      for {
        _ <- _builder_with_method_parse_if_required(p.name.name, p.typeName, short_parameter(p))
        _ <- _builder_with_method_parse_if_required(p.name.name, p.typeName, int_parameter(p))
        _ <- _builder_with_method_parse_if_required(p.name.name, p.typeName, long_parameter(p))
        _ <- _builder_with_method_parse_if_required(p.name.name, p.typeName, float_parameter(p))
        _ <- _builder_with_method_parse_if_required(p.name.name, p.typeName, double_parameter(p))
        _ <- _builder_with_method_parse_if_required(p.name.name, p.typeName, bigint_parameter(p))
        _ <- _builder_with_method_parse_if_required(p.name.name, p.typeName, bigdecimal_parameter(p))
      } yield ()
    } else {
      unit
    }

  private def _builder_with_method_parse_if_required(name: String, proptype: TypeName, param: Parameter): GenM[Unit] =
    if (proptype.contentType == param.typeName)
      unit
    else
      _builder_with_method_parse(name, proptype, param)

  private def _builder_with_method_parse(name: String, proptype: TypeName, param: Parameter): GenM[Unit] = 
    proptype match {
      case m: TypeName.Primitive =>
        _builder_with_method_parse_primitive(name, m, param)
      case m => _builder_with_method_parse_plain(name, m, param)
    }

  private def _builder_with_method_parse_primitive(name: String, proptype: TypeName.Primitive, param: Parameter): GenM[Unit] =
    if (param.typeName.isPrimitive)
      _builder_with_method_parse_primitive_primitive(name, proptype, param)
    else
      _builder_with_method_parse_primitive_plain(name, proptype, param)

  private def _builder_with_method_parse_primitive_primitive(name: String, proptype: TypeName.Primitive, param: Parameter): GenM[Unit] = {
    val methodname = with_method_name(name)
    val varname = name
    val propname = name
    val primitivename = StringUtils.makeTitle(proptype.datatype.name)
    define_cmethods(methodname, builder_type, param) {
      println("Consequence.to", primitivename, "(", varname, ").map(x => copy(", propname, " = Some(x), _failures = _failures))")
    }
  }

  private def _builder_with_method_parse_primitive_plain(name: String, proptype: TypeName.Primitive, param: Parameter): GenM[Unit] = {
    val methodname = with_method_name(name)
    val varname = name
    val propname = name
    val primitivename = proptype.name
    define_cmethods(methodname, builder_type, param) {
      println(varname, ".to" + primitivename, ".map(x => copy(", propname, " = Some(x), _failures = _failures))")
    }
  }

  private def _builder_with_method_parse_plain(name: String, proptype: TypeName, param: Parameter): GenM[Unit] = {
    proptype match {
      case m: TypeName.Container =>
        if (m.isOption)
          _builder_with_method_parse_plain_option(name, m.containee, param)
        else
          println("???")
      case m if m.isString || m.name == "String" =>
        _builder_with_method_parse_plain_string(name, param)
      case m => _builder_with_method_parse_plain_nooption(name, proptype, param)
    }
  }

  private def _builder_with_method_parse_plain_string(name: String, param: Parameter): GenM[Unit] = {
    val methodname = with_method_name(name)
    define_method(methodname, builder_type, param) {
      println("copy(", name, " = Some(", name, "), _failures = _failures)")
    }
  }

  private def _builder_with_method_parse_plain_nooption(name: String, proptype: TypeName, param: Parameter): GenM[Unit] = {
    val methodname = with_method_name(name)
    val propname = name
    // define_cmethods(methodname, builder_type, param) {
    //   println(proptype.name, ".parse(", varname, ").map(x => copy(", propname, " = Some(x)))")
    // }
    _builder_with_methods_parse_plain_nooption(methodname, propname, proptype, param)
  }

  private def _builder_with_method_parse_plain_option(name: String, proptype: TypeName, param: Parameter): GenM[Unit] = {
    val methodname = with_method_name(name)
    val propname = name
    // define_cmethods(methodname, builder_type, param) {
    //   println(proptype.name, ".parse(", varname, ").map(x => copy(", propname, " = Some(x)))")
    // }
    _builder_with_methods_parse_plain_option(methodname, propname, proptype, param)
  }

  // private def _builder_define_with_methods() = {
  //   for {
  //     _ <- _define_method_within_failure()
  //   } yield ()
  // }

  private def _builder_with_methods_parse_plain_nooption(
    methodname: String,
    propname: String,
    proptype: TypeName,
    param: Parameter
  ) = {
    for {
      _ <- _builder_with_method_parse_plain_nooption_nooption(methodname, propname, proptype, param)
      _ <- _builder_with_method_parse_plain_nooption_option(methodname, propname, param)
    } yield ()
  }

  private def _builder_with_methods_parse_plain_option(
    methodname: String,
    propname: String,
    proptype: TypeName,
    param: Parameter
  ) = {
    for {
      _ <- _builder_with_method_parse_plain_option_nooption(methodname, propname, proptype, param)
      _ <- _builder_with_method_parse_plain_option_option(methodname, propname, param)
    } yield ()
  }

  private def _builder_with_method_parse_plain_nooption_nooption(
    methodname: String,
    propname: String,
    proptype: TypeName,
    param: Parameter
  ) = {
    // define_method(methodname, builder_type, param) {
    //   block(s"${proptype.name}.parse(${propname}) match") {
    //     for {
    //       _ <- println(s"case Consequence.Success(s) => copy(${propname} = s)")
    //       _ <- println(s"case m: Consequence.Failure[_] => copy(_failures = _failures :+ m)")
    //     } yield ()
    //   }
    // }
    _builder_with_method_parse_plain_option_nooption(methodname, propname, proptype, param)
  }

  private def _builder_with_method_parse_plain_nooption_option(
    methodname: String,
    propname: String,
    param: Parameter
  ) = {
    // define_method(methodname, builder_type, param) {
    //   block(s"${propname} match") {
    //     for {
    //       _ <- println(s"case Some(s) => ${methodname}(s)")
    //       _ <- println(s"case None => this")
    //     } yield ()
    //   }
    // }
    _builder_with_method_parse_plain_option_option(methodname, propname, param)
  }

  private def _builder_with_method_parse_plain_option_nooption(
    methodname: String,
    propname: String,
    proptype: TypeName,
    param: Parameter
  ) = {
    define_method(methodname, builder_type, param.toRawType) {
      val expr = if (_is_object_parameter_type(proptype)) s"${proptype.name}.createC(${propname})" else s"summon[org.goldenport.convert.ValueReader[${proptype.fullName}]].readC(${propname})"
      block(s"${expr} match") {
        for {
          _ <- println(s"case Consequence.Success(s) => copy(${propname} = Some(s), _failures = _failures)")
          _ <- println(s"case m: Consequence.Failure[_] => copy(_failures = _failures :+ m)")
        } yield ()
      }
    }
  }

  private def _builder_with_method_parse_plain_option_option(
    methodname: String,
    propname: String,
    param: Parameter
  ) = {
    define_method(s"${methodname}Option", builder_type, param.toOptionType) {
      block(s"${propname} match") {
        for {
          _ <- println(s"case Some(s) => ${methodname}(s)")
          _ <- println(s"case None => this")
        } yield ()
      }
    }
  }

  protected final def with_method_name(name: String): String =
    s"with${StringUtils.makeTitle(name)}"

  protected def builder_buildc_method: GenM[Unit] = {
    val m = SMethod.query("buildC", TypeName.consequence(clazz)) {
      _builder_buildc_method_body(builder_parameter)
    }
    define_method(m)
  }

  protected def builder_buildc_with_execution_context_method: GenM[Unit] =
    if (clazz.directive.isCreate)
      for {
        _ <- print("def buildCWithExecutionContext(using ctx: org.goldenport.cncf.context.ExecutionContext): ")
        _ <- print(TypeName.consequence(clazz).name)
        _ <- println(" = {")
        _ <- indent
        _ <- _builder_buildc_method_body(builder_parameter_with_execution_context)
        _ <- outdent
        _ <- println("}")
      } yield ()
    else
      unit

  private def _builder_buildc_method_body(param: Parameter => GenM[Unit]): GenM[Unit] = {
    val params = clazz.parameterSequence.parameters
    if (params.isEmpty)
      println(s"Consequence.success(${clazz.className.name}.apply())")
    else
      for {
        _ <- println("Consequence.ValidatedBuilder.run { builder =>")
        _ <- indent
        _ <- _builder_buildc_validated_reads(params, param)
        _ <- println("builder.build {")
        _ <- indent
        _ <- _builder_buildc_validated_constructor(params)
        _ <- outdent
        _ <- println("}")
        _ <- outdent
        _ <- println("}")
      } yield ()
  }

  private def _builder_buildc_validated_reads(
    params: Seq[Parameter],
    param: Parameter => GenM[Unit]
  ): GenM[Unit] =
    params.toList.zipWithIndex.traverse_ { case (p, i) =>
      for {
        _ <- print(s"val v${i} = builder.read(")
        _ <- param(p)
        _ <- println(")")
      } yield ()
    }

  private def _builder_buildc_validated_constructor(params: Seq[Parameter]): GenM[Unit] = {
    val values = params.toList.zipWithIndex
    for {
      _ <- println(s"${clazz.className.name}(")
      _ <- indent
      _ <- values.traverse_ { case (_, i) =>
        if (i == values.length - 1)
          println(s"v${i}.value")
        else
          println(s"v${i}.value,")
      }
      _ <- outdent
      _ <- println(")")
    } yield ()
  }

  protected def builder_parameters: GenM[Unit] = {
    val a = clazz.parameterSequence
    a.parameters.lastOption match {
      case Some(s) => for {
        _ <- a.parameters.init.traverse_(builder_parameter)
        _ <- builder_parameter_last(s)
      } yield ()
      case None => unit
    }
  }

  protected def builder_parameters_with_execution_context: GenM[Unit] = {
    val a = clazz.parameterSequence
    a.parameters.lastOption match {
      case Some(s) => for {
        _ <- a.parameters.init.traverse_(builder_parameter_with_execution_context)
        _ <- builder_parameter_with_execution_context_last(s)
      } yield ()
      case None => unit
    }
  }

  protected def builder_parameter(p: Parameter): GenM[Unit] =
    print(builder_parameter_line(p))

  protected def builder_parameter_last(p: Parameter): GenM[Unit] =
    println(builder_parameter_line(p))

  protected def builder_parameter_with_execution_context(p: Parameter): GenM[Unit] =
    print(builder_parameter_line_with_execution_context(p))

  protected def builder_parameter_with_execution_context_last(p: Parameter): GenM[Unit] =
    println(builder_parameter_line_with_execution_context(p))

  protected def builder_parameter_line(p: Parameter): String =
    p.typeName match {
      case m: TypeName.Container => builder_parameter_line_container(p, m)
      case m => builder_parameter_line_raw(p)
    }

  protected def builder_parameter_line_with_execution_context(p: Parameter): String =
    p.typeName match {
      case m: TypeName.Container => builder_parameter_line_container_with_execution_context(p, m)
      case _ => builder_parameter_line_raw(p)
    }

  protected def builder_parameter_line_raw(p: Parameter): String =
    builder_parameter_line_raw(p.name.name)

  protected def builder_parameter_line_raw(p: String): String =
    _builder_default_expression_raw(p) match {
      case Some(expr) =>
        s"Consequence.success($p.getOrElse($expr))"
      case None =>
        s"Consequence.successOrPropertyNotFound(${property_name(p)}, $p)"
    }

  protected def builder_parameter_line_container(
    p: Parameter,
    container: TypeName.Container
  ): String =
    if (container.isOption)
      builder_parameter_line_container_option(p)
    else if (is_update_type(container))
      s"Consequence.success(${p.name.name}.getOrElse(Update.noop[${container.containee.name}]))"
    else if (is_condition_type(container))
      s"Consequence.success(${p.name.name}.getOrElse(Condition.any[${container.containee.name}]))"
    else if (container.isList)
      s"Consequence.success(${p.name.name})"
    else if (container.isVector)
      s"Consequence.success(${p.name.name})"
    else if (_is_seq_container(container)) {
      s"Consequence.success(${p.name.name})"
    }
    else if (container.isSet)
      s"Consequence.success(${p.name.name})"
    else if (container.isNonEmptyVector)
      s"Consequence.successOrPropertyNotFound(${property_name(p.name.name)}, ${p.name.name})"
    else
      RAISE.noReachDefect

  protected def builder_parameter_line_container_with_execution_context(
    p: Parameter,
    container: TypeName.Container
  ): String =
    if (container.isOption)
      _context_default_expression(p) match {
        case Some(expr) => s"Consequence.success(${p.name.name}.orElse($expr))"
        case None => builder_parameter_line_container_option(p)
      }
    else
      builder_parameter_line_container(p, container)

  protected def builder_parameter_line_container_option(
    p: Parameter
  ): String = s"Consequence.success(${p.name})"

  protected def builder_build_method: GenM[Unit] =
    for {
      _ <- print("def build(): ")
      _ <- print(clazz.className.name)
      _ <- println(" = {")
      _ <- indent
      _ <- println("buildC().TAKE")
      _ <- outdent
      _ <- println("}")
    } yield ()

  protected def builder_build_recordc_method: GenM[Unit] = {
    val m = SMethod.query("buildC", TypeName.consequence(clazz), Parameter.record) {
      if (is_update) {
        for {
          _ <- println(s"def _build_changes_(record: Record): Consequence[${clazz.className.name}] = {")
          _ <- indent
          _ <- _builder_buildc_method_body(_build_record_param)
          _ <- outdent
          _ <- println("}")
          _ <- println("_build_changes_(org.simplemodeling.model.directive.Update.toChangesRecord(record))")
        } yield ()
      } else {
        _builder_buildc_method_body(_build_record_param)
      }
    }
    define_method(m)
  }

  protected def builder_build_recordc_with_execution_context_method: GenM[Unit] =
    if (clazz.directive.isCreate)
      for {
        _ <- print("def buildCWithExecutionContext(record: Record)(using ctx: org.goldenport.cncf.context.ExecutionContext): ")
        _ <- print(TypeName.consequence(clazz).name)
        _ <- println(" = {")
        _ <- indent
        _ <- println("def _record_get_as_c[A](record: Record, keys: List[String])(using vr: org.goldenport.convert.ValueReader[A]): Consequence[Option[A]] =")
        _ <- indent
        _ <- println("_record_get_as_context_c(record, keys)(using vr, ctx)")
        _ <- outdent
        _ <- println("def _record_get_vector_as_c[A](record: Record, keys: List[String])(using vr: org.goldenport.convert.ValueReader[A]): Consequence[Option[Vector[A]]] =")
        _ <- indent
        _ <- println("_record_get_vector_as_context_c(record, keys)(using vr, ctx)")
        _ <- outdent
        _ <- _builder_buildc_method_body(_build_record_param_with_execution_context)
        _ <- outdent
        _ <- println("}")
      } yield ()
    else
      unit

  private def _builder_record_parameters: GenM[Unit] = {
    val params = clazz.parameterSequence.parameters
    for {
      _ <- FoldTraverseUtil.intercalateTraverseWithEnd_(
        params,
        println(", "),
        println()
      )(_build_record_param)
    } yield ()
  }

  private def _builder_record_parameters_with_execution_context: GenM[Unit] = {
    val params = clazz.parameterSequence.parameters
    for {
      _ <- FoldTraverseUtil.intercalateTraverseWithEnd_(
        params,
        println(", "),
        println()
      )(_build_record_param_with_execution_context)
    } yield ()
  }

  private def _build_record_param(p: Parameter): GenM[Unit] =
    _build_param_or_var(p)(_get_record_param(p))

  private def _build_record_param_with_execution_context(p: Parameter): GenM[Unit] =
    p.typeName match {
      case m: TypeName.Container if m.isOption =>
        _context_default_expression(p) match {
          case Some(expr) =>
            for {
              _ <- print("_record_get_as_c[", p.toRawType.typeName.name, "](record, ", input_keys_name(p.name.name), ")")
              _ <- print(".map(_  orElse ", p.name.name, ".orElse(", expr, "))")
            } yield ()
          case None =>
            _build_record_param(p)
        }
      case _ =>
        _build_record_param(p)
    }

  private def _build_param_or_var(p: Parameter)(param: => GenM[Unit]): GenM[Unit] =
    p.typeName match {
      case m: TypeName.Container if m.isOption && _is_simple_object_attribute_type(m.containee) =>
        _build_param_or_var_simple_object_attribute(p)
      case m: TypeName.Container if m.isOption && _is_record_type(m.containee) =>
        _build_param_or_var_optional_record(p)
      case m: TypeName.Container if m.isOption && _is_record_decodable_object_type(m.containee) =>
        _build_param_or_var_optional_object(p, m)
      case m: TypeName.Container => _build_param_or_var_container(p, m)(param)
      case _ => _build_param_or_var_raw(p)(param)
    }

  private def _build_param_or_var_raw(p: Parameter)(param: => GenM[Unit]): GenM[Unit] =
    if (_has_required_shared_expiry && p.name.name == "expiresAt")
      for {
        _ <- print("_shared_expiry_c(record).flatMap {")
        _ <- println()
        _ <- indent
        _ <- println("case Some(s) => Consequence.success(s)")
        _ <- _build_param_or_var_raw_default(p)
        _ <- outdent
        _ <- print("}")
      } yield ()
    else if (_has_required_shared_expiry && !is_update && p.name.name == "resourceAttributes")
      print("_shared_resource_c(record).map(_.getOrElse(resourceAttributes.getOrElse(org.simplemodeling.model.value.ResourceAttributes())))")
    else if (_is_name_attributes_raw_parameter(p))
      if (_is_independent_composition_child) _build_composition_child_names(p)
      else _build_param_or_var_name_attributes(p)
    else if (_is_name_attributes_update_raw_parameter(p))
      if (_is_independent_composition_child) _build_composition_child_update(p, ismedia = false)
      else _build_param_or_var_name_attributes_update(p)
    else if (_is_descriptive_attributes_raw_parameter(p)) {
      if (_is_independent_composition_child) _build_composition_child_description(p)
      else _build_param_or_var_descriptive_attributes(p)
    }
    else if (_is_content_attributes_raw_parameter(p))
      _build_param_or_var_content_attributes(p)
    else if (_is_composition_child_media(p, "MediaAttributes"))
      _build_composition_child_media(p)
    else if (_is_composition_child_media(p, "MediaAttributesUpdate"))
      _build_composition_child_update(p, ismedia = true)
    else if (_is_simple_object_attribute_parameter(p))
      _build_param_or_var_simple_object_attribute(p)
    else if (_is_record_type(p.toRawType.typeName))
      _build_param_or_var_record(p)
    else
      for {
        _ <- print("_record_get_as_c[", p.toRawType.typeName.name, "](record, ", input_keys_name(p.name.name), ").flatMap {")
        _ <- println()
        _ <- indent
        _ <- println("case Some(s) => Consequence.success(s)")
        _ <- _build_param_or_var_raw_default(p)
        _ <- outdent
        _ <- print("}")
      } yield ()

  private def _build_param_or_var_record(p: Parameter): GenM[Unit] =
    _builder_default_expression_raw(p.name.name) match {
      case Some(expr) =>
        for {
          _ <- print("_record_get_record(record, ", input_keys_name(p.name.name), ").flatMap {")
          _ <- println()
          _ <- indent
          _ <- println("case Some(s) => Consequence.success(s)")
          _ <- println("case None => Consequence.success(", p.name.name, ".getOrElse(", expr, "))")
          _ <- outdent
          _ <- print("}")
        } yield ()
      case None =>
        for {
          _ <- print("_record_get_record(record, ", input_keys_name(p.name.name), ").flatMap {")
          _ <- println()
          _ <- indent
          _ <- println("case Some(s) => Consequence.success(s)")
          _ <- println("case None => Consequence.successOrPropertyNotFound(", property_name(p.name.name), ", ", p.name.name, ")")
          _ <- outdent
          _ <- print("}")
        } yield ()
    }

  private def _build_param_or_var_raw_default(p: Parameter): GenM[Unit] =
    _builder_default_expression_raw(p.name.name) match {
      case Some(expr) =>
        println("case None => Consequence.success(", p.name.name, ".getOrElse(", expr, "))")
      case None =>
        println("case None => Consequence.successOrPropertyNotFound(", property_name(p.name.name), ", ", p.name.name, ")")
    }

  private def _is_name_attributes_raw_parameter(p: Parameter): Boolean =
    (p.name.name == "name_Attributes" || p.name.name == "nameAttributes") &&
      p.toRawType.typeName.name == "NameAttributes"

  private def _is_name_attributes_update_raw_parameter(p: Parameter): Boolean =
    (p.name.name == "name_Attributes" || p.name.name == "nameAttributes") &&
      p.toRawType.typeName.name == "NameAttributesUpdate"

  private def _is_descriptive_attributes_raw_parameter(p: Parameter): Boolean =
    (p.name.name == "descriptive_Attributes" || p.name.name == "descriptiveAttributes") &&
      p.toRawType.typeName.name == "DescriptiveAttributes"

  private def _is_content_attributes_raw_parameter(p: Parameter): Boolean =
    (p.name.name == "content_Attributes" || p.name.name == "contentAttributes") &&
      p.toRawType.typeName.name == "ContentAttributes"

  private def _is_simple_object_attribute_parameter(p: Parameter): Boolean =
    _is_simple_object_attribute_type(p.toRawType.typeName)

  private def _build_param_or_var_simple_object_attribute(p: Parameter): GenM[Unit] =
    if (_is_record_readable_simple_object_attribute_parameter(p))
      _build_param_or_var_record_readable_simple_object_attribute(p)
    else
      _build_param_or_var_default_simple_object_attribute(p)

  private def _is_record_readable_simple_object_attribute_parameter(p: Parameter): Boolean =
    Vector(
      "lifecycleAttributes",
      "publicationAttributes",
      "securityAttributes",
      "resourceAttributes"
    ).contains(p.name.name) && Vector(
      "LifecycleAttributes",
      "PublicationAttributes",
      "SecurityAttributes",
      "ResourceAttributes"
    ).contains(p.toRawType.typeName.name)

  private def _build_param_or_var_record_readable_simple_object_attribute(p: Parameter): GenM[Unit] =
    _builder_default_expression_raw(p.name.name) match {
      case Some(expr) =>
        val issecurity = p.toRawType.typeName.name == "SecurityAttributes"
        val recordexpr = if (issecurity) "securityrecord" else "record"
        for {
          _ <- if (issecurity) {
            for {
              _ <- println("{")
              _ <- indent
              _ <- println("val securityrecord = _record_with_derived_target_aliases(record, \"ownerId\", ", _record_keys_for_derived_target("ownerId"), ")")
            } yield ()
          } else unit
          _ <- print("_record_get_as_c[", p.toRawType.typeName.name, "](record, ", input_keys_name(p.name.name), ").flatMap {")
          _ <- println()
          _ <- indent
          _ <- println("case Some(s) => Consequence.success(s)")
          _ <- println("case None =>")
          _ <- indent
          _ <- println("summon[org.goldenport.convert.ValueReader[", p.toRawType.typeName.name, "]].readC(", recordexpr, ").orElse(Consequence.success(", p.name.name, ".getOrElse(", expr, ")))")
          _ <- outdent
          _ <- outdent
          _ <- print("}")
          _ <- if (issecurity) {
            for {
              _ <- println()
              _ <- outdent
              _ <- print("}")
            } yield ()
          } else unit
        } yield ()
      case None =>
        val issecurity = p.toRawType.typeName.name == "SecurityAttributes"
        val recordexpr = if (issecurity) "securityrecord" else "record"
        for {
          _ <- if (issecurity) {
            for {
              _ <- println("{")
              _ <- indent
              _ <- println("val securityrecord = _record_with_derived_target_aliases(record, \"ownerId\", ", _record_keys_for_derived_target("ownerId"), ")")
            } yield ()
          } else unit
          _ <- print("_record_get_as_c[", p.toRawType.typeName.name, "](record, ", input_keys_name(p.name.name), ").flatMap {")
          _ <- println()
          _ <- indent
          _ <- println("case Some(s) => Consequence.success(s)")
          _ <- println("case None =>")
          _ <- indent
          _ <- println("summon[org.goldenport.convert.ValueReader[", p.toRawType.typeName.name, "]].readC(", recordexpr, ").orElse(Consequence.successOrPropertyNotFound(", property_name(p.name.name), ", ", p.name.name, "))")
          _ <- outdent
          _ <- outdent
          _ <- print("}")
          _ <- if (issecurity) {
            for {
              _ <- println()
              _ <- outdent
              _ <- print("}")
            } yield ()
          } else unit
        } yield ()
    }

  private def _build_param_or_var_default_simple_object_attribute(p: Parameter): GenM[Unit] =
    _builder_default_expression_raw(p.name.name) match {
      case Some(expr) =>
        for {
          _ <- print("Consequence.success(", p.name.name, ".getOrElse(", expr, "))")
        } yield ()
      case None =>
        for {
          _ <- print("Consequence.successOrPropertyNotFound(", property_name(p.name.name), ", ", p.name.name, ")")
        } yield ()
    }

  private def _build_param_or_var_optional_object(
    p: Parameter,
    container: TypeName.Container
  ): GenM[Unit] =
    _builder_default_expression_raw(p.name.name) match {
      case Some(expr) =>
        for {
          _ <- print("_record_get_as_c[", container.containee.fullName, "](record, ", input_keys_name(p.name.name), ")")
          _ <- print(".map(_ orElse ", p.name.name, ".orElse(", expr, "))")
        } yield ()
      case None =>
        for {
          _ <- print("_record_get_as_c[", container.containee.fullName, "](record, ", input_keys_name(p.name.name), ")")
          _ <- print(".map(_ orElse ", p.name.name, ")")
        } yield ()
    }

  private def _build_param_or_var_optional_record(p: Parameter): GenM[Unit] =
    for {
      _ <- print("_record_get_record(record, ", input_keys_name(p.name.name), ")")
      _ <- print(".map(_ orElse ", p.name.name, ")")
    } yield ()

  private def _build_param_or_var_name_attributes(p: Parameter): GenM[Unit] =
    for {
      _ <- println("(")
      _ <- indent
      _ <- println("Consequence.success(",
        input_keys_name(p.name.name),
        ".iterator.flatMap(record.asMap.get).collectFirst {")
      _ <- println("  case m: NameAttributes => m")
      _ <- println("  case m: Record => NameAttributes.Builder(")
      _ <- println("    name = m.getAny(\"name\").collect { case n: Name => n; case s: String => Name(s) },")
      _ <- println("    title = m.getAny(\"title\").collect { case s: String => I18nTitle(s) }")
      _ <- println("  ).build()")
      _ <- println("  case m: Name => NameAttributes.simple(m)")
      _ <- println("  case m: String => NameAttributes.simple(m)")
      _ <- println("}),")
      _ <- println("_record_get_as_c[String](record, List(\"nameAttributes.name\", \"name_attributes.name\", \"name\")),")
      _ <- println("_record_get_as_c[String](record, List(\"nameAttributes.title\", \"name_attributes.title\") ++ ", _record_keys_for_derived_target("title"), ")")
      _ <- outdent
      _ <- println(").mapN { (attrv, namev, titlev) =>")
      _ <- indent
      _ <- println("NameAttributes.Builder(attrv.orElse(", p.name.name, "))")
      _ <- println("  .copy(name = if (attrv.isDefined) None else namev.map(Name(_)))")
      _ <- println("  .copy(title = titlev.map(I18nTitle(_)))")
      _ <- println("  .build()")
      _ <- outdent
      _ <- println("}")
    } yield ()

  private def _build_composition_child_names(p: Parameter): GenM[Unit] =
    for {
      _ <- println("(")
      _ <- indent
      _ <- println("_record_get_as_c[NameAttributes](record, ", input_keys_name(p.name.name), "),")
      _ <- println("_record_get_as_c[Name](record, List(\"nameAttributes.name\", \"name_attributes.name\", \"name\")),")
      _ <- println("_record_get_as_c[I18nTitle](record, List(\"nameAttributes.title\", \"name_attributes.title\") ++ ", _record_keys_for_derived_target("title"), "),")
      _ <- println("NameAttributes.fromRecordC(record.filterFields(field => Set(\"label\", \"code\", \"alias\", \"slug\")(field.key)))")
      _ <- outdent
      _ <- println(").mapN { (nested, name, title, flat) =>")
      _ <- indent
      _ <- println("val base = nested.orElse(", p.name.name, ").getOrElse(flat)")
      _ <- println("base.copy(name = if (nested.isDefined) base.name else name.getOrElse(base.name),")
      _ <- println("  label = flat.label.orElse(base.label), title = title.orElse(base.title),")
      _ <- println("  code = flat.code.orElse(base.code), alias = flat.alias.orElse(base.alias), slug = flat.slug.orElse(base.slug))")
      _ <- outdent
      _ <- print("}")
    } yield ()

  private def _build_composition_child_media(p: Parameter): GenM[Unit] =
    for {
      _ <- println("_record_get_as_c[MediaAttributes](record, ", input_keys_name(p.name.name), ").flatMap {")
      _ <- indent
      _ <- println("case Some(value) => Consequence.success(value)")
      _ <- println("case None =>")
      _ <- indent
      _ <- println("val flat = record.filterFields(field => Set(\"url\", \"images\", \"audios\", \"videos\", \"attachments\")(field.key))")
      _ <- println("if (flat.fields.isEmpty) Consequence.success(", p.name.name, ".getOrElse(MediaAttributes(None, Vector.empty, Vector.empty, Vector.empty, Vector.empty)))")
      _ <- println("else _composition_child_media_c(flat)")
      _ <- outdent
      _ <- outdent
      _ <- print("}")
    } yield ()

  private def _build_composition_child_update(p: Parameter, ismedia: Boolean): GenM[Unit] = {
    val datatype = if (ismedia) "MediaAttributesUpdate" else "NameAttributesUpdate"
    val fields =
      if (ismedia) Vector("url" -> "url") ++ _composition_child_media_names
      else Vector("name", "label", "title", "code", "alias", "slug").map(key => key -> key)
    val keys = input_keys_name(p.name.name)
    for {
      _ <- println("{")
      _ <- indent
      _ <- println(s"val supplied = $keys.iterator.flatMap(record.getAny).toVector.headOption")
      _ <- println(s"val base = supplied.collect { case value: $datatype => value }.orElse(${p.name.name}).getOrElse($datatype())")
      _ <- println("val nested = supplied.collect { case value: Record => value }.getOrElse(Record.empty)")
      _ <- println("supplied match {")
      _ <- indent
      _ <- println(s"""case Some(value) if !value.isInstanceOf[Record] && !value.isInstanceOf[$datatype] => Consequence.valueInvalid(value, org.goldenport.schema.XString)""")
      _ <- println("case _ =>")
      _ <- indent
      _ <- println("for {")
      _ <- indent
      _ <- fields.traverse_ { case (key, field) =>
        val read = if (ismedia) {
          val expr = if (key == "url") s"_.$field" else s"value => Some(value.$field)"
          s"_composition_child_media_c(input).map($expr)"
        } else {
          val expr = if (key == "name") "value => Some(value.name)" else s"_.$field"
          s"NameAttributes.fromRecordC(input).map($expr)"
        }
        val flatkeys = if (key == "title" && !ismedia) _record_keys_for_derived_target(key) else s"""List("$key")"""
        println(s"""$field <- _composition_child_update_c(record, nested, "$key", $flatkeys, base.$field)(input => $read)""")
      }
      _ <- outdent
      _ <- println(s"} yield $datatype(${fields.map(_._2).mkString(", ")})")
      _ <- outdent
      _ <- outdent
      _ <- println("}")
      _ <- outdent
      _ <- print("}")
    } yield ()
  }

  private def _build_param_or_var_name_attributes_update(p: Parameter): GenM[Unit] =
    for {
      _ <- println("(")
      _ <- indent
      _ <- println("Consequence.success(",
        input_keys_name(p.name.name),
        ".iterator.flatMap(record.asMap.get).collectFirst {")
      _ <- println("  case m: NameAttributesUpdate => m")
      _ <- println("  case m: Record => NameAttributesUpdate(")
      _ <- println("    name = m.getAny(\"name\").collect {")
      _ <- println("      case n: Name => Update.set(n)")
      _ <- println("      case s: String => Update.set(Name(s))")
      _ <- println("    }.getOrElse(Update.noop[Name]),")
      _ <- println("    title = m.getAny(\"title\").collect {")
      _ <- println("      case t: I18nTitle => Update.set(t)")
      _ <- println("      case s: String => Update.set(I18nTitle(s))")
      _ <- println("    }.getOrElse(Update.noop[I18nTitle])")
      _ <- println("  )")
      _ <- println("}),")
      _ <- println("_record_get_as_c[String](record, List(\"nameAttributes.name\", \"name_attributes.name\", \"name\")),")
      _ <- println("_record_get_as_c[String](record, List(\"nameAttributes.title\", \"name_attributes.title\") ++ ", _record_keys_for_derived_target("title"), ")")
      _ <- outdent
      _ <- println(").mapN { (attrv, namev, titlev) =>")
      _ <- indent
      _ <- println("val base = attrv.orElse(", p.name.name, ").getOrElse(NameAttributesUpdate())")
      _ <- println("base.copy(")
      _ <- indent
      _ <- println("name = namev.map(s => Update.set(Name(s))).getOrElse(base.name),")
      _ <- println("title = titlev.map(s => Update.set(I18nTitle(s))).getOrElse(base.title)")
      _ <- outdent
      _ <- println(")")
      _ <- outdent
      _ <- println("}")
    } yield ()

  private def _build_composition_child_description(p: Parameter): GenM[Unit] = {
    val fields = _descriptive_fields ++ _additional_descriptive_fields
    val keys = fields.map(EntityStoreMappingProjection.stringLiteral).mkString(", ")
    for {
      _ <- println("(")
      _ <- indent
      _ <- println("_record_get_as_c[DescriptiveAttributes](record, ", input_keys_name(p.name.name), "),")
      _ <- println(s"summon[org.goldenport.convert.ValueReader[DescriptiveAttributes]].readC(record.filterFields(field => Set($keys)(field.key)))")
      _ <- outdent
      _ <- println(").mapN { (nested, flat) =>")
      _ <- indent
      _ <- println("val base = nested.orElse(", p.name.name, ").getOrElse(DescriptiveAttributes.empty)")
      _ <- println("base.copy(")
      _ <- indent
      _ <- intercalateTraverse_(fields, println(",")) { field =>
        val member = if (field == "abstract") "`abstract`" else field
        print(s"$member = flat.$member.orElse(base.$member)")
      }
      _ <- println()
      _ <- outdent
      _ <- println(")")
      _ <- outdent
      _ <- print("}")
    } yield ()
  }

  private def _build_param_or_var_descriptive_attributes(p: Parameter): GenM[Unit] =
    for {
      _ <- println("(")
      _ <- indent
      _ <- println("Consequence.success(",
        input_keys_name(p.name.name),
        ".iterator.flatMap(record.asMap.get).collectFirst {")
      _ <- println("  case m: DescriptiveAttributes => m")
      _ <- println("  case m: Record => DescriptiveAttributes.Builder(")
      _ <- println("    headline = m.getAny(\"headline\").collect { case s: String => I18nBrief(s) },")
      _ <- println("    summary = m.getAny(\"summary\").collect { case s: String => I18nSummary(s) },")
      _ <- println("    description = m.getAny(\"description\").collect { case s: String => I18nDescription(s) }")
      _ <- println("  ).build()")
      _ <- println("}),")
      _ <- println("_record_get_as_c[String](record, List(\"headline\")),")
      _ <- println("_record_get_as_c[String](record, List(\"summary\")),")
      _ <- println("_record_get_as_c[String](record, List(\"description\")),")
      _ <- println("Consequence.success(None)")
      _ <- outdent
      _ <- println(").mapN { (attrv, headlinev, summaryv, descriptionv, _) =>")
      _ <- indent
      _ <- println("DescriptiveAttributes.Builder(attrv.orElse(", p.name.name, "))")
      _ <- println("  .copy(headline = headlinev.map(I18nBrief(_)))")
      _ <- println("  .copy(summary = summaryv.map(I18nSummary(_)))")
      _ <- println("  .copy(description = descriptionv.map(I18nDescription(_)))")
      _ <- println("  .build()")
      _ <- outdent
      _ <- println("}")
    } yield ()

  private def _build_param_or_var_content_attributes(p: Parameter): GenM[Unit] =
    for {
      _ <- println("(")
      _ <- indent
      _ <- println("_record_get_as_c[ContentAttributes](record, ", input_keys_name(p.name.name), "),")
      _ <- println("_record_get_as_c[ContentBody](record, ", _record_keys_for_derived_target("content"), "),")
      _ <- println("_record_get_as_c[MimeType](record, List(\"contentMimeType\", \"content_mime_type\", \"mimeType\", \"mime_type\", \"contentType\", \"content_type\")),")
      _ <- println("_record_get_as_c[java.nio.charset.Charset](record, List(\"contentCharset\", \"content_charset\", \"charset\")),")
      _ <- println("_record_get_as_c[ContentMarkup](record, List(\"contentMarkup\", \"content_markup\", \"markup\")),")
      _ <- println("_record_get_vector_of_record_c(record, List(\"contentReferences\", \"content_references\", \"references\"))(ContentReferenceOccurrence.createC)")
      _ <- outdent
      _ <- println(").mapN { (attrv, contentv, mimev, charsetv, markupv, referencesv) =>")
      _ <- indent
      _ <- println("ContentAttributes.Builder(attrv.orElse(", p.name.name, "))")
      _ <- println("  .copy(content = contentv)")
      _ <- println("  .copy(mimeType = mimev)")
      _ <- println("  .copy(charset = charsetv)")
      _ <- println("  .copy(markup = markupv)")
      _ <- println("  .copy(references = referencesv)")
      _ <- println("  .build()")
      _ <- outdent
      _ <- println("}")
    } yield ()

  private def _record_keys_for_derived_target(target: String): String = {
    val keys = target +: clazz.directive.derivedAttributes.flatMap { attr =>
      attr.derived.map(_.trim).filter(_ == target).map(_ => attr.name.name)
    }
    keys.distinct.map(x => "\"" + x + "\"").mkString("List(", ", ", ")")
  }

  private def _build_param_or_var_container(
    p: Parameter,
    container: TypeName.Container
  )(param: => GenM[Unit]): GenM[Unit] = {
    if (_has_required_shared_expiry && p.name.name == "expiresAt" && is_update_type(container)) {
      print("_shared_expiry_c(record).map(_.map(Update.set).getOrElse(expiresAt.getOrElse(Update.noop[java.time.Instant])))")
    } else if (container.isOption) {
      for {
        _ <- param
        _ <- print(".map(_  orElse ", p.name.name, ")")
      } yield ()
    } else if (_has_shared_expiry_declaration && p.name.name == "expiresAt" && is_condition_type(container)) {
      print("_shared_expiry_c(record).map(_.map(Condition.is).getOrElse(expiresAt.getOrElse(Condition.any[java.time.Instant])))")
    } else if (is_condition_type(container)) {
      _build_param_or_var_condition(p, container)
    } else if (is_update_type(container)) {
      _build_param_or_var_update(p, container)
    } else if (_is_nested_ordered_container(container)) {
      _build_param_or_var_nested_collection(p, container)
    } else if (container.isNonEmptyVector) {
      _build_param_or_var_non_empty_vector(p, container)
    } else if (_is_record_type(container.containee)) {
      _build_param_or_var_record_collection(p, container)
    } else if (_is_model_record_decodable_object_container(container)) {
      _build_param_or_var_object_collection(p, container)
    } else if (_is_value_readable_object_container(container)) {
      _build_param_or_var_value_collection(p, container)
    } else if (container.isList || container.isVector || container.isSet || _is_seq_container(container)) {
      _build_param_or_var_value_collection(p, container)
    } else {
      RAISE.noReachDefect
    }
  }

  private def _is_nested_ordered_container(container: TypeName.Container): Boolean = {
    (container.isList || container.isVector || container.isNonEmptyVector || _is_seq_container(container)) &&
      container.containee.isInstanceOf[TypeName.Container]
  }

  private def _nested_read_expression(typename: TypeName, value: String): String = {
    typename match {
      case container: TypeName.Container =>
        val child = _nested_read_expression(container.containee, "item")
        val helper = if (container.isNonEmptyVector) "_decode_non_empty_ordered_c" else "_decode_ordered_c"
        val read = s"$helper[${container.containee.fullName}]($value)(item => $child)"
        if (container.isList) read + ".map(_.toList)"
        else if (_is_seq_container(container)) read + ".map(_.toSeq)"
        else read
      case leaf if _is_record_type(leaf) =>
        s"summon[org.goldenport.convert.ValueReader[org.goldenport.record.Record]].readC($value)"
      case leaf if _is_record_decodable_object_type(leaf) =>
        s"org.goldenport.convert.ValueReader.recordReader[${leaf.fullName}]((record: Record) => ${leaf.fullName}.createC(record)).readC($value)"
      case leaf =>
        s"summon[org.goldenport.convert.ValueReader[${leaf.fullName}]].readC($value)"
    }
  }

  private def _nested_collection_read(p: Parameter, container: TypeName.Container): String = {
    val decode = _nested_read_expression(container, "value")
    s"_record_get_nested_c[${container.fullName}](record, ${input_keys_name(p.name.name)})(value => $decode)"
  }

  private def _build_param_or_var_nested_collection(p: Parameter, container: TypeName.Container): GenM[Unit] = {
    val read = _nested_collection_read(p, container)
    if (container.isNonEmptyVector) {
      print(read, ".flatMap { case Some(value) => Consequence.success(value); case None => Consequence.successOrPropertyNotFound(",
        property_name(p.name.name), ", ", p.name.name, ") }")
    } else {
      _builder_default_expression_raw(p.name.name) match {
        case Some(expr) => print(read, ".map(_.getOrElse(", p.name.name, ".getOrElse(", expr, ")))")
        case None => print(read, ".map(_.getOrElse(", p.name.name, "))")
      }
    }
  }

  private def _is_seq_container(container: TypeName.Container): Boolean = {
    Set("scala.Seq", "scala.collection.Seq", "scala.collection.immutable.Seq").contains(container.container.fullName)
  }

  private def _restore_vector_container(container: TypeName.Container): String = {
    if (container.isList) {
      ".map(_.map(_.toList))"
    } else if (container.isSet) {
      ".map(_.map(_.toSet))"
    } else if (_is_seq_container(container)) {
      ".map(_.map(_.toSeq))"
    } else {
      ""
    }
  }

  private def _build_param_or_var_non_empty_vector(
    p: Parameter,
    container: TypeName.Container
  ): GenM[Unit] = {
    val readexpr = s"_record_get_as_c[${container.fullName}](record, ${input_keys_name(p.name.name)})"
    for {
      _ <- print(readexpr, ".flatMap {")
      _ <- println()
      _ <- indent
      _ <- println("case Some(value) => Consequence.success(value)")
      _ <- println("case None => Consequence.successOrPropertyNotFound(", property_name(p.name.name), ", ", p.name.name, ")")
      _ <- outdent
      _ <- print("}")
    } yield ()
  }

  private def _build_param_or_var_record_collection(
    p: Parameter,
    container: TypeName.Container
  ): GenM[Unit] = {
    val lifted = _restore_vector_container(container)
    for {
      _ <- print("_record_get_as_c[scala.Vector[org.goldenport.record.Record]](record, ", input_keys_name(p.name.name), ")", lifted, ".flatMap {")
      _ <- println()
      _ <- indent
      _ <- println("case Some(s) => Consequence.success(s)")
      _ <- println("case None => Consequence.success(", p.name.name, ")")
      _ <- outdent
      _ <- print("}")
    } yield ()
  }

  private def _is_record_decodable_object_container(p: TypeName.Container): Boolean =
    (p.isList || p.isVector || p.isSet) && _is_record_decodable_object_type(p.containee)

  private def _is_model_record_decodable_object_container(p: TypeName.Container): Boolean =
    (p.isList || p.isVector || p.isSet) && _is_model_record_decodable_object_type(p.containee)

  private def _is_value_readable_object_container(p: TypeName.Container): Boolean = {
    (p.isList || p.isVector || p.isSet || _is_seq_container(p)) &&
      _is_value_readable_object_type(p.containee) &&
      !_is_model_record_decodable_object_type(p.containee)
  }

  private def _is_value_readable_object_type(p: TypeName): Boolean =
    _is_record_decodable_object_type(p) || (p match {
      case TypeName.Plain(pkg, _, _) =>
        pkg.name == "org.simplemodeling.model.datatype" ||
        pkg.name == "org.simplemodeling.model.value"
      case _ =>
        false
    })

  private def _is_model_record_decodable_object_type(p: TypeName): Boolean =
    _is_record_decodable_object_type(p) && _is_generated_entity_package(p)

  private def _is_generated_entity_package(p: TypeName): Boolean =
    p match {
      case TypeName.Plain(pkg, _, _) =>
        val base = _generated_model_package_base
        pkg.name == s"$base.entity" || pkg.name.startsWith(s"$base.entity.")
      case _ => false
    }

  private def _is_generated_model_package(p: TypeName): Boolean =
    p match {
      case TypeName.Plain(pkg, _, _) =>
        val base = _generated_model_package_base
        pkg.name == base || pkg.name.startsWith(s"$base.")
      case _ => false
    }

  private def _generated_model_package_base: String =
    _generated_model_package_base_for(clazz.packageName.name)

  private def _generated_model_package_base_for(name: String): String = {
    Vector(".entity", ".value", ".domain", ".service", ".component", ".subsystem")
      .flatMap(suffix => _substring_before(name, suffix))
      .headOption
      .getOrElse(name)
  }

  private def _substring_before(
    value: String,
    token: String
  ): Option[String] = {
    val i = value.indexOf(token)
    if (i >= 0) Some(value.substring(0, i)) else None
  }

  private def _is_record_decodable_object_type(p: TypeName): Boolean =
    p match {
      case TypeName.Plain(pkg, _, _) =>
        pkg.name.nonEmpty &&
        pkg.name != "scala" &&
        pkg.name != "java.lang" &&
        pkg.name != "org.goldenport.datatype" &&
        pkg.name != "org.simplemodeling.model.datatype" &&
        pkg.name != "org.simplemodeling.model.value"
      case _ => false
    }

  private def _build_param_or_var_value_collection(
    p: Parameter,
    container: TypeName.Container
  ): GenM[Unit] = {
    val lifted = _restore_vector_container(container)
    _builder_default_expression_raw(p.name.name) match {
      case Some(expr) =>
        print("_record_get_vector_as_c[", container.containee.fullName, "](record, ", input_keys_name(p.name.name), ")", lifted, ".map(_.getOrElse(", p.name.name, ".getOrElse(", expr, ")))")
      case None =>
        for {
          _ <- print("_record_get_vector_as_c[", container.containee.fullName, "](record, ", input_keys_name(p.name.name), ")", lifted, ".flatMap {")
          _ <- println()
          _ <- indent
          _ <- println("case Some(s) => Consequence.success(s)")
          _ <- println("case None => Consequence.success(", p.name.name, ")")
          _ <- outdent
          _ <- print("}")
        } yield ()
    }
  }

  private def _build_param_or_var_object_collection(
    p: Parameter,
    container: TypeName.Container
  ): GenM[Unit] = {
    val decode = s"(r: Record) => ${container.containee.fullName}.createC(r)"
    val lifted = _restore_vector_container(container)
    _builder_default_expression_raw(p.name.name) match {
      case Some(expr) =>
        print("_record_get_vector_of_record_c(record, ", input_keys_name(p.name.name), ")(", decode, ")", lifted, ".map(_.getOrElse(", p.name.name, ".getOrElse(", expr, ")))")
      case None =>
        for {
          _ <- print("_record_get_vector_of_record_c(record, ", input_keys_name(p.name.name), ")(", decode, ")", lifted, ".flatMap {")
          _ <- println()
          _ <- indent
          _ <- println("case Some(s) => Consequence.success(s)")
          _ <- println("case None => Consequence.success(", p.name.name, ")")
          _ <- outdent
          _ <- print("}")
        } yield ()
    }
  }

  private def _build_param_or_var_condition(
    p: Parameter,
    container: TypeName.Container
  ): GenM[Unit] = {
    val propname = property_name(p.name.name)
    val keyname = input_keys_name(p.name.name)
    container.containee match {
      case inner: TypeName.Container if _is_nested_ordered_container(inner) =>
        val read = _nested_collection_read(p, inner)
        print(read, ".flatMap { case Some(value) => Consequence.success(Condition.is(value)); case None => Consequence.success(",
          p.name.name, ".getOrElse(Condition.any[", inner.fullName, "])) }")
      case inner: TypeName.Container if inner.isNonEmptyVector =>
        print("_record_get_as_c[", inner.fullName, "](record, ", keyname,
          ").flatMap { case Some(value) => Consequence.success(Condition.is(value)); case None => Consequence.success(",
          p.name.name, ".getOrElse(Condition.any[", inner.fullName, "])) }")
      case m if !m.isInstanceOf[TypeName.Container] && _is_record_type(m) =>
        for {
          _ <- print("_record_get_record(record, ", keyname, ").flatMap {")
          _ <- println()
          _ <- indent
          _ <- println("case Some(s) => Consequence.success(Condition.is(s))")
          _ <- println("case None => Consequence.success(", p.name.name, ".getOrElse(Condition.any[Record]))")
          _ <- outdent
          _ <- print("}")
        } yield ()
      case inner: TypeName.Container if _is_record_type(inner.containee) &&
          (inner.isList || inner.isVector || inner.isSet || _is_seq_container(inner)) => {
        for {
          _ <- print("_record_get_as_c[scala.Vector[org.goldenport.record.Record]](record, ", keyname, ")", _restore_vector_container(inner), ".flatMap {")
          _ <- println()
          _ <- indent
          _ <- println("case Some(s) => Consequence.success(Condition.is(s))")
          _ <- println("case None => Consequence.success(", p.name.name, ".getOrElse(Condition.any[", inner.fullName, "]))")
          _ <- outdent
          _ <- print("}")
        } yield ()
      }
      case inner: TypeName.Container if _is_model_record_decodable_object_container(inner) =>
        val decode = s"(r: Record) => ${inner.containee.fullName}.createC(r)"
        for {
          _ <- print("_record_get_vector_of_record_c(record, ", keyname, ")(", decode, ").flatMap {")
          _ <- println()
          _ <- indent
          _ <- println("case Some(s) => Consequence.success(Condition.is(s))")
          _ <- println("case None => Consequence.success(", p.name.name, ".getOrElse(Condition.any[", inner.name, "]))")
          _ <- outdent
          _ <- print("}")
        } yield ()
      case inner: TypeName.Container if _is_value_readable_object_container(inner) ||
          inner.isList || inner.isVector || inner.isSet || _is_seq_container(inner) => {
        for {
          _ <- print("_record_get_vector_as_c[", inner.containee.fullName, "](record, ", keyname, ")", _restore_vector_container(inner), ".flatMap {")
          _ <- println()
          _ <- indent
          _ <- println("case Some(s) => Consequence.success(Condition.is(s))")
          _ <- println("case None => Consequence.success(", p.name.name, ".getOrElse(Condition.any[", inner.name, "]))")
          _ <- outdent
          _ <- print("}")
        } yield ()
      }
      case _ =>
        for {
          _ <- print("_record_get_as_c[", container.containee.name, "](record, ", keyname, ").flatMap {")
          _ <- println()
          _ <- indent
          _ <- println("case Some(s) => Consequence.success(Condition.is(s))")
          _ <- println("case None => Consequence.success(", p.name.name, ".getOrElse(Condition.any[", container.containee.name, "]))")
          _ <- outdent
          _ <- print("}")
        } yield ()
    }
  }

  private def _build_param_or_var_update(
    p: Parameter,
    container: TypeName.Container
  ): GenM[Unit] = {
    val keyname = input_keys_name(p.name.name)
    for {
      _ <- print("_record_get_update_set_null[", container.containee.fullName, "](record, ", keyname, ") match {")
      _ <- println()
      _ <- indent
      _ <- println("case Some(s) => Consequence.success(s)")
      _ <- print("case None => ")
      _ <- _build_param_or_var_update_value(p, container)
      _ <- println()
      _ <- outdent
      _ <- print("}")
    } yield ()
  }

  private def _build_param_or_var_update_value(
    p: Parameter,
    container: TypeName.Container
  ): GenM[Unit] = {
    val keyname = input_keys_name(p.name.name)
    container.containee match {
      case inner: TypeName.Container if _is_nested_ordered_container(inner) =>
        val read = _nested_collection_read(p, inner)
        print(read, ".flatMap { case Some(value) => Consequence.success(Update.set(value)); case None => Consequence.success(",
          p.name.name, ".getOrElse(Update.noop[", inner.fullName, "])) }")
      case inner: TypeName.Container if inner.isNonEmptyVector =>
        print("_record_get_as_c[", inner.fullName, "](record, ", keyname,
          ").flatMap { case Some(value) => Consequence.success(Update.set(value)); case None => Consequence.success(",
          p.name.name, ".getOrElse(Update.noop[", inner.fullName, "])) }")
      case m if !m.isInstanceOf[TypeName.Container] && _is_record_type(m) =>
        for {
          _ <- print("_record_get_record(record, ", keyname, ").flatMap {")
          _ <- println()
          _ <- indent
          _ <- println("case Some(s) => Consequence.success(Update.set(s))")
          _ <- println("case None => Consequence.success(", p.name.name, ".getOrElse(Update.noop[Record]))")
          _ <- outdent
          _ <- print("}")
        } yield ()
      case inner: TypeName.Container if _is_record_type(inner.containee) &&
          (inner.isList || inner.isVector || _is_seq_container(inner)) => {
        for {
          _ <- print("_record_get_as_c[scala.Vector[org.goldenport.record.Record]](record, ", keyname, ")", _restore_vector_container(inner), ".flatMap {")
          _ <- println()
          _ <- indent
          _ <- println("case Some(s) => Consequence.success(Update.set(s))")
          _ <- println("case None => Consequence.success(", p.name.name, ".getOrElse(Update.noop[", inner.fullName, "]))")
          _ <- outdent
          _ <- print("}")
        } yield ()
      }
      case inner: TypeName.Container if _is_model_record_decodable_object_container(inner) =>
        val decode = s"(r: Record) => ${inner.containee.fullName}.createC(r)"
        for {
          _ <- print("_record_get_vector_of_record_c(record, ", keyname, ")(", decode, ")", _restore_vector_container(inner), ".flatMap {")
          _ <- println()
          _ <- indent
          _ <- println("case Some(s) => Consequence.success(Update.set(s))")
          _ <- println("case None => Consequence.success(", p.name.name, ".getOrElse(Update.noop[", inner.fullName, "]))")
          _ <- outdent
          _ <- print("}")
        } yield ()
      case inner: TypeName.Container if _is_value_readable_object_container(inner) ||
          inner.isList || inner.isVector || inner.isSet || _is_seq_container(inner) =>
        for {
          _ <- print("_record_get_vector_as_c[", inner.containee.fullName, "](record, ", keyname, ")", _restore_vector_container(inner), ".flatMap {")
          _ <- println()
          _ <- indent
          _ <- println("case Some(s) => Consequence.success(Update.set(s))")
          _ <- println("case None => Consequence.success(", p.name.name, ".getOrElse(Update.noop[", inner.fullName, "]))")
          _ <- outdent
          _ <- print("}")
        } yield ()
      case _ =>
        for {
          _ <- print("_record_get_as_c[", container.containee.name, "](record, ", keyname, ").flatMap {")
          _ <- println()
          _ <- indent
          _ <- println("case Some(s) => Consequence.success(Update.set(s))")
          _ <- println("case None => Consequence.success(", p.name.name, ".getOrElse(Update.noop[", container.containee.name, "]))")
          _ <- outdent
          _ <- print("}")
        } yield ()
    }
  }

  private def _get_record_param(p: Parameter): GenM[Unit] =
    print("_record_get_as_c[", p.toRawType.typeName.name, "](record, ", input_keys_name(p.name.name), ")")

  private def _context_default_expression(p: Parameter): Option[String] = {
    val key = p.name.name.toLowerCase(java.util.Locale.ROOT)
    key match {
      case "name" =>
        p.toRawType.typeName.fullName match {
          case "String" | "scala.String" | "java.lang.String" =>
            Some("Some(ctx.security.principal.id.value)")
          case "Name" | "org.goldenport.datatype.Name" =>
            Some("Some(Name(ctx.security.principal.id.value))")
          case _ =>
            None
        }
      case "createdat" =>
        Some("Some(java.time.Instant.now(ctx.clock))")
      case "updatedat" =>
        Some("Some(java.time.Instant.now(ctx.clock))")
      case "createdby" =>
        Some("Some(Identifier(ctx.security.principal.id.value))")
      case "updatedby" =>
        Some("Some(Identifier(ctx.security.principal.id.value))")
      case "poststatus" =>
        Some("Some(org.simplemodeling.model.statemachine.PostStatus.default)")
      case "aliveness" =>
        Some("Some(org.simplemodeling.model.statemachine.Aliveness.default)")
      case "traceid" =>
        Some("Some(ctx.observability.traceId.value)")
      case "correlationid" =>
        Some("ctx.observability.correlationId.map(_.value)")
      case _ =>
        None
    }
  }

  private def _builder_default_expression_raw(name: String): Option[String] = {
    if (clazz.directive.isUpdate) {
      name match {
        case "name_Attributes" => Some("org.simplemodeling.model.value.NameAttributesUpdate()")
        case "nameAttributes" => Some("org.simplemodeling.model.value.NameAttributesUpdate()")
        case "descriptive_Attributes" => Some("org.simplemodeling.model.value.DescriptiveAttributesUpdate()")
        case "descriptiveAttributes" => Some("org.simplemodeling.model.value.DescriptiveAttributesUpdate()")
        case "content_Attributes" => Some("org.simplemodeling.model.value.ContentAttributesUpdate()")
        case "contentAttributes" => Some("org.simplemodeling.model.value.ContentAttributesUpdate()")
        case "lifecycle_Attributes" => Some("org.simplemodeling.model.value.LifecycleAttributesUpdate()")
        case "lifecycleAttributes" => Some("org.simplemodeling.model.value.LifecycleAttributesUpdate()")
        case "publication_Attributes" => Some("org.simplemodeling.model.value.PublicationAttributesUpdate()")
        case "publicationAttributes" => Some("org.simplemodeling.model.value.PublicationAttributesUpdate()")
        case "security_Attributes" => Some("org.simplemodeling.model.value.SecurityAttributesUpdate()")
        case "securityAttributes" => Some("org.simplemodeling.model.value.SecurityAttributesUpdate()")
        case "resource_Attributes" => Some("org.simplemodeling.model.value.ResourceAttributesUpdate()")
        case "resourceAttributes" => Some("org.simplemodeling.model.value.ResourceAttributesUpdate()")
        case "audit_Attributes" => Some("org.simplemodeling.model.value.AuditAttributesUpdate()")
        case "auditAttributes" => Some("org.simplemodeling.model.value.AuditAttributesUpdate()")
        case "media_Attributes" => Some("org.simplemodeling.model.value.MediaAttributesUpdate()")
        case "mediaAttributes" => Some("org.simplemodeling.model.value.MediaAttributesUpdate()")
        case "contextual_Attribute" => Some("org.simplemodeling.model.value.ContextualAttributesUpdate()")
        case "contextualAttribute" => Some("org.simplemodeling.model.value.ContextualAttributesUpdate()")
        case _ => None
      }
    } else {
    name match {
      case "revision" if _is_simple_entity_output =>
        Some("org.simplemodeling.model.datatype.EntityRevision.INITIAL")
      case "name_Attributes" =>
        Some("org.simplemodeling.model.value.NameAttributes.simple(Name(\"unknown\"))")
      case "nameAttributes" =>
        Some("org.simplemodeling.model.value.NameAttributes.simple(Name(\"unknown\"))")
      case "descriptive_Attributes" =>
        Some("org.simplemodeling.model.value.DescriptiveAttributes.empty")
      case "descriptiveAttributes" =>
        Some("org.simplemodeling.model.value.DescriptiveAttributes.empty")
      case "content_Attributes" =>
        Some("org.simplemodeling.model.value.ContentAttributes.empty")
      case "contentAttributes" =>
        Some("org.simplemodeling.model.value.ContentAttributes.empty")
      case "lifecycle_Attributes" =>
        Some("org.simplemodeling.model.value.LifecycleAttributes(java.time.Instant.EPOCH, java.time.Instant.EPOCH, Identifier(\"system\"), Identifier(\"system\"), org.simplemodeling.model.statemachine.PostStatus.default, org.simplemodeling.model.statemachine.Aliveness.default)")
      case "lifecycleAttributes" =>
        Some("org.simplemodeling.model.value.LifecycleAttributes(java.time.Instant.EPOCH, java.time.Instant.EPOCH, Identifier(\"system\"), Identifier(\"system\"), org.simplemodeling.model.statemachine.PostStatus.default, org.simplemodeling.model.statemachine.Aliveness.default)")
      case "publication_Attributes" =>
        Some("org.simplemodeling.model.value.PublicationAttributes(None, None, None, None, None)")
      case "publicationAttributes" =>
        Some("org.simplemodeling.model.value.PublicationAttributes(None, None, None, None, None)")
      case "security_Attributes" =>
        Some("org.simplemodeling.model.value.SecurityAttributes(org.goldenport.datatype.ObjectId(Identifier(\"system\")), org.goldenport.datatype.ObjectId(Identifier(\"system\")), org.simplemodeling.model.value.SecurityAttributes.Rights(org.simplemodeling.model.value.SecurityAttributes.Rights.Permissions(read = true, write = true, execute = true), org.simplemodeling.model.value.SecurityAttributes.Rights.Permissions(read = true, write = false, execute = false), org.simplemodeling.model.value.SecurityAttributes.Rights.Permissions(read = true, write = false, execute = false)), org.goldenport.datatype.ObjectId(Identifier(\"system\")))")
      case "securityAttributes" =>
        Some("org.simplemodeling.model.value.SecurityAttributes(org.goldenport.datatype.ObjectId(Identifier(\"system\")), org.goldenport.datatype.ObjectId(Identifier(\"system\")), org.simplemodeling.model.value.SecurityAttributes.Rights(org.simplemodeling.model.value.SecurityAttributes.Rights.Permissions(read = true, write = true, execute = true), org.simplemodeling.model.value.SecurityAttributes.Rights.Permissions(read = true, write = false, execute = false), org.simplemodeling.model.value.SecurityAttributes.Rights.Permissions(read = true, write = false, execute = false)), org.goldenport.datatype.ObjectId(Identifier(\"system\")))")
      case "resource_Attributes" =>
        Some("org.simplemodeling.model.value.ResourceAttributes()")
      case "resourceAttributes" =>
        Some("org.simplemodeling.model.value.ResourceAttributes()")
      case "audit_Attributes" =>
        Some("org.simplemodeling.model.value.AuditAttributes()")
      case "auditAttributes" =>
        Some("org.simplemodeling.model.value.AuditAttributes()")
      case "media_Attributes" =>
        Some("org.simplemodeling.model.value.MediaAttributes(None, Vector.empty, Vector.empty, Vector.empty, Vector.empty)")
      case "mediaAttributes" =>
        Some("org.simplemodeling.model.value.MediaAttributes(None, Vector.empty, Vector.empty, Vector.empty, Vector.empty)")
      case "contextual_Attribute" =>
        Some("org.simplemodeling.model.value.ContextualAttributes()")
      case "contextualAttribute" =>
        Some("org.simplemodeling.model.value.ContextualAttributes()")
      case _ =>
        None
    }
    }
  }

  private def _is_simple_entity_output: Boolean =
    clazz.parentClass.exists {
      case TypeName.Plain(pkg, "SimpleEntity", _) =>
        pkg.name == "org.simplemodeling.model"
      case _ => false
    }

  // protected def builder_build_recordc_method(p: T): GenM[Unit] = {
  //   val m = SMethod.create("buildC", TypeName.consequence(p), Parameter.record) {
  //     val attrs = p.attributeSequence.attributes
  //     for {
  //       _ <- println("copy(")
  //       _ <- indent
  //       _ <- FoldTraverseUtil.intercalateTraverseWithEnd_(
  //         attrs,
  //         println(", "),
  //         println()
  //       )(_build_attr_record)
  //       _ <- outdent
  //       _ <- println(")")
  //     } yield ()
  //   }
  //   define_method(m)
  // }

  // private def _build_attr_record(p: Attribute): GenM[Unit] = {
  //   for {
  //     _ <- print(p.name.name, " = record.getAs[", p.typeName.name, "](", property_name(p.name.name), ")")
  //   } yield ()
  // }

  protected def builder_build_record_method: GenM[Unit] = {
    val param = Parameter.record
    define_method_consequence_take("build", clazz, param)
  }

  protected def create_method: GenM[Unit] = {
    for {
      _ <- print("def create(")
      _ <- required_parameter_list(clazz.parameterSequence)
      _ <- println(s"): ${clazz.className.name} = {")
      _ <- indent
      _ <- print("createC(")
      _ <- required_invoke_parameters(clazz.parameterSequence)
      _ <- println(").TAKE")
      _ <- outdent
      _ <- println("}")
    } yield ()
  }

  protected def createc_method_required: GenM[Unit] = {
    createc_method(clazz.parameterSequence.requiredPatameters)
  }

  protected def createc_method_required_with_execution_context: GenM[Unit] =
    if (clazz.directive.isCreate)
      createc_method_with_execution_context(clazz.parameterSequence.requiredPatameters)
    else
      unit

  protected def createc_method(params: Seq[Parameter]): GenM[Unit] = {
    for {
      _ <- print("def createC")
      _ <- parameter_list(params)
      _ <- println(s": Consequence[${clazz.className.name}] = {")
      _ <- indent
      _ <- builder_build(params)
      _ <- outdent
      _ <- println("}")
    } yield ()
  }

  protected def createc_method_with_execution_context(params: Seq[Parameter]): GenM[Unit] = {
    for {
      _ <- print("def createWithExecutionContextC")
      _ <- parameter_list(params)
      _ <- println(s"(using ctx: org.goldenport.cncf.context.ExecutionContext): Consequence[${clazz.className.name}] = {")
      _ <- indent
      _ <- builder_build_with_execution_context(params)
      _ <- outdent
      _ <- println("}")
    } yield ()
  }

  protected def builder_build(params: Seq[Parameter]): GenM[Unit] = {
    def _with_(p: Parameter) = s".with${StringUtils.makeTitle(p.name.name)}(${p.name})"
    val withs = params.map(_with_).mkString
    for {
      _ <- println("val builder = Builder()")
      _ <- if (withs.nonEmpty)
        for {
          _ <- println(s"val builder2 = builder$withs")
          _ <- println("builder2.buildC()")
        } yield ()
      else
        println("builder.buildC()")
    } yield ()
  }

  protected def builder_build_with_execution_context(params: Seq[Parameter]): GenM[Unit] = {
    def _with_(p: Parameter) = s".with${StringUtils.makeTitle(p.name.name)}(${p.name})"
    val withs = params.map(_with_).mkString
    for {
      _ <- println("val builder = Builder()")
      _ <- if (withs.nonEmpty)
        for {
          _ <- println(s"val builder2 = builder$withs")
          _ <- println("builder2.buildCWithExecutionContext")
        } yield ()
      else
        println("builder.buildCWithExecutionContext")
    } yield ()
  }

  protected def create_record_method: GenM[Unit] = {
    val param = Parameter.record
    define_method_consequence_take("create", clazz, param)
  }

  protected def create_method_with_execution_context: GenM[Unit] =
    if (clazz.directive.isCreate)
      for {
        _ <- print("def createWithExecutionContext(")
        _ <- required_parameter_list(clazz.parameterSequence)
        _ <- println(s")(using ctx: org.goldenport.cncf.context.ExecutionContext): ${clazz.className.name} = {")
        _ <- indent
        _ <- print("createWithExecutionContextC(")
        _ <- required_invoke_parameters(clazz.parameterSequence)
        _ <- println(").TAKE")
        _ <- outdent
        _ <- println("}")
      } yield ()
    else
      unit

  protected def create_recordc_method: GenM[Unit] = {
    val m = SMethod.query("createC", TypeName.consequence(clazz), Parameter.record) {
      for {
        _ <- if (is_powertype)
          for {
            _ <- println("""record.getAny("value") match {""")
            _ <- println("  case Some(n: Int) => fromDbValue(n).map(Consequence.success).getOrElse(Consequence.valueInvalid(n, org.goldenport.schema.XInt))")
            _ <- println("  case Some(n: Long) if n.isValidInt => fromDbValue(n.toInt).map(Consequence.success).getOrElse(Consequence.valueInvalid(n, org.goldenport.schema.XInt))")
            _ <- println("""  case Some(s: String) => from(s).orElse(s.trim.toIntOption.flatMap(fromDbValue)).map(Consequence.success).getOrElse(Consequence.valueInvalid(s, org.goldenport.schema.XString))""")
            _ <- println("""  case Some(other) => from(other.toString).map(Consequence.success).getOrElse(Consequence.valueInvalid(other, org.goldenport.schema.XString))""")
            _ <- println("""  case None => Consequence.recordNotFound("value", record)""")
            _ <- println("}")
          } yield ()
        else
          for {
            _ <- println("val builder = Builder()")
            _ <- println("builder.buildC(record)")
          } yield ()
      } yield ()
    }
    define_method(m)
  }

  protected def create_recordc_method_with_execution_context: GenM[Unit] =
    if (clazz.directive.isCreate)
      for {
        _ <- println(s"def createWithExecutionContextC(record: Record)(using ctx: org.goldenport.cncf.context.ExecutionContext): Consequence[${clazz.className.name}] = {")
        _ <- indent
        _ <- println("val builder = Builder()")
        _ <- println("builder.buildCWithExecutionContext(record)")
        _ <- outdent
        _ <- println("}")
      } yield ()
    else
      unit

  protected def create_record_method_with_execution_context: GenM[Unit] =
    if (clazz.directive.isCreate)
      for {
        _ <- println(s"def createWithExecutionContext(record: Record)(using ctx: org.goldenport.cncf.context.ExecutionContext): ${clazz.className.name} = {")
        _ <- indent
        _ <- println("createWithExecutionContextC(record).TAKE")
        _ <- outdent
        _ <- println("}")
      } yield ()
    else
      unit

  // object Age:
  //     given Eql[Age, Age] = Eql.derived
  //     given Eq[Age]       = Eq.by(_.value)
  //     given Hash[Age]     = Hash.by(_.value)
  //     given Ordering[Age] = Ordering.by(_.value)
  //     given Show[Age]     = Show.show(a => s"Age(${a.value})")
  //     given Encoder[Age]  = Encoder.encodeInt.contramap(_.value)
  //     given Decoder[Age]  = Decoder.decodeInt.map(Age(_))

  protected def given_typeclasses: GenM[Unit] = {
    val name = clazz.className.name
    // println(s"given Eql[", name, ",", name, "]")
    for {
      _ <- _can_equal(name)
      _ <- _eq(name)
      _ <- _value_reader(name)
      _ <- _nominal_scalar_codec(name)
      _ <- _entity(name)
    } yield ()
  }

  private def _can_equal(name: String): GenM[Unit] =
    if (is_value)
      println(s"given CanEqual[", name, ",", name, "] = CanEqual.derived")
    else
      unit

  private def _eq(name: String): GenM[Unit] =
    if (is_value) {
      for {
        _ <- println("// Domain semantic equality = equality of identity")
        _ <- if (clazz.directive.isQuery || clazz.directive.isUpdate)
          println(s"given Eq[", name, "] = Eq.fromUniversalEquals")
        else if (_has_id_parameter)
          println(s"given Eq[", name, "] = Eq.by(_.id)")
        else
          println(s"given Eq[", name, "] = Eq.fromUniversalEquals")
      } yield ()
    } else {
      unit
    }

  private def _has_id_parameter: Boolean =
    clazz.parameterSequence.parameters.exists(_.name.name == "id")

  private def _value_reader(name: String): GenM[Unit] = {
    if (is_value) {
      for {
        _ <- println(s"given org.goldenport.convert.ValueReader[$name] with {")
        _ <- if (is_nominal_scalar || is_powertype || _single_scalar_value_parameter.nonEmpty)
          println(s"  def readC(v: Any): Consequence[$name] = v match")
        else
          println(s"  def readC(value: Any): Consequence[$name] =")
        _ <- if (is_nominal_scalar) {
          _scalar_value_reader(name)
        } else if (is_powertype) {
          for {
            _ <- println(s"    case m: $name => Consequence.success(m)")
            _ <- println(s"    case n: Int => fromDbValue(n).map(Consequence.success).getOrElse(Consequence.valueInvalid(v, org.goldenport.schema.XInt))")
            _ <- println(s"    case n: Long if n.isValidInt => readC(n.toInt)")
            _ <- println(s"    case s: String => from(s).orElse(s.trim.toIntOption.flatMap(fromDbValue)).map(Consequence.success).getOrElse(Consequence.valueInvalid(v, org.goldenport.schema.XString))")
            _ <- println(s"    case m: Record => createC(m)")
            _ <- println(s"    case _ => Consequence.valueInvalid(v, org.goldenport.schema.XString)")
          } yield ()
        } else if (_single_scalar_value_parameter.nonEmpty) {
          _scalar_value_reader(name)
        } else {
          println(s"    org.goldenport.convert.ValueReader.recordReader[$name]((record: Record) => createC(record)).readC(value)")
        }
        _ <- println("}")
      } yield ()
    } else {
      unit
    }
  }

  private def _scalar_value_reader(name: String): GenM[Unit] =
    _single_scalar_value_parameter match {
      case Some(parameter) =>
        for {
          _ <- println(s"    case m: $name => Consequence.success(m)")
          _ <-
            if (parameter.typeName.isString || parameter.typeName.name == "String")
              for {
                _ <- println(s"    case m: Record if ${input_keys_name(parameter.name.name)}.exists(key => m.getAny(key).isDefined) => createC(m)")
                _ <- println(s"    case m: Record => Consequence.valueInvalid(m, org.goldenport.schema.XString)")
              } yield ()
            else
              println(s"    case m: Record => createC(m)")
          _ <- println(s"    case other => summon[org.goldenport.convert.ValueReader[${parameter.typeName.fullName}]].readC(other).flatMap(value => createC(value).recoverWith(conclusion => Consequence.valueInvalid(conclusion.displayMessage)))")
        } yield ()
      case None =>
        RAISE.syntaxErrorFault(s"Scalar datastore value ${clazz.className.name} requires exactly one scalar value parameter.")
    }

  private def _nominal_scalar_codec(name: String): GenM[Unit] =
    if (is_nominal_scalar)
      _single_scalar_value_parameter match {
        case Some(parameter) =>
          val underlying = parameter.typeName.fullName
          for {
            _ <- println(s"given Codec[$name] = Codec.from(")
            _ <- indent
            _ <- println(s"summon[io.circe.Decoder[$underlying]].emap(value => scala.util.Try($name(value)).toEither.left.map(error => Option(error.getMessage).getOrElse(error.getClass.getSimpleName))),")
            _ <- println(s"summon[io.circe.Encoder[$underlying]].contramap(_.value)")
            _ <- outdent
            _ <- println(")")
          } yield ()
        case None =>
          RAISE.syntaxErrorFault(s"Nominal scalar ${clazz.className.name} requires exactly one scalar value parameter.")
      }
    else
      unit

  protected def powertype_object_part: GenM[Unit] = {
    val xs = clazz.directive.enumerationValues
    val name = clazz.className.name
    val names = xs.map(_.name)
    val values = if (names.isEmpty) "" else names.mkString(", ")
    val dbvalues = xs.flatMap(x => x.dbValue.map(v => s"$v -> ${x.name}"))
    val labels = xs.map(x => s""""${x.value}" -> "${x.label}"""")
    for {
      _ <- xs.foldLeft(unit) { (z, x) =>
        z.flatMap(_ => println(s"""val ${x.name}: $name = $name("${x.value}")"""))
      }
      _ <- if (xs.nonEmpty) separator else unit
      _ <- println(s"val default: Option[$name] = Vector($values).headOption")
      _ <- println(s"""private val _by_value: Map[String, $name] = Vector($values).map(x => x.value -> x).toMap""")
      _ <- println(s"private val _by_db_value: Map[Int, $name] = Vector(${dbvalues.mkString(", ")}).toMap")
      _ <- println(s"""private val _labels: Map[String, String] = Map(${labels.mkString(", ")})""")
      _ <- println(s"def from(value: String): Option[$name] = _by_value.get(value.trim)")
      _ <- println(s"def fromDbValue(value: Int): Option[$name] = _by_db_value.get(value)")
      _ <- println("def dbValueOf(value: String): Option[Int] = {")
      _ <- println("  val trimmed = value.trim")
      _ <- println("  _by_db_value.collectFirst { case (k, v) if v.value == trimmed => k }")
      _ <- println("}")
      _ <- println(s"given numericCodeCodec: org.goldenport.convert.NumericCodeCodec[$name] = org.goldenport.convert.NumericCodeCodec.instance(value => dbValueOf(value.value), fromDbValue)")
      _ <- println("""def labelOf(value: String): String = _labels.getOrElse(value.trim, value.trim)""")
    } yield ()
  }

  private def _entity(name: String): GenM[Unit] = {
    if (is_query) {
      for {
        _ <- _shared_expiry_readers
        _ <- println(s"""val collectionId: EntityCollectionId = EntityCollectionId("major", "minor", "${StringUtils.camelToUnderscore(name)}")""") // TODO major, minor
        _ <- println(s"given EntityPersistentQuery[$name] = EntityPersistentQuery.derived(createC, collectionId)")
      } yield ()
    } else if (is_update) {
      for {
        _ <- _declared_store_mapping
        _ <- println(s"""val collectionId: EntityCollectionId = EntityCollectionId("major", "minor", "${StringUtils.camelToUnderscore(name)}")""") // TODO major, minor
        _ <- println(s"given EntityPersistentUpdate[$name] with {")
        _ <- _declared_store_hooks(name, persistent = false)
        _ <- println(s"  def toRecord(e: $name): Record = e.toRecord()")
        _ <- println(s"  def fromRecord(r: Record): Consequence[$name] = createC(r)")
        _ <- println(s"  override def toStoreRecord(e: $name): Record = e.toDataStore()")
        _ <- println(s"  override def fromStoreRecord(r: Record): Consequence[$name] = createC(r)")
        _ <- println(s"  def collection(e: $name): EntityCollectionId = collectionId")
        _ <- println("}")
      } yield ()
    } else if (is_entity_value_create) {
      for {
        _ <- _declared_store_mapping
        _ <- println(s"""val collectionId: EntityCollectionId = EntityCollectionId("major", "minor", "${StringUtils.camelToUnderscore(name)}")""") // TODO major, minor
        _ <- println(s"given EntityPersistentCreate[$name] with {")
        _ <- _declared_store_hooks(name, persistent = false)
        _ <- println(s"  def id(e: $name): Option[EntityId] = e.id")
        _ <- println(s"  def collection(e: $name): EntityCollectionId = collectionId")
        _ <- println(s"  def toRecord(e: $name): Record = e.toRecord()")
        _ <- println(s"  override def toStoreRecord(e: $name): Record = e.toDataStore()")
        _ <- println("}")
      } yield ()
    } else if (is_entity_value) {
      for {
        _ <- _declared_store_mapping
        _ <- _store_record_projection_metadata
        _ <- _store_record_collection_compatibility
        _ <- println(s"""val collectionId: EntityCollectionId = EntityCollectionId("major", "minor", "${StringUtils.camelToUnderscore(name)}")""") // TODO major, minor
        _ <- println(s"given EntityPersistent[$name] with {")
        _ <- _declared_store_hooks(name, persistent = true)
        _ <- println(s"  def id(e: $name): EntityId = e.id")
        _ <- println(s"  def toRecord(e: $name): Record = e.toRecord()")
        _ <- println(s"  def fromRecord(r: Record): Consequence[$name] = createC(r)")
        _ <- println(s"  override def toStoreRecord(e: $name): Record = e.toDataStore()")
        _ <- println(s"  override def fromStoreRecord(r: Record): Consequence[$name] = ${_from_store_record_expression("r")}")
        _ <- println("}")
      } yield ()
    } else {
      unit
    }
  }

  private def _store_record_projection_metadata: GenM[Unit] = {
    val attributes = attributes_vector.filter(x => _is_store_scalar_string_type(x.typeName))
    if (attributes.isEmpty) {
      println("private val _store_record_attributes: Vector[EntityStoreAttribute] = Vector.empty")
    } else {
      for {
        _ <- println("private val _store_record_attributes: Vector[EntityStoreAttribute] = Vector(")
        _ <- indent
        _ <- FoldTraverseUtil.intercalateTraverseWithEnd_(
          attributes,
          println(","),
          println()
        ) { attribute =>
          val logicalname = attribute.name.name
          val storagename = attribute.dbColumnName.getOrElse(logicalname)
          print(
            "EntityStoreAttribute.scalarString(",
            "\"" + logicalname + "\", ",
            "\"" + storagename + "\")"
          )
        }
        _ <- outdent
        _ <- println(")")
        _ <- println()
      } yield ()
    }
  }

  private def _is_store_scalar_string_type(p: TypeName): Boolean =
    p match {
      case m: TypeName.Primitive =>
        m.isString
      case m: TypeName.Container if m.isOption =>
        _is_store_scalar_string_type(m.containee)
      case _: TypeName.Container =>
        false
      case m: TypeName.Plain =>
        scala_context
          .resolveDeclaredType(m.fullName, clazz.packageName.name)
          .exists(_is_store_scalar_string_model)
      case _ =>
        false
    }

  private def _is_store_scalar_string_model(p: org.simplemodeling.model.MObject): Boolean =
    p match {
      case m: MValue =>
        m.attributes match {
          case List(attribute) =>
            attribute.attributeType match {
              case datatype: MDataType => datatype.datatype == XString
              case _ => false
            }
          case _ =>
            false
        }
      case _ =>
        false
    }

  private def _store_record_collection_compatibility: GenM[Unit] = {
    val names = _legacy_store_collection_attribute_names
    val nameliterals = names.map(x => "\"" + x + "\"").mkString(", ")
    if (names.isEmpty) {
      unit
    } else {
      for {
        _ <- println("private def _normalize_store_record_collections(record: Record): Record =")
        _ <- indent
        _ <- println(s"Vector($nameliterals).foldLeft(record) { (z, key) =>")
        _ <- indent
        _ <- println("z.getAny(key) match {")
        _ <- indent
        _ <- println("case Some(s: String) if s.contains(\",\") =>")
        _ <- indent
        _ <- println("val values = s.split(\",\").iterator.map(_.trim).filter(_.nonEmpty).toVector")
        _ <- println("z.upsertSingle(key, values)")
        _ <- outdent
        _ <- println("case _ => z")
        _ <- outdent
        _ <- println("}")
        _ <- outdent
        _ <- println("}")
        _ <- outdent
        _ <- println()
      } yield ()
    }
  }

  private def _legacy_store_collection_attribute_names: Vector[String] =
    attributes_vector.collect {
      case p if _is_legacy_store_collection_type(p.typeName) => p.name.name
    }

  private def _is_legacy_store_collection_type(p: TypeName): Boolean = p match {
    case m: TypeName.Container if m.isCollection =>
      m.containee.toRawType match {
        case x: TypeName.Plain => _is_generated_data_store_package(x)
        case _ => false
      }
    case _ => false
  }

  private def _from_store_record_expression(name: String): String =
    if (_legacy_store_collection_attribute_names.isEmpty)
      s"EntityStoreRecordProjection.project($name, _store_record_attributes).flatMap(createC)"
    else
      s"EntityStoreRecordProjection.project($name, _store_record_attributes).flatMap(projected => createC(projected).orElse(createC(_normalize_store_record_collections(projected))))"

  //
  protected def parameter_list(p: ParameterSequence): GenM[Unit] =
    parameter_list(p.parameters)

  protected def parameter_list(ps: Seq[Parameter]): GenM[Unit] = {
    val s = ps.map(parameter_item).mkString("(", ", ", ")")
    print(s)
  }

  protected def parameter_item(p: Parameter): String = {
    s"${p.name.name}: ${p.typeName.name}${_parameter_default_suffix(p)}${_parameter_constraints_suffix(p)}"
  }

  protected def class_parameter_list(p: ParameterSequence): GenM[Unit] =
    class_parameter_list(p.parameters)

  protected def class_parameter_list(ps: Seq[Parameter]): GenM[Unit] = {
    val s = ps.map(class_parameter_item).mkString("(", ", ", ")")
    print(s)
  }

  protected def class_parameter_item(p: Parameter): String = {
    val n = p.name.name
    val constructorname = if (_has_required_shared_expiry && n == "resourceAttributes") "resourceAttributesInput" else _class_constructor_parameter_name(n)
    val prefix =
      if (_has_required_shared_expiry && n == "resourceAttributes")
        "private val "
      else if (_is_override_parameter_for_parent(n))
        "override val "
      else
        ""
    s"$prefix$constructorname: ${p.typeName.name}${_parameter_default_suffix(p)}${_parameter_constraints_suffix(p)}"
  }

  private def _parameter_constraints_suffix(p: Parameter): String =
    if (p.constraints.isEmpty)
      ""
    else
      p.constraints.map(c => s"${c.name}=${c.literal}").mkString(" /* constraints: ", ", ", " */")

  private def _is_override_parameter_for_parent(name: String): Boolean =
    clazz.parentClass.exists {
      case TypeName.Plain(pkg, "SimpleEntity", _) if pkg.name == "org.simplemodeling.model" =>
        _simple_entity_override_keys.contains(name)
      case TypeName.Plain(pkg, "SimpleEntityCreate", _) if pkg.name == "org.simplemodeling.model" =>
        _simple_entity_create_override_keys.contains(name)
      case TypeName.Plain(pkg, "SimpleEntityUpdate", _) if pkg.name == "org.simplemodeling.model" =>
        _simple_entity_update_override_keys.contains(name)
      case TypeName.Plain(pkg, "SimpleEntityQuery", _) if pkg.name == "org.simplemodeling.model" =>
        _simple_entity_query_override_keys.contains(name)
      case _ =>
        false
    }

  private val _simple_object_attribute_keys: Set[String] = Set(
    "name_Attributes",
    "descriptive_Attributes",
    "content_Attributes",
    "lifecycle_Attributes",
    "publication_Attributes",
    "security_Attributes",
    "resource_Attributes",
    "audit_Attributes",
    "media_Attributes",
    "contextual_Attribute"
  )

  private val _simple_object_attribute_constructor_names: Map[String, String] = Map(
    "name_Attributes" -> "nameAttributes",
    "descriptive_Attributes" -> "descriptiveAttributes",
    "content_Attributes" -> "contentAttributes",
    "lifecycle_Attributes" -> "lifecycleAttributes",
    "publication_Attributes" -> "publicationAttributes",
    "security_Attributes" -> "securityAttributes",
    "resource_Attributes" -> "resourceAttributes",
    "audit_Attributes" -> "auditAttributes",
    "media_Attributes" -> "mediaAttributes",
    "contextual_Attribute" -> "contextualAttribute"
  )

  private def _class_constructor_parameter_name(name: String): String =
    _simple_object_attribute_constructor_names.getOrElse(name, name)

  private val _simple_object_attribute_constructor_keys: Set[String] =
    _simple_object_attribute_keys.map(_class_constructor_parameter_name)

  private val _simple_entity_override_keys: Set[String] =
    _simple_object_attribute_keys ++ _simple_object_attribute_constructor_keys ++ Set("id", "revision", "name", "title")

  private val _simple_entity_create_override_keys: Set[String] =
    _simple_object_attribute_keys ++ _simple_object_attribute_constructor_keys + "id"

  private val _simple_entity_update_override_keys: Set[String] =
    _simple_object_attribute_keys ++ _simple_object_attribute_constructor_keys + "id"

  private val _simple_entity_query_override_keys: Set[String] =
    _simple_object_attribute_keys ++ _simple_object_attribute_constructor_keys + "id"

  private def _simple_object_attribute_alias_definitions: GenM[Unit] = {
    unit
  }

  private def _simple_object_attribute_alias_definition(
    original: String,
    typename: String,
    constructorname: String
  ): GenM[Unit] = {
    val access =
      clazz.parentClass match {
        case Some(TypeName.Plain(pkg, "SimpleEntity", _)) if pkg.name == "org.simplemodeling.model" =>
          "protected "
        case _ =>
          ""
      }
    println(s"override ${access}def $original: $typename = $constructorname")
  }

  private def _simple_entity_projection_attribute_definitions: GenM[Unit] =
    unit

  private def _has_constructor_parameter(name: String): Boolean =
    clazz.parameterSequence.parameters.exists(p =>
      p.name.name == name || p.name.name == _class_constructor_parameter_name(name)
    )

  private def _simple_entity_projection_value_package: String =
    if (clazz.packageName.name.contains(".entity.view.summary"))
      "org.simplemodeling.model.value.summary"
    else if (clazz.packageName.name.contains(".entity.view.detail"))
      "org.simplemodeling.model.value.detail"
    else
      "org.simplemodeling.model.value.detail"

  private def _parameter_default_suffix(p: Parameter): String =
    if (p.isDefault) {
      val a = p.typeName match {
        case m: TypeName.Container if m.isOption => "None"
        case m: TypeName.Container if m.isList => "Nil"
        case m: TypeName.Container if m.isVector => "Vector.empty"
        case m: TypeName.Container if m.isSet => "Set.empty"
        case m: TypeName.Container => s"${m.container.name}.empty"
        case m: TypeName.Plain => s"${m.name}.empty"
        case m: TypeName.Primitive => m.datatype match {
          case XString => "\"\""
          case XInt => "0"
          case m => "0" // TODO
        }
      }
      s" = $a"
    } else {
      ""
    }

  protected final def required_parameter_list(p: ParameterSequence): GenM[Unit] = {
    val xs = p.requiredPatameters.map(parameter_item)
    print_list(xs)
  }

  protected final def required_invoke_parameters(p: ParameterSequence): GenM[Unit] = {
    val xs = p.requiredPatameters.map(_.name.name)
    print_list(xs)
  }

  protected final def print_list(ps: Seq[String]): GenM[Unit] =
    print(ps.mkString(", "))

  protected final def print_parenthes_list(ps: Seq[String]): GenM[Unit] =
    print(ps.mkString("(", ", ", ")"))
}
