package org.simplemodeling.SimpleModeler.generator.scala

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import org.goldenport.values.Designation
import org.smartdox.Description
import org.simplemodeling.model._
import org.simplemodeling.model.domain.{MDomainComponent, MDomainValue}
import org.simplemodeling.SimpleModeler.generator.SourceArtifacts
import org.simplemodeling.SimpleModeler.generator.scala.model.ScalaModel
import org.simplemodeling.SimpleModeler.generator.scala.model.SComponent
import org.simplemodeling.SimpleModeler.generators.scala.{Scala3ComponentGenerator, Scala3PowertypeFamilyGenerator, Scala3ValueFamilyGenerator}
import org.simplemodeling.SimpleModeler.transformer.scala.ScalaModelTransformer.Purpose
import org.simplemodeling.SimpleModeler.transformers.scala.ComponentScalaModelTransformer

/*
 * @since   Nov.  8, 2026
 * @version Dec. 28, 2026
 */
object NestedValueCodecFixtureGenerator {
  private val _package = "org.simplemodeling.generatedcodec.value"

  private def _attribute(name: String, datatype: MAttributeType, multiplicity: MMultiplicity): MAttribute =
    MAttribute(Designation(name), datatype, multiplicity, Nil, None)

  private def _value(name: String, attributes: List[MAttribute]): MDomainValue =
    MDomainValue(Description.name(name), MPackageRef(_package), Nil, None, Nil, Nil, attributes, Nil)

  private def _reference(name: String): MAttributeType =
    MObjectAttributeType(MObjectRef.create(_package + "." + name))

  def values: Vector[MDomainValue] = Vector(
    _value("Leaf", List(_attribute("text", MDataType.string, MOne))),
    _value("Branch", List(_attribute("leaf", _reference("Leaf"), MOne))),
    _value("Envelope", List(
      _attribute("optional", _reference("Branch"), MZeroOne),
      _attribute("ordered", _reference("Branch"), MZeroMore),
      _attribute("nonempty", _reference("Leaf"), MOneMore))))

  def main(args: Array[String]): Unit = {
    val output = Paths.get(args(0))
    def _write_(artifacts: SourceArtifacts): Unit =
      artifacts.slots.foreach { slot =>
        val path = output.resolve(slot.path.stripPrefix("/"))
        Files.createDirectories(path.getParent)
        Files.write(path, slot.content.getBytes(StandardCharsets.UTF_8))
      }
    val products = values
    val context = ScalaModel.Context.fromObjects(products)
    val generator = new Scala3ValueFamilyGenerator(context)
    products.foreach(value => _write_(generator.generate(value).take))
    _command_products().foreach(_write_)
  }

  private def _command_products(): Vector[SourceArtifacts] = {
    val pkg = "org.simplemodeling.generatedcodec.notification"
    val affiliation = MPackageRef(pkg)
    val id = MNominalDataType(Description.name("AccountId"), MPackageRef(pkg + ".datatype"),
      MDataType.string.datatype, Nil)
    val delivery = MPowertype(Description.name("Delivery"), affiliation,
      List(MPowertypeKind("email", Some("1")), MPowertypeKind("queued", Some("2"))))
    val idtype = MObjectAttributeType(id.toObjectRef)
    val deliverytype = MObjectAttributeType(delivery.toObjectRef)
    val recordtype = MBuiltinStructuredDataType.SemiStructuredData
    val uritype = MObjectAttributeType(MObjectRef.create("java.net.URI"))
    val instanttype = MObjectAttributeType(MObjectRef.create("java.time.Instant"))
    val declarations = Vector(
      ("audienceQuery", recordtype, "record", MZeroOne),
      ("metadata", recordtype, "record", MZeroOne),
      ("actionUrl", uritype, "uri", MZeroOne),
      ("createdAt", instanttype, "instant", MZeroOne),
      ("scheduledAt", instanttype, "instant", MZeroOne),
      ("recipientId", idtype, "AccountId", MZeroOne),
      ("senderId", idtype, "AccountId", MZeroOne),
      ("priority", deliverytype, "Delivery", MZeroOne),
      ("channel", deliverytype, "Delivery", MOne),
      ("status", deliverytype, "Delivery", MOne))
    val input = _value("CreateNotification", declarations.map { case (name, datatype, _, cardinality) =>
      _attribute(name, datatype, cardinality)
    }.toList).copy(affiliation = affiliation)
    val fields = declarations.map { case (name, _, datatype, cardinality) =>
      MComponent.OperationField(name, datatype, multiplicity = if (cardinality == MOne) "1" else "?")
    }
    val command = MOperation.command("createNotification", List(MParameter("record", input)), MResult.unit)
    val legacytype = MObjectAttributeType(MObjectRef.create(pkg + ".legacy.LegacyPayload"))
    val legacyinput = _value("ImportNotification", List(_attribute("payload", legacytype, MZeroOne)))
      .copy(affiliation = affiliation)
    val legacy = MOperation.command("importNotification", List(MParameter("record", legacyinput)), MResult.unit)
    val queryinput = _value("FindNotification", List(_attribute("metadata", recordtype, MZeroOne)))
      .copy(affiliation = affiliation)
    val query = MOperation.query("findNotification", ComponentPart.queryRecordParameters(queryinput), MResult.unit)
    val servicepkg = MPackage(pkg, MPackageRef.default, Vector.empty)
    val fillers = Vector.tabulate(62)(index => MOperation.query(s"probe$index", List(MParameter.record), MResult.unit))
    val service = MService(servicepkg, "Notification", Vector(command, legacy, query) ++ fillers)
    val auditinput = _value("Record", List(_attribute("note", MDataType.string, MOne)))
      .copy(affiliation = MPackageRef(pkg + ".audit"))
    val annotate = MOperation.command("annotate", List(MParameter("record", auditinput)), MResult.unit)
    val audit = MService(servicepkg, "Audit",
      Vector(MOperation.query(command.name, List(MParameter.record), MResult.unit), annotate),
      Description.name("Audit"), Vector(MComponent.UseCaseDefinition("Read notification history")))
    val component = MDomainComponent(Description.name("Notification"),
      MObject.Core(affiliation, services = List(service, audit)),
      MComponent.Core(entities = Vector.empty, operationDefinitions = Vector(
        MComponent.OperationDefinition(name = command.name, kind = "COMMAND", inputType = input.name, serviceName = Some("Notification"),
          outputType = "unit", inputValueKind = "COMMAND_VALUE", parameters = fields),
        MComponent.OperationDefinition(name = legacy.name, kind = "COMMAND", inputType = legacyinput.name,
          outputType = "unit", inputValueKind = "COMMAND_VALUE",
          parameters = Vector(MComponent.OperationField("payload", "LegacyPayload", multiplicity = "?"))),
        MComponent.OperationDefinition(name = query.name, kind = "QUERY", inputType = queryinput.name,
          outputType = "unit", inputValueKind = "QUERY_VALUE", parameters = fields.filter(_.name == "metadata")),
        MComponent.OperationDefinition(name = annotate.name, kind = "COMMAND", inputType = auditinput.name,
          outputType = "unit", inputValueKind = "COMMAND_VALUE", serviceName = Some("Audit"),
          parameters = Vector(MComponent.OperationField("note", "string")))) ++
        fillers.map(operation => MComponent.OperationDefinition(name = operation.name, kind = "QUERY",
          inputType = "record", outputType = "unit", inputValueKind = "RECORD", serviceName = Some("Notification")))))
    val context = ScalaModel.Context.withComponentIdentity(pkg, "Notification", None) {
      ScalaModel.Context.fromObjects(Vector(id, delivery, input, legacyinput, queryinput, component))
    }
    val transformed = ScalaModel.Context.withContext(context) {
      new ComponentScalaModelTransformer().apply((component, Purpose.Plain)).take.collectFirst {
        case model: SComponent => model
      }.getOrElse(sys.error("Notification component model missing"))
    }
    Vector(
      new Scala3ValueFamilyGenerator(context).generate(id).take,
      new Scala3PowertypeFamilyGenerator(context).generate(delivery).take,
      new Scala3ComponentGenerator(context).generate(transformed).take)
  }
}
