package org.simplemodeling.SimpleModeler.generator.scala

import org.scalatest.GivenWhenThen
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.smartdox.Description
import org.simplemodeling.model._
import org.simplemodeling.model.domain.MDomainComponent
import org.simplemodeling.SimpleModeler.generator.SourceArtifacts
import org.simplemodeling.SimpleModeler.generator.scala.model.ScalaModel
import org.simplemodeling.SimpleModeler.generators.scala.Scala3ComponentFamilyGenerator

/*
 * @since   Dec. 20, 2026
 * @version Dec. 28, 2026
 */
final class ComponentEntityOperationsProjectionSpec extends AnyWordSpec with Matchers with GivenWhenThen {
  "Component operation registration" should {
    "preserve the empty and single-operation factory behavior" in {
      val operations = Vector(_query("lookup"))
      val empty = _facade(_generate(Vector.empty, Vector.empty))
      val single = _facade(_generate(operations, Vector.empty))

      empty should not include "object EntityService extends ServiceDefinition"
      empty should not include "EntityServiceFactory"
      single should include ("object EntityService extends ServiceDefinition")
      single should include ("operations.foldLeft(ServiceDefinition.Specification.Builder(\"entity\")")
      single should include ("builder.operation(operation)")
      single should include ("object LookupOperation extends OperationDefinition")
      single should include ("case Some(s) => s.entity.createLookupActionCall(core, this)")
    }

    "emit separate sources for entity operations and register interleaved operations in declaration order" in {
      Given("interleaved operations belonging to distinct entities and to the service itself")
      val declared = Vector.tabulate(32) { i =>
        Vector(s"inspectAlpha$i" -> "Alpha", s"inspectBeta$i" -> "Beta")
      }.flatten
      val methods = Vector("loadAlpha", declared(1)._1, "probe", "deleteBetaHard", declared.head._1) ++
        declared.drop(2).map(_._1)
      val definitions = declared.zipWithIndex.map { case ((name, owner), index) =>
        val definition = MComponent.OperationDefinition(name, "QUERY", inputType = "Record", outputType = "Record",
          inputValueKind = "RECORD", serviceName = Some("entity"))
        if (index % 2 == 0) definition.copy(entityName = Some(owner))
        else definition.copy(entityNames = Vector(owner))
      }

      When("the generator emits the component")
      val generated = _generate(methods.map(_query), definitions)
      Then("the output is deterministic and preserves sharding, service paths and registration order")
      generated shouldBe _generate(methods.map(_query), definitions)
      val facade = _facade(generated)
      val alpha = _source(generated, "CapacityComponentEntityServiceAlphaOperations1.scala")
      val beta = _source(generated, "CapacityComponentEntityServiceBetaOperations2.scala")
      val service = _source(generated, "CapacityComponentEntityServiceServiceOperations3.scala")
      facade should include ("CapacityComponentEntityServiceAlphaOperations1.operations")
      facade should include ("CapacityComponentEntityServiceBetaOperations2.operations")
      facade should include ("CapacityComponentEntityServiceServiceOperations3.operations")
      facade should include (".flatten.sortBy(_._1).map(_._2)")
      facade should include ("operations.foldLeft(")
      facade should include ("inline def LoadAlphaOperation: _root_.capacity.CapacityComponentEntityServiceAlphaOperations1.LoadAlphaOperation.type")
      facade should include ("inline def DeleteBetaHardOperation: _root_.capacity.CapacityComponentEntityServiceBetaOperations2.DeleteBetaHardOperation.type")
      facade should include ("def createInspectAlpha0ActionCall(core: ActionCall.Core, action: _root_.capacity.CapacityComponentEntityServiceAlphaOperations1.InspectAlpha0Query)")
      facade should not include "object LoadAlphaOperation extends OperationDefinition"
      facade should not include "CmlOperationDefinition("
      alpha should include ("object LoadAlphaOperation extends OperationDefinition")
      alpha should include ("object InspectAlpha0Operation extends OperationDefinition")
      alpha should include ("case Some(s) => s.entity.createLoadAlphaActionCall(core, this)")
      alpha should not include "DeleteBetaHardOperation"
      beta should include ("object DeleteBetaHardOperation extends OperationDefinition")
      beta should include ("object InspectBeta0Operation extends OperationDefinition")
      beta should not include "InspectAlpha0Operation"
      service should include ("object ProbeOperation extends OperationDefinition")

      val registrations = "\\((\\d+), (\\w+)Operation\\)".r
      val names = "OperationDefinition\\.Specification\\.Builder\\(\"([^\"]+)\"\\)".r
      val indexed = Vector(alpha, beta, service).flatMap { source =>
        val operationNames = names.findAllMatchIn(source).map(_.group(1)).toVector
        registrations.findAllMatchIn(source).map(_.group(1).toInt).toVector.zip(operationNames)
      }
      indexed.sortBy(_._1).map(_._2) shouldBe methods

      val emittedMetadata = "name = \"([^\"]+)\"".r
      val metadata = (1 to 3).toVector.flatMap { index =>
        val source = _source(generated, s"CapacityComponentOperationDefinitions$index.scala")
        emittedMetadata.findAllMatchIn(source).map(_.group(1)).toVector
      }
      metadata shouldBe definitions.map(_.name)
    }

    "keep ambiguous action names available in their own shards" in {
      Given("operations in different shards selecting the same action name")
      val methods = Vector("readAlpha", "readBeta") ++ Vector.tabulate(63)(i => s"probe$i")
      val definitions = Vector("Alpha", "Beta").map { owner =>
        MComponent.OperationDefinition(s"read$owner", "QUERY", inputType = "SharedInput", outputType = "Record",
          inputValueKind = "QUERY_VALUE", serviceName = Some("entity"), entityName = Some(owner))
      }

      When("the generator emits the service facade")
      val generated = _generate(methods.map(_query), definitions)
      val facade = _facade(generated)
      val exports = facade.linesIterator.filter(_.trim.startsWith("inline def ")).mkString("\n")
      Then("the facade exposes both operations while their actions remain shard-qualified")
      exports should include ("ReadAlphaOperation")
      exports should include ("ReadBetaOperation")
      exports should not include "SharedInput"
      facade should include ("action: _root_.capacity.CapacityComponentEntityServiceAlphaOperations1.SharedInput")
      facade should include ("action: _root_.capacity.CapacityComponentEntityServiceBetaOperations2.SharedInput")
    }
  }

  private def _query(name: String): MOperation =
    MOperation.query(name, MParameter.record, MResult(MObjectRef.record))

  private def _generate(
    operations: Vector[MOperation],
    definitions: Vector[MComponent.OperationDefinition]
  ): Vector[SourceArtifacts.Slot] = {
    val pkg = MPackage("capacity", MPackageRef.default, Vector.empty)
    val component = MDomainComponent(Description.name("Capacity"),
      MObject.Core(MPackageRef("capacity"), services = List(MService(pkg, "entity", operations))),
      MComponent.Core(entities = Vector.empty, operationDefinitions = definitions,
        entityRuntimeDescriptors = Vector("Alpha", "Beta").map(MComponent.EntityRuntimeDescriptor(_, "capacity"))))
    val context = ScalaModel.Context.fromObjects(Vector(component))
    new Scala3ComponentFamilyGenerator(context).generate(component).take.slots
  }

  private def _facade(sources: Vector[SourceArtifacts.Slot]): String =
    _source(sources, "CapacityComponent.scala")

  private def _source(sources: Vector[SourceArtifacts.Slot], filename: String): String =
    sources.find(_.path.endsWith("/" + filename)).getOrElse(fail(s"Missing generated source $filename")).content
}
