package org.simplemodeling.SimpleModeler.generator.scala

import scalaz._, Scalaz._
import model._
import Generator.{State => GState, _}
import org.simplemodeling.model.{MComponent, MNominalDataType, MPowertype}
import org.simplemodeling.SimpleModeler.generator.scala.Generator.GenM
import org.simplemodeling.SimpleModeler.generator.scala.Scala3ClassGeneratorBase.ClassKind
import org.simplemodeling.SimpleModeler.transformer.scala.ScalaModelTransformer.Purpose

/*
 * @since   Feb. 12, 2026
 *  version Feb. 27, 2026
 *  version Apr. 30, 2026
 *  version May. 15, 2026
 *  version Jun. 27, 2026
 *  version Jul. 25, 2026
 *  version Aug. 14, 2026
 *  version Oct. 31, 2026
 * @version Dec. 28, 2026
 * @author  ASAMI, Tomoharu
 */
trait ComponentPart[T <: SClassBase] { self: Scala3ClassGeneratorExecutor[T] =>
  private val _component: Option[SComponent] = clazz match {
    case m: SComponent => Some(m)
    case _ => None
  }
  private lazy val _component_processor = _component.map(new ComponentProcessor(_))
  private val _operation_definition_type = "org.goldenport.cncf.operation.CmlOperationDefinition"

  protected val service_vector: Vector[SService] = _component match {
    case Some(s) => s.services.toVector
    case None => Vector.empty
  }

  protected final def component_class_part(
  ): GenM[Unit] = {
    _component match {
      case Some(s) =>
        for {
          _ <- println("// StateMachine transition rule provider")
          _ <- println("protected def stateMachineGuardResolver: GuardBindingResolver[Any, TransitionEvent] = new GuardBindingResolver[Any, TransitionEvent] {")
          _ <- indent
          _ <- println("def resolve(name: String): Consequence[Guard[Any, TransitionEvent]] =")
          _ <- indent
          _ <- println("Consequence.configurationInvalid(s\"Missing state machine guard binding: $name\")")
          _ <- outdent
          _ <- outdent
          _ <- println("}")
          _ <- _state_machine_rules_method(s)
          _ <- _state_machine_definitions_method(s.stateMachineDefinitions)
          _ <- _event_reception_definitions_method(s.eventReceptionDefinitions)
          _ <- _event_routing_definitions_method(s.eventRoutingDefinitions)
          _ <- _event_subscription_definitions_method(s.eventSubscriptionDefinitions)
          _ <- _component_descriptors_method(s)
          _ <- _aggregate_definitions_method(s.aggregateDefinitions)
          _ <- _view_definitions_method(s.viewDefinitions)
          _ <- _relationship_definitions_method(s.relationshipDefinitions)
          _ <- _operation_definitions_method(s)
          _ <- _component_definitions_method(s.componentDefinitions)
          _ <- _subsystem_definitions_method(s.subsystemDefinitions)
          _ <- _component_api_class_part(s)
        } yield ()
      case None =>
        unit
    }
  }

  private def _component_descriptors_method(
    s: SComponent
  ): GenM[Unit] = {
    val defs = s.entityRuntimeDescriptors
    if (defs.isEmpty) {
      println("override def componentDescriptors: Vector[org.goldenport.cncf.component.ComponentDescriptor] = Vector.empty")
    } else {
      for {
        _ <- println("override def componentDescriptors: Vector[org.goldenport.cncf.component.ComponentDescriptor] = Vector(")
        _ <- indent
        _ <- println("org.goldenport.cncf.component.ComponentDescriptor(")
        _ <- indent
        _ <- println(s"name = Some(${_string_literal(s.componentName)}),")
        _ <- println(s"componentName = Some(${_string_literal(s.componentName)}),")
        _ <- println("entityRuntimeDescriptors = Vector(")
        _ <- indent
        _ <- defs.zipWithIndex.foldLeft(unit) { case (z, (d, i)) =>
          z.flatMap { _ =>
            for {
              _ <- _entity_runtime_descriptor_expr(d)
              _ <- if (i < defs.length - 1) println(",") else unit
            } yield ()
          }
        }
        _ <- outdent
        _ <- println(")")
        _ <- outdent
        _ <- println(")")
        _ <- outdent
        _ <- println(")")
      } yield ()
    }
  }

  private def _entity_runtime_descriptor_expr(
    d: SComponent.EntityRuntimeDescriptor
  ): GenM[Unit] = {
    val entitykind = _string_literal(d.entityKind.getOrElse(""))
    val usagekind = _string_literal(d.usageKind.getOrElse(""))
    val operationkind = _string_literal(d.operationKind.getOrElse(""))
    val entitykindexpr = d.entityKind
      .map(_ => s"org.goldenport.cncf.entity.runtime.EntityKind.parse(${entitykind})")
      .orElse(d.operationKind.map(_ => s"org.goldenport.cncf.entity.runtime.EntityRuntimeDescriptor.legacyEntityKind(org.goldenport.cncf.security.EntityOperationKind.parse(${operationkind}))"))
      .getOrElse("org.goldenport.cncf.entity.runtime.EntityKind.default")
    val operationkindexpr = d.operationKind
      .map(_ => s"org.goldenport.cncf.security.EntityOperationKind.parse(${operationkind})")
      .orElse(d.entityKind.map(_ => s"org.goldenport.cncf.entity.runtime.EntityKind.parse(${entitykind}).legacyOperationKind"))
      .getOrElse("org.goldenport.cncf.security.EntityOperationKind.default")
    val applicationdomain = _string_literal(d.applicationDomain.getOrElse(""))
    val revisionmodelkindexpr = d.revisionModelKind
      .map {
        case "simple-entity" =>
          "Some(org.goldenport.cncf.entity.EntityRevisionModelKind.SimpleEntity)"
        case "non-simple-entity" =>
          "Some(org.goldenport.cncf.entity.EntityRevisionModelKind.NonSimpleEntity)"
        case x =>
          throw new IllegalArgumentException(
            s"Unsupported Entity revision model kind: $x"
          )
      }
      .getOrElse("None")
    val revisionrepresentationexpr = d.revisionRepresentation
      .map {
        case "embedded" =>
          "Some(org.goldenport.cncf.entity.EntityRevisionRepresentation.Embedded)"
        case "detached" =>
          "Some(org.goldenport.cncf.entity.EntityRevisionRepresentation.Detached)"
        case x =>
          throw new IllegalArgumentException(
            s"Unsupported Entity revision representation: $x"
          )
      }
      .getOrElse("None")
    for {
      _ <- println("org.goldenport.cncf.entity.runtime.EntityRuntimeDescriptor(")
      _ <- indent
      _ <- println(s"entityName = ${_string_literal(d.entityName)},")
      _ <- println(s"collectionId = ${d.entityObjectName}.collectionId,")
      _ <- println("memoryPolicy = org.goldenport.cncf.entity.runtime.EntityMemoryPolicy.LoadToMemory,")
      _ <- println("partitionStrategy = org.goldenport.cncf.entity.runtime.PartitionStrategy.byOrganizationMonthUTC,")
      _ <- println("maxPartitions = 64,")
      _ <- println("maxEntitiesPerPartition = 10000,")
      _ <- println("workingSet = None,")
      _ <- println("workingSetPolicy = None,")
      _ <- println("workingSetPolicySource = None,")
      _ <- println("schema = None,")
      _ <- println("aggregateNames = Vector.empty,")
      _ <- println(s"viewNames = ${_string_vector_expr(d.viewNames)},")
      _ <- println(s"entityKind = ${entitykindexpr},")
      _ <- println(s"usageKind = org.goldenport.cncf.security.EntityUsageKind.parse(${usagekind}),")
      _ <- println(s"operationKind = ${operationkindexpr},")
      _ <- println(s"applicationDomain = org.goldenport.cncf.security.EntityApplicationDomain.parse(${applicationdomain}),")
      _ <- println(s"entityKindExplicit = ${d.entityKind.isDefined},")
      _ <- println(s"operationKindExplicit = ${d.operationKind.isDefined},")
      _ <- println(s"revisionModelKind = ${revisionmodelkindexpr},")
      _ <- println(s"revisionRepresentation = ${revisionrepresentationexpr}")
      _ <- outdent
      _ <- println(")")
    } yield ()
  }

  private def _state_machine_rules_method(
    component: SComponent
  ): GenM[Unit] = {
    val rules = component.stateMachineTransitionRules
    if (rules.isEmpty) {
      println("override def stateMachineTransitionRules: Vector[CollectionTransitionRule[Any]] = Vector.empty")
    } else {
      for {
        _ <- println("override def stateMachineTransitionRules: Vector[CollectionTransitionRule[Any]] = Vector(")
        _ <- indent
        _ <- rules.zipWithIndex.foldLeft(unit) { case (z, (r, i)) =>
          z.flatMap { _ =>
            for {
              _ <- _state_machine_rule_expr(r, component)
              _ <- if (i < rules.length - 1) println(",") else unit
            } yield ()
          }
        }
        _ <- outdent
        _ <- println(")")
      } yield ()
    }
  }

  private def _event_reception_definitions_method(
    defs: Vector[SComponent.EventReceptionDefinition]
  ): GenM[Unit] =
    if (defs.isEmpty) {
      println("override def eventReceptionDefinitions: Vector[org.goldenport.cncf.event.CmlEventDefinition] = Vector.empty")
    } else {
      for {
        _ <- println("override def eventReceptionDefinitions: Vector[org.goldenport.cncf.event.CmlEventDefinition] = Vector(")
        _ <- indent
        _ <- defs.zipWithIndex.foldLeft(unit) { case (z, (d, i)) =>
          z.flatMap { _ =>
            for {
              _ <- _event_reception_definition_expr(d)
              _ <- if (i < defs.length - 1) println(",") else unit
            } yield ()
          }
        }
        _ <- outdent
        _ <- println(")")
      } yield ()
    }

  private def _state_machine_definitions_method(
    defs: Vector[SComponent.StateMachineDefinition]
  ): GenM[Unit] =
    if (defs.isEmpty) {
      println("override def stateMachineDefinitions: Vector[org.goldenport.cncf.statemachine.CmlStateMachineDefinition] = Vector.empty")
    } else {
      for {
        _ <- println("override def stateMachineDefinitions: Vector[org.goldenport.cncf.statemachine.CmlStateMachineDefinition] = Vector(")
        _ <- indent
        _ <- defs.zipWithIndex.foldLeft(unit) { case (z, (d, i)) =>
          z.flatMap { _ =>
            for {
              _ <- _state_machine_definition_expr(d)
              _ <- if (i < defs.length - 1) println(",") else unit
            } yield ()
          }
        }
        _ <- outdent
        _ <- println(")")
      } yield ()
    }

  private def _state_machine_definition_expr(
    p: SComponent.StateMachineDefinition
  ): GenM[Unit] =
    for {
      _ <- println("org.goldenport.cncf.statemachine.CmlStateMachineDefinition(")
      _ <- indent
      _ <- println(s"name = ${_string_literal(p.name)},")
      _ <- println(s"states = ${_string_vector_expr(p.states)},")
      _ <- println(s"events = ${_string_vector_expr(p.events)},")
      _ <- println(s"historyFieldName = ${_option_string_literal(p.historyFieldName)},")
      _ <- println(s"historyComposites = ${_history_composite_vector_expr(p.historyComposites)}${_normalized_state_machine_arg(p.normalization)}")
      _ <- outdent
      _ <- println(")")
    } yield ()

  private def _event_routing_definitions_method(
    defs: Vector[SComponent.EventRoutingDefinition]
  ): GenM[Unit] =
    if (defs.isEmpty) {
      println("override def eventRoutingDefinitions: Vector[org.goldenport.cncf.event.CmlRoutingDefinition] = Vector.empty")
    } else {
      for {
        _ <- println("override def eventRoutingDefinitions: Vector[org.goldenport.cncf.event.CmlRoutingDefinition] = Vector(")
        _ <- indent
        _ <- defs.zipWithIndex.foldLeft(unit) { case (z, (d, i)) =>
          z.flatMap { _ =>
            for {
              _ <- _event_routing_definition_expr(d)
              _ <- if (i < defs.length - 1) println(",") else unit
            } yield ()
          }
        }
        _ <- outdent
        _ <- println(")")
      } yield ()
    }

  private def _event_subscription_definitions_method(
    defs: Vector[SComponent.EventSubscriptionDefinition]
  ): GenM[Unit] =
    if (defs.isEmpty) {
      println("override def eventSubscriptionDefinitions: Vector[org.goldenport.cncf.event.CmlSubscriptionDefinition] = Vector.empty")
    } else {
      for {
        _ <- println("override def eventSubscriptionDefinitions: Vector[org.goldenport.cncf.event.CmlSubscriptionDefinition] = Vector(")
        _ <- indent
        _ <- defs.zipWithIndex.foldLeft(unit) { case (z, (d, i)) =>
          z.flatMap { _ =>
            for {
              _ <- _event_subscription_definition_expr(d)
              _ <- if (i < defs.length - 1) println(",") else unit
            } yield ()
          }
        }
        _ <- outdent
        _ <- println(")")
      } yield ()
    }

  private def _event_reception_definition_expr(
    p: SComponent.EventReceptionDefinition
  ): GenM[Unit] = {
    val category = _event_category_expr(p.category)
    val kind = p.kind.map(x => s"Some(${_string_literal(x)})").getOrElse("None")
    val actionname = p.actionName.map(x => s"Some(${_string_literal(x)})").getOrElse("None")
    val selectors =
      if (p.selectors.isEmpty)
        "Map.empty"
      else
        p.selectors.toVector.map { case (k, v) =>
          s"${_string_literal(k)} -> ${_string_literal(v)}"
        }.mkString("Map(", ", ", ")")
    for {
      _ <- println("org.goldenport.cncf.event.CmlEventDefinition(")
      _ <- indent
      _ <- println(s"name = ${_string_literal(p.name)},")
      _ <- println(s"category = ${category},")
      _ <- println(s"kind = ${kind},")
      _ <- println(s"selectors = ${selectors},")
      _ <- println(s"actionName = ${actionname},")
      _ <- println(s"priority = ${p.priority}")
      _ <- outdent
      _ <- println(")")
    } yield ()
  }

  private def _event_routing_definition_expr(
    p: SComponent.EventRoutingDefinition
  ): GenM[Unit] = {
    val whenexpr = p.when.map(x => s"Some(${_string_literal(x)})").getOrElse("None")
    val topic = p.topic.map(x => s"Some(${_string_literal(x)})").getOrElse("None")
    val service = p.service.map(x => s"Some(${_string_literal(x)})").getOrElse("None")
    val partition = p.partition.map(x => s"Some(${_string_literal(x)})").getOrElse("None")
    for {
      _ <- println("org.goldenport.cncf.event.CmlRoutingDefinition(")
      _ <- indent
      _ <- println(s"name = ${_string_literal(p.name)},")
      _ <- println(s"when = ${whenexpr},")
      _ <- println(s"topic = ${topic},")
      _ <- println(s"service = ${service},")
      _ <- println(s"partition = ${partition}")
      _ <- outdent
      _ <- println(")")
    } yield ()
  }

  private def _event_subscription_definition_expr(
    p: SComponent.EventSubscriptionDefinition
  ): GenM[Unit] = {
    val route = _dispatch_route_expr(p.route)
    val entity = p.entityName.map(x => s"Some(${_string_literal(x)})").getOrElse("None")
    val target = p.target.map(x => s"Some(${_string_literal(x)})").getOrElse("None")
    val targets =
      if (p.targets.isEmpty)
        "Vector.empty"
      else
        p.targets.map(_string_literal).mkString("Vector(", ", ", ")")
    val selector = p.selector.map(x => s"Some(${_string_literal(x)})").getOrElse("None")
    val activation = _activation_expr(p.activation)
    for {
      _ <- println("org.goldenport.cncf.event.CmlSubscriptionDefinition(")
      _ <- indent
      _ <- println(s"name = ${_string_literal(p.name)},")
      _ <- println(s"eventName = ${_string_literal(p.eventName)},")
      _ <- println(s"route = ${route},")
      _ <- println(s"entityName = ${entity},")
      _ <- println(s"target = ${target},")
      _ <- println(s"targets = ${targets},")
      _ <- println(s"selector = ${selector},")
      _ <- println(s"actionName = ${_string_literal(p.actionName)},")
      _ <- println(s"declaredTargetUpperBound = ${p.declaredTargetUpperBound},")
      _ <- println(s"activation = ${activation}")
      _ <- outdent
      _ <- println(")")
    } yield ()
  }

  private def _aggregate_definitions_method(
    defs: Vector[SComponent.AggregateDefinition]
  ): GenM[Unit] =
    if (defs.isEmpty) {
      println("override def aggregateDefinitions: Vector[org.goldenport.cncf.entity.aggregate.AggregateDefinition] = Vector.empty")
    } else {
      for {
        _ <- println("override def aggregateDefinitions: Vector[org.goldenport.cncf.entity.aggregate.AggregateDefinition] = Vector(")
        _ <- indent
        _ <- defs.zipWithIndex.foldLeft(unit) { case (z, (d, i)) =>
          z.flatMap { _ =>
            for {
              _ <- println("org.goldenport.cncf.entity.aggregate.AggregateDefinition(")
              _ <- indent
              _ <- println(s"name = ${_string_literal(d.name)},")
              _ <- println(s"entityName = ${_string_literal(d.entityName)},")
              _ <- _aggregate_members("members", d.members)
              _ <- println(",")
              _ <- _aggregate_creates("creates", d.creates)
              _ <- println(",")
              _ <- _aggregate_commands("commands", d.commands)
              _ <- println(",")
              _ <- _aggregate_state("state", d.state)
              _ <- println(",")
              _ <- _aggregate_invariants("invariants", d.invariants)
              _ <- outdent
              _ <- println(")")
              _ <- if (i < defs.length - 1) println(",") else unit
            } yield ()
          }
        }
        _ <- outdent
        _ <- println(")")
      } yield ()
    }

  private def _aggregate_members(
    label: String,
    defs: Vector[SComponent.AggregateMemberDefinition]
  ): GenM[Unit] =
    if (defs.isEmpty)
      println(s"$label = Vector.empty")
    else
      for {
        _ <- println(s"$label = Vector(")
        _ <- indent
        _ <- defs.zipWithIndex.foldLeft(unit) { case (z, (d, i)) =>
          z.flatMap { _ =>
            for {
              _ <- println("org.goldenport.cncf.entity.aggregate.AggregateMemberDefinition(")
              _ <- indent
              _ <- println(s"name = ${_string_literal(d.name)},")
              _ <- println(s"entityName = ${_string_literal(d.entityName)},")
              _ <- println(s"kind = ${_option_string_literal(d.kind)},")
              _ <- println(s"boundary = ${_option_string_literal(d.boundary)},")
              _ <- println(s"join = ${_option_string_literal(d.join)},")
              _ <- println(s"joinFieldName = ${_option_string_literal(d.joinFieldName)},")
              _ <- println(s"multiplicity = ${_option_string_literal(d.multiplicity)}")
              _ <- outdent
              _ <- println(")")
              _ <- if (i < defs.length - 1) println(",") else unit
            } yield ()
          }
        }
        _ <- outdent
        _ <- println(")")
      } yield ()

  private def _aggregate_creates(
    label: String,
    defs: Vector[SComponent.AggregateCreateDefinition]
  ): GenM[Unit] =
    if (defs.isEmpty)
      println(s"$label = Vector.empty")
    else
      for {
        _ <- println(s"$label = Vector(")
        _ <- indent
        _ <- defs.zipWithIndex.foldLeft(unit) { case (z, (d, i)) =>
          z.flatMap { _ =>
            for {
              _ <- println("org.goldenport.cncf.entity.aggregate.AggregateCreateDefinition(")
              _ <- indent
              _ <- println(s"name = ${_string_literal(d.name)},")
              _ <- println(s"input = ${_string_map_literal(d.input)},")
              _ <- println(s"validations = ${_string_vector_literal(d.validations)},")
              _ <- println(s"events = ${_string_vector_literal(d.events)},")
              _ <- println(s"initialState = ${_option_string_literal(d.initialState)},")
              _ <- println(s"implementation = ${_option_string_literal(d.implementation)}")
              _ <- outdent
              _ <- println(")")
              _ <- if (i < defs.length - 1) println(",") else unit
            } yield ()
          }
        }
        _ <- outdent
        _ <- println(")")
      } yield ()

  private def _aggregate_commands(
    label: String,
    defs: Vector[SComponent.AggregateCommandDefinition]
  ): GenM[Unit] =
    if (defs.isEmpty)
      println(s"$label = Vector.empty")
    else
      for {
        _ <- println(s"$label = Vector(")
        _ <- indent
        _ <- defs.zipWithIndex.foldLeft(unit) { case (z, (d, i)) =>
          z.flatMap { _ =>
            for {
              _ <- println("org.goldenport.cncf.entity.aggregate.AggregateCommandDefinition(")
              _ <- indent
              _ <- println(s"name = ${_string_literal(d.name)},")
              _ <- println(s"input = ${_string_map_literal(d.input)},")
              _ <- println(s"validations = ${_string_vector_literal(d.validations)},")
              _ <- println(s"events = ${_string_vector_literal(d.events)},")
              _ <- println(s"newState = ${_option_string_literal(d.newState)},")
              _ <- println(s"implementation = ${_option_string_literal(d.implementation)}")
              _ <- outdent
              _ <- println(")")
              _ <- if (i < defs.length - 1) println(",") else unit
            } yield ()
          }
        }
        _ <- outdent
        _ <- println(")")
      } yield ()

  private def _aggregate_state(
    label: String,
    defs: Vector[SComponent.AggregateStateDefinition]
  ): GenM[Unit] =
    if (defs.isEmpty)
      println(s"$label = Vector.empty")
    else
      for {
        _ <- println(s"$label = Vector(")
        _ <- indent
        _ <- defs.zipWithIndex.foldLeft(unit) { case (z, (d, i)) =>
          z.flatMap { _ =>
            for {
              _ <- println("org.goldenport.cncf.entity.aggregate.AggregateStateDefinition(")
              _ <- indent
              _ <- println(s"name = ${_string_literal(d.name)},")
              _ <- println(s"datatype = ${_option_string_literal(d.datatype)},")
              _ <- println(s"multiplicity = ${_option_string_literal(d.multiplicity)}")
              _ <- outdent
              _ <- println(")")
              _ <- if (i < defs.length - 1) println(",") else unit
            } yield ()
          }
        }
        _ <- outdent
        _ <- println(")")
      } yield ()

  private def _aggregate_invariants(
    label: String,
    defs: Vector[SComponent.AggregateInvariantDefinition]
  ): GenM[Unit] =
    if (defs.isEmpty)
      println(s"$label = Vector.empty")
    else
      for {
        _ <- println(s"$label = Vector(")
        _ <- indent
        _ <- defs.zipWithIndex.foldLeft(unit) { case (z, (d, i)) =>
          z.flatMap { _ =>
            for {
              _ <- println("org.goldenport.cncf.entity.aggregate.AggregateInvariantDefinition(")
              _ <- indent
              _ <- println(s"name = ${_string_literal(d.name)},")
              _ <- println(s"expression = ${_option_string_literal(d.expression)}")
              _ <- outdent
              _ <- println(")")
              _ <- if (i < defs.length - 1) println(",") else unit
            } yield ()
          }
        }
        _ <- outdent
        _ <- println(")")
      } yield ()

  private def _view_query_definitions_expr(
    defs: Vector[SComponent.ViewQueryDefinition]
  ): String =
    if (defs.isEmpty)
      "Vector.empty"
    else
      defs.map { d =>
        val expr = _option_string_literal(d.expression)
        s"org.goldenport.cncf.entity.view.ViewQueryDefinition(name = ${_string_literal(d.name)}, expression = ${expr})"
      }.mkString("Vector(", ", ", ")")

  private def _view_definitions_method(
    defs: Vector[SComponent.ViewDefinition]
  ): GenM[Unit] =
    if (defs.isEmpty) {
      println("override def viewDefinitions: Vector[org.goldenport.cncf.entity.view.ViewDefinition] = Vector.empty")
    } else {
      for {
        _ <- println("override def viewDefinitions: Vector[org.goldenport.cncf.entity.view.ViewDefinition] = Vector(")
        _ <- indent
        _ <- defs.zipWithIndex.foldLeft(unit) { case (z, (d, i)) =>
          z.flatMap { _ =>
            for {
              _ <- println("org.goldenport.cncf.entity.view.ViewDefinition(")
              _ <- indent
              _ <- println(s"name = ${_string_literal(d.name)},")
              _ <- println(s"entityName = ${_string_literal(d.entityName)},")
              _ <- println(s"viewNames = ${_string_vector_expr(d.viewNames)},")
              _ <- println(s"viewFields = ${_string_vector_map_expr(d.viewFields)},")
              _ <- println(s"queries = ${_view_query_definitions_expr(d.queries)},")
              _ <- println(s"sourceEvents = ${_string_vector_expr(d.sourceEvents)},")
              _ <- println(s"rebuildable = ${_option_boolean_expr(d.rebuildable)}")
              _ <- outdent
              _ <- println(")")
              _ <- if (i < defs.length - 1) println(",") else unit
            } yield ()
          }
        }
        _ <- outdent
        _ <- println(")")
      } yield ()
    }

  private def _operation_definitions_method(
    component: SComponent
  ): GenM[Unit] = {
    val defs = component.operationDefinitions
    val shards = _component_processor.toVector.flatMap(_.metadataShards)
    val signature = s"override def operationDefinitions: Vector[${_operation_definition_type}] ="
    if (defs.isEmpty) {
      println(s"$signature Vector.empty")
    } else if (shards.isEmpty) {
      _operation_definition_batch(signature, defs)
    } else {
      for {
        _ <- println(signature)
        _ <- indent
        _ <- println("Vector(")
        _ <- indent
        _ <- _comma_separated_lines(shards.map { case (name, _) => s"$name.definitions" })
        _ <- outdent
        _ <- println(").flatten")
        _ <- outdent
      } yield ()
    }
  }

  private def _comma_separated_lines(lines: Vector[String]): GenM[Unit] =
    lines.zipWithIndex.traverse_ { case (line, index) =>
      println(if (index + 1 == lines.size) line else line + ",")
    }

  private def _operation_definition_shards(processor: ComponentProcessor): Vector[(String, GenM[Unit])] = {
    val scope = processor.component.packageName.name.split('.').lastOption.filter(_.nonEmpty)
      .map(name => s"private[$name] ").getOrElse("")
    processor.metadataShards.map { case (name, definitions) =>
      name -> block(s"${scope}object $name") {
        _operation_definition_batch(s"def definitions: Vector[${_operation_definition_type}] =", definitions)
      }
    }
  }

  private def _operation_definition_batch(
    signature: String,
    definitions: Vector[SComponent.OperationDefinition]
  ): GenM[Unit] = {
    val constructors = definitions.zipWithIndex.map { case (definition, index) =>
      s"operationDefinition${index + 1}" -> definition
    }
    // Wide request and result schemas can exceed the JVM method size limit as a single Vector expression.
    for {
      _ <- block(s"$signature Vector(") {
        _comma_separated_lines(constructors.map(_._1))
      }
      _ <- println(")")
      _ <- constructors.traverse_ { case (name, definition) =>
        block(s"private def $name: ${_operation_definition_type} =") {
          _operation_definition_expr(definition)
        }
      }
    } yield ()
  }

  private def _operation_definition_expr(
    d: SComponent.OperationDefinition
  ): GenM[Unit] = {
    val summary = d.summary.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
    val execution = d.execution.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
    val commandkind = d.commandKind.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
    val commandexecutionproperties = _string_map_record_expr(d.commandExecutionProperties)
    val commandexecutionpolicy = d.commandExecutionPolicy
      .map(_string_literal)
      .map(x => s"org.goldenport.cncf.action.CommandExecutionPolicy.parse($x)")
      .getOrElse("None")
    val implementation = d.implementation.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
    val inputsummary = d.inputSummary.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
    val inputdescription = d.inputDescription.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
    val outputsummary = d.outputSummary.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
    val outputdescription = d.outputDescription.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
    val visibility = d.visibility.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
    val access = d.access.map { a =>
      val resource = a.resource.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
      val target = a.target.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
      val mode = a.mode.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
      val relation = a.relation.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
      val operationmodel = a.operationModel.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
      val entityusage = a.entityUsage.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
      val entityoperationkind = a.entityOperationKind.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
      val entityapplicationdomain = a.entityApplicationDomain.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
      val condition = a.condition.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
      s"""Some(org.goldenport.cncf.operation.CmlOperationAccess(policy = ${_string_literal(a.policy)}, resource = ${resource}, target = ${target}, mode = ${mode}, relation = ${relation}, operationModel = ${operationmodel}, entityUsage = ${entityusage}, entityOperationKind = ${entityoperationkind}, entityApplicationDomain = ${entityapplicationdomain}, condition = ${condition}))"""
    }.getOrElse("None")
    val entityname = d.entityName.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
    val entitynames = d.entityNames.map(_string_literal).mkString("Vector(", ", ", ")")
    val operationauthorization = _operation_authorization_expr(d.operationAuthorization)
    val childentitybindings = _operation_child_entity_bindings_expr(d.childEntityBindings)
    val associationbinding = _operation_association_binding_expr(d.associationBinding)
    val evaluation = _operation_evaluation_expr(d.evaluation)
    for {
      _ <- println("org.goldenport.cncf.operation.CmlOperationDefinition(")
      _ <- indent
      _ <- println(s"name = ${_string_literal(d.name)},")
      _ <- println(s"kind = ${_string_literal(d.kind)},")
      _ <- println(s"summary = ${summary},")
      _ <- println(s"execution = ${execution},")
      _ <- println(s"commandKind = ${commandkind},")
      _ <- println(s"commandExecutionProperties = ${commandexecutionproperties},")
      _ <- println(s"commandExecutionPolicy = ${commandexecutionpolicy},")
      _ <- println(s"implementation = ${implementation},")
      _ <- println(s"entityName = ${entityname},")
      _ <- println(s"entityNames = ${entitynames},")
      _ <- println(s"inputType = ${_string_literal(d.inputType)},")
      _ <- println(s"inputSummary = ${inputsummary},")
      _ <- println(s"inputDescription = ${inputdescription},")
      _ <- println(s"outputType = ${_string_literal(d.outputType)},")
      _ <- println(s"outputSummary = ${outputsummary},")
      _ <- println(s"outputDescription = ${outputdescription},")
      _ <- println(s"inputValueKind = ${_string_literal(d.inputValueKind)},")
      _ <- println(s"visibility = ${visibility},")
      _ <- println(s"access = ${access},")
      _ <- println(s"parameters = ${_operation_fields_expr(d.parameters)},")
      _ <- println(s"resultFields = ${_operation_fields_expr(d.resultFields)},")
      _ <- println(s"operationAuthorization = ${operationauthorization},")
      _ <- println(s"childEntityBindings = ${childentitybindings},")
      _ <- println(s"associationBinding = ${associationbinding},")
      _ <- println(s"evaluation = ${evaluation}")
      _ <- outdent
      _ <- println(")")
    } yield ()
  }

  private def _operation_evaluation_expr(
    p: Option[SComponent.OperationEvaluation]
  ): String =
    p.map { e =>
      val corpus = e.corpus.map { c =>
        val outcomes = c.outcomes.map(x => s"org.goldenport.cncf.operation.evaluation.OperationEvaluationOutcome.${_evaluation_outcome_name(x)}").mkString("Vector(", ", ", ")")
        val sampling = c.sampling.map(x => s"Some(org.goldenport.cncf.operation.evaluation.OperationEvaluationName.unsafe(${_string_literal(x)}))").getOrElse("None")
        val redaction = c.redaction.map(x => s"Some(org.goldenport.cncf.operation.evaluation.OperationEvaluationName.unsafe(${_string_literal(x)}))").getOrElse("None")
        s"Some(org.goldenport.cncf.operation.evaluation.CmlCorpusEvaluationDeclaration(capture = org.goldenport.cncf.operation.evaluation.CorpusCaptureMode.${_enum_name(c.capture)}, profile = org.goldenport.cncf.operation.evaluation.OperationEvaluationName.unsafe(${_string_literal(c.profile)}), admission = org.goldenport.cncf.operation.evaluation.EvaluationAdmissionRequirement.${_enum_name(c.admission)}, outcomes = $outcomes, sampling = $sampling, redaction = $redaction))"
      }.getOrElse("None")
      val experiment = e.experiment.map { x =>
        val variantprofile = x.variantProfile.map(v => s"Some(org.goldenport.cncf.operation.evaluation.OperationEvaluationName.unsafe(${_string_literal(v)}))").getOrElse("None")
        s"Some(org.goldenport.cncf.operation.evaluation.CmlExperimentEvaluationDeclaration(eligible = ${x.eligible}, purpose = org.goldenport.cncf.operation.evaluation.OperationEvaluationName.unsafe(${_string_literal(x.purpose)}), admission = org.goldenport.cncf.operation.evaluation.EvaluationAdmissionRequirement.${_enum_name(x.admission)}, variantProfile = $variantprofile))"
      }.getOrElse("None")
      s"Some(org.goldenport.cncf.operation.evaluation.CmlOperationEvaluationDeclaration(corpus = $corpus, experiment = $experiment))"
    }.getOrElse("None")

  private def _enum_name(p: String): String =
    p.trim.toLowerCase(java.util.Locale.ROOT).split("[-_]", -1).filter(_.nonEmpty).map(_.capitalize).mkString

  private def _evaluation_outcome_name(p: String): String =
    p.trim.toLowerCase(java.util.Locale.ROOT) match {
      case "success" => "Success"
      case "failure" => "Failure"
      case "timeout" => "Timeout"
      case "cancellation" => "Cancellation"
      case x => throw new IllegalArgumentException(s"Unsupported operation evaluation outcome: $x")
    }

  private def _relationship_definitions_method(
    defs: Vector[SComponent.RelationshipDefinition]
  ): GenM[Unit] =
    if (defs.isEmpty) {
      println("override def relationshipDefinitions: Vector[org.goldenport.cncf.operation.CmlEntityRelationshipDefinition] = Vector.empty")
    } else {
      for {
        _ <- println("override def relationshipDefinitions: Vector[org.goldenport.cncf.operation.CmlEntityRelationshipDefinition] = Vector(")
        _ <- indent
        _ <- defs.zipWithIndex.foldLeft(unit) { case (z, (d, i)) =>
          z.flatMap { _ =>
            val sourcerole = d.sourceRole.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
            val targetrole = d.targetRole.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
            val multiplicity = d.multiplicity.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
            val parentidfield = d.parentIdField.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
            val valuefield = d.valueField.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
            val sortorderfield = d.sortOrderField.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
            val associationdomain = d.associationDomain.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
            val targetkind = d.targetKind.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
            val lifecyclepolicy = d.lifecyclePolicy.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
            for {
              _ <- println("org.goldenport.cncf.operation.CmlEntityRelationshipDefinition(")
              _ <- indent
              _ <- println(s"name = ${_string_literal(d.name)},")
              _ <- println(s"kind = ${_string_literal(d.kind)},")
              _ <- println(s"sourceEntityName = ${_string_literal(d.sourceEntityName)},")
              _ <- println(s"targetEntityName = ${_string_literal(d.targetEntityName)},")
              _ <- if (d.targetModelKind != "entity") println(s"targetModelKind = ${_string_literal(d.targetModelKind)},") else unit
              _ <- println(s"sourceRole = ${sourcerole},")
              _ <- println(s"targetRole = ${targetrole},")
              _ <- println(s"multiplicity = ${multiplicity},")
              _ <- println(s"storageMode = ${_string_literal(d.storageMode)},")
              _ <- println(s"parentIdField = ${parentidfield},")
              _ <- if (d.valueField.nonEmpty) println(s"valueField = ${valuefield},") else unit
              _ <- println(s"sortOrderField = ${sortorderfield},")
              _ <- println(s"associationDomain = ${associationdomain},")
              _ <- println(s"targetKind = ${targetkind},")
              _ <- println(s"lifecyclePolicy = ${lifecyclepolicy}")
              _ <- outdent
              _ <- println(")")
              _ <- if (i < defs.length - 1) println(",") else unit
            } yield ()
          }
        }
        _ <- outdent
        _ <- println(")")
      } yield ()
    }

  private def _operation_child_entity_bindings_expr(
    values: Vector[SComponent.OperationChildEntityBinding]
  ): String =
    if (values.isEmpty)
      "Vector.empty"
    else
      values.map { x =>
        val relationshipname = x.relationshipName.map(_string_literal).map(v => s"Some($v)").getOrElse("None")
        val sourceentityidparameters = x.sourceEntityIdParameters.map(_string_literal).mkString("Vector(", ", ", ")")
        val sourceentityidresultfields = x.sourceEntityIdResultFields.map(_string_literal).mkString("Vector(", ", ", ")")
        val childidfield = x.childIdField.map(_string_literal).map(v => s"Some($v)").getOrElse("None")
        val sortorderfield = x.sortOrderField.map(_string_literal).map(v => s"Some($v)").getOrElse("None")
        s"""org.goldenport.cncf.operation.CmlOperationChildEntityBinding(name = ${_string_literal(x.name)}, entityName = ${_string_literal(x.entityName)}, inputParameter = ${_string_literal(x.inputParameter)}, parentIdField = ${_string_literal(x.parentIdField)}, relationshipName = ${relationshipname}, sourceEntityIdMode = ${_string_literal(x.sourceEntityIdMode)}, sourceEntityIdParameters = ${sourceentityidparameters}, sourceEntityIdResultFields = ${sourceentityidresultfields}, childIdField = ${childidfield}, sortOrderField = ${sortorderfield}, createsEntity = ${x.createsEntity}, failurePolicy = ${_string_literal(x.failurePolicy)})"""
      }.mkString("Vector(", ", ", ")")

  private def _operation_association_binding_expr(
    value: Option[SComponent.OperationAssociationBinding]
  ): String =
    value.map { x =>
      val roles = x.roles.map(_string_literal).mkString("Vector(", ", ", ")")
      val parameters = x.parameters.map(_string_literal).mkString("Vector(", ", ", ")")
      val sourceentityidparameters = x.sourceEntityIdParameters.map(_string_literal).mkString("Vector(", ", ", ")")
      val sourceentityidresultfields = x.sourceEntityIdResultFields.map(_string_literal).mkString("Vector(", ", ", ")")
      val targetidparameters = x.targetIdParameters.map(_string_literal).mkString("Vector(", ", ", ")")
      val sortorderparameters = x.sortOrderParameters.map(_string_literal).mkString("Vector(", ", ", ")")
      s"""Some(org.goldenport.cncf.operation.CmlOperationAssociationBinding(domain = ${_string_literal(x.domain)}, targetKind = ${_string_literal(x.targetKind)}, createsAssociation = ${x.createsAssociation}, detachesAssociation = ${x.detachesAssociation}, roles = ${roles}, parameters = ${parameters}, sourceEntityIdMode = ${_string_literal(x.sourceEntityIdMode)}, sourceEntityIdParameters = ${sourceentityidparameters}, sourceEntityIdResultFields = ${sourceentityidresultfields}, targetIdParameters = ${targetidparameters}, sortOrderParameters = ${sortorderparameters}))"""
    }.getOrElse("None")

  private def _component_definitions_method(
    defs: Vector[SComponent.ComponentDefinition]
  ): GenM[Unit] =
    if (defs.isEmpty) {
      println("override def componentDefinitionRecords: Vector[Record] = Vector.empty")
    } else {
      for {
        _ <- println("override def componentDefinitionRecords: Vector[Record] = Vector(")
        _ <- indent
        _ <- defs.zipWithIndex.foldLeft(unit) { case (z, (d, i)) =>
          z.flatMap { _ =>
            for {
              _ <- _component_definition_record_expr(d)
              _ <- if (i < defs.length - 1) println(",") else unit
            } yield ()
          }
        }
        _ <- outdent
        _ <- println(")")
      } yield ()
    }

  private def _operation_authorization_expr(
    p: Option[SComponent.OperationAuthorization]
  ): String =
    p.map { x =>
      val operationmodes = _operation_modes_expr(x.operationModes)
      val allowanonymous = x.allowAnonymous.map(_.toString).map(v => s"Some($v)").getOrElse("None")
      val anonymousoperationmodes = _operation_modes_expr(x.anonymousOperationModes)
      s"Some(org.goldenport.cncf.security.OperationAuthorizationRule(operationModes = ${operationmodes}, allowAnonymous = ${allowanonymous}.getOrElse(false), anonymousOperationModes = ${anonymousoperationmodes}))"
    }.getOrElse("None")

  private def _operation_modes_expr(
    xs: Vector[String]
  ): String =
    if (xs.isEmpty)
      "Vector.empty"
    else
      xs.map { x =>
        s"org.goldenport.cncf.config.OperationMode.${_operation_mode_term(x)}"
      }.mkString("Vector(", ", ", ")")

  private def _operation_mode_term(
    p: String
  ): String =
    p.trim.toLowerCase(java.util.Locale.ROOT) match {
      case "production" | "prod" => "Production"
      case "demo" => "Demo"
      case "develop" | "development" | "dev" => "Develop"
      case "test" => "Test"
      case other =>
        other.split("[-_\\s]+").toVector.filter(_.nonEmpty).map(_.capitalize).mkString
    }

  private def _subsystem_definitions_method(
    defs: Vector[SComponent.SubsystemDefinition]
  ): GenM[Unit] =
    if (defs.isEmpty) {
      println("override def subsystemDefinitionRecords: Vector[Record] = Vector.empty")
    } else {
      for {
        _ <- println("override def subsystemDefinitionRecords: Vector[Record] = Vector(")
        _ <- indent
        _ <- defs.zipWithIndex.foldLeft(unit) { case (z, (d, i)) =>
          z.flatMap { _ =>
            for {
              _ <- _subsystem_definition_record_expr(d)
              _ <- if (i < defs.length - 1) println(",") else unit
            } yield ()
          }
        }
        _ <- outdent
        _ <- println(")")
      } yield ()
    }

  private def _component_definition_record_expr(
    p: SComponent.ComponentDefinition
  ): GenM[Unit] = {
    val actors = _actor_vector_expr(p.actors)
    val coordinates = _string_vector_expr(p.coordinates.map(_.asString))
    val componentlets = _string_vector_expr(p.componentlets)
    val extensionpoints = _string_vector_expr(p.extensionPoints)
    val domainvisions = _vision_vector_expr(p.domainVisions)
    val domaincapabilities = _capability_vector_expr(p.domainCapabilities)
    val domainqualities = _quality_vector_expr(p.domainQualities)
    val domainconstraints = _constraint_vector_expr(p.domainConstraints)
    val domainusecases = _use_case_vector_expr(p.domainUseCases)
    val usecases = _use_case_vector_expr(p.useCases)
    val services = _component_service_vector_expr(p.services)
    val extensionbindings =
      if (p.extensionBindings.isEmpty)
        "Record.empty"
      else
        "Record.data(" + p.extensionBindings.toVector.sortBy(_._1).map { case (k, v) =>
          s"${_string_literal(k)} -> ${_string_literal(v)}"
        }.mkString(", ") + ")"
    for {
      _ <- println("Record.data(")
      _ <- indent
      _ <- println(s"${_string_literal("name")} -> ${_string_literal(p.name)},")
      _ <- println(s"${_string_literal("actors")} -> ${actors},")
      _ <- println(s"${_string_literal("coordinates")} -> ${coordinates},")
      _ <- println(s"${_string_literal("componentlets")} -> ${componentlets},")
      _ <- println(s"${_string_literal("extension_points")} -> ${extensionpoints},")
      _ <- println(s"${_string_literal("extension_bindings")} -> ${extensionbindings},")
      _ <- println(s"${_string_literal("domain_visions")} -> ${domainvisions},")
      _ <- println(s"${_string_literal("domain_capabilities")} -> ${domaincapabilities},")
      _ <- println(s"${_string_literal("domain_qualities")} -> ${domainqualities},")
      _ <- println(s"${_string_literal("domain_constraints")} -> ${domainconstraints},")
      _ <- println(s"${_string_literal("domain_use_cases")} -> ${domainusecases},")
      _ <- println(s"${_string_literal("use_cases")} -> ${usecases},")
      _ <- println(s"${_string_literal("services")} -> ${services}")
      _ <- outdent
      _ <- println(")")
    } yield ()
  }

  private def _component_service_vector_expr(
    services: Vector[SComponent.ComponentServiceDefinition]
  ): String =
    services.map { service =>
      val standardspi = service.spiStandard.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
      val multiplicity = service.spiMultiplicity.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
      val apiname = service.spiApiName.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
      val componentapi = service.spiComponentApi.map(_string_literal).map(x => s"Some($x)").getOrElse("None")
      s"Record.data(" +
        s"${_string_literal("name")} -> ${_string_literal(service.name)}, " +
        s"${_string_literal("spi_standard")} -> $standardspi, " +
        s"${_string_literal("spi_direction")} -> ${_string_literal(service.spiDirection)}, " +
        s"${_string_literal("spi_socket")} -> ${service.spiSocket}, " +
        s"${_string_literal("spi_multiplicity")} -> $multiplicity, " +
        s"${_string_literal("spi_required")} -> ${service.spiRequired}, " +
        s"${_string_literal("spi_api_name")} -> $apiname, " +
        s"${_string_literal("spi_component_api")} -> $componentapi)"
    }.mkString("Vector(", ", ", ")")

  private def _subsystem_definition_record_expr(
    p: SComponent.SubsystemDefinition
  ): GenM[Unit] = {
    val components = _string_vector_expr(p.components.map(_.asString))
    val domainvisions = _vision_vector_expr(p.domainVisions)
    val domaincontexts = _context_vector_expr(p.domainContexts)
    val domainsystemcontexts = _system_context_vector_expr(p.domainSystemContexts)
    val domaincontextmaps = _context_map_vector_expr(p.domainContextMaps)
    val domaincapabilities = _capability_vector_expr(p.domainCapabilities)
    val domainqualities = _quality_vector_expr(p.domainQualities)
    val domainconstraints = _constraint_vector_expr(p.domainConstraints)
    val domainusecases = _use_case_vector_expr(p.domainUseCases)
    val extensionbindings =
      if (p.extensionBindings.isEmpty)
        "Record.empty"
      else
        "Record.data(" + p.extensionBindings.toVector.sortBy(_._1).map { case (k, v) =>
          s"${_string_literal(k)} -> ${_string_literal(v)}"
        }.mkString(", ") + ")"
    val config =
      if (p.config.isEmpty)
        "Record.empty"
      else
        "Record.data(" + p.config.toVector.sortBy(_._1).map { case (k, v) =>
          s"${_string_literal(k)} -> ${_string_literal(v)}"
        }.mkString(", ") + ")"
    for {
      _ <- println("Record.data(")
      _ <- indent
      _ <- println(s"${_string_literal("name")} -> ${_string_literal(p.name)},")
      _ <- println(s"${_string_literal("components")} -> ${components},")
      _ <- println(s"${_string_literal("extension_bindings")} -> ${extensionbindings},")
      _ <- println(s"${_string_literal("config")} -> ${config},")
      _ <- println(s"${_string_literal("domain_visions")} -> ${domainvisions},")
      _ <- println(s"${_string_literal("domain_contexts")} -> ${domaincontexts},")
      _ <- println(s"${_string_literal("domain_system_contexts")} -> ${domainsystemcontexts},")
      _ <- println(s"${_string_literal("domain_context_maps")} -> ${domaincontextmaps},")
      _ <- println(s"${_string_literal("domain_capabilities")} -> ${domaincapabilities},")
      _ <- println(s"${_string_literal("domain_qualities")} -> ${domainqualities},")
      _ <- println(s"${_string_literal("domain_constraints")} -> ${domainconstraints},")
      _ <- println(s"${_string_literal("domain_use_cases")} -> ${domainusecases}")
      _ <- outdent
      _ <- println(")")
    } yield ()
  }

  private def _operation_field_web_validation_hints_expr(
    p: SComponent.OperationField
  ): Option[String] = {
    val constraints = _effective_operation_field_constraints(p)
    val args = constraints.flatMap { c =>
      _normalize_operation_constraint(c.name) match {
        case "min-length" => Some(s"minLength = Some(${c.literal})")
        case "max-length" => Some(s"maxLength = Some(${c.literal})")
        case "min" => Some(s"min = Some(BigDecimal(${_string_literal(c.literal)}))")
        case "max" => Some(s"max = Some(BigDecimal(${_string_literal(c.literal)}))")
        case "step" => Some(s"step = Some(BigDecimal(${_string_literal(c.literal)}))")
        case "pattern" => Some(s"pattern = Some(${_string_literal(c.value.toString)})")
        case _ => None
      }
    }
    if (args.isEmpty) None
    else Some(s"org.goldenport.schema.WebValidationHints(${args.mkString(", ")})")
  }

  private def _effective_operation_field_constraints(
    p: SComponent.OperationField
  ): Vector[org.simplemodeling.SimpleModeler.transformer.maker.PConstraint] = {
    val declared = p.constraints.map(x => _normalize_operation_constraint(x.name)).toSet
    p.constraints ++ p.typeConstraints.filterNot(x => declared.contains(_normalize_operation_constraint(x.name)))
  }

  private def _normalize_operation_constraint(p: String): String =
    Option(p).getOrElse("").trim.toLowerCase(java.util.Locale.ROOT).replace("_", "-") match {
      case "minlength" => "min-length"
      case "maxlength" => "max-length"
      case "regex" => "pattern"
      case x => x
    }

  private def _operation_fields_expr(
    p: Vector[SComponent.OperationField]
  ): String =
    if (p.isEmpty)
      "Vector.empty"
    else
      p.map { x =>
        val args = Vector(
          Some(s"name = ${_string_literal(x.name)}"),
          Some(s"datatype = ${_string_literal(x.datatype)}"),
          Some(s"multiplicity = ${_string_literal(x.multiplicity)}"),
          x.label.map(v => s"label = Some(${_string_literal(v)})"),
          x.controlType.map(v => s"controlType = Some(${_string_literal(v)})"),
          x.placeholder.map(v => s"placeholder = Some(${_string_literal(v)})"),
          x.help.map(v => s"help = Some(${_string_literal(v)})"),
          x.required.map(v => s"required = Some(${v})"),
          x.confidentiality.map(v => s"confidentiality = Some(${_string_literal(v)})"),
          _operation_field_web_validation_hints_expr(x).map(v => s"validation = $v"),
          x.update.map { update =>
            val sourcemultiplicity = _string_literal(update.sourceMultiplicity)
            s"update = Some(org.goldenport.cncf.operation.CmlOperationUpdateField(sourceMultiplicity = $sourcemultiplicity, nullAllowed = ${update.nullAllowed}))"
          }
        ).flatten
        s"""org.goldenport.cncf.operation.CmlOperationField(${args.mkString(", ")})"""
      }.mkString("Vector(", ", ", ")")

  private def _use_case_vector_expr(
    p: Vector[SComponent.UseCaseDefinition]
  ): String =
    if (p.isEmpty)
      "Vector.empty"
    else
      p.map(_use_case_record_expr).mkString("Vector(", ", ", ")")

  private def _use_case_record_expr(
    p: SComponent.UseCaseDefinition
  ): String = {
    val scenarios =
      if (p.scenarios.isEmpty)
        "Vector.empty"
      else
        p.scenarios.map(_use_case_scenario_record_expr).mkString("Vector(", ", ", ")")
    val actorrefs = _actor_reference_vector_expr(p.actorReferences)
    s"""Record.data(${_string_literal("name")} -> ${_string_literal(p.name)}, ${_string_literal("id")} -> ${_option_to_value_expr(p.id)}, ${_string_literal("summary")} -> ${_option_to_value_expr(p.summary)}, ${_string_literal("description")} -> ${_option_to_value_expr(p.description)}, ${_string_literal("actor")} -> ${_option_to_value_expr(p.actor)}, ${_string_literal("primary_actor")} -> ${_option_to_value_expr(p.primaryActor)}, ${_string_literal("secondary_actor")} -> ${_option_to_value_expr(p.secondaryActor)}, ${_string_literal("supporting_actor")} -> ${_option_to_value_expr(p.supportingActor)}, ${_string_literal("stakeholder")} -> ${_option_to_value_expr(p.stakeholder)}, ${_string_literal("goal")} -> ${_option_to_value_expr(p.goal)}, ${_string_literal("precondition")} -> ${_option_to_value_expr(p.precondition)}, ${_string_literal("postcondition")} -> ${_option_to_value_expr(p.postcondition)}, ${_string_literal("trigger")} -> ${_option_to_value_expr(p.trigger)}, ${_string_literal("priority")} -> ${_option_to_value_expr(p.priority)}, ${_string_literal("status")} -> ${_option_to_value_expr(p.status)}, ${_string_literal("actor_references")} -> ${actorrefs}, ${_string_literal("scenarios")} -> ${scenarios})"""
  }

  private def _actor_vector_expr(p: Vector[SComponent.ActorDefinition]): String =
    p.map { actor =>
      s"Record.data(${_string_literal("name")} -> ${_string_literal(actor.name)}, ${_string_literal("kind")} -> ${_option_to_value_expr(actor.kind)}, ${_string_literal("summary")} -> ${_option_to_value_expr(actor.summary)}, ${_string_literal("description")} -> ${_option_to_value_expr(actor.description)})"
    }.mkString("Vector(", ", ", ")")

  private def _actor_reference_vector_expr(p: Vector[SComponent.ActorReference]): String =
    p.map { ref =>
      s"Record.data(${_string_literal("name")} -> ${_string_literal(ref.name)}, ${_string_literal("role")} -> ${_string_literal(ref.role)}, ${_string_literal("target_kind")} -> ${_string_literal(ref.targetKind)})"
    }.mkString("Vector(", ", ", ")")

  private def _capability_vector_expr(
    ps: Vector[SComponent.CapabilityDefinition]
  ): String =
    if (ps.isEmpty)
      "Vector.empty"
    else
      ps.map(_capability_record_expr).mkString("Vector(", ", ", ")")

  private def _capability_record_expr(
    p: SComponent.CapabilityDefinition
  ): String =
    s"""Record.data(${_string_literal("name")} -> ${_string_literal(p.name)}, ${_string_literal("summary")} -> ${_option_to_value_expr(p.summary)}, ${_string_literal("description")} -> ${_option_to_value_expr(p.description)}, ${_string_literal("actor")} -> ${_option_to_value_expr(p.actor)}, ${_string_literal("primary_actor")} -> ${_option_to_value_expr(p.primaryActor)}, ${_string_literal("secondary_actor")} -> ${_option_to_value_expr(p.secondaryActor)}, ${_string_literal("supporting_actor")} -> ${_option_to_value_expr(p.supportingActor)}, ${_string_literal("stakeholder")} -> ${_option_to_value_expr(p.stakeholder)}, ${_string_literal("goal")} -> ${_option_to_value_expr(p.goal)}, ${_string_literal("precondition")} -> ${_option_to_value_expr(p.precondition)}, ${_string_literal("postcondition")} -> ${_option_to_value_expr(p.postcondition)})"""

  private def _vision_vector_expr(
    ps: Vector[SComponent.VisionDefinition]
  ): String =
    if (ps.isEmpty) "Vector.empty" else ps.map(_vision_record_expr).mkString("Vector(", ", ", ")")

  private def _vision_record_expr(
    p: SComponent.VisionDefinition
  ): String =
    s"""Record.data(${_string_literal("name")} -> ${_string_literal(p.name)}, ${_string_literal("summary")} -> ${_option_to_value_expr(p.summary)}, ${_string_literal("description")} -> ${_option_to_value_expr(p.description)}, ${_string_literal("goal")} -> ${_option_to_value_expr(p.goal)}, ${_string_literal("precondition")} -> ${_option_to_value_expr(p.precondition)}, ${_string_literal("postcondition")} -> ${_option_to_value_expr(p.postcondition)})"""

  private def _context_vector_expr(
    ps: Vector[SComponent.ContextDefinition]
  ): String =
    if (ps.isEmpty) "Vector.empty" else ps.map(_context_record_expr).mkString("Vector(", ", ", ")")

  private def _context_record_expr(
    p: SComponent.ContextDefinition
  ): String =
    s"""Record.data(${_string_literal("name")} -> ${_string_literal(p.name)}, ${_string_literal("summary")} -> ${_option_to_value_expr(p.summary)}, ${_string_literal("description")} -> ${_option_to_value_expr(p.description)})"""

  private def _system_context_vector_expr(
    ps: Vector[SComponent.SystemContextDefinition]
  ): String =
    if (ps.isEmpty) "Vector.empty" else ps.map(_system_context_record_expr).mkString("Vector(", ", ", ")")

  private def _system_context_record_expr(
    p: SComponent.SystemContextDefinition
  ): String =
    s"""Record.data(${_string_literal("name")} -> ${_string_literal(p.name)}, ${_string_literal("summary")} -> ${_option_to_value_expr(p.summary)}, ${_string_literal("description")} -> ${_option_to_value_expr(p.description)})"""

  private def _context_map_vector_expr(
    ps: Vector[SComponent.ContextMapDefinition]
  ): String =
    if (ps.isEmpty) "Vector.empty" else ps.map(_context_map_record_expr).mkString("Vector(", ", ", ")")

  private def _context_map_record_expr(
    p: SComponent.ContextMapDefinition
  ): String =
    s"""Record.data(${_string_literal("name")} -> ${_string_literal(p.name)}, ${_string_literal("summary")} -> ${_option_to_value_expr(p.summary)}, ${_string_literal("description")} -> ${_option_to_value_expr(p.description)})"""

  private def _quality_vector_expr(
    ps: Vector[SComponent.QualityDefinition]
  ): String =
    if (ps.isEmpty) "Vector.empty" else ps.map(_quality_record_expr).mkString("Vector(", ", ", ")")

  private def _quality_record_expr(
    p: SComponent.QualityDefinition
  ): String =
    s"""Record.data(${_string_literal("name")} -> ${_string_literal(p.name)}, ${_string_literal("summary")} -> ${_option_to_value_expr(p.summary)}, ${_string_literal("description")} -> ${_option_to_value_expr(p.description)}, ${_string_literal("goal")} -> ${_option_to_value_expr(p.goal)}, ${_string_literal("precondition")} -> ${_option_to_value_expr(p.precondition)}, ${_string_literal("postcondition")} -> ${_option_to_value_expr(p.postcondition)})"""

  private def _constraint_vector_expr(
    ps: Vector[SComponent.ConstraintDefinition]
  ): String =
    if (ps.isEmpty) "Vector.empty" else ps.map(_constraint_record_expr).mkString("Vector(", ", ", ")")

  private def _constraint_record_expr(
    p: SComponent.ConstraintDefinition
  ): String =
    s"""Record.data(${_string_literal("name")} -> ${_string_literal(p.name)}, ${_string_literal("summary")} -> ${_option_to_value_expr(p.summary)}, ${_string_literal("description")} -> ${_option_to_value_expr(p.description)}, ${_string_literal("goal")} -> ${_option_to_value_expr(p.goal)}, ${_string_literal("precondition")} -> ${_option_to_value_expr(p.precondition)}, ${_string_literal("postcondition")} -> ${_option_to_value_expr(p.postcondition)})"""

  private def _use_case_scenario_record_expr(
    p: SComponent.UseCaseScenario
  ): String = {
    val steps = _string_vector_expr(p.steps)
    val alternates = _string_vector_expr(p.alternates)
    val exceptions = _string_vector_expr(p.exceptions)
    s"""Record.data(${_string_literal("name")} -> ${_string_literal(p.name)}, ${_string_literal("kind")} -> ${_string_literal(p.kind)}, ${_string_literal("summary")} -> ${_option_to_value_expr(p.summary)}, ${_string_literal("description")} -> ${_option_to_value_expr(p.description)}, ${_string_literal("steps")} -> ${steps}, ${_string_literal("alternates")} -> ${alternates}, ${_string_literal("exceptions")} -> ${exceptions})"""
  }

  private def _string_vector_expr(
    p: Vector[String]
  ): String =
    if (p.isEmpty)
      "Vector.empty"
    else
      p.map(_string_literal).mkString("Vector(", ", ", ")")

  private def _string_vector_map_expr(
    p: Map[String, Vector[String]]
  ): String =
    if (p.isEmpty)
      "Map.empty"
    else
      p.toVector.sortBy(_._1).map {
        case (key, values) => s"${_string_literal(key)} -> ${_string_vector_expr(values)}"
      }.mkString("Map(", ", ", ")")

  private def _string_int_map_expr(
    p: Map[String, Int]
  ): String =
    if (p.isEmpty)
      "Map.empty"
    else
      p.toVector.sortBy(_._1).map {
        case (key, value) => s"${_string_literal(key)} -> $value"
      }.mkString("Map(", ", ", ")")

  private def _string_map_record_expr(
    p: Map[String, String]
  ): String =
    if (p.isEmpty)
      "org.goldenport.record.Record.empty"
    else
      p.toVector.sortBy(_._1).map {
        case (key, value) => s"${_string_literal(key)} -> ${_string_literal(value)}"
      }.mkString("org.goldenport.record.Record.data(", ", ", ")")

  private def _event_category_expr(
    p: String
  ): String =
    p match {
      case "ActionEvent" => "org.goldenport.cncf.event.CmlEventCategory.ActionEvent"
      case _ => "org.goldenport.cncf.event.CmlEventCategory.NonActionEvent"
    }

  private def _dispatch_route_expr(
    p: String
  ): String =
    p.toLowerCase match {
      case "multicast" => "org.goldenport.cncf.event.DispatchRoute.Multicast"
      case "broadcast" => "org.goldenport.cncf.event.DispatchRoute.Broadcast"
      case _ => "org.goldenport.cncf.event.DispatchRoute.Unicast"
    }

  private def _activation_expr(
    p: Option[String]
  ): String =
    p.map(_.toLowerCase) match {
      case Some("keepresident") =>
        "Some(org.goldenport.cncf.event.EntityActivationMode.KeepResident)"
      case Some("activateonreceive") =>
        "Some(org.goldenport.cncf.event.EntityActivationMode.ActivateOnReceive)"
      case _ =>
        "None"
    }

  private def _state_machine_rule_expr(
    p: SComponent.StateMachineTransitionRule,
    component: SComponent
  ): GenM[Unit] = {
    val f = p.trigger match {
      case SComponent.TransitionTrigger.Save => "saveRule"
      case SComponent.TransitionTrigger.Update => "updateRule"
      case SComponent.TransitionTrigger.Operation => "operationRule"
    }
    val binding = _cml_transition_binding_expr(
      p.binding,
      component,
      required = p.trigger == SComponent.TransitionTrigger.Operation
    )
    for {
      _ <- println(s"StateMachineRuleBuilder.${f}[Any](")
      _ <- indent
      _ <- println(s"collectionName = ${_string_literal(p.collectionName)},")
      _ <- println(s"eventName = ${_string_literal(p.eventName)},")
      _ <- println(s"machineName = ${_option_string_literal(p.machineName)},")
      _ <- println(s"stateFieldName = ${_option_string_literal(p.stateFieldName)},")
      _ <- println(s"fromState = ${_option_string_literal(p.fromState)},")
      _ <- println(s"fromStateValue = ${_int_option_expr(p.fromStateValue)},")
      _ <- println(s"toState = ${_option_string_literal(p.toState)},")
      _ <- println(s"toStateValue = ${_int_option_expr(p.toStateValue)},")
      _ <- println(s"historyCompositeName = ${_option_string_literal(p.historyCompositeName)},")
      _ <- println(s"historyFieldName = ${_option_string_literal(p.historyFieldName)},")
      _ <- println(s"historyDirectLeaves = ${_string_vector_expr(p.historyDirectLeaves)},")
      _ <- println(s"historyDirectLeafValues = ${_string_int_map_expr(p.historyDirectLeafValues)},")
      _ <- println(s"historyFallbackLeaf = ${_option_string_literal(p.historyFallbackLeaf)},")
      _ <- println(s"expectedHistoryRecordWrites = ${_history_record_write_vector_expr(p.expectedHistoryRecordWrites)},")
      _ <- println(s"priority = ${p.priority},")
      _ <- println(s"declarationOrder = ${p.declarationOrder},")
      _ <- println(s"guard = ${_guard_expr(p.guard)},")
      _ <- println(s"binding = ${binding},")
      _ <- _plan_expr(p.plan)
      _ <- outdent
      _ <- println(")")
    } yield ()
  }

  private def _cml_transition_binding_expr(
    p: Option[MComponent.StateMachineTransitionBinding],
    component: SComponent,
    required: Boolean = false
  ): String =
    p.map { binding =>
      val entityobjectname = component.entityRuntimeDescriptors
        .find(_.entityName == binding.entityName)
        .map(_.entityObjectName)
        .getOrElse(throw new IllegalArgumentException(
          s"StateMachine transition binding references unknown entity '${binding.entityName}'."
        ))
      val componentid = (scala_context.componentNamespace, scala_context.componentLocalId) match {
        case (Some(namespace), Some(localid)) => s"$namespace.$localid"
        case _ => component.componentName
      }
      val operation = binding.operation.map { value =>
        s"Some(org.goldenport.cncf.statemachine.CmlStateMachineOperationIdentity(service = ${_string_literal(value.service)}, operation = ${_string_literal(value.operation)}))"
      }.getOrElse("None")
      val triggercontext = binding.operation.map { _ =>
        s"Some(${_cml_trigger_context_expr(binding.trigger, binding.version)})"
      }.getOrElse("None")
      s"""org.goldenport.cncf.statemachine.CmlTransitionBinding(componentId = org.goldenport.cncf.component.ComponentId(${_string_literal(componentid)}), entityType = ${entityobjectname}.collectionId, machine = ${_cml_machine_identity_expr(binding.machine)}, version = org.goldenport.cncf.statemachine.CmlStateMachineVersion(${binding.version}), transition = ${_cml_transition_identity_expr(binding.transition)}, source = ${_cml_state_identity_expr(binding.source)}, target = ${_cml_transition_target_expr(binding.target)}, trigger = ${_cml_trigger_identity_expr(binding.trigger)}, operation = $operation, triggerContext = $triggercontext)"""
    }.map { binding =>
      if (required) binding else s"Some($binding)"
    }.getOrElse {
      if (required)
        throw new IllegalArgumentException("Operation state-machine transition rule requires an explicit CML transition binding.")
      else
        "None"
    }

  private def _plan_expr(
    p: SComponent.RulePlan
  ): GenM[Unit] = {
    for {
      _ <- println("plan = StateMachineRuleBuilder.plan[Any](")
      _ <- indent
      _ <- _action_vector_expr("exit", p.exit)
      _ <- _transition_action_expr(p.transition)
      _ <- _action_vector_expr("entry", p.entry, islast = true)
      _ <- outdent
      _ <- println(")")
    } yield ()
  }

  private def _action_vector_expr(
    label: String,
    p: Vector[SComponent.RuleAction],
    islast: Boolean = false
  ): GenM[Unit] = {
    val suffix = if (islast) "" else ","
    if (p.isEmpty)
      println(s"${label} = Vector.empty${suffix}")
    else {
      for {
        _ <- println(s"${label} = Vector(")
        _ <- indent
        _ <- p.zipWithIndex.foldLeft(unit) { case (z, (x, i)) =>
          z.flatMap { _ =>
            for {
              _ <- _action_expr(x)
              _ <- if (i < p.length - 1) println(",") else unit
            } yield ()
          }
        }
        _ <- outdent
        _ <- println(s")${suffix}")
      } yield ()
    }
  }

  private def _transition_action_expr(
    p: Option[SComponent.RuleAction]
  ): GenM[Unit] =
    _action_vector_expr("transitionActions", p.toVector)

  private def _action_expr(
    p: SComponent.RuleAction
  ): GenM[Unit] = {
    val script = _string_literal(p.script)
    for {
      _ <- println("StateMachineRuleBuilder.action[Any] { (state, event) =>")
      _ <- indent
      _ <- println("val _ = (state, event)")
      _ <- println(s"val script = ${script}")
      _ <- println("org.goldenport.ConsequenceT.fromConsequence[[X] =>> org.goldenport.cncf.Program[org.goldenport.cncf.unitofwork.UnitOfWorkOp, X], org.goldenport.cncf.workflow.ActionExecution](Consequence.notImplemented(s\"Unbound state machine action: ${script}\"))")
      _ <- outdent
      _ <- println("}")
    } yield ()
  }

  private def _guard_expr(
    p: Option[SComponent.RuleGuard]
  ): String =
    p match {
      case None => "None"
      case Some(SComponent.RuleGuard.Ref(name)) =>
        s"Some(StateMachineRuleBuilder.guardRef[Any](${_string_literal(name)}, stateMachineGuardResolver))"
      case Some(SComponent.RuleGuard.Expression(expr)) =>
        s"""Some(StateMachineRuleBuilder.guardExpression[Any](${_string_literal(expr)})((state, event) => Map("state" -> state, "event" -> event, "ctx" -> Map.empty[String, Any])))"""
    }

  private def _string_literal(p: String): String = {
    val escaped = _escape_string(Option(p).getOrElse(""))
    "\"" + escaped + "\""
  }

  private def _option_string_literal(p: Option[String]): String =
    p.map(x => s"Some(${_string_literal(x)})").getOrElse("None")

  private def _history_composite_vector_expr(
    p: Vector[SComponent.StateMachineHistoryComposite]
  ): String =
    p.map { composite =>
      s"org.goldenport.cncf.statemachine.CmlHistoryCompositeDefinition(name = ${_string_literal(composite.name)}, directLeaves = ${_string_vector_expr(composite.directLeaves)}, fallbackLeaf = ${_option_string_literal(composite.fallbackLeaf)})"
    }.mkString("Vector(", ", ", ")")

  private def _normalized_state_machine_arg(
    p: Option[MComponent.StateMachineNormalization]
  ): String =
    p match {
      case None => ""
      case Some(MComponent.StateMachineNormalization.Accepted(value)) =>
        s",\nnormalized = Some(${_cml_normalized_state_machine_expr(value)})"
      case Some(MComponent.StateMachineNormalization.Rejected(_)) =>
        throw new IllegalArgumentException("Rejected StateMachine normalization cannot be lowered")
    }

  private def _cml_normalized_state_machine_expr(
    p: MComponent.NormalizedStateMachine
  ): String = {
    val machine = _cml_machine_identity_expr(p.identity)
    val initial = p.initialState.getOrElse(
      throw new IllegalArgumentException(s"Accepted StateMachine normalization missing initial state: ${p.identity.qualifiedName}")
    )
    val transitions = p.transitions.sortBy(_.identity.declarationOrder)
    val terminalidentities = transitions.collect {
      case transition if transition.target == MComponent.StateMachineTransitionTarget.Final =>
        transition.identity
    }
    val historyfield = p.historyFieldName
      .map(name => s"Some(org.goldenport.cncf.statemachine.CmlStateMachineHistoryIdentity($machine, ${_string_literal(name)}))")
      .getOrElse("None")
    s"""org.goldenport.cncf.statemachine.CmlNormalizedStateMachine(identity = $machine, version = org.goldenport.cncf.statemachine.CmlStateMachineVersion(${p.version}), initialState = ${_cml_state_identity_expr(initial)}, states = ${_cml_state_definition_vector_expr(p)}, transitions = ${_cml_transition_vector_expr(transitions, p)}, terminalTransitions = ${_cml_transition_identity_vector_expr(terminalidentities)}, topology = ${_cml_topology_expr(p)}, historyField = $historyfield)"""
  }

  private def _cml_machine_identity_expr(
    p: MComponent.StateMachineIdentity
  ): String =
    s"org.goldenport.cncf.statemachine.CmlStateMachineIdentity(${_string_literal(p.qualifiedName)})"

  private def _cml_state_identity_expr(
    p: MComponent.StateMachineStateIdentity
  ): String =
    s"org.goldenport.cncf.statemachine.CmlStateMachineStateIdentity(${_cml_machine_identity_expr(p.machine)}, org.goldenport.cncf.statemachine.CmlStateMachineStatePath(${_string_vector_expr(p.path)}))"

  private def _cml_state_definition_vector_expr(
    p: MComponent.NormalizedStateMachine
  ): String = {
    val composites = p.topology.composites.map(_.identity).toSet
    p.states.map { state =>
      val kind =
        if (composites.contains(state))
          "org.goldenport.cncf.statemachine.CmlStateMachineStateKind.Composite"
        else
          "org.goldenport.cncf.statemachine.CmlStateMachineStateKind.Leaf"
      val parent =
        if (state.path.size <= 1)
          "None"
        else {
          val value = MComponent.StateMachineStateIdentity(state.machine, state.path.dropRight(1))
          s"Some(${_cml_state_identity_expr(value)})"
        }
      s"org.goldenport.cncf.statemachine.CmlStateMachineStateDefinition(identity = ${_cml_state_identity_expr(state)}, kind = $kind, parent = $parent)"
    }.mkString("Vector(", ", ", ")")
  }

  private def _cml_transition_identity_expr(
    p: MComponent.StateMachineTransitionIdentity
  ): String =
    s"org.goldenport.cncf.statemachine.CmlStateMachineTransitionIdentity(${_cml_machine_identity_expr(p.machine)}, ${p.declarationOrder})"

  private def _cml_transition_identity_vector_expr(
    p: Vector[MComponent.StateMachineTransitionIdentity]
  ): String =
    p.map(_cml_transition_identity_expr).mkString("Vector(", ", ", ")")

  private def _cml_transition_vector_expr(
    transitions: Vector[MComponent.NormalizedStateMachineTransition],
    normalized: MComponent.NormalizedStateMachine
  ): String =
    transitions.map(_cml_transition_expr(_, normalized)).mkString("Vector(", ", ", ")")

  private def _cml_transition_expr(
    p: MComponent.NormalizedStateMachineTransition,
    normalized: MComponent.NormalizedStateMachine
  ): String = {
    val source = p.source.getOrElse(
      throw new IllegalArgumentException(s"Accepted StateMachine normalization missing transition source: ${p.identity.declarationOrder}")
    )
    val identity = _cml_transition_identity_expr(p.identity)
    val trigger = _cml_trigger_expr(p.trigger, normalized.version)
    s"""org.goldenport.cncf.statemachine.CmlStateMachineTransition(identity = $identity, source = ${_cml_state_identity_expr(source)}, target = ${_cml_transition_target_expr(p.target)}, trigger = $trigger, priority = ${p.priority.value}, guard = ${_cml_guard_expr(p.guard, p.identity, p.trigger)}, actions = ${_cml_action_vector_expr(p.actions)}, historyWrites = ${_cml_history_write_vector_expr(p.historyWrites, normalized)}, sourceLocation = org.goldenport.cncf.statemachine.CmlStateMachineSourceLocation(${_cml_machine_identity_expr(p.identity.machine)}, ${_string_vector_expr(p.sourceLocation.declarationPath)}))"""
  }

  private def _cml_transition_target_expr(
    p: MComponent.StateMachineTransitionTarget
  ): String =
    p match {
      case MComponent.StateMachineTransitionTarget.State(identity) =>
        s"org.goldenport.cncf.statemachine.CmlStateMachineTransitionTarget.State(${_cml_state_identity_expr(identity)})"
      case MComponent.StateMachineTransitionTarget.ShallowHistory(composite, Some(fallback)) =>
        s"org.goldenport.cncf.statemachine.CmlStateMachineTransitionTarget.ShallowHistory(org.goldenport.cncf.statemachine.CmlStateMachineShallowHistoryTarget(${_cml_state_identity_expr(composite)}, ${_cml_state_identity_expr(fallback)}))"
      case MComponent.StateMachineTransitionTarget.ShallowHistory(_, None) =>
        throw new IllegalArgumentException("Accepted StateMachine normalization shallow-history target missing fallback leaf")
      case MComponent.StateMachineTransitionTarget.Final =>
        "org.goldenport.cncf.statemachine.CmlStateMachineTransitionTarget.Final"
    }

  private def _cml_trigger_expr(
    p: MComponent.StateMachineTriggerIdentity,
    version: Int
  ): String = {
    val identity = _cml_trigger_identity_expr(p)
    s"org.goldenport.cncf.statemachine.CmlStateMachineTrigger(identity = $identity, context = ${_cml_trigger_context_expr(p, version)})"
  }

  private def _cml_trigger_context_expr(
    p: MComponent.StateMachineTriggerIdentity,
    version: Int
  ): String = {
    val identity = _cml_trigger_identity_expr(p)
    val context = s"org.goldenport.cncf.statemachine.CmlStateMachineTriggerContextIdentity($identity)"
    val fields = Vector("eventName", "targetIdentifier", "currentState", "candidateState").map { name =>
      s"org.goldenport.cncf.statemachine.CmlStateMachineTriggerContextField(org.goldenport.cncf.statemachine.CmlStateMachineTriggerContextFieldIdentity($context, ${_string_literal(name)}), org.goldenport.cncf.statemachine.CmlStateMachineScalarType.StringValue)"
    }.mkString("Vector(", ", ", ")")
    s"org.goldenport.cncf.statemachine.CmlStateMachineTriggerContext(identity = $context, version = org.goldenport.cncf.statemachine.CmlStateMachineVersion($version), fields = $fields)"
  }

  private def _cml_trigger_identity_expr(
    p: MComponent.StateMachineTriggerIdentity
  ): String =
    s"org.goldenport.cncf.statemachine.CmlStateMachineTriggerIdentity(${_cml_machine_identity_expr(p.machine)}, ${_string_literal(p.eventName)})"

  private def _cml_guard_expr(
    p: MComponent.StateMachineGuardProgram,
    transition: MComponent.StateMachineTransitionIdentity,
    trigger: MComponent.StateMachineTriggerIdentity
  ): String =
    p match {
      case MComponent.StateMachineGuardProgram.Predicate(program) =>
        val name = s"predicate-${transition.declarationOrder}"
        s"org.goldenport.cncf.statemachine.CmlStateMachineGuardProgram.Predicate(${_cml_guard_identity_expr(transition, name)}, ${_cml_predicate_program_expr(program, trigger)})"
      case MComponent.StateMachineGuardProgram.Named(identity) =>
        s"org.goldenport.cncf.statemachine.CmlStateMachineGuardProgram.Named(${_cml_guard_identity_expr(identity.transition, identity.name)}, ${_string_literal(identity.name)})"
    }

  private def _cml_guard_identity_expr(
    transition: MComponent.StateMachineTransitionIdentity,
    name: String
  ): String =
    s"org.goldenport.cncf.statemachine.CmlStateMachineGuardIdentity(${_cml_transition_identity_expr(transition)}, ${_string_literal(name)})"

  private def _cml_predicate_program_expr(
    p: MComponent.PredicateProgram,
    trigger: MComponent.StateMachineTriggerIdentity
  ): String =
    s"org.goldenport.cncf.statemachine.CmlStateMachinePredicateProgram(org.goldenport.cncf.statemachine.CmlStateMachineVersion(${p.version}), ${_cml_predicate_expr(p.expression, trigger)})"

  private def _cml_predicate_expr(
    p: MComponent.StateMachinePredicate,
    trigger: MComponent.StateMachineTriggerIdentity
  ): String =
    p match {
      case MComponent.StateMachinePredicate.Always =>
        "org.goldenport.cncf.statemachine.CmlStateMachinePredicate.Literal(true)"
      case MComponent.StateMachinePredicate.Literal(MComponent.StateMachinePredicateValue.Bool(value)) =>
        s"org.goldenport.cncf.statemachine.CmlStateMachinePredicate.Literal($value)"
      case MComponent.StateMachinePredicate.Equals(field, value) =>
        s"org.goldenport.cncf.statemachine.CmlStateMachinePredicate.Equal(${_cml_predicate_field_value_expr(field, trigger)}, ${_cml_predicate_value_expr(value)})"
      case MComponent.StateMachinePredicate.NotEquals(field, value) =>
        s"org.goldenport.cncf.statemachine.CmlStateMachinePredicate.NotEqual(${_cml_predicate_field_value_expr(field, trigger)}, ${_cml_predicate_value_expr(value)})"
      case MComponent.StateMachinePredicate.IsPresent(field) =>
        s"org.goldenport.cncf.statemachine.CmlStateMachinePredicate.Present(${_cml_predicate_field_identity_expr(field, trigger)})"
      case MComponent.StateMachinePredicate.All(terms) =>
        s"org.goldenport.cncf.statemachine.CmlStateMachinePredicate.All(${terms.map(_cml_predicate_expr(_, trigger)).mkString("Vector(", ", ", ")")})"
      case MComponent.StateMachinePredicate.Any(terms) =>
        s"org.goldenport.cncf.statemachine.CmlStateMachinePredicate.Any(${terms.map(_cml_predicate_expr(_, trigger)).mkString("Vector(", ", ", ")")})"
      case MComponent.StateMachinePredicate.Not(term) =>
        s"org.goldenport.cncf.statemachine.CmlStateMachinePredicate.Not(${_cml_predicate_expr(term, trigger)})"
    }

  private def _cml_predicate_field_value_expr(
    field: MComponent.StateMachinePredicateField,
    trigger: MComponent.StateMachineTriggerIdentity
  ): String =
    s"org.goldenport.cncf.statemachine.CmlStateMachinePredicateValue.Field(${_cml_predicate_field_identity_expr(field, trigger)})"

  private def _cml_predicate_field_identity_expr(
    field: MComponent.StateMachinePredicateField,
    trigger: MComponent.StateMachineTriggerIdentity
  ): String = {
    val name = field match {
      case MComponent.StateMachinePredicateField.EventName => "eventName"
      case MComponent.StateMachinePredicateField.TargetIdentifier => "targetIdentifier"
      case MComponent.StateMachinePredicateField.CurrentState => "currentState"
      case MComponent.StateMachinePredicateField.CandidateState => "candidateState"
    }
    s"org.goldenport.cncf.statemachine.CmlStateMachineTriggerContextFieldIdentity(org.goldenport.cncf.statemachine.CmlStateMachineTriggerContextIdentity(${_cml_trigger_identity_expr(trigger)}), ${_string_literal(name)})"
  }

  private def _cml_predicate_value_expr(
    p: MComponent.StateMachinePredicateValue
  ): String =
    p match {
      case MComponent.StateMachinePredicateValue.Text(value) =>
        s"org.goldenport.cncf.statemachine.CmlStateMachinePredicateValue.StringLiteral(${_string_literal(value)})"
      case MComponent.StateMachinePredicateValue.Bool(value) =>
        s"org.goldenport.cncf.statemachine.CmlStateMachinePredicateValue.BooleanLiteral($value)"
    }

  private def _cml_action_vector_expr(
    p: MComponent.NormalizedStateMachineActionPlan
  ): String = {
    val actions = Vector(
      p.exit.sortBy(_.identity.declarationOrder).map(action => _cml_action_expr(action, "Exit")),
      p.transition.sortBy(_.identity.declarationOrder).map(action => _cml_action_expr(action, "Transition")),
      p.entry.sortBy(_.identity.declarationOrder).map(action => _cml_action_expr(action, "Entry"))
    ).flatten
    actions.mkString("Vector(", ", ", ")")
  }

  private def _cml_action_expr(
    p: MComponent.NormalizedStateMachineAction,
    phase: String
  ): String =
    s"org.goldenport.cncf.statemachine.CmlStateMachineActionBinding(org.goldenport.cncf.statemachine.CmlStateMachineActionIdentity(${_cml_transition_identity_expr(p.identity.transition)}, org.goldenport.cncf.statemachine.CmlStateMachineActionPhase.$phase, ${p.identity.declarationOrder}), ${_string_literal(p.reference)})"

  private def _cml_history_write_vector_expr(
    p: Vector[MComponent.StateMachineHistoryWrite],
    normalized: MComponent.NormalizedStateMachine
  ): String =
    if (p.isEmpty)
      "Vector.empty"
    else {
      val name = normalized.historyFieldName.getOrElse(
        throw new IllegalArgumentException(s"Accepted StateMachine normalization history writes missing history field: ${normalized.identity.qualifiedName}")
      )
      val history = s"org.goldenport.cncf.statemachine.CmlStateMachineHistoryIdentity(${_cml_machine_identity_expr(normalized.identity)}, ${_string_literal(name)})"
      p.map { write =>
        s"org.goldenport.cncf.statemachine.CmlStateMachineHistoryWrite($history, ${_cml_state_identity_expr(write.composite)}, ${_cml_state_identity_expr(write.leaf)})"
      }.mkString("Vector(", ", ", ")")
    }

  private def _cml_topology_expr(
    p: MComponent.NormalizedStateMachine
  ): String = {
    val targets = p.transitions.flatMap { transition =>
      transition.target match {
        case MComponent.StateMachineTransitionTarget.ShallowHistory(composite, Some(fallback)) =>
          Vector(composite -> s"org.goldenport.cncf.statemachine.CmlStateMachineShallowHistoryTarget(${_cml_state_identity_expr(composite)}, ${_cml_state_identity_expr(fallback)})")
        case MComponent.StateMachineTransitionTarget.ShallowHistory(_, None) =>
          throw new IllegalArgumentException("Accepted StateMachine normalization shallow-history target missing fallback leaf")
        case _ => Vector.empty
      }
    }
    val composites = p.topology.composites.map { composite =>
      val histories = targets.collect {
        case (identity, target) if identity == composite.identity => target
      }.distinct
      if (histories.size > 1)
        throw new IllegalArgumentException(s"Accepted StateMachine normalization has multiple shallow-history targets for ${composite.identity.path.mkString("/")}")
      s"org.goldenport.cncf.statemachine.CmlStateMachineCompositeTopology(${_cml_state_identity_expr(composite.identity)}, ${composite.directLeaves.map(_cml_state_identity_expr).mkString("Vector(", ", ", ")")}, ${histories.mkString("Vector(", ", ", ")")})"
    }
    s"org.goldenport.cncf.statemachine.CmlStateMachineTopology(${composites.mkString("Vector(", ", ", ")")})"
  }

  private def _history_record_write_vector_expr(
    p: Vector[SComponent.StateMachineHistoryRecordWrite]
  ): String =
    p.map { write =>
      s"org.goldenport.cncf.statemachine.HistoryRecordWrite(compositeName = ${_string_literal(write.compositeName)}, leafName = ${_string_literal(write.leafName)})"
    }.mkString("Vector(", ", ", ")")

  private def _option_boolean_expr(p: Option[Boolean]): String =
    p.map(x => s"Some(${x.toString})").getOrElse("None")

  private def _int_option_expr(p: Option[Int]): String =
    p.map(x => s"Some(${x.toString})").getOrElse("None")

  private def _option_to_value_expr(p: Option[String]): String =
    p.map(_string_literal).getOrElse("None")

  private def _string_vector_literal(p: Vector[String]): String =
    if (p.isEmpty)
      "Vector.empty"
    else
      p.map(_string_literal).mkString("Vector(", ", ", ")")

  private def _string_map_literal(p: Map[String, String]): String =
    if (p.isEmpty)
      "Map.empty"
    else
      p.iterator.map { case (k, v) =>
        s"${_string_literal(k)} -> ${_string_literal(v)}"
      }.mkString("Map(", ", ", ")")

  private def _escape_string(p: String): String =
    p.flatMap {
      case '\\' => "\\\\"
      case '"' => "\\\""
      case '\n' => "\\n"
      case '\r' => "\\r"
      case '\t' => "\\t"
      case c => c.toString
    }

  private def _normalize_text(p: Option[String]): Option[String] =
    p.map(_.trim).filter(_.nonEmpty)

  private def _summary_text(p: Option[String]): Option[String] =
    _normalize_text(p).
      flatMap(x => _first_sentence(x).orElse(_first_non_empty_line(x))).
      filter(_.nonEmpty)

  private def _description_builder_suffix(p: Option[String]): String = {
    val summary = _summary_text(p).map(x => s".summary(${_string_literal(x)})").getOrElse("")
    val description = _normalize_text(p).map(x => s".description(${_string_literal(x)})").getOrElse("")
    summary + description
  }

  private def _doc_method_name(name: String): String =
    s"doc${name.capitalize}"

  private def _first_non_empty_line(p: String): Option[String] =
    p.linesIterator.map(_.trim).find(_.nonEmpty)

  private def _first_sentence(p: String): Option[String] = {
    val s = p.trim
    val idx = s.indexWhere(_ == '.')
    if (idx >= 0)
      Some(s.substring(0, idx + 1).trim).filter(_.nonEmpty)
    else
      None
  }

  private def _comment_lines(p: Option[String]): Vector[String] =
    _normalize_text(p).toVector.flatMap(_.split("\r?\n").toVector.map(_.trim).filter(_.nonEmpty))

  private def _comment(p: Option[String]): GenM[Unit] =
    SemanticScaladoc.lines(p).traverse_(line => println(line))

  private def _component_api_class_part(
    component: SComponent
  ): GenM[Unit] = {
    val providers = _component_api_providers(component)
    val consumers = _component_api_consumers(component)
    if (providers.isEmpty && consumers.isEmpty)
      unit
    else
      for {
        _ <- separator
        _ <- if (providers.nonEmpty) {
          val values = providers.map(p => s"${_component_api_full_name(component, p)}.Provider").mkString("Vector(", ", ", ")")
          println(s"override def componentApiProviders: Vector[org.goldenport.cncf.spi.SpiProvider[?]] = super.componentApiProviders ++ $values")
        } else unit
        _ <- consumers.traverse_(_component_api_consumer_class_part)
      } yield ()
  }

  private def _component_api_consumer_class_part(
    definition: SComponent.ComponentServiceDefinition
  ): GenM[Unit] = {
    val api = definition.spiComponentApi.get
    val basename = _scala_member_name(definition.name)
    val fieldname = s"_${basename}_component_api_socket"
    val socketname = _string_literal(definition.name)
    definition.spiMultiplicity.getOrElse("1") match {
      case "*" =>
        for {
          _ <- separator
          _ <- println(s"private val $fieldname = new $api.SocketSet($socketname, ${definition.spiRequired})")
          _ <- println(s"withPort(Component.Port.input($fieldname).orElse(port))")
          _ <- println(s"protected final def $basename(")
          _ <- indent
          _ <- println("selector: org.goldenport.cncf.spi.ComponentSelector = org.goldenport.cncf.spi.ComponentSelector()")
          _ <- outdent
          _ <- println(s")(using org.goldenport.cncf.context.ExecutionContext): Consequence[$api] = $fieldname.resolve(selector)")
        } yield ()
      case "?" =>
        for {
          _ <- separator
          _ <- println(s"private val $fieldname = new $api.Socket($socketname, false)")
          _ <- println(s"withPort(Component.Port.input($fieldname).orElse(port))")
          _ <- println(s"protected final def $basename: Option[$api] = $fieldname.serviceOption")
        } yield ()
      case _ =>
        for {
          _ <- separator
          _ <- println(s"private val $fieldname = new $api.Socket($socketname, true)")
          _ <- println(s"withPort(Component.Port.input($fieldname).orElse(port))")
          _ <- println(s"protected final def $basename: $api = $fieldname.service")
        } yield ()
    }
  }

  private def _component_api_providers(
    component: SComponent
  ): Vector[SComponent.ComponentServiceDefinition] =
    component.componentDefinitions.flatMap(_.services).filter { definition =>
      definition.spiDirection.equalsIgnoreCase("provides") && definition.spiSocket
    }

  private def _component_api_consumers(
    component: SComponent
  ): Vector[SComponent.ComponentServiceDefinition] =
    component.componentDefinitions.flatMap(_.services).filter { definition =>
      definition.spiDirection.equalsIgnoreCase("requires") && definition.spiComponentApi.nonEmpty
    }

  private def _component_api_name(
    definition: SComponent.ComponentServiceDefinition
  ): String = {
    val stem = definition.spiApiName.map(_.trim).filter(_.nonEmpty).getOrElse(_title_name(definition.name))
    if (stem.endsWith("Api")) stem else s"${stem}Api"
  }

  private def _component_api_full_name(
    component: SComponent,
    definition: SComponent.ComponentServiceDefinition
  ): String =
    s"${component.packageName.name}.api.${_component_api_name(definition)}"

  private def _scala_member_name(name: String): String =
    Option(name).getOrElse("")
      .replaceAll("([a-z0-9])([A-Z])", "$1_$2")
      .replaceAll("[^A-Za-z0-9]+", "_")
      .stripPrefix("_")
      .stripSuffix("_")
      .toLowerCase(java.util.Locale.ROOT) match {
        case "" => "component_api"
        case value => value
      }

  private def _title_name(name: String): String =
    Option(name).getOrElse("").split("[^A-Za-z0-9]+").toVector.filter(_.nonEmpty).map { token =>
      token.head.toUpper + token.tail
    }.mkString

  protected final def component_object_part(
  ): GenM[Unit] =
    _component_processor.fold(unit)(_.serviceObjectPart())

  protected final def component_package_parts: Vector[(String, GenM[Unit])] =
    _component_processor.toVector.flatMap { processor =>
      processor.servicePackageParts() ++ _operation_definition_shards(processor)
    }

  private def _available_generated_name(base: String, occupied: String => Boolean): String =
    (Iterator(base) ++ Iterator.from(2).map(i => s"${base}_$i")).find(name => !occupied(name)).get

  class ComponentProcessor(
    val component: SComponent
  ) extends SComponent.Processor {
    import ComponentProcessor._
    import ComponentEntityOperationsPart.Shard

    private lazy val _package_shards = {
      val pkg = component.packageName.name
      val generated = scala.collection.mutable.Set(component.className.name)
      def reserve(base: String): String = {
        val name = _available_generated_name(base, candidate => {
          val qualified = if (pkg.isEmpty) candidate else s"$pkg.$candidate"
          generated.contains(candidate) ||
            scala_context.declaredTypeRegistry.containsQualifiedObject(qualified)
        })
        generated += name
        name
      }

      val operationShards = if (ComponentEntityOperationsPart.needsOperationShards(component))
        services.filter(_.methods.nonEmpty).map { service =>
          service.serviceName -> ComponentEntityOperationsPart.operationShards(
            component, service, service_object_name(service), _operation_model_definition)
            .map(shard => shard.copy(name = reserve(shard.name)))
        }.toMap
      else
        Map.empty[String, Vector[Shard]]
      val metadataShards = ComponentEntityOperationsPart.metadataShards(component).map { case (name, definitions) =>
        reserve(name) -> definitions
      }
      (operationShards, metadataShards)
    }

    private def _shards = _package_shards._1

    def metadataShards: Vector[(String, Vector[SComponent.OperationDefinition])] = _package_shards._2

    def serviceObjectPart(): GenM[Unit] = {
      for {
        ds <- _services()
        _ <- _factory(ds)
      } yield ()
    }

    def servicePackageParts(): Vector[(String, GenM[Unit])] =
      services.toVector.flatMap { service =>
        _shards.getOrElse(service.serviceName, Vector.empty).map { shard =>
          shard.name -> _operation_shard(service, shard)
        }
      }

    private def _factory(actioncalldescs: ActionCallDescriptorCollection): GenM[Unit] = {
      val servicedefs = services.filter(_.methods.nonEmpty).map(service_object_name)
      val componentid = (scala_context.componentNamespace, scala_context.componentLocalId) match {
        case (Some(namespace), Some(localid)) => s"$namespace.$localid"
        case _ => component_name
      }
      val componentexpr = scala_context.componentDisplayName match {
        case Some(displayname) =>
          s"new ${component_class_name}() { override def displayName: String = ${_string_literal(displayname)} }"
        case None =>
          s"${component_class_name}()"
      }
      for {
        _ <- _comment(component.description)
        _ <- println(s"val name = ${_string_literal(componentid)}")
        _ <- println(s"val componentId = ComponentId(name)")
        _ <- separator
        _ <- println(s"class Factory extends Component.SinglePrimaryBundleFactory {")
        _ <- indent
        _ <- println("protected def create_Component(params: ComponentCreate): Component =")
        _ <- indent
        _ <- println(componentexpr)
        _ <- outdent
        _ <- separator
        _ <- println(s"override protected def create_Core(")
        _ <- indent
        _ <- println(s"params: ComponentCreate,")
        _ <- println(s"comp: Component")
        _ <- outdent
        _ <- println(s"): Component.Core = spec_create(")
        _ <- indent
        _ <- println(s"name,")
        _ <- println(s"componentId,")
        _ <- blockExpression("Vector")(servicedefs)
        _ <- outdent
        _ <- println(s")")
        _ <- separator
        _ <- _aggregate_factory_methods
        _ <- separator
        _ <- actioncalldescs.setup
        _ <- services.filter(service => _shards.contains(service.serviceName)).traverse_ { service =>
          println(s"val ${service_name(service)} = ${service_object_name(service)}Factory()")
        }
        _ <- outdent
        _ <- println(s"}")
        _ <- actioncalldescs.define
        _ <- services.traverse_ { service =>
          _shards.get(service.serviceName).fold(unit)(_sharded_service_factory(service, _))
        }
      } yield ()
    }

    private def _aggregate_factory_methods: GenM[Unit] = {
      val defs = component.aggregateDefinitions.groupBy(_.entityName).values.toVector.map(_.head).sortBy(_.entityName)
      if (defs.isEmpty)
        unit
      else
        for {
          _ <- intercalateTraverse_(defs, separator)(d => _aggregate_factory_method(d))
        } yield ()
    }

    private def _aggregate_factory_method(
      d: SComponent.AggregateDefinition
    ): GenM[Unit] =
      println(s"def ${_aggregate_factory_method_name(d)}(record: Record): Consequence[Any] = ${_aggregate_class_name(d)}.createC(record)")

    private def _aggregate_factory_method_name(
      d: SComponent.AggregateDefinition
    ): String =
      s"create${_aggregate_entity_class_name(d.entityName)}Aggregate"

    private def _aggregate_class_name(
      d: SComponent.AggregateDefinition
    ): String =
      s"_root_.${component.packageName.name}.entity.aggregate.${_aggregate_entity_class_name(d.entityName)}"

    private def _aggregate_entity_class_name(
      name: String
    ): String =
      name.split("[^A-Za-z0-9]+").toVector.filter(_.nonEmpty).map(make_title).mkString

    private def _action_call_factory(actioncalldescs: ActionCallDescriptorCollection): GenM[Unit] = {
      actioncalldescs.methodsInServices
    }

    // private def _action_call_create(): GenM[Unit] = {
    //   val actionclassname = ???
    //   val actioncallname: String = ???
    //   val actioncallclassname = ???
    //   for {
    //     _ <- block(s"def create${actioncallname}(") {
    //       for {
    //         _ <- println(s"core: ActionCall.Core,")
    //         _ <- println(s"action: ${actionclassname}")
    //       } yield ()
    //     }
    //     _ <- block(s"): $actioncallname =") {
    //       println(s"$actioncallclassname(core, action)")
    //     }
    //   } yield()
    // }

    private def _services(): GenM[ActionCallDescriptorCollection] =
      services.filter(_.methods.nonEmpty).traverse(_service(_)).map(ActionCallDescriptorCollection.combineAll)

    private def _service(service: SService): GenM[ActionCallDescriptorCollection] = {
      val servicename = service_name(service)
      val serviceobjectname = service_object_name(service)
      val shards = _shards.getOrElse(servicename, Vector.empty)
      val recordtype = if (shards.isEmpty) "Record" else "_root_.org.goldenport.record.Record"
      val vectortype = if (shards.isEmpty) "Vector" else "_root_.scala.collection.immutable.Vector"
      val componentowner = if (component.packageName.name.isEmpty) component_class_name
        else s"_root_.${component.packageName.name}.$component_class_name"
      for {
        _ <- _comment(service.description)
        ds <- blockR(s"object ${serviceobjectname} extends ServiceDefinition {") {
          for {
            _ <-
              if (service.useCases.isEmpty)
                println(s"def useCaseRecords: $vectortype[$recordtype] = $vectortype.empty")
              else
                block(s"def useCaseRecords: $vectortype[$recordtype] =") {
                  if (shards.isEmpty)
                    println(_use_case_vector_expr(service.useCases))
                  else
                    println(s"$componentowner.${_sharded_service_use_cases_name(service)}.records")
                }
            _ <- _service_specification(service, shards)
            ds <- if (shards.nonEmpty) _service_operation_aliases(shards).map(_ => Vector.empty[ActionCallDescriptor])
              else service.methods.map(_.copy(serviceName = Some(servicename))).traverse(_operation(servicename))
          } yield ds
        }
        _ <- if (shards.nonEmpty && service.useCases.nonEmpty)
          block(s"private object ${_sharded_service_use_cases_name(service)}") {
            println(s"def records: Vector[Record] = ${_use_case_vector_expr(service.useCases)}")
          }
        else unit
      } yield if (shards.nonEmpty) ActionCallDescriptorCollection.empty
        else ActionCallDescriptorCollection(servicename, serviceobjectname, ds)
    }

    private def _sharded_service_use_cases_name(service: SService): String =
      _available_generated_name(s"${service_object_name(service)}UseCases",
        services.map(service_object_name).toSet.contains)

    private def _shard_reference(shard: Shard): String =
      if (component.packageName.name.isEmpty) shard.name
      else s"_root_.${component.packageName.name}.${shard.name}"

    private def _service_operation_aliases(shards: Vector[Shard]): GenM[Unit] = {
      val members = shards.map { shard =>
        shard.operations.flatMap { case (method, _) =>
          Vector(operation_object_name(method) -> false, _action_value_class_name(method) -> true,
            action_call_class_name(method) -> true)
        }
      }
      // Names shared by different operations remain available through their shards.
      val unique = members.flatten.groupBy(_._1).collect { case (name, Vector(_)) => name }.toSet
      shards.zip(members).traverse_ { case (shard, names) =>
        val owner = _shard_reference(shard)
        names.filter(x => unique(x._1)).traverse_[GenM] { case (name, istype) =>
          for {
            _ <- if (istype) println(s"type $name = $owner.$name") else unit
            _ <- println(s"inline def $name: $owner.$name.type = $owner.$name")
          } yield ()
        }
      }
    }

    private def _service_specification(service: SService, shards: Vector[Shard]): GenM[Unit] = {
      val name = _string_literal(service_name(service))
      val builderowner = if (shards.isEmpty) "ServiceDefinition" else "_root_.org.goldenport.protocol.spec.ServiceDefinition"
      val builder = s"$builderowner.Specification.Builder($name)${_description_builder_suffix(service.description)}"
      block("val specification = {") {
        for {
          _ <- if (shards.isEmpty) {
            for {
              _ <- block("val operations = Vector[OperationDefinition](") {
                _comma_separated_lines(service.methods.map(operation_object_name))
              }
              _ <- println(")")
            } yield ()
          } else {
            for {
              _ <- block("val operations = _root_.scala.collection.immutable.Vector(") {
                _comma_separated_lines(shards.map(shard => s"${_shard_reference(shard)}.operations"))
              }
              _ <- println(").flatten.sortBy(_._1).map(_._2)")
            } yield ()
          }
          _ <- println(s"operations.foldLeft($builder) { (builder, operation) =>")
          _ <- indent
          _ <- println("builder.operation(operation)")
          _ <- outdent
          _ <- println("}.build()")
        } yield ()
      }
    }

    private def _operation_shard(service: SService, shard: Shard): GenM[Unit] =
      block(s"object ${shard.name}") {
        for {
          _ <- println(s"import ${component_class_name}.*")
          _ <- separator
          _ <- block("def operations: Vector[(Int, OperationDefinition)] = Vector(") {
            _comma_separated_lines(shard.operations.map { case (method, index) =>
              s"($index, ${operation_object_name(method)})"
            })
          }
          _ <- println(")")
          descriptors <- shard.operations.traverse { case (method, _) =>
            _operation(service_name(service))(method)
          }
          _ <- separator
          _ <- block(s"class ${_operation_shard_factory_name(shard)}()") {
            descriptors.traverse_(_.method)
          }
        } yield ()
      }

    private def _operation_shard_factory_name(shard: Shard): String = {
      val occupied = shard.operations.flatMap { case (method, _) =>
        Vector(operation_object_name(method), _action_value_class_name(method), action_call_class_name(method))
      }.toSet
      _available_generated_name("Factory", occupied.contains)
    }

    private def _sharded_service_factory(service: SService, shards: Vector[Shard]): GenM[Unit] =
      block(s"class ${service_object_name(service)}Factory()") {
        shards.traverse_[GenM] { shard =>
          val owner = _shard_reference(shard)
          val factory = s"$owner.${_operation_shard_factory_name(shard)}"
          for {
            _ <- println(s"val ${shard.factoryMember}: $factory = $factory()")
            _ <- shard.operations.traverse_ { case (method, _) =>
              val action = _action_value_class_name(method)
              val call = action_call_class_name(method)
              val delegate = shard.factoryMember
              println(s"def create$call(core: ActionCall.Core, action: $owner.$action): $owner.$call = $delegate.create$call(core, action)")
            }
          } yield ()
        }
      }

    private def _operation(factory: String)(op: SMethod): GenM[ActionCallDescriptor] = {
      val operationobject = operation_object_name(op)
      val operationname = operation_name(op)
      val actionclassname = _action_value_class_name(op)
      val outputtype = _operation_output_type(op)
      for {
        _ <- _comment(op.description)
        _ <- separator
        _ <- block(s"object ${operationobject} extends OperationDefinition") {
          for {
            _ <- block(s"""val specification = OperationDefinition.Specification.Builder("$operationname").""") {
              for {
                _ <- println("copy(")
                _ <- indent
                _ <- println(s"content = org.goldenport.value.BaseContent.Builder(${_string_literal(operationname)})${_description_builder_suffix(op.description)},")
                _ <- println(s"request = ${_request_definition_expr(op)},")
                _ <- println(s"""response = ResponseDefinition(result = List(org.goldenport.schema.DataType.Named("${outputtype}")))""")
                _ <- outdent
                _ <- println(").build()")
              } yield ()
            }
            _ <- separator
            _ <- block("def validateRequest(") {
              println("req: Request")
            }
            _ <- block("): Consequence[Unit] =") {
              for {
                _ <- println("given Request = req")
                _ <- println("Consequence.zipN(specification.request.parameters.map(resolveParameter)).map(_ => ())")
              } yield ()
            }
            _ <- separator
            _ <- block("override def createOperationRequest(") {
              println("req: Request")
            }
            _ <- block(s"): Consequence[${actionclassname}] =") {
              println(s"${actionclassname}.create(req)")
            }
          } yield ()
        }
        _ <- _action(factory, op)
        ds <- _action_call(op)
      } yield ds
    }

    private def _request_definition_expr(op: SMethod): String = {
      val fields = _operation_model_definition(op).map(_.parameters).getOrElse(Vector.empty)
      val carrier = _query_schema_carrier(op)
      carrier.foreach { value =>
        val parameters = value.parameterSequence.parameters
        val names = parameters.map(x => _operation_contract_name(x.name.name))
        val declared = fields.map(x => _operation_contract_name(x.name))
        if (names.distinct.size != names.size || declared.distinct.size != declared.size || names.toSet != declared.toSet)
          org.goldenport.RAISE.syntaxErrorFault("Query schema carrier does not match declared request fields")
        fields.foreach { field =>
          val typed = parameters.find(x => _operation_contract_name(x.name.name) == _operation_contract_name(field.name)).get
          val declaredRecord = org.simplemodeling.model.MBuiltinStructuredDataType.get(field.datatype)
            .contains(org.simplemodeling.model.MBuiltinStructuredDataType.SemiStructuredData)
          if ((_is_query_record_type(typed.typeName) && !declaredRecord) ||
              (declaredRecord && !_is_query_record_type(typed.typeName) &&
                !_is_operation_custom_structured_name(typed.typeName, field.datatype)))
            org.goldenport.RAISE.syntaxErrorFault("Query schema carrier Record type conflicts with declared field: " + field.name)
        }
      }
      if (fields.nonEmpty) {
        val fieldnames = fields.map(x => _operation_contract_name(x.name)).toSet
        val additions = _request_parameters(op).filterNot(x => fieldnames.contains(_operation_contract_name(x.name.name)))
        val typedinputs = carrier.map(_.parameterSequence.parameters).getOrElse(_operation_schema_parameters(op))
        val definitions =
          fields.map(x => _operation_field_parameter_definition_expr(x, typedinputs, carrier.isDefined)) ++ additions.map(_parameter_definition_expr)
        s"RequestDefinition(parameters = List(${definitions.mkString(", ")}))"
      }
      else {
        val params = _request_parameters(op)
        if (params.isEmpty) {
          "RequestDefinition.empty"
        }
        else {
          s"RequestDefinition(parameters = List(${params.map(_parameter_definition_expr).mkString(", ")}))"
        }
      }
    }

    private def _operation_contract_name(p: String): String =
      Option(p).getOrElse("").filter(_.isLetterOrDigit).toLowerCase(java.util.Locale.ROOT)

    private def _query_schema_carrier(op: SMethod): Option[SClassBase] = {
      val wrapper = op.parameters.parameters.headOption.flatMap(_.value)
      val parameters = wrapper.map(_.parameterSequence.parameters).getOrElse(Vector.empty)
      if (op.descriptor.kind != SMethod.Kind.Query || !parameters.exists(_.name.name == ComponentPart.querySchemaCarrierName)) None
      else parameters match {
        case Vector(record, carrier) if op.descriptor.kind == SMethod.Kind.Query &&
            record.typeName.fullName == "org.goldenport.record.Record" && record.value.isEmpty &&
            carrier.name.name == ComponentPart.querySchemaCarrierName && carrier.value.isDefined => carrier.value
        case _ => org.goldenport.RAISE.syntaxErrorFault("Invalid query schema carrier")
      }
    }

    private def _operation_schema_parameters(op: SMethod): Vector[Parameter] = {
      def _flatten_(p: Parameter): Vector[Parameter] = {
        p.value match {
          case Some(v) => {
            Vector(p) ++ v.parameterSequence.parameters.flatMap(_flatten_)
          }
          case None => {
            Vector(p)
          }
        }
      }
      op.parameters.parameters.flatMap(_flatten_)
    }

    private def _is_operation_structured_type(p: TypeName): Boolean = {
      p match {
        case TypeName.Container(_, child) => {
          _is_operation_structured_type(child)
        }
        case _: TypeName.Structured => {
          true
        }
        case TypeName.Plain(pkg, "Record", _) if pkg.name == "org.goldenport.record" => {
          true
        }
        case _ => {
          false
        }
      }
    }

    private def _is_operation_custom_structured_name(typename: TypeName, spelling: String): Boolean = {
      typename match {
        case TypeName.Container(_, child) => _is_operation_custom_structured_name(child, spelling)
        case TypeName.Plain(pkg, name, _) =>
          pkg.name.nonEmpty && Set("Json", "Record").contains(name) &&
            !(pkg.name == "org.goldenport.record" && name == "Record") &&
            Option(spelling).exists(_.trim.equalsIgnoreCase(name))
        case _ => false
      }
    }

    private def _request_parameters(op: SMethod): Vector[Parameter] = {
      val hasQueryCarrier = _query_schema_carrier(op).isDefined
      def flatten(p: Parameter): Vector[Parameter] =
        if (hasQueryCarrier && p.name.name == ComponentPart.querySchemaCarrierName) Vector.empty else p.value match {
          case Some(v) =>
            v.parameterSequence.parameters.
              filterNot(x => x.name.name == "_failures" || _is_simple_object_attribute_parameter(x)).
              flatMap(flatten)
          case None if p.typeName.fullName == "org.goldenport.record.Record" => Vector.empty
          case None => Vector(p)
        }
      op.parameters.parameters.flatMap(flatten)
    }

    private def _is_simple_object_attribute_parameter(p: Parameter): Boolean =
      Set(
        "nameAttributes",
        "name_Attributes",
        "descriptiveAttributes",
        "descriptive_Attributes",
        "contentAttributes",
        "content_Attributes",
        "lifecycleAttributes",
        "lifecycle_Attributes",
        "publicationAttributes",
        "publication_Attributes",
        "securityAttributes",
        "security_Attributes",
        "resourceAttributes",
        "resource_Attributes",
        "auditAttributes",
        "audit_Attributes",
        "mediaAttributes",
        "media_Attributes",
        "contextualAttribute",
        "contextual_Attribute"
      ).contains(p.name.name)

    private def _parameter_definition_expr(p: Parameter): String = {
      val name = _string_literal(p.name.name)
      val datatype = schema_datatype_expr(p.typeName)
      val multiplicity = schema_parameter_multiplicity_expr(p)
      val web = schema_web_column_expr(p)
      val confidentiality = _parameter_confidentiality_expr(p)
      s"ParameterDefinition(content = org.goldenport.value.BaseContent.simple($name), kind = ParameterDefinition.Kind.Property, domain = org.goldenport.schema.ValueDomain(datatype = $datatype, multiplicity = $multiplicity), web = $web, confidentiality = $confidentiality)"
    }

    private def _parameter_confidentiality_expr(p: Parameter): String =
      p.confidentiality
        .orElse(p.web.confidentiality)
        .map(v => s"org.goldenport.schema.DataConfidentiality.getOrPublic(Some(${_string_literal(v)}))")
        .getOrElse("org.goldenport.schema.DataConfidentiality.Public")

    private def _operation_field_parameter_definition_expr(
      p: SComponent.OperationField,
      typedinputs: Vector[Parameter],
      querycarrier: Boolean
    ): String = {
      val name = _string_literal(p.name)
      val multiplicity = _schema_multiplicity_expr(p.multiplicity)
      val datatype = typedinputs
        .find(x => _operation_contract_name(x.name.name) == _operation_contract_name(p.name))
        .filter(x => _is_operation_structured_type(x.typeName) || _is_operation_custom_structured_name(x.typeName, p.datatype))
        .map(x => if (querycarrier && _is_query_record_type(x.typeName))
          """org.goldenport.schema.DataType.Named("record")""" else schema_datatype_expr(x.typeName))
        .getOrElse(_schema_datatype_expr(p.datatype))
      val web = _operation_field_web_column_expr(p)
      s"ParameterDefinition(content = org.goldenport.value.BaseContent.simple($name), kind = ParameterDefinition.Kind.Property, domain = org.goldenport.schema.ValueDomain(datatype = $datatype, multiplicity = $multiplicity), web = $web, confidentiality = ${_operation_field_confidentiality_expr(p)})"
    }

    private def _is_query_record_type(t: TypeName): Boolean = t match {
      case TypeName.Container(_, child) => _is_query_record_type(child)
      case TypeName.Structured(org.simplemodeling.model.MBuiltinStructuredDataType.SemiStructuredData) => true
      case TypeName.Plain(pkg, "Record", _) if pkg.name == "org.goldenport.record" => true
      case _ => false
    }

    private def _operation_field_web_column_expr(
      p: SComponent.OperationField
    ): String = {
      val validation = _operation_field_web_validation_hints_expr(p)
      val args = Vector(
        p.controlType.orElse(_operation_field_default_control_type(p)).map(x => s"controlType = Some(${_string_literal(x)})"),
        Some(s"required = Some(${p.required.getOrElse(_operation_field_default_required(p))})"),
        p.placeholder.map(x => s"placeholder = Some(${_string_literal(x)})"),
        p.help.map(x => s"help = Some(${_string_literal(x)})"),
        validation.map(x => s"validation = $x"),
        Some(s"confidentiality = ${_operation_field_confidentiality_expr(p)}")
      ).flatten
      s"org.goldenport.schema.WebColumn(${args.mkString(", ")})"
    }

    private def _operation_field_default_control_type(
      p: SComponent.OperationField
    ): Option[String] =
      _normalize_operation_datatype(p.datatype) match {
        case "text" | "i18ntext" => Some("textarea")
        case _ => None
      }

    private def _operation_field_default_required(
      p: SComponent.OperationField
    ): Boolean =
      _schema_multiplicity_expr(p.multiplicity) match {
        case "org.goldenport.schema.Multiplicity.ZeroOne" | "org.goldenport.schema.Multiplicity.ZeroMore" => false
        case _ => true
      }

    private def _normalize_operation_datatype(p: String): String =
      Option(p).getOrElse("").trim.toLowerCase(java.util.Locale.ROOT).replace("_", "").replace("-", "")

    private def _operation_field_confidentiality_expr(p: SComponent.OperationField): String =
      p.confidentiality
        .map(v => s"org.goldenport.schema.DataConfidentiality.getOrPublic(Some(${_string_literal(v)}))")
        .getOrElse("org.goldenport.schema.DataConfidentiality.Public")

    private def _schema_multiplicity_expr(p: String): String =
      Option(p).map(_.trim).getOrElse("1") match {
        case "1" | "one" => "org.goldenport.schema.Multiplicity.One"
        case "?" | "0..1" | "zero-or-one" => "org.goldenport.schema.Multiplicity.ZeroOne"
        case "*" | "0..*" | "zero-or-more" => "org.goldenport.schema.Multiplicity.ZeroMore"
        case "+" | "1..*" | "one-or-more" => "org.goldenport.schema.Multiplicity.OneMore"
        case _ => "org.goldenport.schema.Multiplicity.ZeroOne"
      }

    private def _schema_datatype_expr(p: String): String =
      Option(p).map(_.trim.toLowerCase(java.util.Locale.ROOT)).getOrElse("string") match {
        case "string" => "org.goldenport.schema.XString"
        case "text" => """org.goldenport.schema.DataType.Named("text")"""
        case "name" => """org.goldenport.schema.DataType.Named("name")"""
        case "boolean" | "bool" => "org.goldenport.schema.XBoolean"
        case "int" => "org.goldenport.schema.XInt"
        case "integer" => "org.goldenport.schema.XInteger"
        case "long" => "org.goldenport.schema.XLong"
        case "float" => "org.goldenport.schema.XFloat"
        case "double" => "org.goldenport.schema.XDouble"
        case "decimal" => "org.goldenport.schema.XDecimal"
        case "blob" => "org.goldenport.schema.XBlob"
        case "filebundle" => "org.goldenport.schema.XFileBundle"
        case "mimetype" | "mime_type" => "org.goldenport.schema.XMimeType"
        case "charset" => "org.goldenport.schema.XCharset"
        case "contentbody" | "content_body" => "org.goldenport.schema.XContentBody"
        case "contentmarkup" | "content_markup" => "org.goldenport.schema.XContentMarkup"
        case "datetime" | "dateTime" => "org.goldenport.schema.XDateTime"
        case "localdatetime" | "localDateTime" => "org.goldenport.schema.XLocalDateTime"
        case "entityid" => """org.goldenport.schema.DataType.Named("entityid")"""
        case declared if org.simplemodeling.model.MBuiltinStructuredDataType.get(declared).isDefined =>
          org.goldenport.RAISE.syntaxErrorFault(s"Operation structured datatype requires semantic input: $declared")
        case other => s"""org.goldenport.schema.DataType.Named(${_string_literal(other)})"""
      }

    private def _action(factory: String, op: SMethod): GenM[Unit] = {
      val actionclassname = _action_value_class_name(op)
      val actioncallclassname = action_call_class_name(op)
      val factorymethodname = s"create${actioncallclassname}"
      val opkind = op.descriptor.kind match {
        case SMethod.Kind.Query => "QueryAction"
        case SMethod.Kind.Command => "CommandAction"
      }
      val params = _param_descriptors(op)
      for {
        _ <- separator
        _ <- block(s"final case class ${actionclassname} private (") {
          for {
            _ <- if (params.nonEmpty)
              println("request: Request,")
            else
              println("request: Request")
            _ <- params.zipWithIndex.traverse { case ((paramname, paramclasstype), i) =>
              val islast = i == params.length - 1
              if (islast)
                println(s"${paramname}: ${_action_parameter_type_name(paramclasstype)}")
              else
                println(s"${paramname}: ${_action_parameter_type_name(paramclasstype)},")
            }
          } yield ()
        }
        _ <- block(s") extends ${opkind}()") {
          block(s"override def createCall(core: ActionCall.Core): ActionCall =") {
            for {
              _ <- block(s"core.getFactory[${component_factory_class_name}] match") {
                for {
                  _ <- println(s"case Some(s) => s.${factory}.${factorymethodname}(core, this)")
                  _ <- println(s"case None => ${actioncallclassname}(core, this)")
                } yield ()
              }
            } yield ()
          }
        }
        _ <- _action_companion_object(op, params, actionclassname, operation_object_name(op))
      } yield ()
    }

    private def _action_parameter_type_name(tpe: TypeName): String = tpe match {
      case TypeName.Container(container, leaf)
          if container.fullName == "cats.data.NonEmptyVector" =>
        s"cats.data.NonEmptyVector[${leaf.fullName}]"
      case TypeName.Container(container, leaf) =>
        s"${_action_parameter_type_name(container)}[${_action_parameter_type_name(leaf)}]"
      case TypeName.Plain(pkg, _, _) if pkg.name.startsWith("java.") =>
        tpe.fullName
      case m if _shards.nonEmpty && m.fullName == "org.goldenport.record.Record" =>
        "_root_.org.goldenport.record.Record"
      case _ => typename_relative_name(tpe)
    }

    private def _action_value_class_name(op: SMethod): String =
      _operation_model_definition(op).flatMap { definition =>
        Option(definition.inputValueKind).map(_.trim.toUpperCase(java.util.Locale.ROOT)) match {
          case Some("COMMAND_VALUE") | Some("QUERY_VALUE") =>
            Option(definition.inputType).map(_.trim).filter(_.nonEmpty).map { name =>
              make_title(name.split("[.#]").last)
            }
          case _ => None
        }
      }.getOrElse(action_class_name(op))

    private def _param_descriptors(op: SMethod): Vector[(String, TypeName)] =
      op.parameters.parameters.headOption match {
        case Some(s) => s.value match {
          case Some(v) if _query_schema_carrier(op).isDefined =>
            val record = v.parameterSequence.parameters.head
            Vector((record.name.name, record.typeName))
          case Some(v) => _command_value_descriptors(op, v).getOrElse(_action_descriptors(v))
          case None => Vector((s.name.name, s.typeName))
        }
        case None => Vector(("p", TypeName.parse("Record"))) // TODO
      }

    private def _command_value_descriptors(
      op: SMethod,
      action: SClassBase
    ): Option[Vector[(String, TypeName)]] =
      for {
        definition <- _operation_model_definition(op)
        if Option(definition.inputValueKind).exists(_.trim.toUpperCase(java.util.Locale.ROOT) == "COMMAND_VALUE")
        parameter <- action.parameterSequence.parameters match {
          case Vector(p) => Some(p)
          case _ => None
        }
        value <- parameter.value
        if value.directive.purpose.contains(Purpose.Plain)
        if !value.directive.classKind.contains(ClassKind.EntityValue)
        if value.className.name == _action_value_class_name(op)
        if value.parameterSequence.parameters.nonEmpty
      } yield _action_descriptors(value)

    private def _param_descriptor(op: SMethod): (String, TypeName) =
      _param_descriptors(op).head

    private def _action_descriptor(action: SClassBase): (String, TypeName) =
      _action_descriptors(action).head

    private def _action_descriptors(action: SClassBase): Vector[(String, TypeName)] =
      action.parameterSequence.parameters.headOption match {
        case Some(_) =>
          action.parameterSequence.parameters.map { s =>
            s.value match {
              case Some(v) => (s.name.name, TypeName.create(v))
              case None => (s.name.name, s.typeName)
            }
          }
        case None => Vector(("p", TypeName.create(action)))
      }

    private def _action_companion_object(
      op: SMethod,
      params: Vector[(String, TypeName)],
      actionclassname: String,
      operationobjectname: String
    ): GenM[Unit] = {
      val namedstructured = op.parameters.parameters.headOption.flatMap(_.value).
        exists(value => _command_value_descriptors(op, value).isDefined)
      block(s"object $actionclassname") {
        for {
          _ <- block(s"def create(request: Request): Consequence[$actionclassname] =") {
            for {
              _ <- println(s"$operationobjectname.validateRequest(request).flatMap { _ =>")
              _ <- indent
              _ <- _action_companion_object_create_body(params, actionclassname, namedstructured)
              _ <- outdent
              _ <- println("}")
            } yield ()
          }
          _ <- _action_unsafe_for_test(params, actionclassname)
        } yield ()
      }
    }

    private def _action_unsafe_for_test(
      params: Vector[(String, TypeName)],
      actionclassname: String
    ): GenM[Unit] =
      params match {
        case Vector((paramname, paramtype)) if paramtype.fullName == "org.goldenport.record.Record" =>
          val pkg = component_packagename.name.split("\\.").lastOption.getOrElse("")
          val scope = if (pkg.isEmpty) "" else s"private[$pkg] "
          for {
            _ <- separator
            _ <- block(s"${scope}def unsafeForTest(") {
              for {
                _ <- println("request: Request,")
                _ <- if (_shards.isEmpty) println(s"$paramname: Record")
                  else println(s"$paramname: _root_.org.goldenport.record.Record")
              } yield ()
            }
            _ <- block(s"): $actionclassname =") {
              println(s"$actionclassname(request, $paramname)")
            }
          } yield ()
        case _ =>
          unit
      }

    private def _action_companion_object_create_body(
      params: Vector[(String, TypeName)],
      actionclassname: String,
      namedstructured: Boolean
    ): GenM[Unit] = params match {
      case Vector() =>
        println(s"Consequence.success($actionclassname(request))")
      case Vector((paramname, paramtype)) =>
        block(s"${_action_companion_object_create_expr(paramname, paramtype, namedstructured)}.") {
          println(s"map($actionclassname(request, _))")
        }
      case xs =>
        for {
          _ <- println("for {")
          _ <- indent
          _ <- xs.traverse { case (name, tpe) =>
            println(s"$name <- ${_action_companion_object_create_expr(name, tpe, namedstructured)}")
          }.map(_ => ())
          _ <- outdent
          _ <- println(s"} yield $actionclassname(request, ${xs.map(_._1).mkString(", ")})")
        } yield ()
    }

    private def _action_companion_object_create_expr(
      paramname: String,
      paramtype: TypeName,
      namedstructured: Boolean
    ): String = paramtype match {
      case TypeName.Container(container, leaf)
          if namedstructured && container.name == "Option" && _has_keyed_request_reader(leaf) =>
        s"""request.toRecord.getAsC[${leaf.fullName}]("${paramname}")"""
      case TypeName.Container(container, leaf)
          if namedstructured && container.name == "Vector" && _has_keyed_request_reader(leaf) =>
        s"""request.toRecord.getAsC[scala.Vector[${leaf.fullName}]]("${paramname}").map(_.getOrElse(Vector.empty))"""
      case TypeName.Container(container, leaf)
          if namedstructured && container.fullName == "cats.data.NonEmptyVector" && _has_keyed_request_reader(leaf) =>
        s"""Consequence.successOrRecordNotFound[${paramtype.fullName}]("${paramname}", request.toRecord)"""
      case m if namedstructured && _has_keyed_request_reader(m) =>
        s"""Consequence.successOrRecordNotFound[${m.fullName}]("${paramname}", request.toRecord)"""
      case m if m.fullName == "org.goldenport.record.Record" =>
        "Consequence.success(request.toRecord)"
      case m if m.fullName.startsWith("org.goldenport.cncf.directive.Query") =>
        "Consequence.success(org.goldenport.cncf.directive.Query.fromRecord(request.toRecord))"
      case m if m.isPlatform =>
        s"""Consequence.successOrRecordNotFound[${typename_relative_name(paramtype)}]("${paramname}", request.toRecord)"""
      case m if _is_single_value_request_type(m) =>
        s"""Consequence.successOrRecordNotFound[${paramtype.name}]("${paramname}", request.toRecord)"""
      case TypeName.Container(container, containee) if container.name == "Option" && containee.isString =>
        s"""Consequence.success(request.toRecord.getString("${paramname}"))"""
      case TypeName.Container(container, containee) => containee match {
        case mm if mm.fullName == "org.goldenport.record.Record" =>
          s"Consequence.success(${container.name}(request.toRecord))"
        case mm if mm.isPlatform =>
          s"""Consequence.successOrRecordNotFound[${typename_relative_name(containee)}]("${paramname}", request.toRecord).map(x => ${container.name}(x))"""
        case mm if _is_single_value_request_type(mm) =>
          s"""Consequence.successOrRecordNotFound[${containee.name}]("${paramname}", request.toRecord).map(x => ${container.name}(x))"""
        case _ =>
          s"${containee.fullName}.createC(request.toRecord).map(${container.name}(_))"
      }
      case _ =>
        s"${paramtype.fullName}.createC(request.toRecord)"
    }

    private def _has_keyed_request_reader(tpe: TypeName): Boolean = tpe match {
      case _: TypeName.Structured => true
      case m if m.isPrimitive || _is_single_value_request_type(m) => true
      case m if m.fullName.startsWith("org.goldenport.cncf.directive.Query") => false
      case m if m.isPlatform => true
      case m if m.fullName == "java.net.URI" || m.fullName == "java.time.Instant" => true
      case m: TypeName.Plain =>
        scala_context.resolveDeclaredType(m.fullName, m.packageName.name).exists {
          case value: MNominalDataType => value.qualifiedName == m.fullName
          case value: MPowertype => value.qualifiedName == m.fullName
          case _ => false
        }
      case _ => false
    }

    private def _is_single_value_request_type(tpe: TypeName): Boolean =
      tpe.fullName == "org.simplemodeling.model.datatype.EntityId"

    private def _action_call(op: SMethod): GenM[ActionCallDescriptor] = {
      val paramtypename = _param_type_fullname(op)
      val actionclassname = _action_value_class_name(op)
      val actioncallclassname = action_call_class_name(op)
      val access = op.access.orElse(_operation_access(op))
      for {
        _ <- separator
        _ <- block(s"abstract class ${actioncallclassname}() extends FunctionalActionCall") {
          access match {
            case Some(x) =>
              _action_call_authorize(op, x)
            case None =>
              println("")
          }
        }
        _ <- block(s"object ${actioncallclassname}") {
          for {
            _ <- block("case class Instance(") {
              for {
                _ <- println(s"core: ActionCall.Core,")
                _ <- println(s"override val action: ${actionclassname}")
              } yield ()
            }
            _ <- block(s") extends ${actioncallclassname}") {
              block("protected def build_Program: ExecUowM[OperationResponse] =") {
                _action_program(op)
              }
            }
            _ <- separator
            _ <- block(s"def apply(") {
              for {
                _ <- println(s"core: ActionCall.Core,")
                _ <- println(s"action: ${actionclassname}")
              } yield ()
            }
            _ <- println(s"): ${actioncallclassname} = Instance(core, action)")
          } yield ()
        }
      } yield ActionCallDescriptor(actionclassname, actioncallclassname)
    }

    private def _action_call_authorize(
      op: SMethod,
      access: SComponent.OperationAccess
    ): GenM[Unit] =
      access.policy.trim.toLowerCase(java.util.Locale.ROOT) match {
        case "owner_or_manager" | "owner-or-manager" =>
          println("")
        case _ =>
          println("")
      }

    private def _param_type_fullname(op: SMethod): String = {
      val (paramname, paramclasstype) = _param_descriptor(op)
      _param_type_fullname(paramclasstype)
    }

    private def _param_type_fullname(paramtype: TypeName): String =
      paramtype match {
        case m if m.fullName == "org.goldenport.record.Record" => "Record"
        case m if m.isPlatform => paramtype.name
        case TypeName.Container(container, containee) => _param_type_fullname(containee)
        case m => paramtype.fullName
      }

    private def _action_program(op: SMethod): GenM[Unit] = {
      op.body match {
        case Some(s) => s()
        case None if _is_echo_record_command(op) =>
          println("ExecUowM.pure(OperationResponse.create(action.request.toRecord))")
        case None if _is_sync_by_design_command(op) =>
          println("ExecUowM.pure(OperationResponse.create(action.request.toRecord))")
        case None => println("uowmNotImplemented")
      }
    }

    private def _is_echo_record_command(op: SMethod): Boolean =
      op.descriptor.kind == SMethod.Kind.Command &&
        _operation_model_definition(op).exists { definition =>
          definition.implementation.exists(_.trim.equalsIgnoreCase("echo-record"))
        }

    private def _is_sync_by_design_command(op: SMethod): Boolean =
      op.descriptor.kind == SMethod.Kind.Command &&
        _operation_model_definition(op).exists { definition =>
          definition.execution.exists(_.trim.equalsIgnoreCase("sync"))
        }

    private def _normalize_operation_marker(name: String): String =
      Option(name).getOrElse("").toLowerCase.replaceAll("[^a-z0-9]", "") match {
        case s if s.endsWith("command") => s.stripSuffix("command")
        case s if s.endsWith("operation") => s.stripSuffix("operation")
        case s => s
      }

    private def _operation_access(op: SMethod): Option[SComponent.OperationAccess] =
      _operation_model_definition(op).flatMap(_.access)

    private def _operation_output_type(op: SMethod): String = {
      val runtimeoutput = op.returnType.name
      _operation_model_definition(op) match {
        case Some(definition)
            if _has_entity_update_value(op) &&
              _is_unit_output(definition.outputType) &&
              !_is_unit_output(runtimeoutput) =>
          runtimeoutput
        case Some(definition) =>
          definition.outputType
        case None =>
          runtimeoutput
      }
    }

    private def _has_entity_update_value(op: SMethod): Boolean = {
      def go(p: SClassBase): Boolean =
        p.directive.isUpdate || p.parameterSequence.parameters.exists(_.value.exists(go))

      op.parameters.parameters.exists(_.value.exists(go))
    }

    private def _is_unit_output(p: String): Boolean =
      Option(p).getOrElse("").split('.').lastOption.exists(_.equalsIgnoreCase("unit"))

    private lazy val _operation_definitions_by_marker =
      component.operationDefinitions.groupBy(definition => _normalize_operation_marker(definition.name))

    private def _operation_model_definition(
      op: SMethod
    ): Option[SComponent.OperationDefinition] = {
      val opmarkers = Set(
        _normalize_operation_marker(op.name.name),
        _normalize_operation_marker(operation_name(op))
      ).filter(_.nonEmpty)
      val candidates = opmarkers.toVector.flatMap(marker => _operation_definitions_by_marker.getOrElse(marker, Vector.empty))
      val qualified = op.serviceName.toVector.flatMap { owner =>
        candidates.filter(_.serviceName.exists(name => _normalize_service_owner(name) == _normalize_service_owner(owner)))
      }
      val selected = if (qualified.nonEmpty) qualified else candidates.filter(_.serviceName.isEmpty)
      selected match {
        case Vector() => None
        case Vector(definition) => Some(definition)
        case _ => org.goldenport.RAISE.syntaxErrorFault(
          s"Ambiguous operation '${op.name.name}' for service owner '${op.serviceName.getOrElse("<ownerless>")}': ${selected.size} matching definitions."
        )
      }
    }

    private def _normalize_service_owner(name: String): String =
      name.toLowerCase(java.util.Locale.ROOT).replaceAll("[^a-z0-9]", "")

    private def _action_program_entity: GenM[Unit] = {
      ???
    }

    private def _action_program_entity_create: GenM[Unit] = {
      for {
        //                  _ <- println(s"given EntityPersistentCreate[${paramtypename}] = EntityPersistentCreate[${paramtypename}]")
        _ <- block("for") {
          println("r <- entity_create(action.entity)")
        }
        _ <- println("yield OperationResponse(r.toRecord)")
      } yield ()
    }
  }
  object ComponentProcessor {
    case class ActionCallDescriptorCollection(
      descriptors: Vector[ActionCallServiceDescriptor] = Vector.empty
    ) {
      def +(rhs: ActionCallDescriptorCollection) =
        copy(descriptors ++ rhs.descriptors)

      def setup: GenM[Unit] = descriptors.traverse(_.setup).void

      def define: GenM[Unit] = descriptors.traverse(_.define).void

      def methodsInServices: GenM[Unit] = descriptors.traverse(_.methodsInService).void
    }
    object ActionCallDescriptorCollection {
      val empty = new ActionCallDescriptorCollection(Vector.empty)

      implicit object ActionCallDescriptorCollectionMonoid extends Monoid[ActionCallDescriptorCollection] {
        def zero = empty
        def append(lhs: ActionCallDescriptorCollection, rhs: => ActionCallDescriptorCollection) = lhs + rhs
      }

      def apply(
        servicename: String,
        serviceclassname: String,
        xs: Seq[ActionCallDescriptor]
      ): ActionCallDescriptorCollection =
        ActionCallDescriptorCollection(
          Vector(
            ActionCallServiceDescriptor(servicename, serviceclassname, xs.toVector)
          )
        )

      def combineAll(xs: Seq[ActionCallDescriptorCollection]): ActionCallDescriptorCollection =
        xs.foldLeft(empty)(_ + _)
    }

    case class ActionCallServiceDescriptor(
      name: String,
      serviceClassName: String,
      actionCall: Vector[ActionCallDescriptor]
    ) {
      val factoryClassName = s"${serviceClassName}Factory"

      def setup: GenM[Unit] = println(s"val $name = $factoryClassName()")

      def define: GenM[Unit] = {
        block(s"class ${factoryClassName}()") {
          for {
            _ <- println(s"import ${serviceClassName}.*")
            _ <- actionCall.traverse(_.method).void
          } yield ()
        }
      }

      def methodsInService: GenM[Unit] = {
        block(s"object ${factoryClassName}") {
          for {
            _ <- println(s"import ${serviceClassName}.*")
            _ <- actionCall.traverse(_.method).void
          } yield ()
        }
      }
    }

    case class ActionCallDescriptor(
      actionClassName: String,
      actionCallClassName: String
    ) {
      def method: GenM[Unit] = {
        for {
          _ <- block(s"def create${actionCallClassName}(") {
            for {
              _ <- println("core: ActionCall.Core,")
              _ <- println(s"action: ${actionClassName}")
            } yield ()
          }
          _ <- block(s"): ${actionCallClassName} =") {
            println(s"${actionCallClassName}(core, action)")
          }
        } yield ()
      }
    }
  }
}

object ComponentPart {
  private val querySchemaCarrierName = "__querySchemaCarrier"

  def queryRecordParameters(value: org.simplemodeling.model.MValue): List[org.simplemodeling.model.MParameter] =
    List(org.simplemodeling.model.MParameter.record,
      org.simplemodeling.model.MParameter(querySchemaCarrierName, value))
}

/*
package com.example.sample

import org.goldenport.Consequence
import org.goldenport.protocol.Request
import org.goldenport.protocol.spec.*
import org.goldenport.protocol.operation.OperationResponse
import org.goldenport.cncf.component.Component
import org.goldenport.cncf.component.CollaboratorComponent
import org.goldenport.cncf.component.ComponentId
import org.goldenport.cncf.component.ComponentCreate
import org.goldenport.cncf.action.{Action, ActionCall, CollaboratorActionCall}
import org.goldenport.cncf.action.Query

final class SampleComponent() extends CollaboratorComponent {
}

object SampleCollaboratorComponent {
  val name = "sample"
  val componentId = ComponentId(name)

  class Factory extends Component.SinglePrimaryBundleFactory {
    protected def create_Component(params: ComponentCreate): Component =
      SampleComponent()

    override protected def create_Core(
      params: ComponentCreate,
      comp: Component
    ): Component.Core = spec_create(
      name,
      componentId,
      MainService
    )
  }
}

object MainService extends ServiceDefinition {
  val specification = ServiceDefinition.Specification.Builder("main").
    operation(
      PingOperation
    ).build()
  
  object PingOperation extends OperationDefinition {
    val specification = OperationDefinition.Specification.Builder("ping").
      build()

    override def createOperationRequest(
      req: Request
    ): Consequence[PingQuery] =
      Consequence.success(PingQuery(req))
  }
}

final case class PingQuery(
  request: Request
) extends Query() {
  override def createCall(core: ActionCall.Core): ActionCall = {
    val ccore = core.createCollaboratorActionCallCore("ping")
    PingActionCall(core, ccore, this)
  }
}

final case class PingActionCall(
  core: ActionCall.Core,
  collaboratorCore: CollaboratorActionCall.Core,
  query: PingQuery,
) extends CollaboratorActionCall {
}
 */ 
