package org.simplemodeling.SimpleModeler.generator.scala

import java.util.Locale
import org.goldenport.util.StringUtils
import model.{SComponent, SMethod, SService}

private[scala] object ComponentEntityOperationsPart {
  // Keep existing typed names and Factory override methods for small components.
  private val _legacy_operation_limit = 64
  private val _operations_per_shard = 64
  private val _metadata_per_shard = 24

  final case class Shard(
    name: String,
    factoryMember: String,
    operations: Vector[(SMethod, Int)]
  )

  def needsOperationShards(component: SComponent): Boolean =
    component.services.iterator.map(_.methods.size).sum > _legacy_operation_limit

  def operationShards(
    component: SComponent,
    service: SService,
    serviceClassName: String,
    definition: SMethod => Option[SComponent.OperationDefinition]
  ): Vector[Shard] = {
    val defaultowners = _default_owners(component, service.serviceName)
    val methods = service.methods.map(_.copy(serviceName = Some(service.serviceName)))
    val groups = methods.zipWithIndex.groupBy { case (method, _) =>
      definition(method).flatMap(_declared_owner).orElse(defaultowners.get(method.name.name))
    }.toVector.sortBy(_._2.head._2)
    val parts = groups.flatMap { case (owner, operations) =>
      val label = owner.map(StringUtils.makeTitle(_)).getOrElse("Service")
      operations.grouped(_operations_per_shard).map(label -> _).toVector
    }
    parts.zipWithIndex.map { case ((label, operations), index) =>
      val ordinal = index + 1
      Shard(s"${component.className.name}${serviceClassName}${label}Operations$ordinal",
        s"operations$ordinal", operations)
    }
  }

  def metadataShards(component: SComponent): Vector[(String, Vector[SComponent.OperationDefinition])] = {
    val definitions = component.operationDefinitions
    if (definitions.size <= _metadata_per_shard)
      Vector.empty
    else
      definitions.grouped(_metadata_per_shard).zipWithIndex.map { case (chunk, index) =>
        s"${component.className.name}OperationDefinitions${index + 1}" -> chunk
      }.toVector
  }

  private def _declared_owner(definition: SComponent.OperationDefinition): Option[String] =
    definition.entityName.filter(_.nonEmpty).orElse {
      definition.entityNames.filter(_.nonEmpty).distinct match {
        case Vector(owner) => Some(owner)
        case _ => None
      }
    }

  // The default CRUD families need an owner even if they have no authored metadata.
  private def _default_owners(component: SComponent, serviceName: String): Map[String, String] = {
    val service = serviceName.toLowerCase(Locale.ROOT)
    val pairs = component.entityRuntimeDescriptors.flatMap { entity =>
      val title = StringUtils.makeTitle(entity.entityName)
      _default_operation_names(service, title, entity.viewNames).map(_ -> entity.entityName)
    }
    pairs.groupBy(_._1).flatMap { case (operation, matches) =>
      matches.map(_._2).distinct match {
        case Vector(owner) => Some(operation -> owner)
        case _ => None
      }
    }
  }

  private def _default_operation_names(service: String, title: String, views: Vector[String]): Vector[String] = {
    val crud = Vector(s"create$title", s"load$title", s"save$title", s"update$title", s"delete$title", s"search$title")
    service match {
      case "aggregate" => crud
      case "entity" => crud ++ crud.filterNot(_ == s"delete$title").map(_ + "Record") :+ s"delete${title}Hard"
      case "view" =>
        Vector(s"load$title", s"load${title}ByView", s"search$title", s"search${title}Record") ++
          views.flatMap { view =>
            val suffix = StringUtils.makeTitle(view)
            Vector(s"load$title$suffix", s"search$title$suffix", s"search$title${suffix}Record")
          }
      case _ => Vector.empty
    }
  }
}
