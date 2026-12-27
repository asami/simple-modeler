package org.simplemodeling.generatedcodec

import java.net.URI
import java.time.Instant
import org.goldenport.cncf.action.ActionCall
import org.goldenport.cncf.component.Component
import org.goldenport.cncf.context.ExecutionContext
import org.goldenport.protocol.{Property, Request}
import org.goldenport.record.Record
import org.goldenport.schema.{DataType, Multiplicity}
import org.scalacheck.{Gen, Prop, Test}
import org.scalatest.GivenWhenThen
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.simplemodeling.generatedcodec.notification.NotificationComponent
import org.simplemodeling.generatedcodec.notification.NotificationComponent.{AuditService, NotificationService}

/*
 * @since   Dec. 27, 2026
 * @version Dec. 28, 2026
 */
final class StructuredCommandDecodingSpec extends AnyWordSpec with Matchers with GivenWhenThen {
  private val _required = List("channel" -> "email", "status" -> "queued")

  private def _request(operation: String, fields: List[(String, Any)]): Request =
    Request.of(component = "org.simplemodeling.generatedcodec.notification.Notification", service = "Notification", operation = operation,
      properties = fields.map { case (name, value) => Property(name, value, None) })

  "Generated named command decoding" should {
    "dispatch a sharded action through the existing service factory override" in {
      Given("a factory written against the service's original action and ActionCall names")
      import NotificationService.{CreateNotification, CreateNotificationActionCall, CreateNotificationOperation}
      var called = false
      val fixturefactory = new NotificationComponent.Factory {
        override val Notification: NotificationComponent.NotificationServiceFactory =
          new NotificationComponent.NotificationServiceFactory {
            override def createCreateNotificationActionCall(
              core: ActionCall.Core,
              action: CreateNotification
            ): CreateNotificationActionCall = {
              called = true
              super.createCreateNotificationActionCall(core, action)
            }
          }
      }
      val component = new NotificationComponent() {
        override def factoryOption: Option[Component.Factory] = Some(fixturefactory)
      }
      val operation: CreateNotificationOperation.type = CreateNotificationOperation
      val action: CreateNotification =
        operation.createOperationRequest(_request("createNotification", _required)).TAKE
      When("the action creates a call using the component factory")
      val call = action.createCall(ActionCall.Core(action, ExecutionContext.create(), Some(component), None))
      Then("the original override runs and the same-named audit operation remains distinct")
      called shouldBe true
      call shouldBe a[CreateNotificationActionCall]
      operation.specification.request.parameters.map(_.name) should contain ("channel")
      AuditService.CreateNotificationOperation.specification.request.parameters shouldBe empty
      val auditrequest = _request("createNotification", Nil).copy(service = Some("Audit"))
      val auditaction: AuditService.CreateNotificationQuery =
        AuditService.CreateNotificationOperation.createOperationRequest(auditrequest).TAKE
      auditaction.record shouldBe auditrequest.toRecord
      AuditService.useCaseRecords.map(_.getString("name")) shouldBe Vector(Some("Read notification history"))
      val annotation: AuditService.Record = AuditService.AnnotateOperation.createOperationRequest(
        _request("annotate", List("note" -> "audit")).copy(service = Some("Audit"))).TAKE
      annotation.note shouldBe "audit"
      classOf[CreateNotification].getName should include ("NotificationServiceServiceOperations1")
      NotificationService.operations.operations.toVector.size shouldBe 65
    }

    "decode each value from its own request property" in {
      Given("distinct nominal IDs, timestamps and Records with shared field types")
      val samples = Gen.choose(1, 1000000)
      val property = Prop.forAll(samples) { seed =>
        val recipient = s"recipient-$seed"
        val sender = s"sender-$seed"
        val created = Instant.ofEpochSecond(seed.toLong)
        val scheduled = created.plusSeconds(60)
        val url = URI.create(s"https://example.org/notifications/$seed")
        val audience = Record.create(Vector("audience" -> seed))
        val metadata = Record.create(Vector("metadata" -> seed))
        val fields = List(
          "recipientId" -> recipient, "senderId" -> sender, "createdAt" -> created.toString,
          "scheduledAt" -> scheduled.toString, "actionUrl" -> url.toString,
          "priority" -> "queued", "audienceQuery" -> audience, "metadata" -> metadata)
        val action = NotificationService.CreateNotificationOperation
          .createOperationRequest(_request("createNotification", _required ++ fields)).TAKE
        action.recipientId.exists(_.value == recipient) && action.senderId.exists(_.value == sender) &&
          action.createdAt.contains(created) && action.scheduledAt.contains(scheduled) &&
          action.actionUrl.contains(url) && action.priority.exists(_.value == "queued") &&
          action.audienceQuery.contains(audience) && action.metadata.contains(metadata) &&
          action.channel.value == "email" && action.status.value == "queued"
      }
      When("the generated operation validates and decodes the CNCF requests")
      val result = Test.check(Test.Parameters.default.withMinSuccessfulTests(50), property)
      Then("the fields retain their own values")
      withClue(result.toString)(result.passed shouldBe true)
    }

    "preserve absent options and reject malformed present values and absent required keys" in {
      Given("a valid minimal request and requests with missing or malformed fields")
      val invalid = List("actionUrl" -> "http://[", "createdAt" -> "invalid-instant",
        "priority" -> "invalid-priority")
      val operation = NotificationService.CreateNotificationOperation
      When("the generated operation creates the action")
      val minimal = operation.createOperationRequest(_request("createNotification", _required)).TAKE
      val missing = operation.createOperationRequest(_request("createNotification", _required.tail))
      val failures = invalid.map(field =>
        operation.createOperationRequest(_request("createNotification", _required :+ field)))
      Then("only genuinely absent optional properties become None")
      List(minimal.audienceQuery, minimal.metadata, minimal.actionUrl, minimal.createdAt,
        minimal.scheduledAt, minimal.priority, minimal.recipientId, minimal.senderId).foreach(_ shouldBe None)
      missing.isSuccess shouldBe false
      failures.foreach(_.isSuccess shouldBe false)
    }

    "preserve the whole Record for a query with a schema carrier" in {
      Given("a query request with a declared Record property")
      val metadata = Record.create(Vector("label" -> "query"))
      val request = _request("findNotification", List("metadata" -> metadata))
      When("the generated query operation creates its action")
      val operation = NotificationService.FindNotificationOperation
      val action = operation.createOperationRequest(request).TAKE
      Then("the action receives the whole request and the public schema exposes only the optional Record property")
      action.record shouldBe request.toRecord
      operation.specification.request.parameters.map(parameter =>
        (parameter.name, parameter.datatype, parameter.multiplicity)) shouldBe
        List(("metadata", DataType.Named("record"), Multiplicity.ZeroOne))
    }

    "preserve the whole-request constructor for a custom field without a keyed reader" in {
      Given("a flat request for a custom payload with only a Record constructor")
      val request = _request("importNotification", List("text" -> "from the whole request"))
      When("the generated command operation decodes the payload")
      val action = NotificationService.ImportNotificationOperation.createOperationRequest(request).TAKE
      Then("the constructor reads the flat request property")
      action.payload.map(_.text) shouldBe Some("from the whole request")
    }
  }
}
