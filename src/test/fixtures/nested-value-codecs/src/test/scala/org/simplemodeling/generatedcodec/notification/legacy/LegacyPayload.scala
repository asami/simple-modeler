package org.simplemodeling.generatedcodec.notification.legacy

import org.goldenport.Consequence
import org.goldenport.record.Record

/*
 * @since   Dec. 27, 2026
 * @version Dec. 27, 2026
 */
final case class LegacyPayload(text: String)

object LegacyPayload {
  def createC(record: Record): Consequence[LegacyPayload] =
    Consequence.successOrRecordNotFound[String]("text", record).map(LegacyPayload.apply)
}
