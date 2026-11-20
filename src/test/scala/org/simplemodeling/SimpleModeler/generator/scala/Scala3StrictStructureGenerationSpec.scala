package org.simplemodeling.SimpleModeler.generator.scala

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.goldenport.values.Designation
import org.smartdox.Description
import org.simplemodeling.model._
import org.simplemodeling.model.domain.{MDomainResource, MDomainValue}
import org.simplemodeling.SimpleModeler.generator.scala.model._
import org.simplemodeling.SimpleModeler.generators.scala.{Scala3CaseClassGenerator, Scala3EntityFamilyGenerator, Scala3ValueFamilyGenerator}
import org.simplemodeling.SimpleModeler.transformer.scala.ScalaModelTransformer.Purpose

final class Scala3StrictStructureGenerationSpec extends AnyWordSpec with Matchers {
  "Scala 3 structural givens" should {
    "retain an active strict equality import and brace the value and nested readers" in {
      val nested = TypeName.vector(TypeName.vector(TypeName.Primitive.string))
      val parameter = Parameter.create("items", nested).copy(isAttribute = true)
      val value = SCaseClass(ClassCore(PackageName("example"), ClassDeclaration.CaseClass,
        ClassName("Envelope"), parameterSequence = ParameterSequence(Vector(parameter))))
      val source = new Scala3CaseClassGenerator(ScalaModel.Context.default).generate(value).take.slots.head.content
      val tokens = lex(source)
      activeImport(tokens)
      givenBody(tokens, Vector("given", "org", ".", "goldenport", ".", "convert", ".", "ValueReader", "[", "Envelope", "]"), "readC")
      givenBody(tokens, Vector("given", "org", ".", "goldenport", ".", "convert", ".", "ValueReader", "[", "A", "]"), "readC")
    }

    "omit unused scalar-value imports and helpers while retaining structured readers" in {
      // Mirrors the CML VALUE/ATTRIBUTE declarations: one required string attribute.
      def generated(name: String, multiplicity: MMultiplicity) = {
        val attribute = MAttribute(Designation("value"), MDataType.string, multiplicity, Nil, None)
        val value = MDomainValue(Description.name(name), MPackageRef("domain.value"), Nil,
          None, Nil, Nil, List(attribute), Nil)
        new Scala3ValueFamilyGenerator().generate(value).take.slots.head
      }
      Vector("CountryCode", "RegionCode").foreach { name =>
        val artifact = generated(name, MOne)
        artifact.path should endWith (s"domain/value/$name.scala")
        val source = artifact.content
        activeImport(lex(source))
        source should include (s"given CanEqual[$name,$name] = CanEqual.derived")
        source should include ("private def _record_get_as_c[A]")
        source should include ("private def _to_external_value")
        Vector("import cats.implicits.*", "import cats.syntax.all.*", "import io.circe.generic.semiauto.*",
          "import org.goldenport.ConsequenceT", "import org.goldenport.datatype.*", "import org.goldenport.schema.Schema",
          "import org.goldenport.protocol.", "import org.simplemodeling.model.datatype.*",
          "import org.simplemodeling.model.value.", "import org.simplemodeling.model.directive.*", s"import $name.*",
          "private def _to_data_store_value", "private def _permission_json",
          "private def _record_get_update_set_null", "private def _record_get_as_context_c", "private def _record_with_derived_target_aliases",
          "private def _record_get_record", "private def _record_get_vector_as_c",
          "private def _record_get_vector_as_context_c").foreach(x => source should not include x)
      }
      val structured = generated("Envelope", MZeroMore).content
      structured should include ("private def _to_data_store_value")
      structured should include ("private def _record_get_vector_as_c")
      structured.split("_record_get_vector_as_c\\[", -1).length should be > 2
    }

    "retain context readers used by a create-purpose string value builder" in {
      val parameter = Parameter.create("value", TypeName.Primitive.string).copy(isAttribute = true)
      val core = ClassCore(PackageName("example"), ClassDeclaration.CaseClass,
        ClassName("CreateCode"), parameterSequence = ParameterSequence(Vector(parameter)))
        .withPurpose(Purpose.Create)
      val source = new Scala3CaseClassGenerator(ScalaModel.Context.default)
        .generate(SCaseClass(core)).take.slots.head.content
      source should include ("def buildCWithExecutionContext(record: Record)")
      source should include ("private def _record_get_as_context_c[A](")
      source should include ("private def _record_get_vector_as_context_c[A](")
      source should include ("_record_get_as_context_c(record, keys)(using vr, ctx)")
      source should include ("_record_get_vector_as_context_c(record, keys)(using vr, ctx)")
    }

    "brace the three generated entity persistence implementations" in {
      val attr = MAttribute(Designation("name"), MDataType.string, MOne, Nil, None)
      val entity = MDomainResource(Description.name("Proposal"), MPackageRef("org.example.proposal"), Nil,
        None, Nil, Nil, List(attr), Nil, Nil, Nil)
      val context = ScalaModel.Context.fromObjects(Vector(entity))
      val products = new Scala3EntityFamilyGenerator(context).generate(entity).take.slots.map(x => x.path -> x.content).toMap
      Vector(
        ("/entity/update/Proposal.scala", "EntityPersistentUpdate", "fromStoreRecord"),
        ("/entity/create/Proposal.scala", "EntityPersistentCreate", "id"),
        ("/entity/Proposal.scala", "EntityPersistent", "fromStoreRecord")
      ).foreach { case (suffix, name, member) =>
        val matches = products.toVector.filter(_._1.endsWith(suffix))
        withClue(suffix) { matches.size shouldBe 1 }
        val tokens = lex(matches.head._2)
        activeImport(tokens)
        givenBody(tokens, Vector("given", name, "[", "Proposal", "]"), member)
      }
    }

    "ignore comments and literals when checking structural tokens" in {
      val tokens = lex("""// import scala.language.strictEquality
        |val text = "given Example with { def readC }"
        |/* given Example with { def readC } */
        |given Example with { def readC = 1 }
        |""".stripMargin)
      tokens.sliding(6).count(_ == Vector("import", "scala", ".", "language", ".", "strictEquality")) shouldBe 0
      givenBody(tokens, Vector("given", "Example"), "readC")
    }
  }

  // Tokenize the syntax relevant to these checks, discarding comments and literals.
  private val tokenPattern = ("(?s)/\\*.*?\\*/|//[^\\n]*|\"\"\".*?\"\"\"|\"(?:\\\\.|[^\"\\\\])*\"|" +
    "'(?:\\\\.|[^'\\\\])*'|[A-Za-z_$][A-Za-z0-9_$]*|[^\\s]").r
  private def lex(source: String): Vector[String] = tokenPattern.findAllIn(source).filterNot { t =>
    t.startsWith("//") || t.startsWith("/*") || t.startsWith("\"") || t.startsWith("'")
  }.toVector

  private def activeImport(tokens: Vector[String]): Unit = {
    val prefix = Vector("import", "scala", ".", "language", ".", "strictEquality")
    val positions = tokens.indices.filter(i => tokens.slice(i, i + prefix.size) == prefix)
    positions.size shouldBe 1
    // The file-level import precedes every selected given and is outside braces.
    val before = tokens.take(positions.head)
    before.count(_ == "{") shouldBe before.count(_ == "}")
    tokens.indexOf("given") should be > positions.head
  }

  private def givenBody(tokens: Vector[String], prefix: Vector[String], member: String): Unit = {
    val positions = tokens.indices.filter(i => tokens.slice(i, i + prefix.size) == prefix)
    positions.size shouldBe 1
    val start = positions.head + prefix.size
    tokens.slice(start, start + 2) shouldBe Vector("with", "{")
    var depth = 1
    var i = start + 2
    val body = Vector.newBuilder[String]
    while (i < tokens.size && depth > 0) {
      val t = tokens(i)
      if (t == "{") depth += 1
      if (t == "}") depth -= 1
      if (depth > 0) body += t
      i += 1
    }
    depth shouldBe 0
    body.result().sliding(2).exists(_ == Vector("def", member)) shouldBe true
  }
}
