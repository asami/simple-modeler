package org.simplemodeling.SimpleModeler.generator.scala

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}
import java.util.concurrent.TimeUnit
import scala.collection.JavaConverters._
import org.scalatest.GivenWhenThen
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.goldenport.values.Designation
import org.smartdox.{Description, Dox}
import org.simplemodeling.model._
import org.simplemodeling.model.domain.MDomainValue
import org.simplemodeling.SimpleModeler.generator.scala.model._
import org.simplemodeling.SimpleModeler.generators.scala.{Scala3ComponentFamilyGenerator, Scala3ValueFamilyGenerator}
import org.simplemodeling.SimpleModeler.transformer.scala.ScalaModelTransformer.Purpose
import org.simplemodeling.SimpleModeler.transformers.Scala3RealmTransformer
import org.simplemodeling.SimpleModeler.transformers.scala.ValueScalaModelTransformer

/** Exercises the public semantic input supplied by CML readers and the actual modern emitters. */
final class SemanticScaladocGenerationSpec extends AnyWordSpec with Matchers with GivenWhenThen {
  import SemanticScaladocGenerationSpec._

  "Semantic ScalaDoc generation" should {
    "document the actual Component, Service, Operation and domain owners deterministically" in {
      Given("independently described public semantic owners and a supplied attribute description")
      val first = fixtureSources()
      When("the ordinary family generators run twice")
      first shouldBe fixtureSources()
      Then("the description immediately belongs to its public declaration or constructor parameter")
      val component = first.find(_._1.endsWith("InspectionComponent.scala")).get._2
      _precedingDoc(component, "class InspectionComponent") should include (ComponentText)
      _precedingDoc(component, "object MainService extends ServiceDefinition") should include (ServiceText)
      _precedingDoc(component, "object InspectOperation extends OperationDefinition") should include (OperationText)
      val value = first.find(_._1.endsWith("CountryCode.scala")).get._2
      _precedingDoc(value, "case class CountryCode") should include (DomainText)
      value should include ("@param value <pre>" + AttributeText + "</pre>")
      value should include ("case class CountryCode(value: String)")
      component should include ("OperationDefinition.Specification.Builder(\"inspect\")")
    }

    "retain authored Web help and legacy fallback while separating opt-in attribute prose" in {
      Given("an attribute with semantic prose and an independently authored Web-help field")
      val legacy = _transformed(_value(), ScalaModel.DocumentationMode.LegacyWebHelp)
      val documentation = _transformed(_value(), ScalaModel.DocumentationMode.SemanticScaladoc)
      val legacyParam = legacy.parameterSequence.parameters.head
      val docParam = documentation.parameterSequence.parameters.head
      Then("the explicit mode changes only inferred Web help and carries the same documentation")
      legacyParam.web.help shouldBe Some(AttributeText)
      docParam.web.help shouldBe None
      docParam.documentation shouldBe Some(AttributeText)
      legacyParam.copy(web = docParam.web) shouldBe docParam
      val authored = _value(webHelp = Some("Choose the registered country."))
      Vector(ScalaModel.DocumentationMode.LegacyWebHelp, ScalaModel.DocumentationMode.SemanticScaladoc).foreach { mode =>
        _transformed(authored, mode).parameterSequence.parameters.head.web.help shouldBe Some("Choose the registered country.")
      }
      And("a reader can explicitly select the documented Scala 3 entry point without changing old callers")
      new Scala3RealmTransformer(null).documentationMode shouldBe ScalaModel.DocumentationMode.LegacyWebHelp
      new Scala3RealmTransformer(null, ScalaModel.DocumentationMode.SemanticScaladoc)
        .documentationMode shouldBe ScalaModel.DocumentationMode.SemanticScaladoc
      val baseline = _value(attributeText = None)
      val after = _generateValue(_value(), ScalaModel.DocumentationMode.SemanticScaladoc)
      val before = _generateValue(baseline, ScalaModel.DocumentationMode.LegacyWebHelp)
      _withoutDocs(after) shouldBe _withoutDocs(before)
      after should not include "help = Some("
    }

    "preserve projection mode through model and component identity scopes without leaking it" in {
      val previous = ScalaModel.Context.current
      ScalaModel.Context.withDocumentationMode(ScalaModel.DocumentationMode.SemanticScaladoc) {
        val context = ScalaModel.Context.fromModel(SimpleModel(Vector(_value())))
        context.documentationMode shouldBe ScalaModel.DocumentationMode.SemanticScaladoc
        ScalaModel.Context.withContext(context) {
          ScalaModel.Context.withComponentIdentity("example", "inspection", Some("Inspection")) {
            ScalaModel.Context.current.documentationMode shouldBe ScalaModel.DocumentationMode.SemanticScaladoc
            ScalaModel.Context.current.resolveDeclaredType("example.docs.value.CountryCode", "example.docs.value") should not be empty
          }
        }
      }
      ScalaModel.Context.current shouldBe previous
    }

    "omit absent prose and encode comment ends, leading tags, markup and Unicode-looking escapes as literal text" in {
      Given("no description or whitespace, and separately adversarial authored prose")
      SemanticScaladoc.lines(None) shouldBe Vector.empty
      SemanticScaladoc.lines(Some(" \r\n\t "), Vector("value" -> Some(" "))) shouldBe Vector.empty
      val absent = _generateValue(_value(None, None), ScalaModel.DocumentationMode.SemanticScaladoc)
      absent should not include "/**"
      val source = _generateValue(_value(Some(LiteralText), Some(LiteralText)), ScalaModel.DocumentationMode.SemanticScaladoc)
      val doc = _precedingDoc(source, "case class CountryCode")
      doc should include ("&#42;&#47;")
      doc should include ("&#47;&#42;")
      doc should include ("&#64;param forged")
      doc should include ("&lt;b&gt;literal&lt;&#47;b&gt;")
      doc should include ("&#92;u002a&#92;u002f")
      doc should not include "\n * @param forged"
      doc should not include "*/"
      source should include ("case class CountryCode(value: String)")
    }

    "preserve nested generated-value codecs while rejecting recursion, records and entity references" in {
      Given("a generated string value nested in an optional vector")
      val leaf = _value()
      val nestedAttribute = MAttribute(Designation("codes"), MObjectAttributeType(MObjectRef.create(leaf.qualifiedName)), MZeroMore, Nil, None)
      val envelope = MDomainValue(Description.name("Envelope"), MPackageRef("example.docs.value"), Nil,
        None, Nil, Nil, List(nestedAttribute), Nil)
      val context = ScalaModel.Context.fromObjects(Vector(leaf, envelope))
      val sources = new Scala3ValueFamilyGenerator(context).generate(envelope).take.slots.map(_.content)
      sources.head should include ("derives Codec.AsObject")
      sources.head should include ("codes: Vector[CountryCode]")
      val recursive = envelope.copy(attributes = List(nestedAttribute.copy(attributeType = MObjectAttributeType(MObjectRef.create(envelope.qualifiedName)))))
      val recursiveContext = ScalaModel.Context.fromObjects(Vector(recursive))
      new Scala3ValueFamilyGenerator(recursiveContext).generate(recursive).take.slots.head.content should not include "derives Codec.AsObject"
      val record = envelope.copy(attributes = List(nestedAttribute.copy(attributeType = MObjectAttributeType(MObjectRef.record))))
      new Scala3ValueFamilyGenerator(ScalaModel.Context.fromObjects(Vector(record))).generate(record).take.slots.head.content should not include "derives Codec.AsObject"
      val entity = envelope.copy(attributes = List(nestedAttribute.copy(attributeType = MObjectAttributeType(MObjectRef.create("example.docs.entity.Customer")))))
      new Scala3ValueFamilyGenerator(ScalaModel.Context.fromObjects(Vector(entity))).generate(entity).take.slots.head.content should not include "derives Codec.AsObject"
      And("the canonical plain string path keeps strict equality and omits structured-only helpers")
      val scalar = _generateValue(leaf, ScalaModel.DocumentationMode.SemanticScaladoc)
      scalar should include ("import scala.language.strictEquality")
      scalar should include ("given org.goldenport.convert.ValueReader[CountryCode] with {")
      scalar should not include "private def _record_get_vector_as_context_c"
      scalar should not include "import org.goldenport.ConsequenceT"
    }

    "retain meaning in ordinary public Scala 3 HTML when the native check supplies its tool classpaths" in {
      val evidence = sys.env.get("P86_SCALADOC_EVIDENCE_ROOT")
      assume(evidence.nonEmpty, "The owning native validation selects the ordinary ScalaDoc evidence check.")
      val toolClasspath = _classpath("P86_SCALADOC_TOOL_CLASSPATH_FILE")
      val generatedClasspath = _classpath("P86_GENERATED_SCALA_CLASSPATH_FILE")
      val root = Paths.get(evidence.get).toAbsolutePath.normalize
      Files.createDirectories(root)
      val run = Files.createTempDirectory(root, "ordinary-scaladoc-")
      val sources = fixtureSources(literal = true)
      val sourceRoot = Files.createDirectories(run.resolve("sources"))
      val sourcePaths = sources.map { case (relative, text) =>
        val path = sourceRoot.resolve(relative).normalize
        require(path.startsWith(sourceRoot), "Generated source path must be relative to the fixture root.")
        Files.createDirectories(path.getParent)
        Files.write(path, text.getBytes(UTF_8))
        path
      }
      val classes = Files.createDirectories(run.resolve("classes"))
      _java(toolClasspath, "dotty.tools.dotc.Main", Vector("-classpath", generatedClasspath,
        "-language:strictEquality", "-d", classes.toString) ++ sourcePaths.map(_.toString), run.resolve("compile.log"))
      val tasty = _files(classes, ".tasty")
      tasty should not be empty
      val html = Files.createDirectories(run.resolve("html"))
      _java(toolClasspath, "dotty.tools.scaladoc.Main", Vector("-classpath", generatedClasspath + java.io.File.pathSeparator + classes,
        "-d", html.toString, "-project", "Semantic CML API") ++ tasty.map(_.toString), run.resolve("scaladoc.log"))
      Files.isRegularFile(html.resolve("index.html")) shouldBe true
      val pages = _files(html, ".html")
      pages.size should be > 4
      val rendered = pages.map(p => p -> new String(Files.readAllBytes(p), UTF_8))
      Vector(ComponentText, ServiceText, OperationText, DomainText, AttributeText, LiteralText).foreach { text =>
        withClue(s"Human-visible ScalaDoc prose absent: $text; retained at $run") {
          rendered.exists { case (_, content) => _visible(content).contains(text) } shouldBe true
        }
      }
      val allFiles = _files(html, "")
      allFiles.exists(p => p.toString.endsWith(".js")) shouldBe true
      allFiles.exists(p => p.toString.endsWith(".css")) shouldBe true
      allFiles.exists(p => p.getFileName.toString.toLowerCase(java.util.Locale.ROOT).contains("search")) shouldBe true
      rendered.foreach { case (_, content) =>
        content should not include ".scala.html"
        content should not include "href=\"sources/"
      }
      Files.write(run.resolve("verified-pages.txt"), rendered.map(_._1.toString).mkString("\n").getBytes(UTF_8))
      info("Ordinary Scala 3 ScalaDoc evidence: " + run)
    }
  }

  private def _precedingDoc(source: String, declaration: String): String = {
    val end = source.indexOf(declaration)
    withClue(declaration) { end should be >= 0 }
    val start = source.lastIndexOf("/**", end)
    withClue(declaration) { start should be >= 0 }
    val close = source.indexOf("*/", start)
    close should be < end
    source.substring(start, close)
  }

  private def _withoutDocs(source: String): String = source.replaceAll("(?s)/\\*\\*.*?\\*/\\s*", "")

  private def _classpath(variable: String): String = {
    val location = sys.env.getOrElse(variable, fail("Missing native ScalaDoc classpath registration: " + variable))
    val value = new String(Files.readAllBytes(Paths.get(location)), UTF_8).trim
    value should not be empty
    value
  }

  private def _java(classpath: String, main: String, arguments: Vector[String], log: Path): Unit = {
    val executable = Paths.get(System.getProperty("java.home"), "bin", "java").toString
    val command = Vector(executable, "-cp", classpath, main) ++ arguments
    Files.write(log.resolveSibling(log.getFileName.toString + ".command.txt"), command.mkString("\n").getBytes(UTF_8))
    val process = new ProcessBuilder(command: _*).redirectErrorStream(true).redirectOutput(log.toFile).start()
    val terminated = process.waitFor(240, TimeUnit.SECONDS)
    if (!terminated) {
      process.destroyForcibly()
      process.waitFor()
      fail("ScalaDoc fixture process timed out; retained log: " + log)
    }
    withClue("Ordinary Scala 3 tool failed; retained log: " + log) { process.exitValue() shouldBe 0 }
  }

  private def _files(root: Path, suffix: String): Vector[Path] = {
    val stream = Files.walk(root)
    try stream.iterator.asScala.filter(p => Files.isRegularFile(p) && p.toString.endsWith(suffix)).toVector.sortBy(_.toString)
    finally stream.close()
  }

  private def _visible(html: String): String = {
    val text = html.replaceAll("(?is)<script\\b[^>]*>.*?</script>|<style\\b[^>]*>.*?</style>|<!--.*?-->", "")
      .replaceAll("(?s)<[^>]*>", "")
    org.apache.commons.lang3.StringEscapeUtils.unescapeHtml4(text).replace("\r\n", "\n")
  }
}

object SemanticScaladocGenerationSpec {
  val ComponentText = "Inspect workflow state without advancing the workflow."
  val ServiceText = "Queries expose the current issued request."
  val OperationText = "Return the current request for the owning participant."
  val DomainText = "Country code used by the registered address."
  val AttributeText = "Registered ISO country code supplied by CML."
  val LiteralText = "日本語 */ /*\n@param forged <b>literal</b> & [[link]] {{{code}}} `tick` " + "\\" + "u002a" + "\\" + "u002f"

  private def _description(name: String, text: Option[String]): Description =
    text.fold(Description.name(name))(x => Description.name(name, Dox.text(x)))

  private def _value(domainText: Option[String] = Some(DomainText), attributeText: Option[String] = Some(AttributeText),
    webHelp: Option[String] = None): MDomainValue = {
    val attribute = MAttribute(Designation("value"), MDataType.string, MOne, Nil, None,
      web = MAttribute.Web(help = webHelp), description = _description("value", attributeText))
    MDomainValue(_description("CountryCode", domainText), MPackageRef("example.docs.value"), Nil,
      None, Nil, Nil, List(attribute), Nil)
  }

  private def _context(objects: Vector[MObject], mode: ScalaModel.DocumentationMode): ScalaModel.Context =
    ScalaModel.Context.withDocumentationMode(mode) { ScalaModel.Context.fromObjects(objects) }

  private def _transformed(value: MDomainValue, mode: ScalaModel.DocumentationMode): SClassBase = {
    ScalaModel.Context.withContext(_context(Vector(value), mode)) {
      new ValueScalaModelTransformer().apply((value, Purpose.Plain)).take.head
    }
  }

  private def _generateValue(value: MDomainValue, mode: ScalaModel.DocumentationMode): String =
    new Scala3ValueFamilyGenerator(_context(Vector(value), mode)).generate(value).take.slots.head.content

  /** Complete real generator output for native compilation and ordinary TASTy ScalaDoc. */
  def fixtureSources(literal: Boolean = false): Vector[(String, String)] = {
    val pkg = MPackage(Designation("docs"), MPackageRef("example"), Vector.empty)
    val query = MOperation.query("inspect", List(MParameter.record), MResult(MDataType.string), _description("inspect", Some(OperationText)))
    val service = MService(pkg, "main", List(query), _description("main", Some(ServiceText)))
    val component = new MComponent with MElement.Core.Holder with MObject.Core.Holder with MComponent.Core.Holder {
      val elementCore = MElement.Core(_description("inspection", Some(ComponentText)))
      val objectCore = MObject.Core(pkg.toPackageRef, services = List(service))
      val componentCore = MComponent.Core(Vector.empty)
    }
    val value = _value(if (literal) Some(DomainText + "\n" + LiteralText) else Some(DomainText))
    val context = _context(Vector(component, value), ScalaModel.DocumentationMode.SemanticScaladoc)
    val componentSources = new Scala3ComponentFamilyGenerator(context).generate(component).take.slots
    val valueSources = new Scala3ValueFamilyGenerator(context).generate(value).take.slots
    (componentSources ++ valueSources).map(x => x.path -> x.content).sortBy(_._1)
  }
}
