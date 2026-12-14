package org.openapitools.codegen.scala;

import io.swagger.parser.OpenAPIParser;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.parser.core.models.ParseOptions;
import org.openapitools.codegen.ClientOptInput;
import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.languages.ScalaSttp4JsoniterClientCodegen;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.function.Consumer;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import static org.openapitools.codegen.TestUtils.assertFileContains;
import static org.openapitools.codegen.TestUtils.assertFileNotContains;
import static org.testng.Assert.assertEquals;

/**
 * What the generator writes for features.yaml (OpenAPI 3.1), the spec of the
 * scala-sttp4-jsoniter-features samples, whose tests check the same code at runtime.
 */
public class ScalaSttp4JsoniterFeaturesTest {

    private static final String SPEC = "src/test/resources/3_1/scala/scala-sttp4-jsoniter/features.yaml";

    private Path generate() throws IOException {
        return generate(SPEC);
    }

    /** The codegen of the last generate call, to read what it warned of. */
    private ScalaSttp4JsoniterClientCodegen lastCodegen;

    private Path generate(String spec) throws IOException {
        return generate(spec, codegen -> { });
    }

    private Path generate(String spec, Consumer<ScalaSttp4JsoniterClientCodegen> options) throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser().readLocation(spec, null, new ParseOptions()).getOpenAPI();

        ScalaSttp4JsoniterClientCodegen codegen = new ScalaSttp4JsoniterClientCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        options.accept(codegen);
        lastCodegen = codegen;

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.API_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.API_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.SUPPORTING_FILES, "true");
        // on, as when every file is generated: the webhooks must still not be written
        generator.setGeneratorPropertyDefault(CodegenConstants.WEBHOOKS, "true");
        generator.opts(input).generate();

        return output.toPath().resolve("src/main/scala/org/openapitools/client");
    }

    @Test
    public void webhooksAreNotPartOfTheClient() throws IOException {
        Path client = generate();

        // the webhook has the operations' tag: written, it replaced FeaturesApi
        Path api = client.resolve("api/FeaturesApi.scala");
        assertFileContains(api, "def getThing(", "def upload(", "def sharedPathItem");
        assertFileNotContains(api, "thingChanged", "ThingChanged");
        try (Stream<Path> files = Files.list(client.resolve("api"))) {
            assertEquals(files.map(p -> p.getFileName().toString()).collect(Collectors.toList()),
                    List.of("FeaturesApi.scala"));
        }
    }

    @Test
    public void pathItemRefsAreResolved() throws IOException {
        assertFileContains(generate().resolve("api/FeaturesApi.scala"),
                "def sharedPathItem(using",
                "ParamEncoding.url(baseUrl, \"shared\")");
    }

    @Test
    public void serverVariablesTakeTheirDefaults() throws IOException {
        assertFileContains(generate().resolve("api/FeaturesApi.scala"), "def apply(baseUrl: String = \"http://localhost/v1\")");
    }

    @Test
    public void readmeTellsWhereAnApiKeyIsSent() throws IOException {
        // the client package is src/main/scala/org/openapitools/client in the project
        Path project = generate().resolve("../../../../../..").normalize();

        assertFileContains(project.resolve("README.md"),
                "- **API key parameter name**: X-API-Key\n    - **Location**: HTTP header",
                "- **API key parameter name**: api_key\n    - **Location**: URL query string",
                "- **API key parameter name**: session\n    - **Location**: HTTP cookie");
    }

    @Test
    public void securityRequirementsAreCheckedAtCompileTime() throws IOException {
        Path api = generate().resolve("api/FeaturesApi.scala");

        assertFileContains(api,
                "def getThing(id: Long)(using Auth <:< org.openapitools.client.core.Authorization.ApiKey)",
                // security: [] needs nothing
                "def publicInfo: sttp.client4.Request");
    }

    /** OpenAPI 3.1 applies an Encoding Object's style and explode to multipart bodies; 3.0 ignores them there. */
    @Test
    public void multipartStylesApplyFrom31() throws IOException {
        String spec = String.join("\n",
                "openapi: 3.1.0",
                "info: {title: styles, version: '1'}",
                "paths:",
                "  /multipart: {post: {tags: [styles], operationId: sendParts, requestBody: {content: {multipart/form-data: {",
                "    schema: {type: object, properties: {",
                "      tags: {type: array, items: {type: string}}, point: {$ref: '#/components/schemas/Point'}}},",
                "    encoding: {tags: {explode: false}, point: {style: deepObject}}}}}, responses: {'204': {description: ok}}}}",
                "  /form: {post: {tags: [styles], operationId: sendForm, requestBody: {content: {application/x-www-form-urlencoded: {",
                "    schema: {type: object, properties: {point: {$ref: '#/components/schemas/Point'}}},",
                "    encoding: {point: {explode: true}}}}}, responses: {'204': {description: ok}}}}",
                "components: {schemas: {Point: {type: object, properties: {x: {type: integer}}}}}");
        Path file = Files.createTempFile("styles", ".yaml");
        file.toFile().deleteOnExit();
        // explode: true on an object, not only on an array or a map
        String explodedField = "ParamEncoding.urlencoded(\"point\", point, FormStyleFormat.FORM, true)";

        Files.writeString(file, spec);
        assertFileContains(generate(file.toString()).resolve("api/StylesApi.scala"),
                "ParamEncoding.multipart(\"tags\", tags, FormStyleFormat.FORM, false).map((name, value) => multipart(name, value))",
                "ParamEncoding.multipart(\"point\", point, FormStyleFormat.DEEPOBJECT, false).map((name, value) => multipart(name, value))",
                explodedField);

        Files.writeString(file, spec.replace("3.1.0", "3.0.3"));
        assertFileContains(generate(file.toString()).resolve("api/StylesApi.scala"),
                "ParamEncoding.multipart(\"tags\", tags, FormStyleFormat.FORM, true).map((name, value) => multipart(name, value))",
                "point.map(value => multipart(\"point\", ParamEncoding.json(value)).contentType(sttp.model.MediaType.ApplicationJson))",
                explodedField);
    }

    @Test
    public void bodiesAreSentByMediaType() throws IOException {
        Path api = generate().resolve("api/FeaturesApi.scala");

        assertFileContains(api,
                // text is the body itself, not a JSON string
                "def renameThing(id: Long, body: String)",
                // no schema, or contentMediaType: bytes
                "def echoRaw(body: File)",
                "def uploadThingFile(id: Long, body: File)",
                // a download: the file is not created while the request is built
                ".response(asFile(temporaryDownloadFile()).mapWithMetadata(",
                // an optional body: no Content-Type either when it is None
                ".optionalBody(ref)((request, body) => request.contentType(\"application/json\").body(asJson(body)))",
                // an array or a map too: None is no body, an empty one is [] or {}
                "def optionalArrayBody(ref: Option[Seq[Ref]] = scala.None)",
                ".optionalBody(ref)((request, body) => request.contentType(\"application/json\").body(asJson(body)))",
                "def optionalMapBody(requestBody: Option[Map[String, String]] = scala.None)",
                ".optionalBody(requestBody)((request, body) => request.contentType(\"application/json\").body(asJson(body)))",
                // multipart: contentMediaType is a file, contentEncoding: base64 bytes
                "avatar: Option[File] = scala.None",
                "signature: Option[Array[Byte]] = scala.None",
                "avatar.map(multipartFile(\"avatar\", _))",
                // an array of objects, maps or arrays: a JSON part per item
                "refs.map(item => multipart(\"refs\", ParamEncoding.json(item)).contentType(sttp.model.MediaType.ApplicationJson))",
                "attributes.map(item => multipart(\"attributes\", ParamEncoding.json(item)).contentType(sttp.model.MediaType.ApplicationJson))",
                "grid.map(item => multipart(\"grid\", ParamEncoding.json(item)).contentType(sttp.model.MediaType.ApplicationJson))",
                // of single values: a text part per item; a union of primitives is one too
                "ParamEncoding.multipart(\"tags\", tags, FormStyleFormat.FORM, true).map((name, value) => multipart(name, value))",
                "ParamEncoding.multipart(\"code\", code, FormStyleFormat.FORM, true).map((name, value) => multipart(name, value))");
        // a text body is the text, not JSON-encoded
        assertFileContains(api, "      .contentType(\"text/plain\")\n"
                + "      .auth(authConfig, org.openapitools.client.core.ApiKeyLocation.HEADER, \"X-API-Key\")\n"
                + "      .body(body)\n");
        assertFileNotContains(api, ".fileBody(");
    }

    @Test
    public void responsesAreReadByMediaTypeAndStatus() throws IOException {
        Path api = generate().resolve("api/FeaturesApi.scala");

        assertFileContains(api,
                // a schema-less binary response is a download
                "def echoRaw(body: File)(using Auth <:< org.openapitools.client.core.Authorization.ApiKey): sttp.client4.Request[Either[ResponseException[String], File]]",
                // 200 is a Thing and 201 a Ref: only 200 is read as the method's Thing
                ".response(onlyForStatus(code => code == 200, asJson[Thing]))");
    }

    @Test
    public void openApi31TypesHaveAScalaType() throws IOException {
        Path models = generate().resolve("model");

        assertFileContains(models.resolve("Thing.scala"),
                "@named(\"note\") note: Option[String],",
                // a union of primitives is a Scala union, written where it is used
                "@named(\"either\") either: Option[String | Int] = scala.None",
                "@named(\"measure\") measure: Option[Int | Double] = scala.None",
                "@named(\"code\") code: Option[String | Long] = scala.None",
                // of string formats, enums (through references, flattened) and decimals
                "@named(\"stamp\") stamp: Option[OffsetDateTime | Int] = scala.None",
                "@named(\"moment\") moment: Option[String | Status | LocalDate | UUID] = scala.None",
                "@named(\"quote\") quote: Option[BigDecimal | String] = scala.None",
                "@named(\"href\") href: Option[URI | Boolean] = scala.None",
                // members of one Scala type are that type
                "@named(\"label\") label: Option[String] = scala.None",
                // unless JSON cannot tell its members apart; type "null" holds nothing to type
                "@named(\"encoded\") encoded: Option[io.circe.Json] = scala.None",
                "@named(\"nothing\") nothing: Option[io.circe.Json] = scala.None",
                // const is an enum of one value
                "@named(\"kind\") kind: Option[ThingEnums.Kind] = scala.None",
                "@stringified @named(\"amount\") amount: Option[BigDecimal] = scala.None",
                "@named(\"type\") `type`: Option[String] = scala.None");
        assertFileNotContains(models.resolve("Thing.scala"), "ModelNull", "ThingStamp");
        // a union has no model file of its own, named (Code) or inline
        assertFileContains(models.resolve("Thing.scala"), "import java.net.URI", "import java.util.UUID",
                "import java.time.LocalDate");
        for (String union : java.util.List.of("Code", "Moment", "Label", "ThingEither", "ThingMeasure",
                "ThingStamp", "PutCodeAltParameter")) {
            org.testng.Assert.assertFalse(Files.exists(models.resolve(union + ".scala")), union);
        }
        assertFileContains(models.resolve("Blob.scala"),
                "@named(\"data\") data: Option[Array[Byte]] = scala.None",
                "@named(\"legacy\") legacy: Option[Array[Byte]] = scala.None");
    }

    @Test
    public void eachUnionTypeHasOneCodec() throws IOException {
        Path jsonSupport = generate().resolve("core/JsonSupport.scala");

        assertFileContains(jsonSupport,
                // in the order a value is tried in, the same in every union, narrowest first: Int
                // before Double, a number before a string, a UUID, a date and an enum case
                // before a string; the fields keep the spec's order (String | Int)
                "given intOrDoubleCodec: JsonValueCodec[Int | Double] = PrimitiveUnionCodec[Int | Double](PrimitiveUnionCodec.int, PrimitiveUnionCodec.double)",
                "given intOrStringCodec: JsonValueCodec[Int | String] = PrimitiveUnionCodec[Int | String](PrimitiveUnionCodec.int, PrimitiveUnionCodec.string)",
                "given longOrStringCodec: JsonValueCodec[Long | String] = PrimitiveUnionCodec[Long | String](PrimitiveUnionCodec.long, PrimitiveUnionCodec.string)",
                "given uuidOrLocalDateOrStatusOrStringCodec: JsonValueCodec[UUID | LocalDate | Status | String] = "
                        + "PrimitiveUnionCodec[UUID | LocalDate | Status | String](PrimitiveUnionCodec.uuid, PrimitiveUnionCodec.localDate, "
                        + "PrimitiveUnionCodec.enumOf[Status](\"Status\", PrimitiveUnionCodec.stringStart), PrimitiveUnionCodec.string)",
                "given booleanOrUriCodec: JsonValueCodec[Boolean | URI] = PrimitiveUnionCodec[Boolean | URI](PrimitiveUnionCodec.boolean, PrimitiveUnionCodec.uri)",
                // the member types JsonSupport's java.time.* and model imports do not cover
                "import java.net.URI",
                "import java.util.UUID");
        // one codec per union type, however many schemas use it, and no derived one
        assertFileNotContains(jsonSupport, "= deriveJsonCodec[String | Long]", "JsonValueCodec[Code]");
    }

    @Test
    public void unionsAreParametersBodiesAndResponses() throws IOException {
        Path api = generate().resolve("api/FeaturesApi.scala");

        assertFileContains(api,
                "def putCode(code: String | Long, code2: String | Long, alt: Option[String | Int] = scala.None, "
                        + "moment: Option[String | Status | LocalDate | UUID] = scala.None)",
                // what the union's members need
                "import java.time.LocalDate",
                "import java.util.UUID",
                "import org.openapitools.client.model.Status",
                "ParamEncoding.path(\"code\", code, PathStyleFormat.SIMPLE, false)",
                ".body(asJson(code2))",
                ".response(asJson[String | Long])");
        // neither a union nor the model it was resolved into is imported
        assertFileNotContains(api, "import org.openapitools.client.model.String", "model.Code", "model.PutCodeAltParameter");
    }

    @Test
    public void aOneOfWithObjectsIsNotAUnion() throws IOException {
        Path api = generate("src/test/resources/3_0/echo_api.yaml").resolve("api/FormApi.scala");

        // the form's oneOf of two objects and a $ref keeps the fields of each member
        assertFileContains(api, "def testFormOneof(form1: Option[String] = scala.None, form2: Option[Int] = scala.None, "
                + "form3: Option[String] = scala.None, form4: Option[Boolean] = scala.None");
    }

    @Test
    public void aRequiredUnionIsNotAnOption() throws IOException {
        Path client = generate("src/test/resources/3_1/scala/scala-sttp4-jsoniter/required-union.yaml");

        assertFileContains(client.resolve("model/T.scala"),
                "@named(\"either\") either: String | Int,",
                // type: [string, integer, "null"]: null is None, the field is still sent
                "@named(\"eitherOrNull\") eitherOrNull: Option[String | Int],",
                "@named(\"optional\") optional: Option[String | Int] = scala.None,",
                "@named(\"optionalOrNull\") optionalOrNull: Option[String | Int] = scala.None,",
                // the same members in another order: written as listed, the same Scala type
                "@named(\"reversed\") reversed: Option[Int | String] = scala.None");
        // so one codec for both: two would be ambiguous givens
        assertFileContains(client.resolve("core/JsonSupport.scala"), "given tCodec: JsonValueCodec[T] = deriveJsonCodec",
                "given intOrStringCodec: JsonValueCodec[Int | String]");
        assertFileNotContains(client.resolve("core/JsonSupport.scala"), "stringOrIntCodec", "[String | Int]");
    }

    @Test
    public void unionMembersTheJsonCannotTellApartAreWarnedOf() throws IOException {
        generate("src/test/resources/3_1/scala/scala-sttp4-jsoniter/overlapping-union.yaml");
        List<String> warnings = lastCodegen.getUnionWarnings();

        org.testng.Assert.assertEquals(warnings, List.of(
                "Schema Measure (Float | Double): Float is never read, as Double reads every JSON number first. "
                        + "List one number format, or give the members different types.",
                "Schema Exact (BigDecimal | Double | Float): Double is never read, as BigDecimal reads every JSON number first. "
                        + "List one number format, or give the members different types.",
                "Schema Exact (BigDecimal | Double | Float): Float is never read, as BigDecimal reads every JSON number first. "
                        + "List one number format, or give the members different types.",
                "Schema Address (URI | String): JSON cannot tell a URI from a string: a string that is a valid URI "
                        + "(\"abc\" is one) is read as a URI, and only the others as a String."));
    }

    @Test
    public void unionsWithObjectsAreTypeAliases() throws IOException {
        Path client = generate();

        assertFileContains(client.resolve("model/Pet.scala"), "type Pet = Cat | Dog");
        assertFileNotContains(client.resolve("model/Pet.scala"), "case class", "import ");
        assertFileContains(client.resolve("model/Shape.scala"), "type Shape = Circle | Square");
        assertFileContains(client.resolve("model/DrawingParts.scala"), "type DrawingParts = String | Seq[DrawingPartsAnyOfInner]");
        assertFileContains(client.resolve("model/Drawing.scala"),
                "shape: Shape",
                "background: Option[DrawingBackground] = scala.None",
                // single values and arrays of them: written in place
                "title: Option[String | Seq[String]] = scala.None",
                // it contains itself, which a type alias cannot
                "anything: Option[io.circe.Json] = scala.None");
        assertFileContains(client.resolve("api/FeaturesApi.scala"),
                "def replacePet(pet: Pet, ids: Option[String | Seq[String]] = scala.None, filter: Option[ReplacePetFilterParameter] = scala.None, "
                        + "near: Option[ReplacePetNearParameter] = scala.None)",
                "Either[ResponseException[String], Pet]");
    }

    @Test
    public void propertiesNextToOneOfAreInEveryMember() throws IOException {
        Path model = generate().resolve("model");

        // the members are allOf the union's schema: they have its properties, not each other's
        assertFileContains(model.resolve("Animal.scala"), "type Animal = Cow | Hen");
        assertFileContains(model.resolve("Cow.scala"), "kind: String", "milk: Option[Int]");
        assertFileNotContains(model.resolve("Cow.scala"), "eggs");
        // the members do not have them: models with both
        assertFileContains(model.resolve("Placed.scala"), "type Placed = PlacedCircle | PlacedSquare");
        assertFileContains(model.resolve("PlacedCircle.scala"), "radius: Double", "x: Int");
        assertFileNotContains(model.resolve("Circle.scala"), "x: Int");
    }

    @Test
    public void unionCodecsTellTheMembersApart() throws IOException {
        assertFileContains(generate().resolve("core/JsonSupport.scala"),
                // the mapping's values, then the schemas' names
                "ObjectUnionCodec.Discriminator(\"petType\", Map(\"cat\" -> \"Cat\", \"dog\" -> \"Dog\", \"Cat\" -> \"Cat\", \"Dog\" -> \"Dog\"))",
                // the fields, where there is no discriminator
                "ObjectUnionCodec.objectOf[Square](\"Square\", squareCodec, required = Seq(\"side\"), optional = Seq(\"label\"))",
                // one the member does not declare
                "ObjectUnionCodec.objectOf[Circle](\"Circle\", circleCodec, required = Seq(\"radius\"), optional = Seq(), undeclaredTag = Some(\"shape\" -> \"round\"))",
                // a constant of each member
                "ObjectUnionCodec.Discriminator(\"type\", Map(\"text\" -> \"DrawingPartsAnyOfInnerOneOf\", \"image\" -> \"DrawingPartsAnyOfInnerOneOf1\"))");
        // Shape and DrawingBackground are the same type: two codecs would be ambiguous
        assertFileNotContains(generate().resolve("core/JsonSupport.scala"), "drawingBackgroundCodec");
    }

    /** A spec with these schemas, each a line of YAML, and no operations. */
    private Path generateSchemas(String... schemas) throws IOException {
        return generateSchemas("3.1.0", codegen -> { }, schemas);
    }

    private Path generateSchemas(String version, Consumer<ScalaSttp4JsoniterClientCodegen> options, String... schemas)
            throws IOException {
        Path file = Files.createTempFile("schemas", ".yaml");
        file.toFile().deleteOnExit();
        Files.writeString(file, "openapi: " + version + "\ninfo: {title: schemas, version: '1'}\npaths: {}\ncomponents:\n  schemas:\n    "
                + String.join("\n    ", schemas));
        return generate(file.toString(), options);
    }

    @Test
    public void unionsOfOpenApi30AreThoseOf31() throws IOException {
        String[] common = {
                "Cat: {type: object, required: [type], properties: {type: {type: string}}}",
                "Dog: {type: object, required: [type], properties: {type: {type: string}}}",
                "Pet: {oneOf: [{$ref: '#/components/schemas/Cat'}, {$ref: '#/components/schemas/Dog'}], "
                        + "discriminator: {propertyName: type, mapping: {cat: '#/components/schemas/Cat'}}}",
                "Text: {anyOf: [{type: string}, {type: array, items: {type: string}}]}"};
        String holder = "Holder: {type: object, required: [pet, text], properties: {"
                + "pet: {$ref: '#/components/schemas/Pet'}, text: {$ref: '#/components/schemas/Text'}, choice: {%s}}}";
        String members = "oneOf: [{$ref: '#/components/schemas/Cat'}, {$ref: '#/components/schemas/Dog'}%s]";
        List<String> schemas = new ArrayList<>(List.of(common));
        schemas.add(String.format(Locale.ROOT, holder, "nullable: true, " + String.format(Locale.ROOT, members, "")));
        Path from30 = generateSchemas("3.0.3", codegen -> { }, schemas.toArray(new String[0]));
        schemas.set(4, String.format(Locale.ROOT, holder, String.format(Locale.ROOT, members, ", {type: 'null'}")));
        Path from31 = generateSchemas("3.1.0", codegen -> { }, schemas.toArray(new String[0]));

        for (String file : List.of("model/Pet.scala", "model/Holder.scala", "core/JsonSupport.scala")) {
            assertEquals(Files.readString(from30.resolve(file)), Files.readString(from31.resolve(file)), file);
        }
        assertFileContains(from30.resolve("model/Holder.scala"), "pet: Pet", "text: String | Seq[String]",
                "choice: Option[HolderChoice] = scala.None");
    }

    /** DefaultCodegen gives all parameters of one schema the same vendorExtensions map. */
    @Test
    public void aStyleOfOneFieldIsNotOfAnotherOfTheSameSchema() throws IOException {
        String form = "  /%1$s: {post: {tags: [shared], operationId: %1$s, requestBody: {content: {%2$s: {"
                + "schema: {type: object, properties: {point: {$ref: '#/components/schemas/Point'}}}%3$s}}}, responses: {'204': {description: ok}}}}";
        Path file = Files.createTempFile("shared", ".yaml");
        file.toFile().deleteOnExit();
        Files.writeString(file, String.join("\n",
                "openapi: 3.1.0",
                "info: {title: shared, version: '1'}",
                "paths:",
                String.format(Locale.ROOT, form, "styled", "multipart/form-data", ", encoding: {point: {style: deepObject}}"),
                String.format(Locale.ROOT, form, "plain", "multipart/form-data", ""),
                "components: {schemas: {Point: {type: object, x-note: shared, properties: {x: {type: integer}}}}}"));

        assertFileContains(generate(file.toString()).resolve("api/SharedApi.scala"),
                "ParamEncoding.multipart(\"point\", point, FormStyleFormat.DEEPOBJECT, false).map((name, value) => multipart(name, value))",
                "point.map(value => multipart(\"point\", ParamEncoding.json(value)).contentType(sttp.model.MediaType.ApplicationJson))");
    }

    @Test
    public void unionsFollowTheNamingOptions() throws IOException {
        String[] schemas = {
                "Cat: {type: object, required: [type], properties: {type: {type: string}}}",
                "Dog: {type: object, required: [type], properties: {type: {type: string}}}",
                "Pet: {oneOf: [{$ref: '#/components/schemas/Cat'}, {$ref: '#/components/schemas/Dog'}, "
                        + "{type: object, additionalProperties: {type: string}}], discriminator: {propertyName: type, mapping: {cat: Cat}}}"};

        Path named = generateSchemas("3.1.0", codegen -> {
            codegen.setModelNamePrefix("My");
            codegen.setModelNameSuffix("Dto");
        }, schemas);
        // the names of the models, but not of a Map, nor the discriminator's values
        assertFileContains(named.resolve("model/MyPetDto.scala"), "type MyPetDto = MyCatDto | MyDogDto | Map[String, String]");
        assertFileContains(named.resolve("core/JsonSupport.scala"),
                "Map(\"cat\" -> \"MyCatDto\", \"Cat\" -> \"MyCatDto\", \"Dog\" -> \"MyDogDto\")");

        // a class of the user's own for a member: imported where the union and its codec are
        Path mapped = generateSchemas("3.1.0", codegen -> {
            codegen.schemaMapping().put("Cat", "Cat");
            codegen.importMapping().put("Cat", "com.example.Cat");
        }, schemas);
        assertFileContains(mapped.resolve("model/Pet.scala"), "import com.example.Cat", "type Pet = Cat | Dog | Map[String, String]");
        assertFileContains(mapped.resolve("core/JsonSupport.scala"), "import com.example.Cat", "ObjectUnionCodec.objectOf[Cat](");
    }

    @Test
    public void unionsOfTheSameMembersShareACodecWithBothDiscriminators() throws IOException {
        Path client = generateSchemas(
                "Cat: {type: object, required: [type, sound], properties: {type: {type: string}, sound: {type: string}}}",
                "Dog: {type: object, required: [type, sound], properties: {type: {type: string}, sound: {type: string}}}",
                "Pet: {oneOf: [{$ref: '#/components/schemas/Cat'}, {$ref: '#/components/schemas/Dog'}], "
                        + "discriminator: {propertyName: type, mapping: {cat: Cat}}}",
                "Noise: {oneOf: [{$ref: '#/components/schemas/Dog'}, {$ref: '#/components/schemas/Cat'}], "
                        + "discriminator: {propertyName: sound, mapping: {meow: Cat, woof: Dog}}}",
                // the same property, with another value for a member
                "Kitten: {oneOf: [{$ref: '#/components/schemas/Cat'}, {$ref: '#/components/schemas/Dog'}], "
                        + "discriminator: {propertyName: type, mapping: {kitten: Cat}}}");

        assertFileContains(client.resolve("model/Pet.scala"), "type Pet = Cat | Dog");
        assertFileContains(client.resolve("model/Noise.scala"), "type Noise = Dog | Cat");
        Path codecs = client.resolve("core/JsonSupport.scala");
        assertFileContains(codecs, "given petCodec: JsonValueCodec[Pet]",
                "discriminators = Seq("
                        + "ObjectUnionCodec.Discriminator(\"type\", Map(\"cat\" -> \"Cat\", \"Cat\" -> \"Cat\", \"Dog\" -> \"Dog\", \"kitten\" -> \"Cat\")), "
                        + "ObjectUnionCodec.Discriminator(\"sound\", Map(\"meow\" -> \"Cat\", \"woof\" -> \"Dog\", \"Dog\" -> \"Dog\", \"Cat\" -> \"Cat\")))");
        // Cat | Dog and Dog | Cat are one Scala type: more givens would be ambiguous
        assertFileNotContains(codecs, "noiseCodec", "kittenCodec");
    }

    @Test
    public void allOfAUnionWithItsOwnPropertiesIsAUnion() throws IOException {
        Path model = generate().resolve("model");

        assertFileContains(model.resolve("Herded.scala"), "type Herded = HerdedCow | HerdedHen");
        assertFileContains(model.resolve("HerdedCow.scala"), "kind: String", "milk: Option[Int]", "herd: String");
        assertFileNotContains(model.resolve("HerdedCow.scala"), "eggs");
        // the union it is made of, and its members, are as they were
        assertFileContains(model.resolve("Animal.scala"), "type Animal = Cow | Hen");
        assertFileNotContains(model.resolve("Cow.scala"), "herd");
    }

    @Test
    public void unionsWithAMemberThatHasNoCodecAreAnyJson() throws IOException {
        Path client = generateSchemas(
                "Circle: {type: object, properties: {radius: {type: number}}}",
                // bytes as base64 look like any string
                "WithBytes: {oneOf: [{$ref: '#/components/schemas/Circle'}, {type: string, format: byte}]}",
                "WithFiles: {oneOf: [{$ref: '#/components/schemas/Circle'}, {type: array, items: {type: string, format: binary}}]}",
                // numbers in JSON strings: only the annotation of a field says so
                "WithAmounts: {oneOf: [{type: string}, {type: array, items: {type: string, format: decimal}}]}",
                "Holder: {type: object, properties: {bytes: {$ref: '#/components/schemas/WithBytes'}, "
                        + "files: {$ref: '#/components/schemas/WithFiles'}, amounts: {$ref: '#/components/schemas/WithAmounts'}}}");

        assertFileContains(client.resolve("model/Holder.scala"), "bytes: Option[io.circe.Json]",
                "files: Option[io.circe.Json]", "amounts: Option[io.circe.Json]");
        String reason = ": it has a member that JSON does not tell from the others, or with no Scala type. It is generated as any JSON value.";
        assertEquals(lastCodegen.getUnionWarnings(),
                List.of("Schema WithBytes" + reason, "Schema WithFiles" + reason, "Schema WithAmounts" + reason));
    }

    @Test
    public void aModelNamedLikeAFileIsNotOne() throws IOException {
        Path model = generateSchemas(
                "ProfileFile: {type: object, required: [url], properties: {url: {type: string}}}",
                "Avatar: {oneOf: [{type: string}, {type: array, items: {$ref: '#/components/schemas/ProfileFile'}}]}",
                "Holder: {type: object, properties: {avatar: {$ref: '#/components/schemas/Avatar'}}}").resolve("model");

        assertFileContains(model.resolve("Avatar.scala"), "type Avatar = String | Seq[ProfileFile]");
        assertFileContains(model.resolve("Holder.scala"), "avatar: Option[Avatar]");
        assertEquals(lastCodegen.getUnionWarnings(), List.of());
    }

    @Test
    public void itemsThatCanBeNullAreOptions() throws IOException {
        // nullable: true in 3.0, written in the items or in the schema they refer to
        Path from30 = generateSchemas("3.0.3", codegen -> { },
                "Color: {type: string, nullable: true, enum: [red, null]}",
                "Holder: {type: object, properties: {strings: {type: array, items: {type: string, nullable: true}}, "
                        + "colors: {type: array, items: {$ref: '#/components/schemas/Color'}}, "
                        + "free: {type: array, items: {type: object, nullable: true}}, "
                        + "map: {type: object, additionalProperties: {type: array, items: {type: integer, nullable: true}}}}}");

        assertFileContains(from30.resolve("model/Holder.scala"),
                "strings: Option[Seq[Option[String]]]",
                "colors: Option[Seq[Option[Color]]]",
                // JSON has a null of its own
                "free: Option[Seq[io.circe.Json]]",
                "map: Option[Map[String, Seq[Option[Int]]]]");
    }

    @Test
    public void aUnionWithAMemberThatCanBeNullIsAnOption() throws IOException {
        Path client = generateSchemas(
                "Coupon: {type: object, required: [code], properties: {code: {type: integer}}}",
                "Note: {type: [string, 'null']}",
                "MemberNull: {oneOf: [{type: [string, 'null']}, {$ref: '#/components/schemas/Coupon'}]}",
                "Holder: {type: object, required: [ref, inline, alias, nested, own, never, items, single], properties: {"
                        + "ref: {$ref: '#/components/schemas/MemberNull'}, "
                        + "inline: {oneOf: [{type: [string, 'null']}, {$ref: '#/components/schemas/Coupon'}]}, "
                        + "alias: {oneOf: [{$ref: '#/components/schemas/Note'}, {$ref: '#/components/schemas/Coupon'}]}, "
                        + "nested: {anyOf: [{$ref: '#/components/schemas/MemberNull'}, {type: integer}]}, "
                        + "own: {oneOf: [{type: string}, {$ref: '#/components/schemas/Coupon'}, {type: 'null'}]}, "
                        + "never: {oneOf: [{type: string}, {$ref: '#/components/schemas/Coupon'}]}, "
                        + "items: {type: array, items: {$ref: '#/components/schemas/MemberNull'}}, "
                        + "single: {oneOf: [{type: [string, 'null']}, {type: integer}]}}}");

        assertFileContains(client.resolve("model/MemberNull.scala"), "type MemberNull = String | Coupon");
        assertFileContains(client.resolve("model/Holder.scala"),
                "ref: Option[MemberNull],", "inline: Option[HolderInline],", "alias: Option[HolderAlias],",
                "nested: Option[HolderNested],", "own: Option[HolderOwn],", "never: HolderNever,",
                "items: Seq[Option[MemberNull]],", "single: Option[String | Int]");
    }

    @Test
    public void aUnionWithAMemberOfNoTypeIsAnyJson() throws IOException {
        Path client = generateSchemas(
                "Coupon: {type: object, required: [code], properties: {code: {type: integer}}}",
                "WithObject: {oneOf: [{description: anything}, {$ref: '#/components/schemas/Coupon'}]}",
                "WithString: {anyOf: [{type: string}, {description: anything}]}",
                "Holder: {type: object, properties: {o: {$ref: '#/components/schemas/WithObject'}, s: {$ref: '#/components/schemas/WithString'}}}");

        assertFileContains(client.resolve("model/Holder.scala"), "o: Option[io.circe.Json]", "s: Option[io.circe.Json]");
    }

    @Test
    public void unionsThatJsonDoesNotTellApartAreWarnedOf() throws IOException {
        Path model = generateSchemas(
                "A: {type: object, properties: {id: {type: string}}}",
                "B: {type: object, properties: {id: {type: string}}}",
                "Alike: {oneOf: [{$ref: '#/components/schemas/A'}, {$ref: '#/components/schemas/B'}]}",
                "Arrays: {oneOf: [{type: array, items: {type: string}}, {type: array, items: {type: integer}}]}",
                "Holder: {type: object, properties: {arrays: {$ref: '#/components/schemas/Arrays'}}}").resolve("model");

        assertFileContains(model.resolve("Holder.scala"), "arrays: Option[io.circe.Json] = scala.None");
        assertEquals(lastCodegen.getUnionWarnings(), List.of(
                "Schema Alike: JSON cannot tell B from A, which have the same fields: it is read as A. "
                        + "Add a discriminator to the schema.",
                "Schema Arrays: JSON does not tell Seq[String] from Seq[Int]. It is generated as any JSON value."));
    }

    @Test
    public void bytesAreBase64InJson() throws IOException {
        assertFileContains(generate().resolve("core/AdditionalTypeSerializers.scala"),
                "implicit final lazy val ByteArrayCodec: JsonValueCodec[Array[Byte]]",
                "in.readBase64AsBytes(default)",
                "out.writeBase64Val(x, true)");
    }
}
