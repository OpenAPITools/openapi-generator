package org.openapitools.codegen.kotlin;

import io.swagger.parser.OpenAPIParser;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.parser.core.models.ParseOptions;
import org.jetbrains.annotations.NotNull;
import org.openapitools.codegen.ClientOptInput;
import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.languages.KotlinClientCodegen;
import org.openapitools.codegen.languages.features.CXFServerFeatures;
import org.testng.Assert;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

import static org.openapitools.codegen.TestUtils.assertFileContains;
import static org.openapitools.codegen.TestUtils.assertFileNotContains;

public class KotlinClientCodegenApiTest {

    @DataProvider(name = "clientLibraries")
    public Object[][] pathResponses() {
        return new Object[][]{
                {ClientLibrary.JVM_KTOR},
                {ClientLibrary.JVM_OKHTTP4},
                {ClientLibrary.JVM_SPRING_WEBCLIENT},
                {ClientLibrary.JVM_SPRING_RESTCLIENT},
                {ClientLibrary.JVM_RETROFIT2},
                {ClientLibrary.MULTIPLATFORM},
                {ClientLibrary.JVM_VOLLEY},
                {ClientLibrary.JVM_VERTX}
        };
    }

    @Test(dataProvider = "clientLibraries")
    void testPathVariableIsNotEscaped_19930(ClientLibrary library) throws IOException {

        OpenAPI openAPI = readOpenAPI("src/test/resources/3_0/kotlin/issue19930-path-escaping.json");

        KotlinClientCodegen codegen = createCodegen(library);

        String outputPath = codegen.getOutputDir().replace('\\', '/');
        ClientOptInput input = createClientOptInput(openAPI, codegen);

        DefaultGenerator generator = new DefaultGenerator();

        enableOnlyApiGeneration(generator);

        generator.opts(input).generate();

        System.out.println(outputPath);

        assertFileContains(Paths.get(outputPath + "/src/" + library.getSourceRoot() + "/org/openapitools/client/apis/ArticleApi.kt"), "article('{Id}')");
    }

    @DataProvider(name = "useResponseAsReturnType")
    public static Object[][] useResponseAsReturnTypeTestData() {
        return new Object[][]{
                {null, "Response<Pet>", ": Response<Unit>"},
                {true, "Response<Pet>", ": Response<Unit>"},
                {false, "Pet", ""},
                {"false", "Pet", ""}};
    }

    @DataProvider(name = "librariesWithDateQueryHelper")
    public static Object[][] librariesWithDateQueryHelper() {
        return new Object[][]{
                {ClientLibrary.JVM_OKHTTP4},
                {ClientLibrary.JVM_SPRING_WEBCLIENT},
                {ClientLibrary.JVM_SPRING_RESTCLIENT},
                {ClientLibrary.JVM_VERTX}
        };
    }

    @Test
    public void testVolleyParameterDefaults() throws IOException {
        File api = generateParameterDefaultsApi(ClientLibrary.JVM_VOLLEY);
        assertFileContains(api.toPath(),
                "pi0: kotlin.Int = 10,",
                "pi1: kotlin.Int,",
                "pn0: java.math.BigDecimal = java.math.BigDecimal(\"10.0\"),",
                "pn1: java.math.BigDecimal,",
                "qi0: kotlin.Int? = 10,",
                "qi1: kotlin.Int = 71,",
                "qi2: kotlin.Int? = null,",
                "qi3: kotlin.Int,",
                "qn0: java.math.BigDecimal? = java.math.BigDecimal(\"10.0\"),",
                "qn1: java.math.BigDecimal = java.math.BigDecimal(\"71.0\"),",
                "qn2: java.math.BigDecimal? = null,",
                "qn3: java.math.BigDecimal,",
                "hi0: kotlin.Int? = 10,",
                "hi1: kotlin.Int = 71,",
                "hi2: kotlin.Int? = null,",
                "hi3: kotlin.Int,",
                "hn0: java.math.BigDecimal? = java.math.BigDecimal(\"10.0\"),",
                "hn1: java.math.BigDecimal = java.math.BigDecimal(\"71.0\"),",
                "hn2: java.math.BigDecimal? = null,",
                "hn3: java.math.BigDecimal,",
                "fi0: kotlin.Int? = 10,",
                "fi1: kotlin.Int = 71,",
                "fi2: kotlin.Int? = null,",
                "fi3: kotlin.Int,",
                "fn0: java.math.BigDecimal? = java.math.BigDecimal(\"10.0\"),",
                "fn1: java.math.BigDecimal = java.math.BigDecimal(\"71.0\"),",
                "fn2: java.math.BigDecimal? = null)",
                "fn3: java.math.BigDecimal,",
                "fn4: kotlin.collections.List<kotlin.String>,");
    }

    @Test
    public void testRetrofitParameterDefaults() throws IOException {
        File api = generateParameterDefaultsApi(ClientLibrary.JVM_RETROFIT2);
        assertFileContains(api.toPath(),
                "@Path(\"pi0\") pi0: kotlin.Int = 10,",
                "@Path(\"pi1\") pi1: kotlin.Int,",
                "@Path(\"pn0\") pn0: java.math.BigDecimal = java.math.BigDecimal(\"10.0\"),",
                "@Path(\"pn1\") pn1: java.math.BigDecimal,",
                "@Query(\"qi0\") qi0: kotlin.Int? = 10,",
                "@Query(\"qi1\") qi1: kotlin.Int = 71,",
                "@Query(\"qi2\") qi2: kotlin.Int? = null,",
                "@Query(\"qi3\") qi3: kotlin.Int,",
                "@Query(\"qn0\") qn0: java.math.BigDecimal? = java.math.BigDecimal(\"10.0\"),",
                "@Query(\"qn1\") qn1: java.math.BigDecimal = java.math.BigDecimal(\"71.0\"),",
                "@Query(\"qn2\") qn2: java.math.BigDecimal? = null,",
                "@Query(\"qn3\") qn3: java.math.BigDecimal,",
                "@Header(\"hi0\") hi0: kotlin.Int? = 10,",
                "@Header(\"hi1\") hi1: kotlin.Int = 71,",
                "@Header(\"hi2\") hi2: kotlin.Int? = null,",
                "@Header(\"hi3\") hi3: kotlin.Int,",
                "@Header(\"hn0\") hn0: java.math.BigDecimal? = java.math.BigDecimal(\"10.0\"),",
                "@Header(\"hn1\") hn1: java.math.BigDecimal = java.math.BigDecimal(\"71.0\"),",
                "@Header(\"hn2\") hn2: java.math.BigDecimal? = null,",
                "@Header(\"hn3\") hn3: java.math.BigDecimal,",
                "@Part(\"fi0\") fi0: kotlin.Int? = 10,",
                "@Part(\"fi1\") fi1: kotlin.Int = 71,",
                "@Part(\"fi2\") fi2: kotlin.Int? = null,",
                "@Part(\"fi3\") fi3: kotlin.Int,",
                "@Part(\"fn0\") fn0: java.math.BigDecimal? = java.math.BigDecimal(\"10.0\"),",
                "@Part(\"fn1\") fn1: java.math.BigDecimal = java.math.BigDecimal(\"71.0\"),",
                "@Part(\"fn2\") fn2: java.math.BigDecimal? = null)",
                "@Part(\"fn3\") fn3: java.math.BigDecimal,",
                "@Part(\"fn4\") fn4: kotlin.collections.List<kotlin.String>,");
    }

    @Test
    public void testRetrofitExplodedQueryParameterDefaults() throws IOException {
        OpenAPI openAPI = readOpenAPI("src/test/resources/3_0/query-param-form.yaml");
        KotlinClientCodegen codegen = createCodegen(ClientLibrary.JVM_RETROFIT2);
        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);

        List<File> files = generator.opts(createClientOptInput(openAPI, codegen)).generate();
        File api = files.stream().filter(file -> file.getName().equals("DefaultApi.kt")).findAny().orElseThrow();

        assertFileContains(api.toPath(),
                "@Query(\"optionalNumber\") optionalNumber: java.math.BigDecimal? = java.math.BigDecimal(\"10\"),",
                "@Query(\"requiredNumber\") requiredNumber: java.math.BigDecimal = java.math.BigDecimal(\"71\"),",
                "@Query(\"optionalString\") optionalString: kotlin.String? = \"sample\",",
                "@Query(\"requiredString\") requiredString: kotlin.String,",
                "@Query(\"optionalInteger\") optionalInteger: kotlin.Int? = null");
        Assert.assertTrue(Files.readString(api.toPath()).contains("optionalString: kotlin.String? = \"sample\","));
    }

    @Test(dataProvider = "useResponseAsReturnType")
    public void testUseResponseAsReturnType(Object useResponseAsReturnType, String expectedResponse, String expectedUnitResponse) throws IOException {
        OpenAPI openAPI = readOpenAPI("3_0/kotlin/petstore.yaml");

        KotlinClientCodegen codegen = createCodegen(ClientLibrary.JVM_RETROFIT2);
        codegen.additionalProperties().put(KotlinClientCodegen.USE_COROUTINES, "true");
        if (useResponseAsReturnType != null) {
            codegen.additionalProperties().put(KotlinClientCodegen.USE_RESPONSE_AS_RETURN_TYPE, useResponseAsReturnType);
        }

        ClientOptInput input = createClientOptInput(openAPI, codegen);

        DefaultGenerator generator = new DefaultGenerator();

        enableOnlyApiGeneration(generator);

        List<File> files = generator.opts(input).generate();
        File petApi = files.stream().filter(file -> file.getName().equals("PetApi.kt")).findAny().orElseThrow();
        List<String> lines = Files.readAllLines(petApi.toPath()).stream().map(String::trim).collect(Collectors.toList());
        assertFileContainsLine(lines, "suspend fun addPet(@Body pet: Pet): " + expectedResponse);
        assertFileContainsLine(lines, "suspend fun deletePet(@Path(\"petId\") petId: kotlin.Long, @Header(\"api_key\") apiKey: kotlin.String? = null)" + expectedUnitResponse);
    }

    // jvm-vertx populated a `form` MultiMap for form params but dispatched the
    // request via `.send()` only -- the form body was silently dropped. The
    // form must be sent: sendForm for urlencoded, sendMultipartForm (with a
    // MultipartForm + binaryFileUpload for file params) for multipart.
    @Test
    public void testJvmVertxFormBodyIsSent() throws IOException {
        OpenAPI openAPI = readOpenAPI("src/test/resources/3_0/kotlin/kotlin-vertx-form-send.yaml");

        KotlinClientCodegen codegen = createCodegen(ClientLibrary.JVM_VERTX);
        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);

        List<File> files = generator.opts(createClientOptInput(openAPI, codegen)).generate();
        File defaultApi = files.stream().filter(file -> file.getName().equals("DefaultApi.kt")).findAny().orElseThrow();

        String content = new String(Files.readAllBytes(defaultApi.toPath()), StandardCharsets.UTF_8);
        String submitForm = generatedMethod(content, "submitFormWithHttpInfo");
        String submitCharsetForm = generatedMethod(content, "submitCharsetFormWithHttpInfo");
        String uploadFile = generatedMethod(content, "uploadFileWithHttpInfo");

        // the populated form must reach the wire, each dispatch inside its own
        // operation: urlencoded via sendForm, multipart via sendMultipartForm
        Assert.assertTrue(submitForm.contains(".sendForm(form)"), "submitForm must send the urlencoded form");
        Assert.assertFalse(submitForm.contains(".sendMultipartForm(form)"), "submitForm must not send a multipart form");
        Assert.assertTrue(submitCharsetForm.contains(".sendForm(form)"), "submitCharsetForm must send the urlencoded form");
        Assert.assertFalse(submitCharsetForm.contains(".sendMultipartForm(form)"), "submitCharsetForm must not send a multipart form");
        Assert.assertTrue(uploadFile.contains(".sendMultipartForm(form)"), "uploadFile must send the multipart form");
        Assert.assertFalse(uploadFile.contains(".sendForm(form)"), "uploadFile must not send a urlencoded form");

        // multipart: a MultipartForm, file content (not a path string), and
        // urlencoded arrays as individual entries rather than a toString blob
        Assert.assertTrue(uploadFile.contains("io.vertx.ext.web.multipart.MultipartForm.create()"));
        Assert.assertTrue(uploadFile.contains("form.binaryFileUpload(\"myFile\", it.name, it.absolutePath, \"image/jpeg\")"),
                "the encoding-declared contentType must reach binaryFileUpload");
        Assert.assertFalse(uploadFile.contains("form.add(\"myFile\""));

        // sendForm()/sendMultipartForm() set Content-Type themselves; emitting
        // putHeader("Content-Type", ...) on a form operation makes Vert.x 5.1.5
        // throw IllegalStateException for media types with parameters such as
        // "application/x-www-form-urlencoded; charset=UTF-8"
        Assert.assertFalse(submitForm.contains("putHeader(\"Content-Type\""));
        Assert.assertFalse(submitCharsetForm.contains("putHeader(\"Content-Type\""));
        Assert.assertFalse(uploadFile.contains("putHeader(\"Content-Type\""));
        // the charset-parametrized operation is still generated as a form
        Assert.assertTrue(submitCharsetForm.contains("form.add(\"token\""));

        // urlencoded array: serialized via toMultiValue per collectionFormat
        // (the default "csv" joins into a single entry)
        Assert.assertTrue(submitForm.contains("form.add(\"tags\", toMultiValue(it.toList(), \"csv\"))"));
        // urlencoded enum array: the enum .value goes on the wire, not the
        // enum constant's toString()
        Assert.assertTrue(submitForm.contains("form.add(\"statuses\", toMultiValue(it.map { e -> e.value }, \"csv\"))"));
        // multipart array: each item from toMultiValue becomes a form attribute
        Assert.assertTrue(uploadFile.contains("toMultiValue(it.toList(), \"csv\").forEach { form.attribute(\"labels\", it) }"));
        // multipart enum array: same .value handling as the urlencoded array
        Assert.assertTrue(uploadFile.contains("toMultiValue(it.map { e -> e.value }, \"csv\").forEach { form.attribute(\"priorities\", it) }"));
    }

    // With mapFileBinaryToByteArray=true a file form parameter arrives as a
    // ByteArray -- it.name/it.absolutePath do not exist. The bytes go into the
    // multipart body via the Buffer-based binaryFileUpload overload.
    @Test
    public void testJvmVertxFormFileByteArray() throws IOException {
        OpenAPI openAPI = readOpenAPI("src/test/resources/3_0/kotlin/kotlin-vertx-form-send.yaml");

        KotlinClientCodegen codegen = createCodegen(ClientLibrary.JVM_VERTX);
        codegen.additionalProperties().put(KotlinClientCodegen.MAP_FILE_BINARY_TO_BYTE_ARRAY, true);
        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);

        List<File> files = generator.opts(createClientOptInput(openAPI, codegen)).generate();
        File defaultApi = files.stream().filter(file -> file.getName().equals("DefaultApi.kt")).findAny().orElseThrow();

        String content = new String(Files.readAllBytes(defaultApi.toPath()), StandardCharsets.UTF_8);
        String uploadFile = generatedMethod(content, "uploadFileWithHttpInfo");
        Assert.assertTrue(uploadFile.contains("myFile: kotlin.ByteArray"));
        Assert.assertTrue(uploadFile.contains("form.binaryFileUpload(\"myFile\", \"myFile\", Buffer.buffer(it), \"image/jpeg\")"),
                "ByteArray file params must be uploaded via the Buffer-based binaryFileUpload");
        Assert.assertFalse(uploadFile.contains("it.absolutePath"));
    }

    // returns the source of `fun <methodName>(...)` up to its closing brace so
    // assertions can be scoped to a single generated operation
    private static String generatedMethod(String fileContent, String methodName) {
        int start = fileContent.indexOf("fun " + methodName + "(");
        Assert.assertTrue(start >= 0, "generated method not found: " + methodName);
        int end = fileContent.indexOf("\n    }", start);
        Assert.assertTrue(end > start, "generated method body not terminated: " + methodName);
        return fileContent.substring(start, end);
    }

    @Test
    public void testRetrofit2DeleteWithBodyUsesHttpAnnotation_25454() throws IOException {
        OpenAPI openAPI = readOpenAPI("src/test/resources/3_0/kotlin/issue25454-delete-with-body.yaml");

        KotlinClientCodegen codegen = createCodegen(ClientLibrary.JVM_RETROFIT2);

        ClientOptInput input = createClientOptInput(openAPI, codegen);

        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);

        List<File> files = generator.opts(input).generate();
        File defaultApi = files.stream().filter(file -> file.getName().equals("DefaultApi.kt")).findAny().orElseThrow();
        List<String> lines = Files.readAllLines(defaultApi.toPath()).stream().map(String::trim).collect(Collectors.toList());

        // Retrofit rejects @Body, @FormUrlEncoded and @Multipart on @DELETE, so these need @HTTP with hasBody
        assertFileContainsLine(lines, "@HTTP(method = \"DELETE\", path = \"items\", hasBody = true)");
        assertFileContainsLine(lines, "@HTTP(method = \"DELETE\", path = \"items/form\", hasBody = true)");
        // operations without a body, and methods that allow a body, keep the short annotation
        assertFileContainsLine(lines, "@DELETE(\"items/{id}\")");
        assertFileContainsLine(lines, "@POST(\"items\")");
    }

    @Test
    public void testOptionalParamsHaveDefaultNullJvmKtor() throws IOException {
        OpenAPI openAPI = readOpenAPI("3_0/kotlin/petstore.yaml");

        KotlinClientCodegen codegen = createCodegen(ClientLibrary.JVM_KTOR);

        ClientOptInput input = createClientOptInput(openAPI, codegen);

        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);

        List<File> files = generator.opts(input).generate();
        File petApi = files.stream().filter(file -> file.getName().equals("PetApi.kt")).findAny().orElseThrow();

        assertFileContains(petApi.toPath(), "apiKey: kotlin.String? = null");
    }

    @Test
    public void testEnumDefaultForReferencedSchemaParameterJvmOkhttp4() throws IOException {
        OpenAPI openAPI = readOpenAPI("3_0/kotlin/enum-default-query.yaml");

        KotlinClientCodegen codegen = createCodegen(ClientLibrary.JVM_OKHTTP4);
        codegen.additionalProperties().put("enumPropertyNaming", "UPPERCASE");

        ClientOptInput input = createClientOptInput(openAPI, codegen);

        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);

        List<File> files = generator.opts(input).generate();
        File statusApi = files.stream().filter(file -> file.getName().equals("StatusApi.kt")).findAny().orElseThrow();

        assertFileContains(statusApi.toPath(), "state: PetStatus? = PetStatus.AVAILABLE");
    }

    @DataProvider(name = "librariesWithPlainInlineEnumParams")
    public static Object[][] librariesWithPlainInlineEnumParams() {
        return new Object[][]{
                {ClientLibrary.JVM_KTOR},
                {ClientLibrary.JVM_VOLLEY}
        };
    }

    @Test(dataProvider = "librariesWithPlainInlineEnumParams")
    public void testInlineEnumArrayDefaultUsesItemValues_24851(ClientLibrary library) throws IOException {
        OpenAPI openAPI = readOpenAPI("3_0/kotlin/issue24851-enum-array-default-query.yaml");

        KotlinClientCodegen codegen = createCodegen(library);
        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);

        List<File> files = generator.opts(createClientOptInput(openAPI, codegen)).generate();
        File defaultApi = files.stream().filter(file -> file.getName().equals("DefaultApi.kt")).findAny().orElseThrow();

        assertFileContains(defaultApi.toPath(), "colors: kotlin.collections.Set<kotlin.String>? = setOf(\"red\",\"blue\")");
        assertFileContains(defaultApi.toPath(), "sizes: kotlin.collections.List<kotlin.Int>? = arrayListOf(2)");
        assertFileContains(defaultApi.toPath(), "refColors: kotlin.collections.List<Color>? = arrayListOf(Color.RED)");
    }

    @Test(dataProvider = "librariesWithPlainInlineEnumParams")
    public void testInlineEnumScalarDefaultUsesLiteralValue(ClientLibrary library) throws IOException {
        OpenAPI openAPI = readOpenAPI("3_0/kotlin/inline-enum-default-parameter.yaml");
        KotlinClientCodegen codegen = createCodegen(library);
        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);
        List<File> files = generator.opts(createClientOptInput(openAPI, codegen)).generate();
        File defaultApi = files.stream().filter(file -> file.getName().equals("DefaultApi.kt")).findAny().orElseThrow();

        assertFileContains(defaultApi.toPath(), "color: kotlin.String? = \"red\"");
        assertFileContains(defaultApi.toPath(), "priority: kotlin.Int? = 2");
        assertFileContains(defaultApi.toPath(), "acceptLanguage: kotlin.String? = \"en-US\"");
        assertFileContains(defaultApi.toPath(), "currency: kotlin.String? = \"cost\\$quote\"");
        assertFileContains(defaultApi.toPath(), "status: Status? = Status.ACTIVE");
    }

    @Test
    public void testInlineEnumScalarDefaultUsesEnumMemberJvmOkhttp4() throws IOException {
        OpenAPI openAPI = readOpenAPI("3_0/kotlin/inline-enum-default-parameter.yaml");
        KotlinClientCodegen codegen = createCodegen(ClientLibrary.JVM_OKHTTP4);
        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);
        List<File> files = generator.opts(createClientOptInput(openAPI, codegen)).generate();
        File defaultApi = files.stream().filter(file -> file.getName().equals("DefaultApi.kt")).findAny().orElseThrow();

        assertFileContains(defaultApi.toPath(), "color: ColorGetItems? = ColorGetItems.red");
        assertFileContains(defaultApi.toPath(), "priority: PriorityGetItems? = PriorityGetItems._2");
        assertFileContains(defaultApi.toPath(), "acceptLanguage: AcceptLanguageGetItems? = AcceptLanguageGetItems.enMinusUS");
        assertFileContains(defaultApi.toPath(), "currency: CurrencyGetItems? = CurrencyGetItems.costDollarQuote");
        assertFileContains(defaultApi.toPath(), "status: Status? = Status.ACTIVE");
    }

    @Test(dataProvider = "clientLibraries")
    void testEnumReservedDefaultNotHtmlEscaped(ClientLibrary library) throws IOException {
        OpenAPI openAPI = readOpenAPI("src/test/resources/3_0/kotlin/enum-default-query-reserved-word.json");
        KotlinClientCodegen codegen = createCodegen(library);
        ClientOptInput input = createClientOptInput(openAPI, codegen);
        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);

        List<File> files = generator.opts(input).generate();
        File documentApiFile = files.stream().filter(file -> file.getName().equals("DocumentApi.kt")).findAny().orElseThrow();

        String documentApiContents = Files.readString(documentApiFile.toPath());
        if (!documentApiContents.contains("enum class")) {
            return;
        }

        String expectedEnumName = "DispositionDocumentDownload";
        if (!documentApiContents.contains("enum class " + expectedEnumName)) {
            Assert.fail("Kotlin client library " + library.getLibraryName() + " generated enum class name for an operation parameter has changed. Please update the 'expectedEnumName' in this test to match the new name.");
        }

        assertFileContains(documentApiFile.toPath(), "disposition: " + expectedEnumName + "? = DispositionDocumentDownload.`inline`");
    }

    @Test
    public void testOkHttpAcceptHeaderKeepsNonJsonResponseMediaTypesWhenBodyIsNotDeserialized() throws IOException {
        OpenAPI openAPI = readOpenAPI("src/test/resources/3_0/kotlin/issue25733-okhttp-accept-header.yaml");
        File defaultApi = generateApis(openAPI, createOkHttpCodegen(false)).get(0);

        // the body is streamed to a File, so every declared media type is accepted (#25733)
        assertAcceptHeader(defaultApi, "download", "application/gzip, application/json");
        assertAcceptHeader(defaultApi, "downloadOnlyGzip", "application/gzip");
        assertAcceptHeader(defaultApi, "downloadOctetStream", "application/octet-stream, application/json");
        // there is no return type, so the body is skipped and every declared media type is accepted
        assertAcceptHeader(defaultApi, "exportReport", "application/gzip, application/json");
        // the 200 response is a File, so the body is streamed whatever the 201 response is
        assertAcceptHeader(defaultApi, "getPhotoOrPet", "image/png, application/xml, application/json");
    }

    @Test
    public void testOkHttpAcceptHeaderOmitsMediaTypesTheClientCannotDeserialize() throws IOException {
        OpenAPI openAPI = readOpenAPI("src/test/resources/3_0/kotlin/issue25733-okhttp-accept-header.yaml");
        File defaultApi = generateApis(openAPI, createOkHttpCodegen(false)).get(0);

        // a typed body is only parsed as JSON, so application/xml is not advertised, wherever the spec lists it
        assertAcceptHeader(defaultApi, "getPet", "application/json");
        assertNoAcceptHeader(defaultApi, "getPetXmlOnly");
        // the returned 200 response is a model, whatever the 201 response is
        assertAcceptHeader(defaultApi, "getPetOrPhoto", "application/json");
        assertAcceptHeader(defaultApi, "getPetName", "text/plain, application/json");
        // request body media types are not parsed as responses either
        assertAcceptHeader(defaultApi, "pollToken", "application/json");
    }

    @Test
    public void testOkHttpAcceptHeaderWhenFileResponsesAreMappedToByteArray() throws IOException {
        OpenAPI openAPI = readOpenAPI("src/test/resources/3_0/kotlin/issue25733-okhttp-accept-header.yaml");
        File defaultApi = generateApis(openAPI, createOkHttpCodegen(true)).get(0);

        // the body is no longer streamed to a File, so only the media types a ByteArray is parsed from are accepted
        assertAcceptHeader(defaultApi, "download", "application/json");
        assertAcceptHeader(defaultApi, "downloadOctetStream", "application/octet-stream, application/json");
    }

    @Test
    public void testOkHttpPetstoreAcceptHeaderStaysJsonOnlyForModelResponses() throws IOException {
        OpenAPI openAPI = readOpenAPI("3_0/petstore.yaml");
        List<File> apiFiles = generateApis(openAPI, createOkHttpCodegen(false));
        File petApi = apiFiles.stream().filter(file -> file.getName().equals("PetApi.kt")).findAny().orElseThrow();
        File storeApi = apiFiles.stream().filter(file -> file.getName().equals("StoreApi.kt")).findAny().orElseThrow();
        File userApi = apiFiles.stream().filter(file -> file.getName().equals("UserApi.kt")).findAny().orElseThrow();

        // petstore.yaml lists application/xml before application/json for these operations
        assertAcceptHeader(petApi, "getPetById", "application/json");
        assertAcceptHeader(petApi, "findPetsByStatus", "application/json");
        assertAcceptHeader(petApi, "findPetsByTags", "application/json");
        assertAcceptHeader(petApi, "addPet", "application/json");
        assertAcceptHeader(petApi, "updatePet", "application/json");
        assertAcceptHeader(storeApi, "getOrderById", "application/json");
        assertAcceptHeader(storeApi, "placeOrder", "application/json");
        assertAcceptHeader(userApi, "getUserByName", "application/json");
        assertAcceptHeader(userApi, "loginUser", "application/json");
        // /store/inventory only declares application/json
        assertAcceptHeader(storeApi, "getInventory", "application/json");
    }

    @Test
    public void testJvmOkHttp4ApiClientUsesExplicitDateTypeArgumentsForQuerySerialization() throws IOException {
        OpenAPI openAPI = readOpenAPI("3_0/kotlin/petstore.yaml");

        KotlinClientCodegen codegen = createCodegen(ClientLibrary.JVM_OKHTTP4);
        String outputPath = codegen.getOutputDir().replace('\\', '/');

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.API_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.API_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.SUPPORTING_FILES, "true");

        generator.opts(createClientOptInput(openAPI, codegen)).generate();

        String apiClientPath = outputPath + "/src/main/kotlin/org/openapitools/client/infrastructure/ApiClient.kt";
        assertFileContains(Paths.get(apiClientPath), "is OffsetDateTime -> parseDateToQueryString<OffsetDateTime>(value)");
        assertFileContains(Paths.get(apiClientPath), "is OffsetTime -> parseDateToQueryString<OffsetTime>(value)");
        assertFileContains(Paths.get(apiClientPath), "is LocalDateTime -> parseDateToQueryString<LocalDateTime>(value)");
        assertFileContains(Paths.get(apiClientPath), "is LocalDate -> parseDateToQueryString<LocalDate>(value)");
        assertFileContains(Paths.get(apiClientPath), "is LocalTime -> parseDateToQueryString<LocalTime>(value)");
        assertFileNotContains(Paths.get(apiClientPath), "is OffsetDateTime -> parseDateToQueryString(value)");
    }

    @Test(dataProvider = "librariesWithDateQueryHelper")
    public void testGeneratedApisUseExplicitDateTypeArgumentsForQuerySerialization(ClientLibrary library) throws IOException {
        OpenAPI openAPI = readOpenAPI("3_0/kotlin/echo_api.yaml");

        KotlinClientCodegen codegen = createCodegen(library);
        DefaultGenerator generator = new DefaultGenerator();

        enableOnlyApiGeneration(generator);

        List<File> files = generator.opts(createClientOptInput(openAPI, codegen)).generate();
        File queryApi = files.stream().filter(file -> file.getName().equals("QueryApi.kt")).findAny().orElseThrow();

        assertFileContains(queryApi.toPath(), "parseDateToQueryString<kotlin.time.Instant>(");
        assertFileContains(queryApi.toPath(), "parseDateToQueryString<kotlinx.datetime.LocalDate>(");
        assertFileNotContains(queryApi.toPath(), "parseDateToQueryString(datetimeQuery)");
        assertFileNotContains(queryApi.toPath(), "parseDateToQueryString(dateQuery)");
        assertFileNotContains(queryApi.toPath(), "parseDateToQueryString(it)");
    }

    @Test
    public void testJvmKtorQueryParamWithTypeObject() throws IOException {
        OpenAPI openAPI = readOpenAPI("3_0/kotlin/jvm-ktor-type-object-query.yaml");

        KotlinClientCodegen codegen = createCodegen(ClientLibrary.JVM_KTOR);
        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);

        List<File> files = generator.opts(createClientOptInput(openAPI, codegen)).generate();
        File defaultApi = files.stream().filter(file -> file.getName().equals("DefaultApi.kt")).findAny().orElseThrow();

        assertFileContains(defaultApi.toPath(), "mapFormExplode?.forEach { (key, value) -> localVariableQuery[key]");
        assertFileContains(defaultApi.toPath(), "mapFormNoexplode?.takeIf");
        assertFileContains(defaultApi.toPath(), "localVariableQuery[\"map_deep[$key]\"]");

        assertFileContains(defaultApi.toPath(), "modelFormExplode?.a?.let { localVariableQuery[\"a\"]");
        assertFileContains(defaultApi.toPath(), "modelFormNoexplode?.let { _model -> listOfNotNull(_model.a?.let { \"a,$it\" }, _model.b?.let { \"b,$it\" })");
        assertFileContains(defaultApi.toPath(), "localVariableQuery[\"model_deep[a]\"]");

        assertFileNotContains(defaultApi.toPath(), "mapDeep?.apply {");
    }

    @Test(description = "Verify a form style, exploded map query parameter goes on the wire one entry per parameter")
    public void testExplodedObjectQueryParameterJvmOkhttp() throws IOException {
        OpenAPI openAPI = readOpenAPI("src/test/resources/3_0/exploded-object-query-param.yaml");

        KotlinClientCodegen codegen = createCodegen(ClientLibrary.JVM_OKHTTP4);
        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);

        List<File> files = generator.opts(createClientOptInput(openAPI, codegen)).generate();
        File defaultApi = files.stream().filter(file -> file.getName().equals("DefaultApi.kt")).findAny().orElseThrow();

        String content = new String(Files.readAllBytes(defaultApi.toPath()), StandardCharsets.UTF_8);

        // form style with explode - the default - puts every entry on the wire under its own
        // property name. Serializing the whole map with toString() is what used to happen.
        assertFileContains(defaultApi.toPath(), "(filter as? kotlin.collections.Map<*, *>)?.forEach { (key, value) ->");
        assertFileNotContains(defaultApi.toPath(), "put(\"filter\", listOf(filter.toString()))");

        // a declared map behaves the same way
        assertFileContains(defaultApi.toPath(), "(typedFilter as? kotlin.collections.Map<*, *>)?.forEach { (key, value) ->");
        assertFileNotContains(defaultApi.toPath(), "put(\"typedFilter\"");

        // a null entry is left out rather than sent as "null", a collection repeats the key
        // once per element rather than going out as its toString(), and an entry is appended
        // rather than replacing a query parameter of the same name
        assertFileContains(defaultApi.toPath(),
                "is kotlin.collections.Iterable<*> -> value.toList()",
                "}.filterNotNull().map { parameterToString(it) }",
                "put(name, getOrElse(name) { emptyList() } + values)");

        // deepObject and form without explode both keep a single parameter
        assertFileContains(defaultApi.toPath(),
                "put(\"deepFilter\", listOf(deepFilter.toString()))",
                "put(\"flatFilter\", listOf(flatFilter.toString()))");

        // the exploded entries are added after every declared parameter, so a declared
        // parameter's put cannot overwrite an entry that happens to share its name
        Assert.assertTrue(content.indexOf("(filter as? kotlin.collections.Map") > content.indexOf("put(\"flatFilter\""),
                "exploded entries must be added after the declared query parameters");
    }

    @DataProvider(name = "jvmKtorAndMultiplatform")
    public static Object[][] jvmKtorAndMultiplatform() {
        return new Object[][]{
                {ClientLibrary.JVM_KTOR},
                {ClientLibrary.MULTIPLATFORM}
        };
    }

    /**
     * ktor/multiplatform build urlencoded form bodies inside
     * `ParametersBuilder().also {}` whose implicit `it` is the builder. That
     * implicit `it` shadows a function parameter derived from a spec field
     * named `it`: inside the block `it` resolves to the builder, so the
     * parameter value becomes unreachable. jvm-ktor then passes the builder
     * as the append value (a type mismatch that fails to compile), while
     * multiplatform appends `.toString()` and silently sends the builder's
     * string representation instead of the caller's value. The builder must
     * be bound to an explicit name.
     */
    @Test(dataProvider = "jvmKtorAndMultiplatform")
    public void testKtorMultiplatformFormBuilderDoesNotUseImplicitIt(ClientLibrary library) throws IOException {
        OpenAPI openAPI = readOpenAPI("src/test/resources/3_0/kotlin/kotlin-form-it-param.yaml");
        KotlinClientCodegen codegen = createCodegen(library);
        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);
        List<File> files = generator.opts(createClientOptInput(openAPI, codegen)).generate();
        File api = files.stream().filter(f -> f.getName().equals("DefaultApi.kt")).findAny().orElseThrow();
        // the spec `it` param keeps its name; the builder is bound explicitly
        assertFileContains(api.toPath(), "localVariableBuilder.append(\"it\"");
        assertFileNotContains(api.toPath(), "it.append(\"it\"", "it.append(\"name\"");
        if (library == ClientLibrary.JVM_KTOR) {
            // urlencoded array params go through the same named builder (a bare
            // `append("tags", x.toString())` inside `.also {}` cannot resolve);
            // multiplatform serializes urlencoded arrays via toString() — a
            // separate pre-existing bug — so the array shape is asserted for
            // jvm-ktor only
            assertFileContains(api.toPath(), "localVariableBuilder.append(\"tags\"");
        }
    }

    /**
     * File parts in a multipart body are appended as whole FormPart values.
     * multiplatform embedded the wire name as a bare expression
     * (`append(my-file)`): `my-file` parses as a subtraction and fails to
     * compile because `my` and `file` are unresolved identifiers.
     */
    @Test(dataProvider = "jvmKtorAndMultiplatform")
    public void testKtorMultiplatformMultipartFileAppendUsesParameter(ClientLibrary library) throws IOException {
        OpenAPI openAPI = readOpenAPI("src/test/resources/3_0/kotlin/kotlin-multipart-file.yaml");
        KotlinClientCodegen codegen = createCodegen(library);
        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);
        List<File> files = generator.opts(createClientOptInput(openAPI, codegen)).generate();
        File api = files.stream().filter(f -> f.getName().equals("DefaultApi.kt")).findAny().orElseThrow();
        assertFileContains(api.toPath(), "append(myFile)");
        assertFileNotContains(api.toPath(), "append(my-file)");
    }

    /**
     * `.map(block: T.() -> V)` is a receiver lambda, so `.map { value }` reads
     * the wrapper's `value` field — unless a spec parameter named `value`
     * shadows it, in which case the caller's argument is returned instead of
     * the decoded response (or fails to compile when types diverge).
     */
    @Test
    public void testMultiplatformWrapMapReceiverIsThisValue() throws IOException {
        OpenAPI openAPI = readOpenAPI("src/test/resources/3_0/kotlin/kotlin-receiver-value.yaml");
        KotlinClientCodegen codegen = createCodegen(ClientLibrary.MULTIPLATFORM);
        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);
        List<File> files = generator.opts(createClientOptInput(openAPI, codegen)).generate();
        File api = files.stream().filter(f -> f.getName().equals("DefaultApi.kt")).findAny().orElseThrow();
        assertFileContains(api.toPath(), "map { this.value }");
        assertFileNotContains(api.toPath(), "map { value }");
    }

    @DataProvider(name = "librariesWithDeepObjectWireKeys")
    public static Object[][] librariesWithDeepObjectWireKeys() {
        return new Object[][]{
                {ClientLibrary.JVM_KTOR},
                {ClientLibrary.JVM_OKHTTP4}
        };
    }

    // Two deepObject query parameters share the property instances of the same
    // $ref'd schema (fromProperty cache). The per-parameter wire-key prefix must
    // stay parameter-local: filter-a[...] must not be overwritten by filter-b's
    // propagation. jvm-okhttp prefixes keys with the spec baseName (via
    // x-kotlin-param-base-name), not the camelized paramName.
    @Test(dataProvider = "librariesWithDeepObjectWireKeys")
    public void testDeepObjectParamsKeepOwnWireKeyPrefix(ClientLibrary library) throws IOException {
        OpenAPI openAPI = readOpenAPI("src/test/resources/3_0/kotlin/kotlin-deepobject-shared-vars.yaml");

        KotlinClientCodegen codegen = createCodegen(library);
        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);

        List<File> files = generator.opts(createClientOptInput(openAPI, codegen)).generate();
        File searchApi = files.stream().filter(file -> file.getName().equals("DefaultApi.kt")).findAny().orElseThrow();

        // the wire key must be paired with the value of the parameter it names:
        // filter-a[status] must read filterA's property, filter-b[status] filterB's
        if (library == ClientLibrary.JVM_KTOR) {
            assertFileContains(searchApi.toPath(),
                    "filterA?.status?.let { localVariableQuery[\"filter-a[status]\"] = listOf(\"$it\") }",
                    "filterB?.status?.let { localVariableQuery[\"filter-b[status]\"] = listOf(\"$it\") }");
        } else {
            assertFileContains(searchApi.toPath(),
                    "put(\"filter-a[status]\", listOf(filterA.status.toString()))",
                    "put(\"filter-b[status]\", listOf(filterB.status.toString()))");
        }
    }

    // In jvm-volley the API class properties requestFactory, basePath,
    // postProcessors and requestQueue must be read through `this.` inside the
    // suspendCoroutine block, or an operation parameter with the same name
    // shadows them: basePath silently replaces the configured URL and the
    // others do not even compile. Unqualified member access has one of these
    // shapes; spec-parameter uses (parameterToString arguments, the class
    // constructor) never match them.
    private static final Pattern UNQUALIFIED_VOLLEY_MEMBER_ACCESS = Pattern.compile(
            "(?<!this\\.)requestFactory\\.build\\(" +
            "|\"\\$basePath" +
            "|(?<!this\\.)postProcessors\\.forEach" +
            "|(?<!this\\.)requestQueue\\.value");

    @Test
    public void testJvmVolleyApiClassMembersAreThisQualified() throws IOException {
        OpenAPI openAPI = readOpenAPI("src/test/resources/3_0/kotlin/kotlin-volley-member-collision.yaml");

        KotlinClientCodegen codegen = createCodegen(ClientLibrary.JVM_VOLLEY);
        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);

        List<File> files = generator.opts(createClientOptInput(openAPI, codegen)).generate();
        File defaultApi = files.stream().filter(file -> file.getName().equals("DefaultApi.kt")).findAny().orElseThrow();
        List<String> lines = Files.readAllLines(defaultApi.toPath()).stream().map(String::trim).collect(Collectors.toList());

        assertFileContainsLine(lines, "val request: Request<Unit> = this.requestFactory.build(");
        assertFileContainsLine(lines, "\"${this.basePath}$path\",");
        assertFileContainsLine(lines, "this.postProcessors.forEach { it.invoke(request) }");
        assertFileContainsLine(lines, "this.requestQueue.value.add(request)");

        // the spec's own parameters still reach the wire unqualified
        assertFileContainsLine(lines, "\"basePath\" to IRequestFactory.parameterToString(basePath)");
        assertFileContainsLine(lines, "\"requestQueue\" to IRequestFactory.parameterToString(requestQueue),");

        // the four property reads this test pins must not appear without `this.`
        for (String line : lines) {
            Assert.assertFalse(UNQUALIFIED_VOLLEY_MEMBER_ACCESS.matcher(line).find(), "unqualified member reference: " + line);
        }
    }

    private static void assertFileContainsLine(List<String> lines, String line) {
        Assert.assertListContains(lines, s -> s.equals(line), line);
    }

    private KotlinClientCodegen createOkHttpCodegen(boolean mapFileBinaryToByteArray) throws IOException {
        KotlinClientCodegen codegen = createCodegen(ClientLibrary.JVM_OKHTTP4);
        codegen.setMapFileBinaryToByteArray(mapFileBinaryToByteArray);
        return codegen;
    }

    private static List<File> generateApis(OpenAPI openAPI, KotlinClientCodegen codegen) {
        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);

        return generator.opts(createClientOptInput(openAPI, codegen)).generate().stream()
                .filter(file -> file.getName().endsWith("Api.kt"))
                .collect(Collectors.toList());
    }

    // lines of the body of `<operationId>RequestConfig`, i.e. of the operation itself rather than of the whole file
    private static List<String> requestConfigLines(File apiFile, String operationId) throws IOException {
        List<String> lines = Files.readAllLines(apiFile.toPath(), StandardCharsets.UTF_8);
        List<String> body = new ArrayList<>();
        boolean inRequestConfig = false;
        for (String line : lines) {
            if (line.startsWith("    fun " + operationId + "RequestConfig(")) {
                inRequestConfig = true;
            } else if (inRequestConfig) {
                if (line.equals("    }")) {
                    return body;
                }
                body.add(line.trim());
            }
        }
        Assert.fail("No request config of " + operationId + " in " + apiFile.getName());
        return body;
    }

    private static void assertAcceptHeader(File apiFile, String operationId, String expectedAccept) throws IOException {
        List<String> acceptLines = requestConfigLines(apiFile, operationId).stream()
                .filter(line -> line.startsWith("localVariableHeaders[\"Accept\"]"))
                .collect(Collectors.toList());
        Assert.assertEquals(acceptLines,
                Collections.singletonList("localVariableHeaders[\"Accept\"] = \"" + expectedAccept + "\""),
                "Accept header of " + operationId + " in " + apiFile.getName());
    }

    private static void assertNoAcceptHeader(File apiFile, String operationId) throws IOException {
        List<String> acceptLines = requestConfigLines(apiFile, operationId).stream()
                .filter(line -> line.startsWith("localVariableHeaders[\"Accept\"]"))
                .collect(Collectors.toList());
        Assert.assertEquals(acceptLines, Collections.emptyList(),
                "Accept header of " + operationId + " in " + apiFile.getName());
    }

    private static void enableOnlyApiGeneration(DefaultGenerator generator) {
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.SUPPORTING_FILES, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.API_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.API_DOCS, "false");
    }

    @NotNull
    private static ClientOptInput createClientOptInput(OpenAPI openAPI, KotlinClientCodegen codegen) {
        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);
        return input;
    }

    private static OpenAPI readOpenAPI(String url) {
        return new OpenAPIParser()
                .readLocation(url, null, new ParseOptions()).getOpenAPI();
    }

    private KotlinClientCodegen createCodegen(ClientLibrary library) throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        KotlinClientCodegen codegen = new KotlinClientCodegen();
        codegen.setLibrary(library.getLibraryName());
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.setSerializationLibrary(library.getSerializationLibrary());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");
        codegen.additionalProperties().put(KotlinClientCodegen.USE_SPRING_BOOT3, "true");
        codegen.additionalProperties().put(KotlinClientCodegen.DATE_LIBRARY, "kotlinx-datetime");
        return codegen;
    }

    private File generateParameterDefaultsApi(ClientLibrary library) throws IOException {
        OpenAPI openAPI = readOpenAPI("src/test/resources/3_0/issue_10865_default_values.yaml");
        KotlinClientCodegen codegen = createCodegen(library);
        DefaultGenerator generator = new DefaultGenerator();
        enableOnlyApiGeneration(generator);

        List<File> files = generator.opts(createClientOptInput(openAPI, codegen)).generate();
        return files.stream().filter(file -> file.getName().equals("DefaultApi.kt")).findAny().orElseThrow();
    }
}
