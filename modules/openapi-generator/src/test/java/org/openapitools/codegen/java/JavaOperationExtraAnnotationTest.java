/*
 * Copyright 2026 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package org.openapitools.codegen.java;

import com.github.javaparser.JavaParser;
import com.github.javaparser.ParserConfiguration;
import com.github.javaparser.StaticJavaParser;
import com.github.javaparser.ast.body.TypeDeclaration;
import com.github.javaparser.ast.expr.AnnotationExpr;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import org.openapitools.codegen.ClientOptInput;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.JavaClientCodegen;
import org.openapitools.codegen.languages.JavaJAXRSSpecServerCodegen;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;
import static org.openapitools.codegen.TestUtils.newTempFolder;
import static org.openapitools.codegen.TestUtils.parseFlattenSpec;
import static org.openapitools.codegen.VendorExtension.X_OPERATION_EXTRA_ANNOTATION;

public class JavaOperationExtraAnnotationTest {

    private static final String SPEC = "src/test/resources/3_0/java/operation-extra-annotations.yaml";
    private static final String ROLES_ALLOWED = "@jakarta.annotation.security.RolesAllowed({\"reader\", \"a&b\"})";

    @Test
    public void normalizesSingleAnnotationsWithoutChangingTheInput() {
        OpenAPI spec = parseFlattenSpec(SPEC);
        JavaJAXRSSpecServerCodegen codegen = new JavaJAXRSSpecServerCodegen();
        codegen.setOpenAPI(spec);
        Operation get = spec.getPaths().get("/pets").getGet();
        String key = X_OPERATION_EXTRA_ANNOTATION.getName();
        assertThat(codegen.fromOperation("/pets", "get", get, null).vendorExtensions)
                .containsEntry(key, List.of(ROLES_ALLOWED));
        assertThat(get.getExtensions()).containsEntry(key, ROLES_ALLOWED);
    }

    @DataProvider
    public Object[][] generators() {
        List<Object[]> cases = new ArrayList<>();
        for (String library : new JavaClientCodegen().supportedLibraries().keySet()) {
            cases.add(new Object[]{"java", library, Map.of(), "PetsApi.java"});
        }
        for (String library : List.of("okhttp-gson", "okhttp", "jersey2", "jersey3", "restclient", "webclient", "native", "microprofile")) {
            cases.add(new Object[]{"java", library, Map.of("useSingleRequestParameter", true), "PetsApi.java"});
        }
        for (boolean interfaceOnly : List.of(false, true)) {
            cases.add(new Object[]{"jaxrs-spec", null, Map.of("interfaceOnly", interfaceOnly), "PetsApi.java"});
            cases.add(new Object[]{"jaxrs-spec", "quarkus", Map.of("interfaceOnly", interfaceOnly), "PetsApi.java"});
        }
        for (String generator : List.of("jaxrs-jersey", "jaxrs-resteasy", "jaxrs-resteasy-eap", "jaxrs-cxf",
                "jaxrs-cxf-cdi", "jaxrs-cxf-extended", "jaxrs-cxf-client", "java-micronaut-client",
                "java-microprofile", "java-msf4j", "java-pkmst", "java-vertx", "java-vertx-web", "spring")) {
            cases.add(new Object[]{generator, null, Map.of(), "PetsApi.java"});
        }
        cases.add(new Object[]{"jaxrs-jersey", "jersey3", Map.of(), "PetsApi.java"});
        cases.add(new Object[]{"spring", "spring-cloud", Map.of(), "PetsApi.java"});
        cases.add(new Object[]{"spring", "spring-http-interface", Map.of(), "PetsApi.java"});
        for (String library : List.of("se", "mp")) {
            cases.add(new Object[]{"java-helidon-client", library, Map.of(), "PetsApi.java"});
            cases.add(new Object[]{"java-helidon-server", library, Map.of(), "PetsService.java"});
        }
        cases.add(new Object[]{"android", "volley", Map.of(), "PetsApi.java"});
        cases.add(new Object[]{"android", "httpclient", Map.of(), "PetsApi.java"});
        cases.add(new Object[]{"java-micronaut-server", null, Map.of(), "PetsController.java"});
        cases.add(new Object[]{"java-play-framework", null, Map.of(), "PetsApiController.java"});
        cases.add(new Object[]{"java-dubbo", null, Map.of(), "PetsService.java"});
        cases.add(new Object[]{"java-dubbo", null, Map.of(), "PetsServiceController.java"});
        cases.add(new Object[]{"java-helidon-server", "mp", Map.of(), "PetsServiceImpl.java"});
        cases.add(new Object[]{"java-undertow-server", null, Map.of(), "PathHandlerInterface.java"});
        return cases.toArray(new Object[0][]);
    }

    @Test(dataProvider = "generators")
    public void annotatesOnlyTheSpecifiedOperations(String generator, String library, Map<String, Object> options,
                                                    String filename) throws IOException {
        TypeDeclaration<?> api = parseApi(generate(generator, library, options, filename));
        assertAnnotations(api, "listPets", "createPet", "deletePets");
    }

    private static TypeDeclaration<?> parseApi(String source) {
        // RestClient generates a record for the single request parameter.
        JavaParser parser = new JavaParser(new ParserConfiguration().setLanguageLevel(ParserConfiguration.LanguageLevel.JAVA_17));
        var result = parser.parse(source);
        assertThat(result.getProblems()).isEmpty();
        return result.getResult().orElseThrow().getType(0);
    }

    private static void assertAnnotations(TypeDeclaration<?> api, String get, String post, String delete) {
        AnnotationExpr roles = StaticJavaParser.parseAnnotation(ROLES_ALLOWED);
        AnnotationExpr suppressWarnings = StaticJavaParser.parseAnnotation("@SuppressWarnings(\"unchecked\")");
        AnnotationExpr deprecated = StaticJavaParser.parseAnnotation("@Deprecated");
        assertThat(api.getMethodsByName(get)).isNotEmpty().allSatisfy(method ->
                assertThat(method.getAnnotations()).containsOnlyOnce(roles).doesNotContain(deprecated));
        assertThat(api.getMethodsByName(post)).isNotEmpty().allSatisfy(method ->
                assertThat(method.getAnnotations()).containsSequence(suppressWarnings, deprecated)
                        .containsOnlyOnce(suppressWarnings, deprecated).doesNotContain(roles));
        assertThat(api.getMethodsByName(delete)).isNotEmpty().allSatisfy(method ->
                assertThat(method.getAnnotations()).extracting(AnnotationExpr::getNameAsString)
                        .doesNotContain("jakarta.annotation.security.RolesAllowed", "SuppressWarnings", "Deprecated"));
    }

    @Test
    public void wireMockUsesOperationAnnotationsInsideTheResponseLoop() throws IOException {
        TypeDeclaration<?> api = parseApi(generate("java-wiremock", null, Map.of(), "PetsApiMockServer.java"));
        assertAnnotations(api, "stubListPets200", "stubCreatePet204", "stubDeletePets204");
        assertAnnotations(api, "stubListPetsFault", "stubCreatePetFault", "stubDeletePetsFault");
    }

    @Test
    public void camelKeepsUnannotatedRoutesInline() throws IOException {
        String source = generate("java-camel", null, Map.of(), "PetsApi.java");
        TypeDeclaration<?> api = parseApi(source);
        assertAnnotations(api, "configureListPetsRoute", "configureCreatePetRoute", "configure");
        assertThat(source).contains("configureListPetsRoute();", "configureCreatePetRoute();", ".delete(\"/pets\")")
                .doesNotContain("configureDeletePetsRoute");
    }

    @Test
    public void inflectorIncludesAnnotationsInItsCommentedOperationStubs() throws IOException {
        String source = generate("java-inflector", null, Map.of(), "PetsController.java");
        assertThat(source).containsIgnoringWhitespaces("@Deprecated public ResponseContext createPet(")
                .containsIgnoringWhitespaces(ROLES_ALLOWED + " public ResponseContext listPets(");
    }

    @Test
    public void groovyRendersTheExtensionInheritedFromAbstractJavaCodegen() throws IOException {
        String source = generate("groovy", null, Map.of(), "PetsApi.groovy");
        assertThat(source).containsIgnoringWhitespaces("@Deprecated def createPet(")
                .containsIgnoringWhitespaces(ROLES_ALLOWED + " def listPets(");
    }

    private static String generate(String generator, String library, Map<String, Object> options, String filename) throws IOException {
        CodegenConfigurator config = new CodegenConfigurator()
                .setGeneratorName(generator)
                .setInputSpec(SPEC)
                .setOutputDir(newTempFolder().toString())
                .setAdditionalProperties(options)
                .addGlobalProperty("apiTests", "false")
                .addGlobalProperty("apiDocs", "false");
        if (library != null) {
            config.setLibrary(library);
        }
        // Undertow emits its handler interface as a supporting file.
        if (!"java-undertow-server".equals(generator)) {
            config.addGlobalProperty("apis", "");
        }
        ClientOptInput input = config.toClientOptInput();
        assertThat(input.getConfig().getSupportedVendorExtensions()).containsOnlyOnce(X_OPERATION_EXTRA_ANNOTATION);
        Path file = new DefaultGenerator().opts(input).generate().stream()
                .filter(f -> f.getName().equals(filename))
                .map(File::toPath)
                .findFirst().orElseThrow();
        return Files.readString(file);
    }
}
