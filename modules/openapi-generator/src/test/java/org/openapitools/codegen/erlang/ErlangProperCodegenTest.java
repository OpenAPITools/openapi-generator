package org.openapitools.codegen.erlang;

import org.openapitools.codegen.ClientOptInput;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.Test;

import java.io.File;
import java.nio.file.Path;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.openapitools.codegen.TestUtils.newTempFolder;

public class ErlangProperCodegenTest {

    /**
     * A plain 3.0 document may legitimately author an extension named
     * {@code x-oas32-declared-method}: it passes through to
     * vendorExtensions like any authored extension and must not be
     * mistaken for the internal mark the 3.2 restore paths set. While the
     * mark lived in vendorExtensions, the authored extension flipped the
     * REST predicates to exact-case matching, so the codegen's lowercase
     * {@code put} failed isBodyAllowed and api.mustache dropped the
     * request body.
     */
    @Test
    public void authoredDeclaredMethodExtensionStillAllowsBody() {
        final Path output = newTempFolder();
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("erlang-proper")
                .setInputSpec("src/test/resources/3_0/erlang-put-body-authored-marker.yaml")
                .setOutputDir(output.toString().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(clientOptInput).generate();

        var apiFile = output.resolve("src/openapi_api.erl");
        assertThat(files).contains(apiFile.toFile());
        assertThat(apiFile).content()
                .contains("Method      = put,")
                .contains("jsx:encode(Body)");
    }

    /**
     * postProcessOperationsWithModels wraps each CodegenOperation in an
     * ExtendedCodegenOperation field-by-field copy: the internal mark a
     * restored 3.2 operation carries must survive that wrap, or the REST
     * predicates fall back to case-insensitive matching and a custom wire
     * method spelled "put" is misclassified as PUT — api.mustache would
     * render a request body for a method that declares none.
     */
    @Test
    public void restoredCustomMethodKeepsExactCaseClassification() {
        final Path output = newTempFolder();
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("erlang-proper")
                .setInputSpec("src/test/resources/3_2/erlang-restored-custom-method.yaml")
                .setOutputDir(output.toString().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(clientOptInput).generate();

        var apiFile = output.resolve("src/openapi_api.erl");
        assertThat(files).contains(apiFile.toFile());
        assertThat(apiFile).content()
                // the declared wire method reached codegen verbatim
                .contains("Method      = put,")
                // ... and was not classified as PUT: no body is rendered
                .doesNotContain("jsx:encode(Body)");
    }

    /**
     * erlang-proper rewrites every operation's httpMethod to lower case in
     * postProcessOperationsWithModels; the REST predicates on
     * CodegenOperation must keep classifying it the way master did — a
     * lowercase {@code put} still allows a body, so api.mustache's
     * {{#isBodyAllowed}} branch emits Body/ContentType. An exact-case
     * predicate would silently drop the request body from the generated
     * handler.
     */
    @Test
    public void lowercasedHttpMethodStillAllowsBody() {
        final Path output = newTempFolder();
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("erlang-proper")
                .setInputSpec("src/test/resources/3_0/erlang-put-body.yaml")
                .setOutputDir(output.toString().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(clientOptInput).generate();

        var apiFile = output.resolve("src/openapi_api.erl");
        assertThat(files).contains(apiFile.toFile());
        assertThat(apiFile).content()
                // the codegen did rewrite the wire method to lower case
                .contains("Method      = put,")
                // ... and the body branch still rendered for it
                .contains("jsx:encode(Body)");
    }
}
