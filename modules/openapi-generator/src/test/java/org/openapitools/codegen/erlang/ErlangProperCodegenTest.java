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
