package org.openapitools.codegen.cppqt;

import org.openapitools.codegen.ClientOptInput;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static org.testng.Assert.assertEquals;

public class CppQtClientCodegenTest {

    @Test
    public void testOAuthSchemesSharingAFlowDoNotRedeclareVariables() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("cpp-qt-client")
                .setInputSpec("src/test/resources/3_0/cpp-qt-oauth-multiple-schemes.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        ClientOptInput input = configurator.toClientOptInput();
        new DefaultGenerator().opts(input).generate();

        String api = Files.readString(new File(output, "client/OAIDefaultApi.cpp").toPath());

        for (String flow : new String[]{"AuthorizationFlow", "ImplicitFlow",
                "ClientCredentialsFlow", "ResourceOwnerPasswordFlow"}) {
            List<Integer> blocks = enclosingBlocks(api, "QStringList scope" + flow + ";");
            assertEquals(blocks.size(), 2, flow);
            assertEquals(blocks.stream().distinct().count(), 2, flow + " is declared twice in the same block");
        }
    }

    /** Returns, for each occurrence of the declaration, the position of the brace that opens its block. */
    private static List<Integer> enclosingBlocks(String code, String declaration) {
        List<Integer> blocks = new ArrayList<>();
        Deque<Integer> openBraces = new ArrayDeque<>();
        Matcher matcher = Pattern.compile("[{}]|" + Pattern.quote(declaration)).matcher(code);
        while (matcher.find()) {
            if ("{".equals(matcher.group())) {
                openBraces.push(matcher.start());
            } else if ("}".equals(matcher.group())) {
                openBraces.pop();
            } else {
                blocks.add(openBraces.peek());
            }
        }
        return blocks;
    }
}
