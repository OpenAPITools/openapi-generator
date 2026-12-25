/*
 * Copyright 2026 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at http://www.apache.org/licenses/LICENSE-2.0
 */
package org.openapitools.codegen.csharpnetcore;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.Test;

import java.nio.file.Path;

import static org.openapitools.codegen.TestUtils.assertFileContains;
import static org.openapitools.codegen.TestUtils.newTempFolder;

public class CSharpGenericHostContextPathTest {
    @Test
    public void testRelativeServerPathIsUsedWhenBaseAddressHasNoPath() throws Exception {
        Path output = newTempFolder();
        CodegenConfigurator config = new CodegenConfigurator().setGeneratorName("csharp").setLibrary("generichost")
                .setInputSpec("src/test/resources/3_0/csharp/relative-server-context-path.yaml")
                .setOutputDir(output.toString()).addAdditionalProperty("packageName", "ContextPathRepro");
        new DefaultGenerator().opts(config.toClientOptInput()).generate();
        assertFileContains(output.resolve("src/ContextPathRepro/Client/ClientUtils.cs"),
                "public const string CONTEXT_PATH = \"/v1\";");
        assertFileContains(output.resolve("src/ContextPathRepro/Api/UsersApi.cs"),
                "? string.Concat(ClientUtils.CONTEXT_PATH, \"/users/{userId}\")",
                ": string.Concat(HttpClient.BaseAddress.AbsolutePath.TrimEnd('/'), \"/users/{userId}\")");
    }
}
