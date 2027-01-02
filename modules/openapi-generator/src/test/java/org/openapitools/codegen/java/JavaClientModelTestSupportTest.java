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

import org.openapitools.codegen.java.JavaClientModelTestSupport.Workspace;
import org.testng.annotations.Test;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;
import static org.openapitools.codegen.languages.JavaClientCodegen.OKHTTP_GSON;

public class JavaClientModelTestSupportTest {
    @Test
    public void cleansUpGeneratedSourcesAndCompiledClasses() throws Exception {
        Workspace workspace = new Workspace();
        try (workspace) {
            List<Path> sources = workspace.okhttpGsonModels("src/test/resources/3_0/java/oneof-free-form-map.yaml", OKHTTP_GSON);
            assertThat(sources).isNotEmpty().allMatch(source -> source.startsWith(workspace.root));
            Class<?> type = workspace.compile(sources).loadClass("org.openapitools.client.model.Union");
            Path compiled = Path.of(type.getResource("Union.class").toURI());
            assertThat(compiled).startsWith(workspace.root).isRegularFile();
        }
        assertThat(workspace.root).doesNotExist();
    }

    @Test
    public void cleansUpAfterCompilationFailure() throws Exception {
        Workspace workspace = new Workspace();
        assertThatThrownBy(() -> {
            try (workspace) {
                Path source = Files.writeString(workspace.root.resolve("Invalid.java"), "class Invalid { MissingType value; }");
                workspace.compile(List.of(source));
            }
        }).isInstanceOf(AssertionError.class).hasMessageContaining("MissingType");
        assertThat(workspace.root).doesNotExist();
    }

    @Test
    public void cleansUpAfterTestFailure() throws Exception {
        Workspace workspace = new Workspace();
        AssertionError failure = new AssertionError("test failed after loading classes");
        assertThatThrownBy(() -> {
            try (workspace) {
                workspace.compile(List.of(), "package example; class Value {}").loadClass("example.Value");
                throw failure;
            }
        }).isSameAs(failure);
        assertThat(workspace.root).doesNotExist();
    }
}
