package org.openapitools.codegen.templating;

import org.mockito.Mockito;
import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.CodegenOperation;
import org.openapitools.codegen.api.TemplatingExecutor;
import org.openapitools.codegen.languages.RustAxumServerCodegen;
import org.testng.annotations.Test;

import java.io.IOException;
import java.util.HashMap;
import java.util.Map;

import static org.testng.Assert.assertEquals;

public class MustacheEngineAdapterTest {
    @Test(description = "verify https://github.com/OpenAPITools/openapi-generator/issues/20482 is fixed")
    public void testSectionDoesNotConvertObjectToText() throws IOException {
        // Given
        MustacheEngineAdapter adapter = new MustacheEngineAdapter();
        adapter.setCompiler(new RustAxumServerCodegen().processCompiler(adapter.getCompiler()));
        TemplatingExecutor executorMock = Mockito.mock(TemplatingExecutor.class);
        Mockito.when(executorMock.getFullTemplateContents("api.mustache")).thenReturn("{{>operation}}");
        Mockito.when(executorMock.getFullTemplateContents("operation.mustache")).thenReturn(
                "{{#operations}}{{#operation}}{{path}}{{#summary}} {{.}}{{/summary}}{{^notes}} no notes{{/notes}}{{^count}} no count{{/count}}{{#limit}} limit {{.}}{{/limit}}{{/operation}}{{/operations}}");
        CodegenOperation operation = new CodegenOperation() {
            @Override
            public String toString() {
                throw new AssertionError("converted to text");
            }
        };
        operation.path = "/pets";
        operation.summary = "List pets";
        operation.notes = "";
        Map<String, Object> bundle = new HashMap<>();
        bundle.put("operations", Map.of("operation", operation));
        bundle.put("count", 0);
        bundle.put("limit", 10);
        bundle.put(CodegenConstants.MUSTACHE_PARENT_CONTEXT, new Object());

        // When
        String generatedFile = adapter.compileTemplate(executorMock, bundle, "api.mustache");

        // Then
        assertEquals(generatedFile, "/pets List pets no notes no count limit 10");
    }
}
