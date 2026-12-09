/*
 * Copyright 2026 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at http://www.apache.org/licenses/LICENSE-2.0
 */
package org.openapitools.codegen.java;

import com.fasterxml.jackson.annotation.JsonCreator;
import com.fasterxml.jackson.core.JsonParser;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.MapperFeature;
import com.github.javaparser.StaticJavaParser;
import com.github.javaparser.ast.body.ClassOrInterfaceDeclaration;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import javax.tools.ToolProvider;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;

import static org.openapitools.codegen.TestUtils.newTempFolder;
import static org.testng.Assert.*;

public class JavaJacksonLargeOneOfTest {
    @DataProvider
    public Object[][] variants() {
        return new Object[][]{{2, "native"}, {100, "native"}, {101, "native"}, {700, "native"},
                {2, "okhttp"}, {100, "okhttp"}, {101, "okhttp"}, {700, "okhttp"}};
    }

    @Test(dataProvider = "variants")
    public void testDeserializerCompilesAndKeepsOneOfMatching(int count, String library) throws Exception {
        Path output = newTempFolder();
        StringBuilder yaml = new StringBuilder("openapi: 3.0.3\ninfo: {title: OneOf, version: '1'}\npaths: {}\ncomponents:\n  schemas:\n    Union:\n      oneOf:\n");
        for (int i = 0; i < count; i++) yaml.append("        - $ref: '#/components/schemas/Variant").append(i).append("'\n");
        if (count == 700) {
            yaml.append("        - type: array\n          items: {$ref: '#/components/schemas/Variant0'}\n")
                    .append("        - type: object\n          additionalProperties: {type: integer}\n")
                    .append("        - type: string\n");
        }
        for (int i = 0; i < count; i++) yaml.append("    Variant").append(i)
                .append(":\n      type: object\n      properties:\n        kind: {type: string}\n");
        Path spec = output.resolve("oneof.yaml");
        Files.writeString(spec, yaml.toString());
        new DefaultGenerator().opts(new CodegenConfigurator().setGeneratorName("java").setLibrary(library)
                .addAdditionalProperty("serializationLibrary", "jackson")
                .addGlobalProperty("models", "").addGlobalProperty("modelDocs", "false")
                .addGlobalProperty("modelTests", "false")
                .setInputSpec(spec.toString()).setOutputDir(output.toString()).toClientOptInput()).generate();
        ClassOrInterfaceDeclaration union = StaticJavaParser.parse(output.resolve("src/main/java/org/openapitools/client/model/Union.java"))
                .getClassByName("Union").orElseThrow();
        ClassOrInterfaceDeclaration decoder = union.getMembers().stream()
                .filter(m -> m instanceof ClassOrInterfaceDeclaration)
                .map(m -> (ClassOrInterfaceDeclaration) m).filter(c -> c.getNameAsString().equals("UnionDeserializer"))
                .findFirst().orElseThrow();

        // Exercise the generated decoder with real Jackson and small variant stubs, without a nested Maven build.
        StringBuilder fixture = new StringBuilder("import com.fasterxml.jackson.core.*;\n"
                + "import com.fasterxml.jackson.core.type.TypeReference;\nimport com.fasterxml.jackson.databind.*;\n"
                + "import com.fasterxml.jackson.databind.deser.std.StdDeserializer;\n"
                + "import com.fasterxml.jackson.databind.annotation.JsonDeserialize;\n"
                + "import com.fasterxml.jackson.annotation.*;\nimport java.io.*;\nimport java.util.*;\nimport java.util.logging.*;\n"
                + "public class UnionFixture { private static final Logger log=Logger.getLogger(\"test\");\n"
                + "@JsonDeserialize(using=UnionDeserializer.class) public static class Union {\n"
                + "private Object value; public Object getActualInstance(){return value;}\n"
                + "public void setActualInstance(Object value){this.value=value;} }\n");
        fixture.append(decoder).append('\n');
        for (int i = 0; i < count; i++) fixture.append("public static class Variant").append(i)
                .append(" { public String kind; @JsonCreator public Variant").append(i)
                .append("(@JsonProperty(\"kind\") String kind) { if (!\"v").append(i)
                .append("\".equals(kind)")
                .append(i == 0 || i == count - 1 ? " && !\"overlap\".equals(kind)" : "")
                .append(") throw new IllegalArgumentException(); this.kind=kind; } }\n");
        fixture.append("}\n");
        Path source = output.resolve("UnionFixture.java");
        Files.writeString(source, fixture.toString());
        String classpath = Paths.get(ObjectMapper.class.getProtectionDomain().getCodeSource().getLocation().toURI())
                + java.io.File.pathSeparator + Paths.get(JsonParser.class.getProtectionDomain().getCodeSource().getLocation().toURI())
                + java.io.File.pathSeparator + Paths.get(JsonCreator.class.getProtectionDomain().getCodeSource().getLocation().toURI());
        ByteArrayOutputStream diagnostics = new ByteArrayOutputStream();
        assertNotNull(ToolProvider.getSystemJavaCompiler());
        assertEquals(ToolProvider.getSystemJavaCompiler().run(null, diagnostics, diagnostics,
                "--release", "11", "-classpath", classpath, "-d", output.toString(), source.toString()),
                0, diagnostics.toString(StandardCharsets.UTF_8));
        try (URLClassLoader loader = new URLClassLoader(new URL[]{output.toUri().toURL()}, getClass().getClassLoader())) {
            Class<?> type = loader.loadClass("UnionFixture$Union");
            ObjectMapper mapper = new ObjectMapper();
            for (int i : new int[]{0, count - 1}) {
                Object result = mapper.readValue("{\"kind\":\"v" + i + "\"}", type);
                Object value = type.getMethod("getActualInstance").invoke(result);
                assertEquals(value.getClass().getSimpleName(), "Variant" + i);
                assertEquals(mapper.writeValueAsString(value), "{\"kind\":\"v" + i + "\"}");
            }
            for (String json : new String[]{"{\"kind\":\"unknown\"}", "{\"kind\":\"overlap\"}", "null"}) {
                expectThrows(IOException.class, () -> mapper.readValue(json, type));
            }
            if (count == 700) {
                for (String json : new String[]{"[{\"kind\":\"v0\"}]", "{\"count\":3}"}) {
                    Object result = mapper.readValue(json, type);
                    Object value = type.getMethod("getActualInstance").invoke(result);
                    assertTrue(json.startsWith("[") ? value instanceof java.util.List : value instanceof java.util.Map);
                    assertEquals(mapper.writeValueAsString(value), json);
                }
                Object scalar = mapper.readValue("5", type);
                assertEquals(type.getMethod("getActualInstance").invoke(scalar), "5");
                mapper.disable(MapperFeature.ALLOW_COERCION_OF_SCALARS);
                expectThrows(IOException.class, () -> mapper.readValue("5", type));
                scalar = mapper.readValue("\"text\"", type);
                assertEquals(type.getMethod("getActualInstance").invoke(scalar), "text");
            }
        }
    }
}
