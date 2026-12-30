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

import com.google.gson.JsonElement;
import com.google.gson.JsonParser;
import com.google.gson.JsonSyntaxException;
import org.testng.annotations.Test;

import java.io.IOException;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThatThrownBy;
import static org.openapitools.codegen.java.JavaClientModelTestSupport.*;
import static org.openapitools.codegen.languages.JavaClientCodegen.OKHTTP;
import static org.testng.Assert.*;

public class JavaOkHttpGsonMapTest {
    private static final String MODEL_PACKAGE = "org.openapitools.client.model.";

    @Test(dataProvider = "okhttpGsonClients", dataProviderClass = JavaClientModelTestSupport.class)
    public void testOneOfMap(String library) throws Exception {
        String spec = "src/test/resources/3_0/java/oneof-free-form-map.yaml";
        try (Workspace workspace = new Workspace()) {
            ClassLoader loader = workspace.compile(workspace.okhttpGsonModels(spec, library),
                    "import org.openapitools.client.model.Union;\n"
                    + "class Usage { java.util.Map<String, Object> wrap(java.util.Map<String, Object> map) {\n"
                    + "    return new Union(map).getMapStringObject();\n"
                    + "} }");
            Class<?> type = loader.loadClass(MODEL_PACKAGE + "Union");
            for (String json : new String[]{"\"text\"", "{\"key\":true}"}) {
                Object wrapper = read(json, type);
                Object actual = type.getMethod("getActualInstance").invoke(wrapper);
                assertTrue(json.startsWith("{") ? actual instanceof Map : actual instanceof String);
                assertEquals(JsonParser.parseString(write(wrapper)), JsonParser.parseString(json));
            }
        }
    }

    @Test(dataProvider = "okhttpGsonClients", dataProviderClass = JavaClientModelTestSupport.class)
    public void testInlineAnyOfMap(String library) throws Exception {
        String spec = "src/test/resources/3_0/java/issue-21433.yaml";
        try (Workspace workspace = new Workspace()) {
            ClassLoader loader = workspace.compile(workspace.okhttpGsonModels(spec, library),
                    "import org.openapitools.client.model.ExamplePostRequest;\n"
                    + "class Usage { java.util.Map<String, Object> wrap(java.util.Map<String, Object> map) {\n"
                    + "    return new ExamplePostRequest(map).getMapStringObject();\n"
                    + "} }");
            assertStringOrMap(library, loader.loadClass(MODEL_PACKAGE + "ExamplePostRequest"));
        }
    }

    @Test(dataProvider = "okhttpGsonClients", dataProviderClass = JavaClientModelTestSupport.class)
    public void testNamedAnyOfMaps(String library) throws Exception {
        String spec = "src/test/resources/3_0/java/anyof-map-alternatives.yaml";
        try (Workspace workspace = new Workspace()) {
            ClassLoader loader = workspace.compile(workspace.okhttpGsonModels(spec, library));
            assertStringOrMap(library, loader.loadClass(MODEL_PACKAGE + "MapFirst"));

            Class<?> envelope = loader.loadClass(MODEL_PACKAGE + "Envelope");
            Object parent = roundTrip(envelope, "{\"payload\":{\"nested\":[1,true]}}");
            Object payload = envelope.getMethod("getPayload").invoke(parent);
            assertTrue(payload.getClass().getMethod("getMapStringObject").invoke(payload) instanceof Map);
            assertRejected(envelope, "{\"payload\":false}");

            Class<?> strings = loader.loadClass(MODEL_PACKAGE + "StringValues");
            Object stringMap = roundTrip(strings, "{\"key\":\"value\"}");
            assertEquals(strings.getMethod("getMapStringString").invoke(stringMap), Map.of("key", "value"));
            assertRejected(strings, "{\"key\":1}");

            Class<?> models = loader.loadClass(MODEL_PACKAGE + "ModelValues");
            Object modelMap = roundTrip(models, "{\"key\":{\"name\":\"value\"}}");
            Object item = ((Map<?, ?>) models.getMethod("getMapStringItem").invoke(modelMap)).get("key");
            assertEquals(item.getClass(), loader.loadClass(MODEL_PACKAGE + "Item"));
            assertEquals(item.getClass().getMethod("getName").invoke(item), "value");
            assertRejected(models, "{\"key\":{}}");
        }
    }

    private static void assertStringOrMap(String library, Class<?> type) throws Exception {
        Object string = roundTrip(type, "\"text\"");
        assertEquals(type.getMethod("getActualInstance").invoke(string), "text");
        assertEquals(type.getMethod("getString").invoke(string), "text");

        for (String json : new String[]{"{}", "{\"s\":\"abc\",\"n\":1,\"b\":true,\"obj\":{\"a\":2},\"list\":[false,null]}"}) {
            Object wrapper = roundTrip(type, json);
            Object map = type.getMethod("getActualInstance").invoke(wrapper);
            assertTrue(map instanceof Map);
            assertSame(type.getMethod("getMapStringObject").invoke(wrapper), map);
            Object constructed = type.getConstructor(OKHTTP.equals(library) ? Map.class : Object.class).newInstance(map);
            assertSame(type.getMethod("getMapStringObject").invoke(constructed), map);
            assertEquals(JsonParser.parseString(write(constructed)), JsonParser.parseString(json));
        }

        // Gson reads null map entries but omits null object members by default.
        Object withNull = read("{\"key\":null}", type);
        Map<?, ?> map = (Map<?, ?>) type.getMethod("getMapStringObject").invoke(withNull);
        assertTrue(map.containsKey("key"));
        assertNull(map.get("key"));
        assertEquals(JsonParser.parseString(write(withNull)), JsonParser.parseString("{}"));

        for (String invalid : new String[]{"false", "42", "[]"}) {
            assertRejected(type, invalid);
        }
        assertThatThrownBy(() -> type.getMethod("setActualInstance", Object.class).invoke(string, false))
                .hasCauseInstanceOf(RuntimeException.class);
    }

    private static Object roundTrip(Class<?> type, String json) throws Exception {
        JsonElement element = JsonParser.parseString(json);
        type.getMethod("validateJsonElement", JsonElement.class).invoke(null, element);
        Object wrapper = read(json, type);
        assertEquals(JsonParser.parseString(write(wrapper)), element);
        return wrapper;
    }

    private static void assertRejected(Class<?> type, String json) {
        assertThatThrownBy(() -> type.getMethod("validateJsonElement", JsonElement.class)
                .invoke(null, JsonParser.parseString(json))).hasCauseInstanceOf(IOException.class);
        assertThatThrownBy(() -> read(json, type)).hasCauseInstanceOf(JsonSyntaxException.class);
    }
}
