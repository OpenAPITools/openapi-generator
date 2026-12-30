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

import com.google.gson.JsonParser;
import org.testng.annotations.Test;

import java.util.Map;

import static org.openapitools.codegen.java.JavaClientModelTestSupport.*;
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
}
