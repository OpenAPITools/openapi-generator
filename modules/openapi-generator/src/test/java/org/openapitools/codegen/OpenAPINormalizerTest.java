/*
 * Copyright 2018 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     https://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.openapitools.codegen;

import io.swagger.parser.OpenAPIParser;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.PathItem;
import io.swagger.v3.oas.models.media.*;
import io.swagger.v3.oas.models.parameters.Parameter;
import io.swagger.v3.oas.models.responses.ApiResponse;
import io.swagger.v3.oas.models.security.SecurityScheme;
import io.swagger.v3.parser.core.models.ParseOptions;
import org.openapitools.codegen.utils.ModelUtils;
import org.testng.annotations.Test;

import javax.tools.JavaCompiler;
import javax.tools.ToolProvider;
import java.io.File;
import java.io.IOException;
import java.math.BigDecimal;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.*;
import java.util.stream.Stream;

import static org.openapitools.codegen.CodegenConstants.X_ENUM_DESCRIPTIONS;
import static org.testng.Assert.*;

public class OpenAPINormalizerTest {

    private static final String SIMPLIFY_ONE_OF_ANY_OF = "SIMPLIFY_ONEOF_ANYOF";
    private static final String SIMPLIFY_ONEOF_ANYOF_ENUM = "SIMPLIFY_ONEOF_ANYOF_ENUM";
    private static final String REF_AS_PARENT_IN_ALLOF = "REF_AS_PARENT_IN_ALLOF";
    private static final String X_PARENT = "x-parent";
    private static final String X_INTERNAL = "x-internal";

    @Test
    public void testAllOfMemberWithValidationAndPropertiesIsKept() {
        // A schema carrying `properties` but omitting `type: object`, next to a validation keyword,
        // is a model -- not "validation without a type". It used to be classified as unsupported and
        // silently dropped from allOf, so every model inheriting it lost those properties.
        OpenAPI openAPI = TestUtils.parseSpec(
                "src/test/resources/3_0/allof-member-with-validation-and-properties.yaml");

        Schema child = openAPI.getComponents().getSchemas().get("Child");
        assertNotNull(child.getAllOf());
        assertTrue(refsParent(child), "precondition: Child starts out referencing Parent");

        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, new HashMap<>());
        openAPINormalizer.normalize();

        Schema normalizedChild = openAPI.getComponents().getSchemas().get("Child");
        assertNotNull(normalizedChild.getAllOf(),
                "the whole allOf was dropped, so Child lost the inherited properties");
        assertTrue(refsParent(normalizedChild),
                "the allOf member carrying alpha/beta was dropped, so Child lost those properties");
    }

    private static boolean refsParent(Schema schema) {
        if (schema.getAllOf() == null) {
            return false;
        }
        for (Object item : schema.getAllOf()) {
            String ref = ((Schema) item).get$ref();
            if (ref != null && ref.endsWith("/Parent")) {
                return true;
            }
        }
        return false;
    }

    @Test
    public void testOpenAPINormalizerOtherThanObjectWithProperties()
    {
        // to test the rule REF_AS_PARENT_IN_ALLOF
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/issue_21680_array_with_properties.yaml");

        Schema schema = openAPI.getComponents().getSchemas().get("errors");
        assertNotNull(schema);
        assertNotNull(schema.getProperties());

        Map<String, String> options = new HashMap<>();
        options.put("REMOVE_PROPERTIES_FROM_TYPE_OTHER_THAN_OBJECT", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema schema2 = openAPI.getComponents().getSchemas().get("errors");
        assertNotNull(schema2);
        assertNull(schema2.getProperties());
    }

    @Test
    public void testOpenAPINormalizerRefAsParentInAllOf() {
        // to test the rule REF_AS_PARENT_IN_ALLOF
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/allOf_extension_parent.yaml");

        Schema<?> anotherPerson = openAPI.getComponents().getSchemas().get("AnotherPerson");
        assertNull(anotherPerson.getExtensions());

        Schema<?>person = openAPI.getComponents().getSchemas().get("Person");
        assertEquals(person.getExtensions().get(X_PARENT), "abstract");

        Schema<?> preNormPersonA = openAPI.getComponents().getSchemas().get("PersonA");
        assertNull(preNormPersonA.getExtensions());
        Schema<?> preNormPersonB = openAPI.getComponents().getSchemas().get("PersonB");
        assertNull(preNormPersonB.getExtensions());

        Map<String, String> options = new HashMap<>();
        options.put(REF_AS_PARENT_IN_ALLOF, "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema<?>schema3 = openAPI.getComponents().getSchemas().get("AnotherPerson");
        assertEquals(schema3.getExtensions().get(X_PARENT), true);

        Schema<?>schema4 = openAPI.getComponents().getSchemas().get("AnotherParent");
        assertEquals(schema4.getExtensions().get(X_PARENT), true);

        Schema<?>schema5 = openAPI.getComponents().getSchemas().get("Person");
        assertEquals(schema5.getExtensions().get(X_PARENT), "abstract");

        // Verify that all allOf refs gets marked as parents
        Schema<?>schemaWithTwoParents = openAPI.getComponents().getSchemas().get("SchemaWithTwoAllOfRefs");
        assertNull(schemaWithTwoParents.getExtensions());
        Schema<?>personA = openAPI.getComponents().getSchemas().get("PersonA");
        assertEquals(personA.getExtensions().get(X_PARENT), true);
        Schema<?>personB = openAPI.getComponents().getSchemas().get("PersonB");
        assertEquals(personB.getExtensions().get(X_PARENT), true);
    }

    @Test
    public void testOpenAPINormalizerRefAsParentInAllOfAndRefactorAllOfWithProperties() {
        // to test the both REF_AS_PARENT_IN_ALLOF and REFACTOR_ALLOF_WITH_PROPERTIES_ONLY
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/allOf_extension_parent.yaml");

        Schema<?> schema = openAPI.getComponents().getSchemas().get("Child");
        assertNull(schema.getExtensions());

        Schema<?> schema2 = openAPI.getComponents().getSchemas().get("Ancestor");
        assertNull(schema2.getExtensions());

        Map<String, String> options = new HashMap<>();
        options.put(REF_AS_PARENT_IN_ALLOF, "true");
        options.put("REFACTOR_ALLOF_WITH_PROPERTIES_ONLY", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema<?> schema3 = openAPI.getComponents().getSchemas().get("Ancestor");
        assertEquals(schema3.getExtensions().get(X_PARENT), true);

        Schema<?> schema4 = openAPI.getComponents().getSchemas().get("Child");
        assertNull(schema4.getExtensions());
    }

    @Test
    public void testOpenAPINormalizerRefactorAllofWithMetadataOnlySchemas() {
        // to test the rule REF_AS_PARENT_IN_ALLOF
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/allof_with_metadata_only_schemas.yaml");

        Schema schema = openAPI.getComponents().getSchemas().get("ReferenceNumber");
        assertEquals(schema.getAllOf().size(), 3);
        assertEquals(((Schema) schema.getAllOf().get(2)).getExample(), "IEAN1234");

        Map<String, String> options = new HashMap<>();
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema schema2 = openAPI.getComponents().getSchemas().get("ReferenceNumber");
        assertEquals(schema2.getAllOf().size(), 1);
        assertEquals(schema2.getExample(), "IEAN1234");
        assertEquals(((Schema) schema2.getAllOf().get(0)).get$ref(), "#/components/schemas/IEAN8");
    }

    @Test
    public void testOpenAPINormalizerEnableKeepOnlyFirstTagInOperation() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/enableKeepOnlyFirstTagInOperation_test.yaml");

        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getTags().size(), 2);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getDelete().getTags().size(), 1);

        Map<String, String> options = new HashMap<>();
        options.put("KEEP_ONLY_FIRST_TAG_IN_OPERATION", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getTags().size(), 1);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getDelete().getTags().size(), 1);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getTags().get(0), "person");
    }

    @Test
    public void testOpenAPINormalizerRemoveAnyOfOneOfAndKeepPropertiesOnly() {
        // to test the rule REMOVE_ANYOF_ONEOF_AND_KEEP_PROPERTIES_ONLY
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/removeAnyOfOneOfAndKeepPropertiesOnly_test.yaml");

        Schema schema = openAPI.getComponents().getSchemas().get("Person");
        assertEquals(schema.getAnyOf().size(), 2);

        Map<String, String> options = new HashMap<>();
        options.put("REMOVE_ANYOF_ONEOF_AND_KEEP_PROPERTIES_ONLY", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema schema3 = openAPI.getComponents().getSchemas().get("Person");
        assertNull(schema.getAnyOf());
    }


    @Test
    public void testOpenAPINormalizerSimplifyOneOfAnyOfStringAndEnumString() {
        // to test the rule SIMPLIFY_ONEOF_ANYOF_STRING_AND_ENUM_STRING
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/simplifyAnyOfStringAndEnumString_test.yaml");

        Schema schema = openAPI.getComponents().getSchemas().get("AnyOfTest");
        assertEquals(schema.getAnyOf().size(), 2);

        Map<String, String> options = new HashMap<>();
        options.put("SIMPLIFY_ANYOF_STRING_AND_ENUM_STRING", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema schema3 = openAPI.getComponents().getSchemas().get("AnyOfTest");
        assertNull(schema3.getAnyOf());
        assertTrue(schema3 instanceof StringSchema);
        assertTrue(schema3.getEnum().size() > 0);
    }

    @Test
    public void testSimplifyOneOfAnyOfEnum() throws Exception {
        // Load OpenAPI spec from external YAML file
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/simplifyOneOfWithEnums_test.yaml");

        // Test with rule enabled (default)
        Map<String, String> options = new HashMap<>();
        options.put(SIMPLIFY_ONEOF_ANYOF_ENUM, "true");
        OpenAPINormalizer normalizer = new OpenAPINormalizer(openAPI, options);
        normalizer.normalize();

        // Verify component schema was simplified
        Schema colorSchema = openAPI.getComponents().getSchemas().get("ColorEnum");
        assertNull(colorSchema.getOneOf());
        assertEquals(colorSchema.getType(), "string");
        assertEquals(colorSchema.getEnum(), Arrays.asList("red", "green", "blue", "yellow", "purple"));

        Schema statusSchema = openAPI.getComponents().getSchemas().get("StatusEnum");
        assertNull(statusSchema.getOneOf());
        assertEquals(statusSchema.getType(), "number");
        assertEquals(statusSchema.getEnum(), Arrays.asList(1, 2, 3));

        // Verify parameter schema was simplified
        Parameter param = openAPI.getPaths().get("/test").getGet().getParameters().get(0);
        assertNull(param.getSchema().getOneOf());
        assertEquals(param.getSchema().getType(), "string");
        assertEquals(param.getSchema().getEnum(), Arrays.asList("option1", "option2"));

        // Verify parameter schema was simplified
        Parameter anyOfParam = openAPI.getPaths().get("/test").getGet().getParameters().get(1);
        assertNull(anyOfParam.getSchema().getAnyOf());
        assertEquals(anyOfParam.getSchema().getType(), "string");
        assertEquals(anyOfParam.getSchema().getEnum(), Arrays.asList("anyof 1", "anyof 2"));
        assertEquals(anyOfParam.getSchema().getExtensions().get(X_ENUM_DESCRIPTIONS), Arrays.asList("title 1", "title 2"));

        Schema combinedRefsEnum = openAPI.getComponents().getSchemas().get("combinedRefsEnum");

        assertEquals(anyOfParam.getSchema().getType(), "string");
        assertNull(combinedRefsEnum.get$ref());
        assertEquals(combinedRefsEnum.getEnum(), Arrays.asList("A", "B", "C", "D"));
        assertNull(combinedRefsEnum.getOneOf());

        // Test with rule disabled
        OpenAPI openAPI2 = TestUtils.parseSpec("src/test/resources/3_0/simplifyOneOfWithEnums_test.yaml");
        Map<String, String> options2 = new HashMap<>();
        options2.put(SIMPLIFY_ONEOF_ANYOF_ENUM, "false");
        OpenAPINormalizer normalizer2 = new OpenAPINormalizer(openAPI2, options2);
        normalizer2.normalize();

        // oneOf will be removed, as they are in this normalizer if a primitive type has a oneOf
        Schema colorSchema2 = openAPI2.getComponents().getSchemas().get("ColorEnum");
        assertNull(colorSchema2.getOneOf());
        assertNull(colorSchema2.getEnum());

        //If you put string on every subscheme of oneOf, it does not remove it. This might need a fix at some other time
        Parameter param2 = openAPI2.getPaths().get("/test").getGet().getParameters().get(0);
        assertNotNull(param2.getSchema().getOneOf());
        assertNull(param2.getSchema().getEnum());

        //but here it does
        Parameter anyOfParam2 = openAPI2.getPaths().get("/test").getGet().getParameters().get(1);
        assertNull(anyOfParam2.getSchema().getOneOf());
        assertNull(anyOfParam2.getSchema().getEnum());

    }

    @Test
    public void testOpenAPINormalizerSimplifyOneOfAnyOf() {
        // to test the rule SIMPLIFY_ONEOF_ANYOF
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/simplifyOneOfAnyOf_test.yaml");

        Schema schema = openAPI.getComponents().getSchemas().get("AnyOfTest");
        assertEquals(schema.getAnyOf().size(), 4);
        assertNull(schema.getNullable());

        Schema schema2 = openAPI.getComponents().getSchemas().get("OneOfTest");
        assertEquals(schema2.getOneOf().size(), 4);
        assertNull(schema2.getNullable());

        Schema schema2b = openAPI.getComponents().getSchemas().get("OneOfTest2");
        assertEquals(schema2b.getOneOf().size(), 2);
        assertNull(schema2b.getNullable());

        Schema schema5 = openAPI.getComponents().getSchemas().get("OneOfNullableTest");
        assertEquals(schema5.getOneOf().size(), 3);
        assertNull(schema5.getNullable());

        Schema schema7 = openAPI.getComponents().getSchemas().get("Parent");
        assertEquals(((Schema) schema7.getProperties().get("number")).getAnyOf().size(), 1);

        Schema schema9 = openAPI.getComponents().getSchemas().get("AnyOfStringArrayOfString");
        assertEquals(schema9.getAnyOf().size(), 2);

        Schema schema11 = openAPI.getComponents().getSchemas().get("AnyOfAnyType");
        assertEquals(schema11.getAnyOf().size(), 6);

        Schema schema13 = openAPI.getComponents().getSchemas().get("OneOfAnyType");
        assertEquals(schema13.getOneOf().size(), 6);

        Schema schema15 = openAPI.getComponents().getSchemas().get("AnyOfAnyTypeWithRef");
        assertEquals(schema15.getAnyOf().size(), 6);

        Schema schema17 = openAPI.getComponents().getSchemas().get("ParentWithOneOfProperty");
        assertEquals(((Schema) schema17.getProperties().get("number")).getOneOf().size(), 1);

        Schema schema19 = openAPI.getComponents().getSchemas().get("SingleAnyOfTest");
        assertEquals(schema19.getAnyOf().size(), 1);

        Map<String, String> options = new HashMap<>();
        options.put(SIMPLIFY_ONE_OF_ANY_OF, "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema schema3 = openAPI.getComponents().getSchemas().get("AnyOfTest");
        assertNull(schema3.getAnyOf());
        assertTrue(schema3 instanceof StringSchema);
        assertTrue(schema3.getNullable());

        Schema schema4 = openAPI.getComponents().getSchemas().get("OneOfTest");
        assertNull(schema4.getOneOf());
        assertTrue(schema4 instanceof IntegerSchema);
        assertTrue(schema4.getNullable());

        Schema schema4b = openAPI.getComponents().getSchemas().get("OneOfTest2");
        assertNull(schema4b.getOneOf());
        assertTrue(schema4b instanceof StringSchema);
        assertTrue(schema4b.getNullable());

        Schema schema6 = openAPI.getComponents().getSchemas().get("OneOfNullableTest");
        assertEquals(schema6.getOneOf().size(), 2);
        assertTrue(schema6.getNullable());

        Schema schema8 = openAPI.getComponents().getSchemas().get("Parent");
        assertEquals(((Schema) schema8.getProperties().get("number")).get$ref(), "#/components/schemas/Number");

        Schema schema10 = openAPI.getComponents().getSchemas().get("AnyOfStringArrayOfString");
        assertEquals(schema10.getAnyOf().size(), 2);

        Schema schema12 = openAPI.getComponents().getSchemas().get("AnyOfAnyType");
        assertEquals(schema12.getAnyOf(), null);
        assertEquals(schema12.getType(), null);

        Schema schema14 = openAPI.getComponents().getSchemas().get("OneOfAnyType");
        assertEquals(schema14.getOneOf(), null);
        assertEquals(schema14.getType(), null);

        Schema schema16 = openAPI.getComponents().getSchemas().get("AnyOfAnyTypeWithRef");
        assertEquals(schema16.getAnyOf(), null);
        assertEquals(schema16.getType(), null);

        Schema schema18 = openAPI.getComponents().getSchemas().get("ParentWithOneOfProperty");
        assertEquals(((Schema) schema18.getProperties().get("number")).get$ref(), "#/components/schemas/Number");

        Schema schema20 = openAPI.getComponents().getSchemas().get("SingleAnyOfTest");
        assertEquals(schema20.getAnyOf(), null);
        assertEquals(schema20.getType(), "string");
        assertEquals(schema20.getEnum().size(), 2);
    }

    @Test
    public void testOpenAPINormalizerSimplifyOneOfWithSingleRef() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/simplifyOneOfAnyOf_test.yaml");

        Schema oneOfWithSingleRef = openAPI.getComponents().getSchemas().get("ParentWithOneOfProperty");
        assertEquals(((Schema) oneOfWithSingleRef.getProperties().get("number")).getOneOf().size(), 1);

        Map<String, String> options = new HashMap<>();
        options.put(SIMPLIFY_ONE_OF_ANY_OF, "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        oneOfWithSingleRef = openAPI.getComponents().getSchemas().get("ParentWithOneOfProperty");
        assertEquals(((Schema) oneOfWithSingleRef.getProperties().get("number")).get$ref(), "#/components/schemas/Number");
    }

    @Test
    public void testOpenAPINormalizerSimplifyBooleanEnum() {
        // to test the rule SIMPLIFY_BOOLEAN_ENUM
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/simplifyBooleanEnum_test.yaml");

        Schema schema = openAPI.getComponents().getSchemas().get("BooleanEnumTest");
        assertEquals(schema.getProperties().size(), 3);
        assertTrue(schema.getProperties().get("boolean_enum") instanceof BooleanSchema);
        BooleanSchema bs = (BooleanSchema) schema.getProperties().get("boolean_enum");
        assertEquals(bs.getEnum().size(), 2);

        Map<String, String> options = new HashMap<>();
        options.put("SIMPLIFY_BOOLEAN_ENUM", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema schema3 = openAPI.getComponents().getSchemas().get("BooleanEnumTest");
        assertEquals(schema.getProperties().size(), 3);
        assertTrue(schema.getProperties().get("boolean_enum") instanceof BooleanSchema);
        BooleanSchema bs2 = (BooleanSchema) schema.getProperties().get("boolean_enum");
        assertNull(bs2.getEnum()); //ensure the enum has been erased
    }

    @Test
    public void testOpenAPINormalizerSimplifyBooleanEnumWithComposedSchema() {
        // to test the rule SIMPLIFY_BOOLEAN_ENUM
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/simplifyBooleanEnum_test.yaml");

        Schema schema = openAPI.getComponents().getSchemas().get("ComposedSchemaBooleanEnumTest");
        assertEquals(schema.getProperties().size(), 3);
        assertTrue(schema.getProperties().get("boolean_enum") instanceof BooleanSchema);
        BooleanSchema bs = (BooleanSchema) schema.getProperties().get("boolean_enum");
        assertEquals(bs.getEnum().size(), 2);

        Map<String, String> options = new HashMap<>();
        options.put("SIMPLIFY_BOOLEAN_ENUM", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema schema3 = openAPI.getComponents().getSchemas().get("ComposedSchemaBooleanEnumTest");
        assertEquals(schema.getProperties().size(), 3);
        assertTrue(schema.getProperties().get("boolean_enum") instanceof BooleanSchema);
        BooleanSchema bs2 = (BooleanSchema) schema.getProperties().get("boolean_enum");
        assertNull(bs2.getEnum()); //ensure the enum has been erased
    }

    @Test
    public void testOpenAPINormalizerSetTagsInAllOperations() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/enableKeepOnlyFirstTagInOperation_test.yaml");

        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getTags().size(), 2);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getDelete().getTags().size(), 1);

        Map<String, String> options = new HashMap<>();
        options.put("SET_TAGS_FOR_ALL_OPERATIONS", "core");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getTags().size(), 1);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getDelete().getTags().size(), 1);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getTags().get(0), "core");
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getDelete().getTags().get(0), "core");
    }

    @Test
    public void testOpenAPINormalizerSetTagsToOperationId() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/enableKeepOnlyFirstTagInOperation_test.yaml");

        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getTags().size(), 2);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getDelete().getTags().size(), 1);

        Map<String, String> options = new HashMap<>();
        options.put("SET_TAGS_TO_OPERATIONID", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getTags().size(), 1);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getDelete().getTags().size(), 1);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getTags().get(0), "list");
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getDelete().getTags().get(0), "delete");
    }

    @Test
    public void testOpenAPINormalizerSetTagsToVendorExtension() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/enableSetTagsToVendorExtension_test.yaml");

        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getTags().size(), 2);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getExtensions().size(), 1);

        Map<String, String> options = new HashMap<>();
        options.put("SET_TAGS_TO_VENDOR_EXTENSION", "x-tags");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getTags().size(), 1);
    }

    @Test
    public void testAddUnsignedToIntegerWithInvalidMaxValue() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/addUnsignedToIntegerWithInvalidMaxValue_test.yaml");

        Schema person = openAPI.getComponents().getSchemas().get("Person");
        assertNull(((Schema) person.getProperties().get("integer")).getExtensions());
        assertNull(((Schema) person.getProperties().get("int32")).getExtensions());
        assertNull(((Schema) person.getProperties().get("int64")).getExtensions());
        assertNull(((Schema) person.getProperties().get("integer_max")).getExtensions());
        assertNull(((Schema) person.getProperties().get("int32_max")).getExtensions());
        assertNull(((Schema) person.getProperties().get("int64_max")).getExtensions());

        Map<String, String> options = new HashMap<>();
        options.put("ADD_UNSIGNED_TO_INTEGER_WITH_INVALID_MAX_VALUE", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema person2 = openAPI.getComponents().getSchemas().get("Person");
        assertNull(((Schema) person2.getProperties().get("integer")).getExtensions());
        assertNull(((Schema) person2.getProperties().get("int32")).getExtensions());
        assertNull(((Schema) person2.getProperties().get("int64")).getExtensions());
        assertTrue((Boolean) ((Schema) person2.getProperties().get("integer_max")).getExtensions().get("x-unsigned"));
        assertTrue((Boolean) ((Schema) person2.getProperties().get("int32_max")).getExtensions().get("x-unsigned"));
        assertTrue((Boolean) ((Schema) person2.getProperties().get("int64_max")).getExtensions().get("x-unsigned"));
    }

    @Test
    public void testOpenAPINormalizerConvertEnumNullToNullable() {
        // to test the rule SIMPLIFY_ONEOF_ANYOF, which now also covers CONVERT_ENUM_NULL_TO_NULLABLE (removed)
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/convertEnumNullToNullable_test.yaml");

        Schema schema = openAPI.getComponents().getSchemas().get("AnyOfTest");
        assertEquals(schema.getAnyOf().size(), 4);
        assertNull(schema.getNullable());

        Map<String, String> options = new HashMap<>();
        options.put(SIMPLIFY_ONE_OF_ANY_OF, "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema schema3 = openAPI.getComponents().getSchemas().get("AnyOfTest");
        assertEquals(schema3.getAnyOf().size(), 2);
        assertTrue(schema3.getNullable());
    }

    @Test
    public void testOpenAPINormalizerDefaultRules() {
        // to test the rule SIMPLIFY_ONEOF_ANYOF, which now also covers CONVERT_ENUM_NULL_TO_NULLABLE (removed)
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/convertEnumNullToNullable_test.yaml");

        Schema schema = openAPI.getComponents().getSchemas().get("AnyOfTest");
        assertEquals(schema.getAnyOf().size(), 4);
        assertNull(schema.getNullable());

        Map<String, String> options = new HashMap<>();
        // SIMPLIFY_ONEOF_ANYOF is switched on by default as part of v7.0.0 release
        //options.put("SIMPLIFY_ONEOF_ANYOF", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema schema3 = openAPI.getComponents().getSchemas().get("AnyOfTest");
        assertEquals(schema3.getAnyOf().size(), 2);
        assertTrue(schema3.getNullable());
    }

    @Test
    public void testOpenAPINormalizerDisableAll() {
        // to test the rule SIMPLIFY_ONEOF_ANYOF, which now also covers CONVERT_ENUM_NULL_TO_NULLABLE (removed)
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/convertEnumNullToNullable_test.yaml");

        // before test
        Schema schema = openAPI.getComponents().getSchemas().get("AnyOfTest");
        assertEquals(schema.getAnyOf().size(), 4);
        assertNull(schema.getNullable());

        Map<String, String> options = new HashMap<>();
        options.put("DISABLE_ALL", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        // checks should be the same after test
        Schema schema3 = openAPI.getComponents().getSchemas().get("AnyOfTest");
        assertEquals(schema3.getAnyOf().size(), 4);
        assertNull(schema3.getNullable());
    }

    @Test
    public void testOpenAPINormalizerRefactorAllOfWithPropertiesOnly() {
        // to test the rule REFACTOR_ALLOF_WITH_PROPERTIES_ONLY
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/allOf_extension_parent.yaml");

        ComposedSchema schema = (ComposedSchema) openAPI.getComponents().getSchemas().get("allOfWithProperties");
        assertEquals(schema.getAllOf().size(), 1);
        assertEquals(schema.getProperties().size(), 2);
        assertEquals(((Schema) schema.getProperties().get("isParent")).getType(), "boolean");
        assertEquals(((Schema) schema.getProperties().get("mum_or_dad")).getType(), "string");

        Map<String, String> options = new HashMap<>();
        options.put("REFACTOR_ALLOF_WITH_PROPERTIES_ONLY", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema schema2 = openAPI.getComponents().getSchemas().get("allOfWithProperties");
        assertEquals(schema2.getAllOf().size(), 2);
        assertNull(schema2.getProperties());

        Schema newSchema = (Schema) (schema2.getAllOf().get(1));
        assertEquals(((Schema) newSchema.getProperties().get("isParent")).getType(), "boolean");
        assertEquals(((Schema) newSchema.getProperties().get("mum_or_dad")).getType(), "string");
        assertEquals(newSchema.getRequired().get(0), "isParent");
    }

    @Test
    public void testOpenAPINormalizerRefactorAllOfWithPropertiesOnlyKeepsInheritedRequired() {
        // to test the rule REFACTOR_ALLOF_WITH_PROPERTIES_ONLY with required properties declared in the referenced schema
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/allOf_inherited_required.yaml");

        Schema schema = openAPI.getComponents().getSchemas().get("MySchema");
        assertEquals(schema.getAllOf().size(), 1);
        assertEquals(schema.getProperties().size(), 1);

        Map<String, String> options = new HashMap<>();
        options.put("REFACTOR_ALLOF_WITH_PROPERTIES_ONLY", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema schema2 = openAPI.getComponents().getSchemas().get("MySchema");
        assertEquals(schema2.getAllOf().size(), 2);
        assertNull(schema2.getProperties());
        // the required property inherited from the referenced schema stays on the parent schema
        assertEquals(schema2.getRequired(), Arrays.asList("uuid"));

        // the required property declared locally moves with its property
        Schema newSchema = (Schema) (schema2.getAllOf().get(1));
        assertEquals(((Schema) newSchema.getProperties().get("some_property")).getType(), "boolean");
        assertEquals(newSchema.getRequired(), Arrays.asList("some_property"));
    }

    @Test
    public void testOpenAPINormalizerRefactorAllOfWithPropertiesOnlyOnlyInheritedRequired() {
        // to test the rule REFACTOR_ALLOF_WITH_PROPERTIES_ONLY when all required properties are inherited
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/allOf_inherited_required.yaml");

        Map<String, String> options = new HashMap<>();
        options.put("REFACTOR_ALLOF_WITH_PROPERTIES_ONLY", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema schema = openAPI.getComponents().getSchemas().get("MySchemaOnlyInheritedRequired");
        assertEquals(schema.getAllOf().size(), 2);
        assertNull(schema.getProperties());
        assertEquals(schema.getRequired(), Arrays.asList("uuid"));

        Schema newSchema = (Schema) (schema.getAllOf().get(1));
        assertNotNull(newSchema.getProperties().get("some_property"));
        assertNull(newSchema.getRequired());
    }

    @Test
    public void testNormalize31Schema() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/common-parameters.yaml");

        Map<String, String> inputRules = Map.of(
                "NORMALIZE_31SPEC", "true"
        );
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, inputRules);
        openAPINormalizer.normalize();

        Schema pet = openAPI.getComponents().getSchemas().get("Pet");
        // verify schema for property id
        Schema petSchema = (Schema) pet.getProperties().get("id");
        // both type and types are defined
        assertNotNull(petSchema.getType());
        assertNotNull(petSchema.getTypes());
    }

    @Test
    public void testNormalize31BinaryContentMediaType() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/binary-schema.yaml");

        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, Map.of("NORMALIZE_31SPEC", "true"));
        openAPINormalizer.normalize();

        Map<String, Schema> properties = ModelUtils.getSchema(openAPI, "UploadBody").getProperties();

        Schema file = properties.get("file");
        assertEquals(file.getType(), "string");
        assertEquals(file.getFormat(), "binary");

        Schema nullableFile = properties.get("nullableFile");
        assertEquals(nullableFile.getType(), "string");
        assertEquals(nullableFile.getFormat(), "binary");
        assertTrue(nullableFile.getNullable());

        Schema inferredFile = properties.get("inferredFile");
        assertEquals(ModelUtils.getType(inferredFile), "string");
        assertEquals(inferredFile.getType(), "string");
        assertEquals(inferredFile.getFormat(), "binary");

        Schema encodedFile = properties.get("encodedFile");
        assertEquals(encodedFile.getType(), "string");
        assertNull(encodedFile.getFormat());

        Schema image = properties.get("image");
        assertEquals(image.getType(), "string");
        assertNull(image.getFormat());
    }

    @Test
    public void testNormalize31Parameters() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/common-parameters.yaml");

        Map<String, String> inputRules = Map.of(
                "NORMALIZE_31SPEC", "true"
        );
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, inputRules);
        openAPINormalizer.normalize();

        PathItem pathItem = openAPI.getPaths().get("/pet/{petId}");
        assertNotNull(pathItem);

        // check common parameters
        assertEquals(pathItem.getParameters().size(), 1);
        assertNotNull(pathItem.getParameters().get(0).getSchema().getType());
        assertNotNull(pathItem.getParameters().get(0).getSchema().getTypes());

        // check operation (delete) parameters
        assertEquals(pathItem.getDelete().getParameters().size(), 1);
        assertNotNull(pathItem.getDelete().getParameters().get(0).getSchema().getType());
        assertNotNull(pathItem.getDelete().getParameters().get(0).getSchema().getTypes());
    }

    @Test
    public void testNormalize31ExclusiveMinMaxNumericOnly() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/exclusive-min-max.yaml");

        OpenAPINormalizer n = new OpenAPINormalizer(openAPI, Map.of("NORMALIZE_31SPEC", "true"));
        n.normalize();

        Schema<?> schema = openAPI.getPaths()
                .get("/x")
                .getGet()
                .getParameters()
                .get(0)
                .getSchema();

        // exclusiveMinimum: 0
        assertEquals(new BigDecimal("0"), schema.getExclusiveMinimumValue());
        assertEquals(new BigDecimal("0"), schema.getMinimum());
        assertEquals(Boolean.TRUE, schema.getExclusiveMinimum());

        // exclusiveMaximum: 10
        assertEquals(new BigDecimal("10"), schema.getExclusiveMaximumValue());
        assertEquals(new BigDecimal("10"), schema.getMaximum());
        assertEquals(Boolean.TRUE, schema.getExclusiveMaximum());
    }

    @Test
    public void testNormalize31ExclusiveMinMaxStricterThanMinMax() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/exclusive-min-max.yaml");

        OpenAPINormalizer n = new OpenAPINormalizer(openAPI, Map.of("NORMALIZE_31SPEC", "true"));
        n.normalize();

        Schema<?> schema = openAPI.getPaths()
                .get("/foo")
                .getGet()
                .getParameters()
                .get(0)
                .getSchema();

        assertEquals(new BigDecimal("1"), schema.getExclusiveMinimumValue());
        assertEquals(new BigDecimal("1"), schema.getMinimum());
        assertEquals(Boolean.TRUE, schema.getExclusiveMinimum());

        assertEquals(new BigDecimal("10"), schema.getExclusiveMaximumValue());
        assertEquals(new BigDecimal("10"), schema.getMaximum());
        assertEquals(Boolean.TRUE, schema.getExclusiveMaximum());
    }

    @Test
    public void testNormalize31ExclusiveMinMaxEqualToMinMax() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/exclusive-min-max.yaml");

        OpenAPINormalizer n = new OpenAPINormalizer(openAPI, Map.of("NORMALIZE_31SPEC", "true"));
        n.normalize();

        Schema<?> schema = openAPI.getPaths()
                .get("/bar")
                .getGet()
                .getParameters()
                .get(0)
                .getSchema();

        // minimum: 0 + exclusiveMinimum: 0 → must remain exclusive
        assertEquals(new BigDecimal("0"), schema.getExclusiveMinimumValue());
        assertEquals(new BigDecimal("0"), schema.getMinimum());
        assertEquals(Boolean.TRUE, schema.getExclusiveMinimum());

        // maximum: 10 + exclusiveMaximum: 10 → must remain exclusive
        assertEquals(new BigDecimal("10"), schema.getExclusiveMaximumValue());
        assertEquals(new BigDecimal("10"), schema.getMaximum());
        assertEquals(Boolean.TRUE, schema.getExclusiveMaximum());
    }

    @Test
    public void testNormalize31ExclusiveMinMaxInclusiveStricterThanExclusiveValue() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/exclusive-min-max.yaml");

        OpenAPINormalizer n = new OpenAPINormalizer(openAPI, Map.of("NORMALIZE_31SPEC", "true"));
        n.normalize();

        Schema<?> schema = openAPI.getPaths()
                .get("/baz")
                .getGet()
                .getParameters()
                .get(0)
                .getSchema();

        // minimum: 5 is stricter than exclusiveMinimum: 0 (x >= 5 dominates x > 0)
        assertEquals(new BigDecimal("0"), schema.getExclusiveMinimumValue());
        assertEquals(new BigDecimal("5"), schema.getMinimum());
        assertNull(schema.getExclusiveMinimum());

        // maximum: 10 is stricter than exclusiveMaximum: 11 (x <= 10 dominates x < 11)
        assertEquals(new BigDecimal("11"), schema.getExclusiveMaximumValue());
        assertEquals(new BigDecimal("10"), schema.getMaximum());
        assertNull(schema.getExclusiveMaximum());
    }

    @Test
    public void testNormalize31ExclusiveMinMaxBooleanExclusiveAlreadySet() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/exclusive-min-max.yaml");

        OpenAPINormalizer n = new OpenAPINormalizer(openAPI, Map.of("NORMALIZE_31SPEC", "true"));
        n.normalize();

        Schema<?> schema = openAPI.getPaths()
                .get("/old")
                .getGet()
                .getParameters()
                .get(0)
                .getSchema();

        // 3.0-style boolean exclusive flags should remain intact
        assertEquals(new BigDecimal("0"), schema.getMinimum());
        assertNull(schema.getExclusiveMinimum());

        assertEquals(new BigDecimal("10"), schema.getMaximum());
        assertNull(schema.getExclusiveMaximum());

        // Ensure numeric 3.1 value fields are not unexpectedly set by normalization
        assertNull(schema.getExclusiveMinimumValue());
        assertNull(schema.getExclusiveMaximumValue());
    }


    @Test
    public void testRemoveXInternal() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/enableKeepOnlyFirstTagInOperation_test.yaml");
        Schema s = openAPI.getComponents().getSchemas().get("Dummy");

        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getExtensions(), null);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getDelete().getExtensions().get(X_INTERNAL), true);
        assertEquals(s.getExtensions().get(X_INTERNAL), true);

        Map<String, String> options = Map.of("REMOVE_X_INTERNAL", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema s2 = openAPI.getComponents().getSchemas().get("Dummy");
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getExtensions(), null);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getDelete().getExtensions().get(X_INTERNAL), null);
        assertEquals(s2.getExtensions().get(X_INTERNAL), null);
    }

    @Test
    public void testOperationIdFilter() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/enableKeepOnlyFirstTagInOperation_test.yaml");

        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getExtensions(), null);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getDelete().getExtensions().get(X_INTERNAL), true);

        Map<String, String> options = Map.of("FILTER", "operationId:delete|list");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getExtensions().get("x-internal"), false);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getDelete().getExtensions().get("x-internal"), false);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getPut().getExtensions().get("x-internal"), true);
    }

    @Test
    public void testFilterWithMethod() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/enableKeepOnlyFirstTagInOperation_test.yaml");

        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getExtensions(), null);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getDelete().getExtensions().get(X_INTERNAL), true);

        Map<String, String> options = Map.of("FILTER", "method:get");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getExtensions().get(X_INTERNAL), false);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getDelete().getExtensions().get(X_INTERNAL), true);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getPut().getExtensions().get(X_INTERNAL), true);
    }

    static OpenAPINormalizer.Filter parseOperationsFilter(String filters) {
        OpenAPINormalizer.Filter filter = new OpenAPINormalizer.Filter(filters);
        filter.parse();
        return filter;
    }

    @Test
    public void testOperationsFilterParsing() {
        OpenAPINormalizer.Filter filter;

        // no filter
        filter = parseOperationsFilter(" ");
        assertFalse(filter.hasFilter());

        // invalid filter
        assertThrows(IllegalArgumentException.class, () ->
                parseOperationsFilter("operationId:"));

        assertThrows(IllegalArgumentException.class, () ->
                parseOperationsFilter("invalid:invalid:"));

        // extra spaces are trimmed
        filter = parseOperationsFilter("method:\n\t\t\t\tget");
        assertTrue(filter.hasFilter());
        assertEquals(filter.filteringMethodsMap.get(OpenAPINormalizer.Filter.METHOD), Set.of("get"));
        assertFalse(filter.filteringMethodsMap.containsKey(OpenAPINormalizer.Filter.OPERATION_ID));
        assertFalse(filter.filteringMethodsMap.containsKey(OpenAPINormalizer.Filter.TAG));
        assertFalse(filter.filteringMethodsMap.containsKey(OpenAPINormalizer.Filter.PATH));
        // Verify also compatibility fields
        assertEquals(filter.methodFilters, Set.of("get"));
        assertTrue(filter.operationIdFilters.isEmpty());
        assertTrue(filter.tagFilters.isEmpty());
        assertTrue(filter.pathStartingWithFilters.isEmpty());

        // multiple values separated by pipe
        filter = parseOperationsFilter("operationId:\n\t\t\t\tdelete|\n\t\tlist\t");
        assertTrue(filter.hasFilter());
        assertFalse(filter.filteringMethodsMap.containsKey(OpenAPINormalizer.Filter.METHOD));
        assertEquals(filter.filteringMethodsMap.get(OpenAPINormalizer.Filter.OPERATION_ID), Set.of("delete", "list"));
        assertFalse(filter.filteringMethodsMap.containsKey(OpenAPINormalizer.Filter.TAG));
        assertFalse(filter.filteringMethodsMap.containsKey(OpenAPINormalizer.Filter.PATH));
        // Verify also compatibility fields
        assertTrue(filter.methodFilters.isEmpty());
        assertEquals(filter.operationIdFilters, Set.of("delete", "list"));
        assertTrue(filter.tagFilters.isEmpty());
        assertTrue(filter.pathStartingWithFilters.isEmpty());

        // multiple filters
        filter = parseOperationsFilter("operationId:delete|list;path:/v1");
        assertTrue(filter.hasFilter());
        assertFalse(filter.filteringMethodsMap.containsKey(OpenAPINormalizer.Filter.METHOD));
        assertEquals(filter.filteringMethodsMap.get(OpenAPINormalizer.Filter.OPERATION_ID), Set.of("delete", "list"));
        assertFalse(filter.filteringMethodsMap.containsKey(OpenAPINormalizer.Filter.TAG));
        assertEquals(filter.filteringMethodsMap.get(OpenAPINormalizer.Filter.PATH), Set.of("/v1"));
        // Verify also compatibility fields
        assertTrue(filter.methodFilters.isEmpty());
        assertEquals(filter.operationIdFilters, Set.of("delete", "list"));
        assertTrue(filter.tagFilters.isEmpty());
        assertEquals(filter.pathStartingWithFilters, Set.of("/v1"));
    }

    @Test
    public void testMultiFilterParsing() {
        OpenAPINormalizer.Filter filter = parseOperationsFilter("operationId: delete| list ;  tag : testA |testB ");
        assertEquals(filter.filteringMethodsMap.get(OpenAPINormalizer.Filter.OPERATION_ID), Set.of("delete", "list"));
        assertEquals(filter.filteringMethodsMap.get(OpenAPINormalizer.Filter.TAG), Set.of("testA", "testB"));
        // Verify also compatibility fields
        assertEquals(filter.operationIdFilters, Set.of("delete", "list"));
        assertEquals(filter.tagFilters, Set.of("testA", "testB"));
    }

    @Test
    public void testFilterWithTag() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/enableKeepOnlyFirstTagInOperation_test.yaml");

        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getExtensions(), null);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getDelete().getExtensions().get(X_INTERNAL), true);

        Map<String, String> options = Map.of("FILTER", "tag:basic");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getExtensions().get(X_INTERNAL), false);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getDelete().getExtensions().get(X_INTERNAL), true);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getPut().getExtensions().get(X_INTERNAL), true);
    }

    @Test
    public void testCustomRoleFilter() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/enableKeepOnlyFirstTagInOperation_test.yaml");

        Map<String, String> options = Map.of("FILTER", "role:admin");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options) {
            @Override
            protected OpenAPINormalizer.Filter createFilter(OpenAPI openApi, String filters) {
                return new CustomRoleFilter(filters);
            }
        };
        openAPINormalizer.normalize();

        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getGet().getExtensions().get(X_INTERNAL), true);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getDelete().getExtensions().get(X_INTERNAL), true);
        assertEquals(openAPI.getPaths().get("/person/display/{personId}").getPut().getExtensions().get(X_INTERNAL), false);
    }

    private class CustomRoleFilter extends OpenAPINormalizer.Filter {
        private Set<String> filteredRoles;

        public CustomRoleFilter(String filters) {
            super(filters);
        }

        @Override
        protected void parse(String filterName, String filterValue) {
            if ("role".equals(filterName)) {
                this.filteredRoles = splitByPipe(filterValue);
            } else {
                parseFails(filterName, filterValue);
            }
        }

        @Override
        protected boolean hasCustomFilterMatch(String path, Operation operation) {
            return operation.getExtensions() != null && filteredRoles.contains(operation.getExtensions().get("x-role"));
        }
    }

    @Test
    public void testFilterInvalidSyntaxDoesThrow() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/enableKeepOnlyFirstTagInOperation_test.yaml");

        Map<String, String> options = Map.of("FILTER", "tag ; invalid");
        try {
            new OpenAPINormalizer(openAPI, options).normalize();
            fail("Expected IllegalArgumentException");
        } catch (IllegalArgumentException e) {
            assertEquals(e.getMessage(), "FILTER rule must be in the form of `operationId:name1|name2|name3` or `method:get|post|put` or `tag:tag1|tag2|tag3` or `path:/v1|/v2`. Input: `tag ; invalid`. Error: filter with no value not supported :[tag]");
        }
    }

    @Test
    public void testFilterInvalidFilterDoesThrow() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/enableKeepOnlyFirstTagInOperation_test.yaml");

        Map<String, String> options = Map.of("FILTER", "method:get ; unknown:test");
        try {
            new OpenAPINormalizer(openAPI, options).normalize();
            fail("Expected IllegalArgumentException");
        } catch (IllegalArgumentException e) {
            assertEquals(e.getMessage(), "FILTER rule must be in the form of `operationId:name1|name2|name3` or `method:get|post|put` or `tag:tag1|tag2|tag3` or `path:/v1|/v2`. Input: `method:get ; unknown:test`. Error: filter not supported :[unknown:test]");
        }
    }

    @Test
    public void testSecuritySchemesFilter() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/all_security_schemes.yaml");
        Map<String, String> options = Map.of("SECURITY_SCHEMES_FILTER", "key:api_key1 ; type:oauth2");

        new OpenAPINormalizer(openAPI, options).normalize();

        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("api_key1"), true);
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("api_key2"), false);
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("http1"), false);
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("http2"), false);
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("mutualTLS1"), false);
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("mutualTLS2"), false);
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("oauth2_1"), true);
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("oauth2_2"), true);
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("openIdConnect1"), false);
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("openIdConnect2"), false);

        // Check how we clean up the references to the removed security schemes
        // Global security requirements
        assertTrue(openAPI.getSecurity().stream().anyMatch(map -> map.containsKey("api_key1")));
        assertFalse(openAPI.getSecurity().stream().anyMatch(map -> map.containsKey("api_key2")));
        assertFalse(openAPI.getSecurity().stream().anyMatch(map -> map.containsKey("http1")));
        assertFalse(openAPI.getSecurity().stream().anyMatch(map -> map.containsKey("http2")));
        assertFalse(openAPI.getSecurity().stream().anyMatch(map -> map.containsKey("mutualTLS1")));
        assertFalse(openAPI.getSecurity().stream().anyMatch(map -> map.containsKey("mutualTLS2")));
        assertTrue(openAPI.getSecurity().stream().anyMatch(map -> map.containsKey("oauth2_1")));
        assertTrue(openAPI.getSecurity().stream().anyMatch(map -> map.containsKey("oauth2_2")));
        assertFalse(openAPI.getSecurity().stream().anyMatch(map -> map.containsKey("openIdConnect1")));
        assertFalse(openAPI.getSecurity().stream().anyMatch(map -> map.containsKey("openIdConnect2")));
        // We should leave only one (the original one) empty security requirement object
        assertEquals(openAPI.getSecurity().stream().filter(map -> map.isEmpty()).count(), 1);

        // Paths
        assertTrue(openAPI.getPaths().get("/api_keys").getGet().getSecurity().stream()
                .anyMatch(map -> map.containsKey("api_key1")));
        assertFalse(openAPI.getPaths().get("/api_keys").getGet().getSecurity().stream()
                .anyMatch(map -> map.containsKey("api_key2")));
        assertTrue(openAPI.getPaths().get("/api_key1").getHead().getSecurity().stream()
                .anyMatch(map -> map.containsKey("api_key1")));
        assertFalse(openAPI.getPaths().get("/api_key2").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("api_key2")));
        assertFalse(openAPI.getPaths().get("/httpschemes").getGet().getSecurity().stream()
                .anyMatch(map -> map.containsKey("http1")));
        assertFalse(openAPI.getPaths().get("/httpschemes").getGet().getSecurity().stream()
                .anyMatch(map -> map.containsKey("http2")));
        assertFalse(openAPI.getPaths().get("/http1").getHead().getSecurity().stream()
                .anyMatch(map -> map.containsKey("http1")));
        assertFalse(openAPI.getPaths().get("/http2").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("http2")));
        assertFalse(openAPI.getPaths().get("/mutualTLSschemes").getGet().getSecurity().stream()
                .anyMatch(map -> map.containsKey("mutualTLS1")));
        assertFalse(openAPI.getPaths().get("/mutualTLSschemes").getGet().getSecurity().stream()
                .anyMatch(map -> map.containsKey("mutualTLS2")));
        assertFalse(openAPI.getPaths().get("/mutualTLS1").getHead().getSecurity().stream()
                .anyMatch(map -> map.containsKey("mutualTLS1")));
        assertFalse(openAPI.getPaths().get("/mutualTLS2").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("mutualTLS2")));
        assertTrue(openAPI.getPaths().get("/oauth2schemes").getGet().getSecurity().stream()
                .anyMatch(map -> map.containsKey("oauth2_1")));
        assertTrue(openAPI.getPaths().get("/oauth2schemes").getGet().getSecurity().stream()
                .anyMatch(map -> map.containsKey("oauth2_2")));
        assertTrue(openAPI.getPaths().get("/oauth2_1").getHead().getSecurity().stream()
                .anyMatch(map -> map.containsKey("oauth2_1")));
        assertTrue(openAPI.getPaths().get("/oauth2_2").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("oauth2_2")));
        assertFalse(openAPI.getPaths().get("/openidconnectschemes").getGet().getSecurity().stream()
                .anyMatch(map -> map.containsKey("openIdConnect1")));
        assertFalse(openAPI.getPaths().get("/openidconnectschemes").getGet().getSecurity().stream()
                .anyMatch(map -> map.containsKey("openIdConnect2")));
        assertFalse(openAPI.getPaths().get("/openIdConnect1").getHead().getSecurity().stream()
                .anyMatch(map -> map.containsKey("openIdConnect1")));
        assertFalse(openAPI.getPaths().get("/openIdConnect2").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("openIdConnect2")));
        // One of security requirements becomes empty after clean up - we should remove it
        assertEquals(openAPI.getPaths().get("/multipleSecuritySchemes").getGet().getSecurity().size(), 1);
        // Another requirement should contain only api_key1 and oauth2_1 schemes
        assertEquals(openAPI.getPaths().get("/multipleSecuritySchemes").getGet().getSecurity().get(0).size(), 2);
        assertTrue(openAPI.getPaths().get("/multipleSecuritySchemes").getGet().getSecurity().get(0)
                .containsKey("api_key1"));
        assertTrue(openAPI.getPaths().get("/multipleSecuritySchemes").getGet().getSecurity().get(0)
                .containsKey("oauth2_1"));
        assertEquals(
                openAPI.getPaths().get("/multipleSecuritySchemes").getGet().getSecurity().get(0).get("oauth2_1").size(),
                1);
        assertEquals(
                openAPI.getPaths().get("/multipleSecuritySchemes").getGet().getSecurity().get(0).get("oauth2_1").get(0),
                "read:pets");
        // Callbacks defined inline
        assertTrue(openAPI.getPaths().get("/callbackInline").getPost().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("api_key1")));
        assertFalse(openAPI.getPaths().get("/callbackInline").getPost().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("api_key2")));
        assertFalse(openAPI.getPaths().get("/callbackInline").getPost().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("http1")));
        assertFalse(openAPI.getPaths().get("/callbackInline").getPost().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("http2")));
        assertFalse(openAPI.getPaths().get("/callbackInline").getPost().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("mutualTLS1")));
        assertFalse(openAPI.getPaths().get("/callbackInline").getPost().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("mutualTLS2")));
        assertTrue(openAPI.getPaths().get("/callbackInline").getPost().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("oauth2_1")));
        assertTrue(openAPI.getPaths().get("/callbackInline").getPost().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("oauth2_2")));
        assertFalse(openAPI.getPaths().get("/callbackInline").getPost().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("openIdConnect1")));
        assertFalse(openAPI.getPaths().get("/callbackInline").getPost().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("openIdConnect2")));
        // We should leave only one (the original one) empty security requirement object
        assertEquals(openAPI.getPaths().get("/callbackInline").getPost().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .filter(map -> map.isEmpty()).count(), 1);

        // Webhooks
        assertTrue(openAPI.getWebhooks().get("webhookAllSecuritySchemes").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("api_key1")));
        assertFalse(openAPI.getWebhooks().get("webhookAllSecuritySchemes").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("api_key2")));
        assertFalse(openAPI.getWebhooks().get("webhookAllSecuritySchemes").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("http1")));
        assertFalse(openAPI.getWebhooks().get("webhookAllSecuritySchemes").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("http2")));
        assertFalse(openAPI.getWebhooks().get("webhookAllSecuritySchemes").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("mutualTLS1")));
        assertFalse(openAPI.getWebhooks().get("webhookAllSecuritySchemes").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("mutualTLS2")));
        assertTrue(openAPI.getWebhooks().get("webhookAllSecuritySchemes").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("oauth2_1")));
        assertTrue(openAPI.getWebhooks().get("webhookAllSecuritySchemes").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("oauth2_2")));
        assertFalse(openAPI.getWebhooks().get("webhookAllSecuritySchemes").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("openIdConnect1")));
        assertFalse(openAPI.getWebhooks().get("webhookAllSecuritySchemes").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("openIdConnect2")));
        // We should leave only one (the original one) empty security requirement object
        assertEquals(openAPI.getWebhooks().get("webhookAllSecuritySchemes").getPost().getSecurity().stream()
                .filter(map -> map.isEmpty()).count(), 1);

        // Callbacks from Components
        assertTrue(openAPI.getComponents().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("api_key1")));
        assertFalse(openAPI.getComponents().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("api_key2")));
        assertFalse(openAPI.getComponents().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("http1")));
        assertFalse(openAPI.getComponents().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("http2")));
        assertFalse(openAPI.getComponents().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("mutualTLS1")));
        assertFalse(openAPI.getComponents().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("mutualTLS2")));
        assertTrue(openAPI.getComponents().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("oauth2_1")));
        assertTrue(openAPI.getComponents().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("oauth2_2")));
        assertFalse(openAPI.getComponents().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("openIdConnect1")));
        assertFalse(openAPI.getComponents().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream()
                .anyMatch(map -> map.containsKey("openIdConnect2")));
        // We should leave only one (the original one) empty security requirement object
        assertEquals(openAPI.getComponents().getCallbacks().get("callbackAllSecuritySchemes")
                .get("{$request.body#/callbackUrl}").getPost().getSecurity().stream().filter(map -> map.isEmpty())
                .count(), 1);

        // Path items from Components
        // Get operation
        assertTrue(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getGet().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("api_key1")));
        assertFalse(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getGet().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("api_key2")));
        assertFalse(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getGet().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("http1")));
        assertFalse(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getGet().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("http2")));
        assertFalse(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getGet().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("mutualTLS1")));
        assertFalse(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getGet().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("mutualTLS2")));
        assertTrue(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getGet().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("oauth2_1")));
        assertTrue(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getGet().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("oauth2_2")));
        assertFalse(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getGet().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("openIdConnect1")));
        assertFalse(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getGet().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("openIdConnect2")));
        // We should leave only one (the original one) empty security requirement object
        assertEquals(openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getGet().getSecurity().stream()
                .filter(map -> map.isEmpty()).count(), 1);

        // The same for POST operation
        assertTrue(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getPost().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("api_key1")));
        assertFalse(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getPost().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("api_key2")));
        assertFalse(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getPost().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("http1")));
        assertFalse(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getPost().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("http2")));
        assertFalse(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getPost().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("mutualTLS1")));
        assertFalse(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getPost().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("mutualTLS2")));
        assertTrue(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getPost().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("oauth2_1")));
        assertTrue(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getPost().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("oauth2_2")));
        assertFalse(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getPost().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("openIdConnect1")));
        assertFalse(
                openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getPost().getSecurity().stream()
                        .anyMatch(map -> map.containsKey("openIdConnect2")));
        // We should leave only one (the original one) empty security requirement object
        assertEquals(openAPI.getComponents().getPathItems().get("pathItemAllSecuritySchemes").getPost().getSecurity().stream()
                .filter(map -> map.isEmpty()).count(), 1);
    }

    @Test
    public void testSecuritySchemesFilterAndBearerAuthName() {
        // We expect that api_key1 scheme will be converted to bearer auth at first and
        // then the filter will be applied
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/all_security_schemes.yaml");
        Map<String, String> options = Map.of("SECURITY_SCHEMES_FILTER", "key:api_key1",
                "SET_BEARER_AUTH_FOR_NAME", "api_key1");

        new OpenAPINormalizer(openAPI, options).normalize();

        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("api_key1"), true);
        SecurityScheme scheme = openAPI.getComponents().getSecuritySchemes().get("api_key1");
        assertEquals(scheme.getType(), SecurityScheme.Type.HTTP);
        assertEquals(scheme.getScheme(), "bearer");
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("api_key2"), false);
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("http1"), false);
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("http2"), false);
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("mutualTLS1"), false);
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("mutualTLS2"), false);
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("oauth2_1"), false);
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("oauth2_2"), false);
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("openIdConnect1"), false);
        assertEquals(openAPI.getComponents().getSecuritySchemes().containsKey("openIdConnect2"), false);
    }

    @Test
    public void testComposedSchemaDoesNotThrow() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/composed-schema.yaml");

        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, Collections.emptyMap());
        openAPINormalizer.normalize();
    }

    @Test
    public void testSetContainerToNullable() {
        // test `array|map`
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/setContainerToNullable_test.yaml");

        Schema schema = openAPI.getComponents().getSchemas().get("Person");
        assertEquals(((Schema) schema.getProperties().get("array_property")).getNullable(), null);
        assertEquals(((Schema) schema.getProperties().get("set_property")).getNullable(), null);
        assertEquals(((Schema) schema.getProperties().get("map_property")).getNullable(), null);

        Map<String, String> options = new HashMap<>();
        options.put("SET_CONTAINER_TO_NULLABLE", "array|map");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema schema2 = openAPI.getComponents().getSchemas().get("Person");
        assertEquals(((Schema) schema2.getProperties().get("array_property")).getNullable(), true);
        assertEquals(((Schema) schema2.getProperties().get("set_property")).getNullable(), null);
        assertEquals(((Schema) schema2.getProperties().get("map_property")).getNullable(), true);

        // test `set`
        OpenAPI openAPI2 = TestUtils.parseSpec("src/test/resources/3_0/setContainerToNullable_test.yaml");

        Schema schema3 = openAPI2.getComponents().getSchemas().get("Person");
        assertEquals(((Schema) schema3.getProperties().get("array_property")).getNullable(), null);
        assertEquals(((Schema) schema3.getProperties().get("set_property")).getNullable(), null);
        assertEquals(((Schema) schema3.getProperties().get("map_property")).getNullable(), null);

        options.put("SET_CONTAINER_TO_NULLABLE", "set");
        OpenAPINormalizer openAPINormalizer2 = new OpenAPINormalizer(openAPI2, options);
        openAPINormalizer2.normalize();

        Schema schema4 = openAPI2.getComponents().getSchemas().get("Person");
        assertEquals(((Schema) schema4.getProperties().get("array_property")).getNullable(), null);
        assertEquals(((Schema) schema4.getProperties().get("set_property")).getNullable(), true);
        assertEquals(((Schema) schema4.getProperties().get("map_property")).getNullable(), null);
    }

    @Test
    public void testSetPrimitiveTypesToNullable() {
        // test `string|integer|number|boolean`
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/setPrimitiveTypesToNullable_test.yaml");

        Schema schema = openAPI.getComponents().getSchemas().get("Person");
        assertEquals(((Schema) schema.getProperties().get("lastName")).getNullable(), null);
        assertEquals(((Schema) schema.getProperties().get("first_integer")).getNullable(), null);
        assertEquals(((Schema) schema.getProperties().get("first_number")).getNullable(), null);
        assertEquals(((Schema) schema.getProperties().get("first_boolean")).getNullable(), null);

        Map<String, String> options = new HashMap<>();
        options.put("SET_PRIMITIVE_TYPES_TO_NULLABLE", "string|integer|number|boolean");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema schema2 = openAPI.getComponents().getSchemas().get("Person");
        assertEquals(((Schema) schema2.getProperties().get("lastName")).getNullable(), true);
        assertEquals(((Schema) schema2.getProperties().get("first_integer")).getNullable(), true);
        assertEquals(((Schema) schema2.getProperties().get("first_number")).getNullable(), true);
        assertEquals(((Schema) schema2.getProperties().get("first_boolean")).getNullable(), true);

        // test `number` only
        OpenAPI openAPI2 = TestUtils.parseSpec("src/test/resources/3_0/setPrimitiveTypesToNullable_test.yaml");

        Schema schema3 = openAPI2.getComponents().getSchemas().get("Person");
        assertEquals(((Schema) schema3.getProperties().get("lastName")).getNullable(), null);
        assertEquals(((Schema) schema3.getProperties().get("first_integer")).getNullable(), null);
        assertEquals(((Schema) schema3.getProperties().get("first_number")).getNullable(), null);
        assertEquals(((Schema) schema3.getProperties().get("first_boolean")).getNullable(), null);

        options.put("SET_PRIMITIVE_TYPES_TO_NULLABLE", "number");
        OpenAPINormalizer openAPINormalizer2 = new OpenAPINormalizer(openAPI2, options);
        openAPINormalizer2.normalize();

        Schema schema4 = openAPI2.getComponents().getSchemas().get("Person");
        assertEquals(((Schema) schema4.getProperties().get("lastName")).getNullable(), null);
        assertEquals(((Schema) schema4.getProperties().get("first_integer")).getNullable(), null);
        assertEquals(((Schema) schema4.getProperties().get("first_number")).getNullable(), true);
        assertEquals(((Schema) schema4.getProperties().get("first_boolean")).getNullable(), null);
    }

    @Test
    public void testOpenAPINormalizerSimplifyOneOfAnyOf31SpecForIssue18184() {
        // to test the rule SIMPLIFY_ONEOF_ANYOF in 3.1 spec
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/issue_18184.yaml");
        // test spec contains anyOf with a ref to enum and another scheme type is null

        Schema schema = openAPI.getComponents().getSchemas().get("Item");
        assertEquals(((Schema) schema.getProperties().get("my_enum")).getAnyOf().size(), 2);

        Map<String, String> options = new HashMap<>();
        options.put("SIMPLIFY_ANYOF_STRING_AND_ENUM_STRING", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema schema2 = openAPI.getComponents().getSchemas().get("Item");
        assertEquals(((Schema) schema2.getProperties().get("my_enum")).getAnyOf(), null);
        assertEquals(((Schema) schema2.getProperties().get("my_enum")).getAllOf().size(), 1);
        assertEquals(((Schema) schema2.getProperties().get("my_enum")).getNullable(), true);
        assertEquals(((Schema) schema2.getProperties().get("my_enum")).get$ref(), null);
        assertEquals(((Schema) ((Schema) schema2.getProperties().get("my_enum")).getAllOf().get(0)).get$ref(), "#/components/schemas/MyEnum");
    }

    @Test
    public void testOpenAPINormalizerSimplifyOneOfAnyOfWithOnlyNullSubSchemas31SpecForIssue22826() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/issue_22826.yaml");

        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, new HashMap<>());
        openAPINormalizer.normalize();

        Schema schema = openAPI.getComponents().getSchemas().get("Item");
        for (String name : List.of("anyOfAnyTypeOrNull", "oneOfAnyTypeOrNull", "anyOfNull")) {
            Schema property = (Schema) schema.getProperties().get(name);
            assertNull(property.getAnyOf(), name);
            assertNull(property.getOneOf(), name);
            assertEquals(property.getNullable(), Boolean.TRUE, name);
        }
    }

    @Test
    public void testOpenAPINormalizerProcessingArraySchema31Spec() {
        // to test array schema processing in 3.1 spec
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/issue_18291.yaml");

        Schema schema = openAPI.getComponents().getSchemas().get("Foo");
        assertEquals(((Schema) schema.getProperties().get("arrayOfStrings")).getTypes().size(), 1);
        assertEquals(((Schema) schema.getProperties().get("arrayOfStrings")).getTypes().contains("array"), true);
        assertEquals(((Schema) schema.getProperties().get("arrayOfStrings")).getType(), null);
        assertEquals(ModelUtils.isArraySchema((Schema) schema.getProperties().get("arrayOfStrings")), true);
        assertEquals(((Schema) schema.getProperties().get("arrayOfStrings")).getItems().getType(), null);
        assertEquals(((Schema) schema.getProperties().get("arrayOfStrings")).getItems().getTypes().contains("string"), true);

        Schema schema3 = openAPI.getComponents().getSchemas().get("Bar");
        assertEquals(((Schema) schema3.getAllOf().get(0)).get$ref(), "#/components/schemas/Foo");

        Schema schema5 = ModelUtils.getSchema(openAPI, ModelUtils.getSimpleRef(((Schema) schema3.getAllOf().get(0)).get$ref()));
        assertEquals(((Schema) schema5.getProperties().get("arrayOfStrings")).getTypes().size(), 1);
        assertEquals(((Schema) schema5.getProperties().get("arrayOfStrings")).getTypes().contains("array"), true);
        assertEquals(((Schema) schema5.getProperties().get("arrayOfStrings")).getType(), null);
        assertEquals(ModelUtils.isArraySchema((Schema) schema5.getProperties().get("arrayOfStrings")), true);
        assertEquals(((Schema) schema5.getProperties().get("arrayOfStrings")).getItems().getType(), null);
        assertEquals(((Schema) schema5.getProperties().get("arrayOfStrings")).getItems().getTypes().contains("string"), true);

        Schema schema7 = openAPI.getComponents().getSchemas().get("ArrayWithPrefixItems");
        assertEquals(((Schema) schema7.getProperties().get("with_prefixitems")).getItems(), null);
        assertNotEquals(((Schema) schema7.getProperties().get("with_prefixitems")).getPrefixItems(), null);
        assertEquals(((Schema) schema7.getProperties().get("without_items")).getItems(), null);

        Schema schema9 = openAPI.getComponents().getSchemas().get("AnyOfArrayWithPrefixItems");
        assertEquals(((Schema) schema9.getAnyOf().get(0)).getItems(), null);
        assertNotEquals(((Schema) schema9.getAnyOf().get(0)).getPrefixItems(), null);
        assertEquals(((Schema) schema9.getAnyOf().get(1)).getItems(), null);

        Schema schema11 = openAPI.getComponents().getSchemas().get("OneOfArrayWithPrefixItems");
        assertEquals(((Schema) schema11.getOneOf().get(0)).getItems(), null);
        assertNotEquals(((Schema) schema11.getOneOf().get(0)).getPrefixItems(), null);
        assertEquals(((Schema) schema11.getOneOf().get(1)).getItems(), null);

        Schema schema13 = openAPI.getComponents().getSchemas().get("OneOfArrayWithTitle");
        assertEquals(((Schema) schema13.getOneOf().get(0)).getTitle(), "dog_array");
        assertEquals(((Schema) schema13.getOneOf().get(1)).getTitle(), "cat_object");

        Map<String, String> inputRules = Map.of("NORMALIZE_31SPEC", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, inputRules);
        openAPINormalizer.normalize();

        Schema schema2 = openAPI.getComponents().getSchemas().get("Foo");
        assertEquals(((Schema) schema2.getProperties().get("arrayOfStrings")).getTypes().size(), 1);
        assertEquals(((Schema) schema2.getProperties().get("arrayOfStrings")).getTypes().contains("array"), true);
        assertEquals(ModelUtils.isArraySchema((Schema) schema2.getProperties().get("arrayOfStrings")), true);
        assertEquals(((Schema) schema2.getProperties().get("arrayOfStrings")).getItems().getTypes().contains("string"), true);
        assertEquals(((Schema) schema2.getProperties().get("arrayOfStrings")).getItems().getType(), "string");
        assertEquals(((Schema) schema2.getProperties().get("arrayOfStrings")).getType(), "array");

        Schema schema4 = openAPI.getComponents().getSchemas().get("Bar");
        assertEquals(((Schema) schema4.getAllOf().get(0)).get$ref(), "#/components/schemas/Foo");

        Schema schema6 = ModelUtils.getSchema(openAPI, ModelUtils.getSimpleRef(((Schema) schema4.getAllOf().get(0)).get$ref()));
        assertEquals(((Schema) schema6.getProperties().get("arrayOfStrings")).getTypes().size(), 1);
        assertEquals(((Schema) schema6.getProperties().get("arrayOfStrings")).getTypes().contains("array"), true);
        assertEquals(ModelUtils.isArraySchema((Schema) schema6.getProperties().get("arrayOfStrings")), true);
        assertEquals(((Schema) schema6.getProperties().get("arrayOfStrings")).getItems().getTypes().contains("string"), true);
        assertEquals(((Schema) schema6.getProperties().get("arrayOfStrings")).getItems().getType(), "string");
        assertEquals(((Schema) schema6.getProperties().get("arrayOfStrings")).getType(), "array");

        Schema schema8 = openAPI.getComponents().getSchemas().get("ArrayWithPrefixItems");
        assertNotEquals(((Schema) schema8.getProperties().get("with_prefixitems")).getItems(), null);
        assertEquals(((Schema) schema8.getProperties().get("with_prefixitems")).getPrefixItems(), null);
        assertNotEquals(((Schema) schema8.getProperties().get("without_items")).getItems(), null);

        Schema schema10 = openAPI.getComponents().getSchemas().get("AnyOfArrayWithPrefixItems");
        assertNotEquals(((Schema) schema10.getAnyOf().get(0)).getItems(), null);
        assertEquals(((Schema) schema10.getAnyOf().get(0)).getPrefixItems(), null);
        assertNotEquals(((Schema) schema10.getAnyOf().get(1)).getItems(), null);

        Schema schema12 = openAPI.getComponents().getSchemas().get("OneOfArrayWithPrefixItems");
        assertNotEquals(((Schema) schema12.getOneOf().get(0)).getItems(), null);
        assertEquals(((Schema) schema12.getOneOf().get(0)).getPrefixItems(), null);
        assertNotEquals(((Schema) schema12.getOneOf().get(1)).getItems(), null);

        Schema schema14 = openAPI.getComponents().getSchemas().get("OneOfArrayWithTitle");
        assertEquals(((Schema) schema14.getOneOf().get(0)).getTitle(), "dog_array");
        assertEquals(((Schema) schema14.getOneOf().get(1)).getTitle(), "cat_object");
        assertTrue(ModelUtils.isArraySchema((Schema) schema14.getOneOf().get(0)));
        assertEquals(((Schema) schema14.getOneOf().get(0)).getType(), "array");
    }

    @Test
    public void testOpenAPINormalizerProcessingArraySchema31NullabilitySpec() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/null-types-simple.yaml");
        Schema schema = openAPI.getComponents().getSchemas().get("WithNullableType");

        assertNull(((Schema) schema.getProperties().get("arrayDataOrNull")).getNullable());
        assertNull(((Schema) schema.getProperties().get("stringDataOrNull")).getNullable());
        assertNull(((Schema) schema.getProperties().get("oneofOrNull")).getNullable());

        Map<String, String> inputRules = Map.of("NORMALIZE_31SPEC", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, inputRules);
        openAPINormalizer.normalize();

        assertTrue(((Schema) schema.getProperties().get("arrayDataOrNull")).getNullable());
        assertTrue(((Schema) schema.getProperties().get("stringDataOrNull")).getNullable());
        assertTrue(((Schema) schema.getProperties().get("oneofOrNull")).getNullable());
    }

    @Test
    public void testOpenAPINormalizerSimplifyOneOfAnyOf31Spec() {
        // to test the rule SIMPLIFY_ONEOF_ANYOF with 3.1 spec
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/simplifyOneOfAnyOf_test.yaml");

        Schema schema = openAPI.getComponents().getSchemas().get("AnyOfTest");
        assertEquals(schema.getAnyOf().size(), 4);
        assertNull(schema.getNullable());

        Schema schema2 = openAPI.getComponents().getSchemas().get("OneOfTest");
        assertEquals(schema2.getOneOf().size(), 4);
        assertNull(schema2.getNullable());

        Schema schema2b = openAPI.getComponents().getSchemas().get("OneOfTest2");
        assertEquals(schema2b.getOneOf().size(), 2);
        assertNull(schema2b.getNullable());

        Schema schema5 = openAPI.getComponents().getSchemas().get("OneOfNullableTest");
        assertEquals(schema5.getOneOf().size(), 3);
        assertNull(schema5.getNullable());

        Schema schema7 = openAPI.getComponents().getSchemas().get("Parent");
        assertEquals(((Schema) schema7.getProperties().get("number")).getAnyOf().size(), 1);

        Schema schema9 = openAPI.getComponents().getSchemas().get("AnyOfStringArrayOfString");
        assertEquals(schema9.getAnyOf().size(), 2);

        Schema schema11 = openAPI.getComponents().getSchemas().get("AnyOfAnyType");
        assertEquals(schema11.getAnyOf().size(), 6);

        Schema schema13 = openAPI.getComponents().getSchemas().get("OneOfAnyType");
        assertEquals(schema13.getOneOf().size(), 6);

        Schema schema15 = openAPI.getComponents().getSchemas().get("TypeIntegerWithOneOf");
        assertEquals(schema15.getOneOf().size(), 3);

        Schema schema17 = openAPI.getComponents().getSchemas().get("OneOfNullAndRef3");
        assertEquals(schema17.getOneOf().size(), 2);

        Schema schema19 = openAPI.getComponents().getSchemas().get("ParentWithOneOfProperty");
        assertEquals(((Schema) schema19.getProperties().get("number")).getOneOf().size(), 1);

        Schema schema21 = openAPI.getComponents().getSchemas().get("SingleAnyOfTest");
        assertEquals(schema21.getAnyOf().size(), 1);

        Schema schema23 = openAPI.getComponents().getSchemas().get("PropertiesWithAnyOf");
        assertEquals(((Schema) schema23.getProperties().get("anyof_nullable_string")).getAnyOf().size(), 2);
        assertEquals(((Schema) schema23.getProperties().get("anyof_nullable_number")).getAnyOf().size(), 2);

        // start the normalization
        Map<String, String> options = new HashMap<>();
        options.put(SIMPLIFY_ONE_OF_ANY_OF, "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema schema3 = openAPI.getComponents().getSchemas().get("AnyOfTest");
        assertNull(schema3.getAnyOf());
        assertEquals(ModelUtils.getType(schema3), "string");
        assertTrue(schema3.getNullable());

        Schema schema4 = openAPI.getComponents().getSchemas().get("OneOfTest");
        assertNull(schema4.getOneOf());
        assertEquals(ModelUtils.getType(schema4), "integer");
        assertTrue(schema4.getNullable());

        Schema schema4b = openAPI.getComponents().getSchemas().get("OneOfTest2");
        assertNull(schema4b.getOneOf());
        assertEquals(ModelUtils.getType(schema4b), "string");
        assertTrue(schema4b.getNullable());

        Schema schema6 = openAPI.getComponents().getSchemas().get("OneOfNullableTest");
        assertEquals(schema6.getOneOf().size(), 2);
        assertTrue(schema6.getNullable());

        Schema schema8 = openAPI.getComponents().getSchemas().get("Parent");
        assertEquals(((Schema) schema8.getProperties().get("number")).get$ref(), "#/components/schemas/Number");

        Schema schema10 = openAPI.getComponents().getSchemas().get("AnyOfStringArrayOfString");
        assertEquals(schema10.getAnyOf().size(), 2);

        Schema schema12 = openAPI.getComponents().getSchemas().get("AnyOfAnyType");
        assertEquals(schema12.getAnyOf(), null);
        assertEquals(schema12.getType(), null);

        Schema schema14 = openAPI.getComponents().getSchemas().get("OneOfAnyType");
        assertEquals(schema14.getOneOf(), null);
        assertEquals(schema14.getType(), null);

        Schema schema16 = openAPI.getComponents().getSchemas().get("TypeIntegerWithOneOf");
        // After normalization, oneOf with const values should be simplified to enum
        assertEquals(schema16.getOneOf(), null);
        assertEquals(schema16.getEnum().size(), 3);
        assertEquals(schema16.getEnum().get(0), 1);
        // per-value deprecated flags from oneOf sub-schemas should be preserved as x-enum-deprecated
        List<Boolean> enumDeprecated = (List<Boolean>) schema16.getExtensions().get("x-enum-deprecated");
        assertEquals(enumDeprecated.size(), 3);
        assertEquals(enumDeprecated.get(0), Boolean.TRUE);
        assertEquals(enumDeprecated.get(1), Boolean.FALSE);
        assertEquals(enumDeprecated.get(2), Boolean.FALSE);

        Schema schema18 = openAPI.getComponents().getSchemas().get("OneOfNullAndRef3");
        // original oneOf removed and simplified to just $ref (oneOf sub-schema) instead
        assertEquals(schema18.getOneOf(), null);
        assertEquals(schema18.get$ref(), null);
        assertEquals(schema18.getNullable(), true);
        assertEquals(((Schema) schema18.getAllOf().get(0)).get$ref(), "#/components/schemas/Parent");


        Schema schema20 = openAPI.getComponents().getSchemas().get("ParentWithOneOfProperty");
        assertEquals(((Schema) schema20.getProperties().get("number")).get$ref(), "#/components/schemas/Number");

        Schema schema22 = openAPI.getComponents().getSchemas().get("SingleAnyOfTest");
        assertEquals(schema22.getAnyOf(), null);
        assertEquals(schema22.getTypes(), Set.of("string"));
        assertEquals(schema22.getEnum().size(), 2);

        Schema schema24 = openAPI.getComponents().getSchemas().get("PropertiesWithAnyOf");
        assertEquals(((Schema) schema24.getProperties().get("anyof_nullable_string")).getAnyOf(), null);
        assertEquals(((Schema) schema24.getProperties().get("anyof_nullable_string")).getNullable(), true);
        assertEquals(((Schema) schema24.getProperties().get("anyof_nullable_string")).getTypes().size(), 1);
        assertEquals(((Schema) schema24.getProperties().get("anyof_nullable_number")).getAnyOf(), null);
        assertEquals(((Schema) schema24.getProperties().get("anyof_nullable_number")).getNullable(), true);
        assertEquals(((Schema) schema24.getProperties().get("anyof_nullable_number")).getTypes().size(), 1);
    }

    @Test
    public void testOneOfWithStringsWithDifferentPatternsAreCollapsedWithSimplifyOneOfAnyOf() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/simplifyOneOfAnyOf_test.yaml");

        Schema stringPatternsWithOneOf = openAPI.getComponents().getSchemas().get("StringPatternsWithOneOf");
        assertEquals(stringPatternsWithOneOf.getOneOf().size(), 2);

        // start the normalization
        Map<String, String> options = new HashMap<>();
        options.put(SIMPLIFY_ONE_OF_ANY_OF, "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema normalizedStringPatternsWithOneOf = openAPI.getComponents().getSchemas().get("StringPatternsWithOneOf");
        assertNull(normalizedStringPatternsWithOneOf.getOneOf());
    }

    @Test
    public void testOneOfWithConstsIsUntouchedBySimplifyOneOfAnyOf() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/simplifyOneOfAnyOf_test.yaml");

        Schema integerWithOneOfConsts = openAPI.getComponents().getSchemas().get("TypeIntegerWithOneOf");
        assertEquals(integerWithOneOfConsts.getOneOf().size(), 3);

        // start the normalization
        Map<String, String> options = new HashMap<>();
        options.put(SIMPLIFY_ONEOF_ANYOF_ENUM, "false");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema normalizedIntegerWithOneOfConsts = openAPI.getComponents().getSchemas().get("TypeIntegerWithOneOf");
        assertEquals(normalizedIntegerWithOneOfConsts.getOneOf().size(), 3);
    }

    @Test
    public void testOpenAPINormalizerSimplifyOneOfWithSingleRef31Spec() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/simplifyOneOfAnyOf_test.yaml");

        Schema oneOfWithSingleRef = openAPI.getComponents().getSchemas().get("ParentWithOneOfProperty");
        assertEquals(((Schema) oneOfWithSingleRef.getProperties().get("number")).getOneOf().size(), 1);

        Map<String, String> options = new HashMap<>();
        options.put(SIMPLIFY_ONE_OF_ANY_OF, "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        oneOfWithSingleRef = openAPI.getComponents().getSchemas().get("ParentWithOneOfProperty");
        assertEquals(((Schema) oneOfWithSingleRef.getProperties().get("number")).get$ref(), "#/components/schemas/Number");
    }

    @Test
    public void testOpenAPINormalizerSingleConstEnum31Spec() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/enum-single-value.yaml");

        Schema reference_3_0 = openAPI.getComponents().getSchemas().get("SingleValueEnum_3_0");
        assertEquals(((Schema) reference_3_0.getProperties().get("type")).getEnum().size(), 1);

        Schema schema = openAPI.getComponents().getSchemas().get("SingleValueEnum_3_1");
        Schema originalTypeSchema = (Schema) schema.getProperties().get("type");
        assertFalse(ModelUtils.isEnumSchema(originalTypeSchema));
        var originalConst = originalTypeSchema.getConst();
        assertNotNull(originalConst);

        Map<String, String> inputRules = Map.of("NORMALIZE_31SPEC", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, inputRules);
        openAPINormalizer.normalize();

        Schema schema2 = openAPI.getComponents().getSchemas().get("SingleValueEnum_3_1");
        Schema normalizedTypeSchema = (Schema) schema2.getProperties().get("type");
        assertTrue(ModelUtils.isEnumSchema(normalizedTypeSchema));
        assertNull(normalizedTypeSchema.getConst());
        assertEquals(normalizedTypeSchema.getEnum().size(), 1);
        assertEquals(Arrays.asList(originalConst), normalizedTypeSchema.getEnum());
    }

    @Test
    public void testOpenAPINormalizerProcessingAllOfSchema31Spec() {
        // to test array schema processing in 3.1 spec
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/unsupported_schema_test.yaml");

        Schema schema = openAPI.getComponents().getSchemas().get("Dummy");
        assertEquals(((Schema) schema.getProperties().get("property1")).getAllOf().size(), 2);
        assertNotEquals(((Schema) ((Schema) schema.getProperties().get("property2")).getAllOf().get(0)).getIf(), null); // if is set before normalization
        assertNotEquals(((Schema) ((Schema) schema.getProperties().get("property2")).getAllOf().get(1)).getThen(), null); // then is set before normalization

        Map<String, String> inputRules = Map.of("NORMALIZE_31SPEC", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, inputRules);
        openAPINormalizer.normalize();

        Schema schema2 = openAPI.getComponents().getSchemas().get("Dummy");
        assertEquals(((Schema) schema2.getProperties().get("property1")).getAllOf(), null);
        assertEquals(((Schema) schema2.getProperties().get("property2")).getAllOf(), null);
        assertEquals(((Schema) schema2.getProperties().get("property2")).getAllOf(), null);
    }

    @Test
    public void testOpenAPINormalizerNormalizeReferenceSchema() {
        // to test array schema processing in 3.1 spec
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/unsupported_schema_test.yaml");

        Schema schema = openAPI.getComponents().getSchemas().get("Dummy");
        assertEquals(((Schema) schema.getProperties().get("property3")).get$ref(), "#/components/schemas/RefSchema");

        Map<String, String> inputRules = Map.of("NORMALIZE_31SPEC", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, inputRules);
        openAPINormalizer.normalize();

        Schema schema2 = openAPI.getComponents().getSchemas().get("Dummy");
        assertEquals(((Schema) schema2.getProperties().get("property3")).getAllOf().size(), 1);
        assertEquals(((Schema) schema2.getProperties().get("property3")).getDescription(), "Override description in $ref schema");
        assertEquals(((Schema) ((Schema) schema2.getProperties().get("property3")).getAllOf().get(0)).get$ref(), "#/components/schemas/RefSchema");
    }

    @Test
    public void testOpenAPINormalizerComponentsResponses31Spec() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/common-parameters.yaml");
        ApiResponse apiResponse = openAPI.getComponents().getResponses().get("JustAnotherResponse");
        assertEquals(((Schema) apiResponse.getContent().get("application/json").getSchema().getProperties().get("uuid")).getType(), null);
        assertEquals(((Schema) apiResponse.getContent().get("application/json").getSchema().getProperties().get("label")).getType(), null);

        Map<String, String> inputRules = Map.of(
                "NORMALIZE_31SPEC", "true"
        );
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, inputRules);
        openAPINormalizer.normalize();

        ApiResponse apiResponse2 = openAPI.getComponents().getResponses().get("JustAnotherResponse");
        assertEquals(((Schema) apiResponse2.getContent().get("application/json").getSchema().getProperties().get("uuid")).getType(), "integer");
        assertEquals(((Schema) apiResponse2.getContent().get("application/json").getSchema().getProperties().get("label")).getType(), "string");
    }

    @Test
    public void testOpenAPINormalizerBearerAuthSpec() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/2_0/globalSecurity.json");
        SecurityScheme scheme = openAPI.getComponents().getSecuritySchemes().get("api_key");
        assertEquals(scheme.getType(), SecurityScheme.Type.APIKEY);
        assertEquals(scheme.getScheme(), null);
        assertEquals(scheme.getName(), "api_key");
        assertEquals(scheme.getIn(), SecurityScheme.In.HEADER);

        Map<String, String> inputRules = Map.of(
                "SET_BEARER_AUTH_FOR_NAME", "api_key"
        );
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, inputRules);
        openAPINormalizer.normalize();

        SecurityScheme scheme2 = openAPI.getComponents().getSecuritySchemes().get("api_key");
        assertEquals(scheme.getType(), SecurityScheme.Type.HTTP);
        assertEquals(scheme.getScheme(), "bearer");
        assertEquals(scheme.getName(), null);
        assertEquals(scheme.getIn(), null);
    }

    @Test
    public void testNormalizerClass() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/required-properties.yaml");
        Map<String, String> inputRules = Map.of(
                "NORMALIZER_CLASS", RemoveRequiredNormalizer.class.getName()
        );
        OpenAPINormalizer openAPINormalizer = OpenAPINormalizer.createNormalizer(openAPI, inputRules);
        openAPINormalizer.normalize();
        Schema requiredProperties = openAPI.getComponents().getSchemas().get("RequiredProperties");
        assertEquals(requiredProperties.getRequired(), null);
    }

    @Test
    public void testNormalizerClassLoadsFromContextClassLoaderWhenNotOnDefaultClassLoader() throws Exception {
        // Compile a NORMALIZER_CLASS implementation into an isolated directory that is *not* on
        // the classpath used to load OpenAPINormalizerTest/OpenAPINormalizer, then make it
        // resolvable only via a custom thread context classloader. This simulates how Gradle's
        // Worker API sets the TCCL to a classloader that can see a user-supplied classpath.
        Path classesDir = Files.createTempDirectory("normalizer-tccl-test");
        try {
            String className = "org.openapitools.codegen.testfixture.TcclOnlyNormalizer";
            compileNormalizerFixture(classesDir, className);

            ClassLoader originalTccl = Thread.currentThread().getContextClassLoader();
            URLClassLoader isolatedLoader = new URLClassLoader(
                    new URL[]{classesDir.toUri().toURL()}, originalTccl);
            try {
                Thread.currentThread().setContextClassLoader(isolatedLoader);

                OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/required-properties.yaml");
                Map<String, String> inputRules = Map.of("NORMALIZER_CLASS", className);
                OpenAPINormalizer openAPINormalizer = OpenAPINormalizer.createNormalizer(openAPI, inputRules);

                assertEquals(openAPINormalizer.getClass().getName(), className);
                assertEquals(openAPINormalizer.getClass().getClassLoader(), isolatedLoader);
            } finally {
                Thread.currentThread().setContextClassLoader(originalTccl);
                isolatedLoader.close();
            }
        } finally {
            deleteRecursively(classesDir);
        }
    }

    @Test
    public void testNormalizerClassFallsBackToDefaultClassLoaderWhenContextClassLoaderIsNull() {
        // When the TCCL is null (or cannot resolve the class), createNormalizer must fall back to
        // OpenAPINormalizer's own defining classloader, preserving pre-existing behavior.
        ClassLoader originalTccl = Thread.currentThread().getContextClassLoader();
        try {
            Thread.currentThread().setContextClassLoader(null);

            OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/required-properties.yaml");
            Map<String, String> inputRules = Map.of(
                    "NORMALIZER_CLASS", RemoveRequiredNormalizer.class.getName()
            );
            OpenAPINormalizer openAPINormalizer = OpenAPINormalizer.createNormalizer(openAPI, inputRules);
            openAPINormalizer.normalize();

            Schema requiredProperties = openAPI.getComponents().getSchemas().get("RequiredProperties");
            assertEquals(requiredProperties.getRequired(), null);
        } finally {
            Thread.currentThread().setContextClassLoader(originalTccl);
        }
    }

    @Test
    public void testNormalizerClassFallsBackWhenContextClassLoaderCannotResolveClass() {
        // A TCCL that is isolated from the class (e.g. a foreign/unrelated classloader) must not
        // prevent resolution: createNormalizer should fall through to the defining classloader.
        ClassLoader originalTccl = Thread.currentThread().getContextClassLoader();
        try {
            Thread.currentThread().setContextClassLoader(new URLClassLoader(new URL[0], null));

            OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/required-properties.yaml");
            Map<String, String> inputRules = Map.of(
                    "NORMALIZER_CLASS", RemoveRequiredNormalizer.class.getName()
            );
            OpenAPINormalizer openAPINormalizer = OpenAPINormalizer.createNormalizer(openAPI, inputRules);
            openAPINormalizer.normalize();

            Schema requiredProperties = openAPI.getComponents().getSchemas().get("RequiredProperties");
            assertNull(requiredProperties.getRequired());
        } finally {
            Thread.currentThread().setContextClassLoader(originalTccl);
        }
    }

    @Test
    public void testNormalizerClassNotFoundProducesClearErrorMessage() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/required-properties.yaml");
        Map<String, String> inputRules = Map.of(
                "NORMALIZER_CLASS", "org.openapitools.codegen.DoesNotExistNormalizer"
        );
        RuntimeException e = expectThrows(RuntimeException.class,
                () -> OpenAPINormalizer.createNormalizer(openAPI, inputRules));
        assertTrue(e.getMessage().contains("org.openapitools.codegen.DoesNotExistNormalizer"));
        assertTrue(e.getMessage().contains("classpath"));
    }

    private static volatile boolean nonNormalizerStaticInitExecuted = false;
    private static volatile boolean nonNormalizerConstructorExecuted = false;

    public static class NonNormalizerFixture {
        static {
            nonNormalizerStaticInitExecuted = true;
        }

        public NonNormalizerFixture(OpenAPI openAPI, Map<String, String> inputRules) {
            nonNormalizerConstructorExecuted = true;
        }
    }

    @Test
    public void testNormalizerClassRejectsNonSubclassWithoutStaticInitialization() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/required-properties.yaml");
        Map<String, String> inputRules = Map.of(
                "NORMALIZER_CLASS", NonNormalizerFixture.class.getName()
        );
        IllegalArgumentException e = expectThrows(IllegalArgumentException.class,
                () -> OpenAPINormalizer.createNormalizer(openAPI, inputRules));
        assertTrue(e.getMessage().contains(OpenAPINormalizer.class.getName()));
        assertFalse(nonNormalizerStaticInitExecuted, "Static initializer must not run for non-OpenAPINormalizer class");
        assertFalse(nonNormalizerConstructorExecuted, "Constructor must not run for non-OpenAPINormalizer class");
    }

    @Test
    public void testNormalizerClassRejectsBlankClassName() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/required-properties.yaml");
        Map<String, String> inputRules = Map.of("NORMALIZER_CLASS", "   ");
        expectThrows(IllegalArgumentException.class,
                () -> OpenAPINormalizer.createNormalizer(openAPI, inputRules));
    }

    /**
     * Compiles a minimal {@code OpenAPINormalizer} subclass with the given fully qualified class
     * name into {@code outputDir}, using only the current JVM's compile-time classpath (so the
     * resulting class is a valid {@code NORMALIZER_CLASS} but is not itself present anywhere on
     * disk that a default classloader would already see).
     */
    private static void compileNormalizerFixture(Path outputDir, String fullyQualifiedClassName) throws Exception {
        int lastDot = fullyQualifiedClassName.lastIndexOf('.');
        String packageName = fullyQualifiedClassName.substring(0, lastDot);
        String simpleName = fullyQualifiedClassName.substring(lastDot + 1);

        Path sourceDir = Files.createTempDirectory("normalizer-tccl-src");
        try {
            Path packageDir = sourceDir.resolve(packageName.replace('.', File.separatorChar));
            Files.createDirectories(packageDir);
            Path sourceFile = packageDir.resolve(simpleName + ".java");

            String source = "package " + packageName + ";\n"
                    + "import io.swagger.v3.oas.models.OpenAPI;\n"
                    + "import java.util.Map;\n"
                    + "public class " + simpleName + " extends org.openapitools.codegen.OpenAPINormalizer {\n"
                    + "    public " + simpleName + "(OpenAPI openAPI, Map<String, String> inputRules) {\n"
                    + "        super(openAPI, inputRules);\n"
                    + "    }\n"
                    + "}\n";
            Files.writeString(sourceFile, source);

            JavaCompiler compiler = ToolProvider.getSystemJavaCompiler();
            if (compiler == null) {
                throw new org.testng.SkipException(
                        "No system Java compiler available (test requires a JDK, not a JRE)");
            }
            String classpath = System.getProperty("java.class.path");
            int result = compiler.run(null, null, null,
                    "-d", outputDir.toString(),
                    "-cp", classpath,
                    sourceFile.toString());
            assertEquals(result, 0, "Failed to compile test fixture normalizer class");
        } finally {
            deleteRecursively(sourceDir);
        }
    }

    /**
     * Recursively deletes a temporary directory tree created by the NORMALIZER_CLASS
     * classloader-fallback tests, so compiled fixture sources/classes don't leak on disk across
     * test runs.
     */
    private static void deleteRecursively(Path root) throws IOException {
        if (!Files.exists(root)) {
            return;
        }
        try (Stream<Path> paths = Files.walk(root)) {
            paths.sorted(Comparator.reverseOrder())
                    .forEach(path -> {
                        try {
                            Files.deleteIfExists(path);
                        } catch (IOException ignored) {
                            // best-effort cleanup
                        }
                    });
        }
    }


    @Test
    public void testRemoveXInternalFromInlineProperties() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/inline_x_internal_test.yaml");
        Schema parentSchema = openAPI.getComponents().getSchemas().get("ParentSchema");
        Schema inlineProperty = (Schema) parentSchema.getProperties().get("inlineXInternalProperty");

        // Before normalization: x-internal should be present on inline property
        assertNotNull(inlineProperty.getExtensions());
        assertEquals(inlineProperty.getExtensions().get("x-internal"), true);

        // Run normalizer with REMOVE_X_INTERNAL=true
        Map<String, String> options = new HashMap<>();
        options.put("REMOVE_X_INTERNAL", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        // After normalization: x-internal should be removed from inline property
        Schema parentSchemaAfter = openAPI.getComponents().getSchemas().get("ParentSchema");
        Schema inlinePropertyAfter = (Schema) parentSchemaAfter.getProperties().get("inlineXInternalProperty");

        // x-internal extension should be removed (null or not present in map)
        if (inlinePropertyAfter.getExtensions() != null) {
            assertNull(inlinePropertyAfter.getExtensions().get("x-internal"));
        }

        // The property itself should still exist (we're removing the flag, not the property)
        assertNotNull(inlinePropertyAfter);
        assertEquals(inlinePropertyAfter.getType(), "object");

        // Nested properties should still exist
        assertNotNull(inlinePropertyAfter.getProperties());
        assertNotNull(inlinePropertyAfter.getProperties().get("nestedField"));
        assertNotNull(inlinePropertyAfter.getProperties().get("nestedNumber"));
    }

    @Test
    public void testSortModelProperties() {
        // Create a schema with properties in non-alphabetical order
        Schema schema = new ObjectSchema()
                .addProperty("zebra", new StringSchema())
                .addProperty("apple", new StringSchema())
                .addProperty("mango", new IntegerSchema());

        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("TestModel", schema);

        // Verify original order (LinkedHashMap preserves insertion order)
        List<String> originalOrder = new ArrayList<>(schema.getProperties().keySet());
        assertEquals(originalOrder.get(0), "zebra");
        assertEquals(originalOrder.get(1), "apple");
        assertEquals(originalOrder.get(2), "mango");

        // Apply normalizer with SORT_MODEL_PROPERTIES=true
        Map<String, String> options = new HashMap<>();
        options.put("SORT_MODEL_PROPERTIES", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        // Verify properties are now sorted alphabetically
        Schema normalizedSchema = openAPI.getComponents().getSchemas().get("TestModel");
        List<String> sortedOrder = new ArrayList<>(normalizedSchema.getProperties().keySet());
        assertEquals(sortedOrder.get(0), "apple");
        assertEquals(sortedOrder.get(1), "mango");
        assertEquals(sortedOrder.get(2), "zebra");
    }

    @Test
    public void testSortModelPropertiesDisabledByDefault() {
        // Create a schema with properties in non-alphabetical order
        Schema schema = new ObjectSchema()
                .addProperty("zebra", new StringSchema())
                .addProperty("apple", new StringSchema())
                .addProperty("mango", new IntegerSchema());

        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("TestModel", schema);

        // Apply normalizer without SORT_MODEL_PROPERTIES (default is false)
        Map<String, String> options = new HashMap<>();
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        // Verify properties retain original order
        Schema normalizedSchema = openAPI.getComponents().getSchemas().get("TestModel");
        List<String> order = new ArrayList<>(normalizedSchema.getProperties().keySet());
        assertEquals(order.get(0), "zebra");
        assertEquals(order.get(1), "apple");
        assertEquals(order.get(2), "mango");
    }

    public static class RemoveRequiredNormalizer extends OpenAPINormalizer {

        public RemoveRequiredNormalizer(OpenAPI openAPI, Map<String, String> inputRules) {
            super(openAPI, inputRules);
        }

        @Override
        public Schema normalizeSchema(Schema schema, Set<Schema> visitedSchemas) {
            if (skipNormalization(schema, visitedSchemas)) {
                return schema;
            }
            schema.setRequired(null);
            return super.normalizeSchema(schema, visitedSchemas);
        }
    }

    @Test
    public void testReplaceOneOfByDiscriminatorMapping() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/oneOf_issue_23527.yaml");

        Map<String, String> inputRules = Map.of("REPLACE_ONE_OF_BY_DISCRIMINATOR_MAPPING", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, inputRules);
        openAPINormalizer.normalize();

        Schema geoJsonObject = openAPI.getComponents().getSchemas().get("GeoJsonObject");
        Map<String, String> mapping = geoJsonObject.getDiscriminator().getMapping();
        assertEquals(mapping, Map.of("MultiPolygon", "#/components/schemas/Multi-Polygon", "Polygon", "#/components/schemas/Polygon" ));
    }

    @Test
    public void testIssue14769() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/oneOf_issue_14769.yaml");
        Map<String, String> inputRules = Map.of("REPLACE_ONE_OF_BY_DISCRIMINATOR_MAPPING", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, inputRules);
        openAPINormalizer.normalize();
        Schema vehicle = openAPI.getComponents().getSchemas().get("Vehicle");
        Map<String, String> mapping = vehicle.getDiscriminator().getMapping();
        assertEquals(mapping, Map.of("car", "#/components/schemas/Car", "plane", "#/components/schemas/Plane" ));
        Schema car = openAPI.getComponents().getSchemas().get("Car");
        assertNull(car.getProperties());
        assertEquals(car.getAllOf().size(), 2);
        assertEquals(((Schema)car.getAllOf().get(0)).get$ref(), "#/components/schemas/Vehicle");
        assertEquals(((Schema)car.getAllOf().get(1)).getProperties().size(), 1);
        assertEquals(((Schema)car.getAllOf().get(1)).getProperties().keySet(), Set.of("has_4_wheel_drive"));
    }

    @Test
    public void oneOfIssue23276() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/oneOf_issue_23276.yaml");
        Map<String, String> inputRules = Map.of("REPLACE_ONE_OF_BY_DISCRIMINATOR_MAPPING", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, inputRules);
        openAPINormalizer.normalize();
        Schema payload = (Schema)openAPI.getComponents().getSchemas().get("DeviceLifecycleEvent").getProperties().get("payload");
        // inline oneOf are not converted
        assertNotNull(payload.getOneOf());
    }

    @Test
    public void testLooseNullDefinitions() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/bugs/issue_anyof_bare_nullable_object.yaml");

        Schema<?> order = openAPI.getComponents().getSchemas().get("Order");
        assertEquals(((Schema) order.getProperties().get("shippingAddress").getAnyOf().get(0)).get$ref(),  "#/components/schemas/Address");
        assertEquals(((Schema) order.getProperties().get("shippingAddress").getAnyOf().get(1)).getNullable(), true);
        assertEquals(((Schema) order.getProperties().get("shippingAddress").getAnyOf().get(1)).getType(), "object");

        Map<String, String> options = Map.of("LOOSE_NULL_DEFINITIONS", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema<?> order2 = openAPI.getComponents().getSchemas().get("Order");
        assertEquals(order2.getProperties().get("shippingAddress").get$ref(),  null);
        assertEquals(order2.getProperties().get("shippingAddress").getNullable(), true);
        assertEquals( ((Schema) order2.getProperties().get("shippingAddress").getAllOf().get(0)).get$ref(), "#/components/schemas/Address");

        // reset to false after tests
        ModelUtils.looseNullDefinitions = false;
    }

    /**
     * Verify that a schema defined as type:[object,"null"] WITH properties (OAS 3.1 style)
     * is correctly normalized so that nullable:true is set on the schema itself.
     * Regression test for https://github.com/OpenAPITools/openapi-generator/issues/24139
     */
    @Test
    public void testIssue24139NullableObjectWithPropertiesGetsNullableTrue() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/issue_24139.yaml");

        // Before normalization: NestedNullable has types=[object,null], nullable is not yet set
        Schema<?> nestedNullableBefore = openAPI.getComponents().getSchemas().get("NestedNullable");
        assertNotNull(nestedNullableBefore);
        assertNotNull(nestedNullableBefore.getProperties());

        Map<String, String> options = new HashMap<>();
        options.put("NORMALIZE_31SPEC", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        // After normalization: nullable must be true and type must be "object"
        Schema<?> nestedNullableAfter = openAPI.getComponents().getSchemas().get("NestedNullable");
        assertNotNull(nestedNullableAfter);
        assertEquals(nestedNullableAfter.getNullable(), Boolean.TRUE,
                "NestedNullable with type:[object,\"null\"] should have nullable:true after normalization");
        assertEquals(nestedNullableAfter.getType(), "object");
        assertNotNull(nestedNullableAfter.getProperties(),
                "NestedNullable properties must be preserved after normalization");
    }

    /**
     * Regression test: an OAS 3.1 schema with properties but NO explicit type declaration
     * must keep its properties after NORMALIZE_31SPEC normalization.
     * Regression for a potential regression introduced by the fix for issue 24139.
     */
    @Test
    public void testIssue24139ImpliedObjectSchemaKeepsProperties() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/issue_24139.yaml");

        Schema<?> impliedBefore = openAPI.getComponents().getSchemas().get("ImpliedObject");
        assertNotNull(impliedBefore);
        assertNotNull(impliedBefore.getProperties());

        Map<String, String> options = new HashMap<>();
        options.put("NORMALIZE_31SPEC", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, options);
        openAPINormalizer.normalize();

        Schema<?> impliedAfter = openAPI.getComponents().getSchemas().get("ImpliedObject");
        assertNotNull(impliedAfter);
        assertNotNull(impliedAfter.getProperties(),
                "ImpliedObject (no explicit type, just properties) must keep its properties after normalization");
        assertNotNull(impliedAfter.getProperties().get("name"),
                "ImpliedObject.name property must be preserved after normalization");
        assertNull(impliedAfter.getNullable(),
                "ImpliedObject must not be marked nullable (no null type was declared)");
    }

    @Test
    public void testOpenAPINormalizer31SpecNullMapAdditionalProperties() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_1/issue_23945.yaml");
        Map<String, String> inputRules = Map.of("NORMALIZE_31SPEC", "true");
        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, inputRules);
        openAPINormalizer.normalize();

        Schema schema = openAPI.getComponents().getSchemas().get("NullableMaps");

        // `additionalProperties: { type: "null" }` must not keep the OAS 3.1 `null` type (which makes
        // generators emit a fictional `Null` / `ModelNull` value type); it is normalized to an
        // any-type nullable schema so the map value generates as a normal (nullable) object.
        Schema stringMapValue = ModelUtils.getAdditionalProperties((Schema) schema.getProperties().get("stringMap"));
        assertNull(stringMapValue.getType());
        assertNull(stringMapValue.getTypes());
        assertTrue(stringMapValue.getNullable());

        // `additionalProperties: { type: [array, "null"], items: ... }` is normalized to a proper
        // (nullable) array value schema rather than being left half-converted.
        Schema errorsValue = ModelUtils.getAdditionalProperties((Schema) schema.getProperties().get("errorsByKey"));
        assertEquals(errorsValue.getType(), "array");
        assertTrue(errorsValue.getNullable());
        assertNotNull(errorsValue.getItems());
    }

    @Test
    public void testTypelessSchemaInReferencedFileRemainsAnyType() throws IOException {
        Path tempDir = Files.createTempDirectory("openapi-normalizer-typeless-ext");
        Path pathItemFile = tempDir.resolve("variables-path.yaml");
        Files.writeString(pathItemFile,
                "get:\n" +
                "  operationId: getVariable\n" +
                "  responses:\n" +
                "    '200':\n" +
                "      description: ok\n" +
                "      content:\n" +
                "        application/json:\n" +
                "          schema:\n" +
                "            description: Arbitrary variable value\n" +
                "            example: John Doe\n" +
                "    '201':\n" +
                "      description: list of values\n" +
                "      content:\n" +
                "        application/json:\n" +
                "          schema:\n" +
                "            type: array\n" +
                "            items:\n" +
                "              description: Arbitrary item value\n" +
                "              example: item1\n");

        Path schemaFile = tempDir.resolve("variable-value.yaml");
        Files.writeString(schemaFile,
                "description: Arbitrary variable value\n" +
                "example: John Doe\n");

        Path explicitObjectFile = tempDir.resolve("explicit-object.yaml");
        Files.writeString(explicitObjectFile,
                "type: object\n" +
                "description: Explicit free-form object\n");

        Path requiredConstraintFile = tempDir.resolve("required-only.yaml");
        Files.writeString(requiredConstraintFile,
                "required:\n" +
                "  - id\n");

        Path rootSpec = tempDir.resolve("openapi.yaml");
        Files.writeString(rootSpec,
                "openapi: 3.0.3\n" +
                "info:\n" +
                "  title: Typeless External Schema Test\n" +
                "  version: 1.0.0\n" +
                "paths:\n" +
                "  /variables:\n" +
                "    $ref: './variables-path.yaml'\n" +
                "components:\n" +
                "  schemas:\n" +
                "    VariableHolder:\n" +
                "      type: object\n" +
                "      properties:\n" +
                "        value:\n" +
                "          $ref: './variable-value.yaml'\n" +
                "        values:\n" +
                "          type: array\n" +
                "          items:\n" +
                "            $ref: './variable-value.yaml'\n" +
                "        explicitObj:\n" +
                "          $ref: './explicit-object.yaml'\n" +
                "        requiredOnly:\n" +
                "          $ref: './required-only.yaml'\n");

        ParseOptions parseOptions = new ParseOptions();
        parseOptions.setResolve(true);
        parseOptions.setResolveResponses(true);
        OpenAPI openAPI = new OpenAPIParser().readLocation(rootSpec.toString(), null, parseOptions).getOpenAPI();
        assertNotNull(openAPI);

        OpenAPINormalizer openAPINormalizer = new OpenAPINormalizer(openAPI, new HashMap<>());
        openAPINormalizer.normalize();

        Schema<?> responseSchema = openAPI.getPaths().get("/variables")
                .getGet().getResponses().get("200")
                .getContent().get("application/json").getSchema();
        assertNotNull(responseSchema);
        assertNull(responseSchema.getType());
        assertFalse(ModelUtils.isObjectSchema(responseSchema));
        assertTrue(ModelUtils.isAnyType(responseSchema));
        assertFalse(ModelUtils.isFreeFormObject(responseSchema, openAPI));
        assertEquals(responseSchema.getDescription(), "Arbitrary variable value");
        assertEquals(responseSchema.getExample(), "John Doe");

        Schema<?> componentSchema = openAPI.getComponents().getSchemas().get("variable-value");
        assertNotNull(componentSchema);
        assertNull(componentSchema.getType());
        assertFalse(ModelUtils.isObjectSchema(componentSchema));
        assertTrue(ModelUtils.isAnyType(componentSchema));
        assertFalse(ModelUtils.isFreeFormObject(componentSchema, openAPI));
        assertEquals(componentSchema.getDescription(), "Arbitrary variable value");
        assertEquals(componentSchema.getExample(), "John Doe");

        Schema<?> arrayResponseSchema = openAPI.getPaths().get("/variables")
                .getGet().getResponses().get("201")
                .getContent().get("application/json").getSchema();
        assertNotNull(arrayResponseSchema);
        Schema<?> inlineArrayItemSchema = arrayResponseSchema.getItems();
        assertNotNull(inlineArrayItemSchema);
        assertNull(inlineArrayItemSchema.getType());
        assertFalse(ModelUtils.isObjectSchema(inlineArrayItemSchema));
        assertTrue(ModelUtils.isAnyType(inlineArrayItemSchema));
        assertEquals(inlineArrayItemSchema.getDescription(), "Arbitrary item value");

        Schema<?> holderSchema = openAPI.getComponents().getSchemas().get("VariableHolder");
        assertNotNull(holderSchema);
        Schema<?> valuesProp = (Schema<?>) holderSchema.getProperties().get("values");
        assertNotNull(valuesProp);
        assertNotNull(valuesProp.getItems());
        Schema<?> resolvedHolderItem = ModelUtils.getReferencedSchema(openAPI, valuesProp.getItems());
        assertNotNull(resolvedHolderItem);
        assertNull(resolvedHolderItem.getType());
        assertFalse(ModelUtils.isObjectSchema(resolvedHolderItem));
        assertTrue(ModelUtils.isAnyType(resolvedHolderItem));

        Schema<?> explicitObjSchema = openAPI.getComponents().getSchemas().get("explicit-object");
        assertNotNull(explicitObjSchema);
        assertEquals(explicitObjSchema.getType(), "object");
        assertTrue(ModelUtils.isObjectSchema(explicitObjSchema));
        assertTrue(ModelUtils.isFreeFormObject(explicitObjSchema, openAPI));

        Schema<?> requiredOnlySchema = openAPI.getComponents().getSchemas().get("required-only");
        assertNotNull(requiredOnlySchema);
        assertEquals(requiredOnlySchema.getRequired(), Collections.singletonList("id"));
    }

}

