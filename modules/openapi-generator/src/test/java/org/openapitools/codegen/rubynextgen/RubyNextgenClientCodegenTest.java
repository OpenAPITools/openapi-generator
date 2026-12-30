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
package org.openapitools.codegen.rubynextgen;

import org.openapitools.codegen.ClientOptInput;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.RubyNextgenClientCodegen;
import org.testng.annotations.Test;

import java.nio.file.Files;
import java.nio.file.Path;

import static org.testng.Assert.assertEquals;

public class RubyNextgenClientCodegenTest {
    @Test
    public void testObjectQueryParametersRespectStyleAndExplode() throws Exception {
        Path target = Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        ClientOptInput input =
                new CodegenConfigurator()
                        .setGeneratorName("ruby-nextgen")
                        .setInputSpec(
                                "src/test/resources/3_0/ruby-nextgen/object-query-parameters.yaml")
                        .setOutputDir(target.toString())
                        .addAdditionalProperty("gemName", "petstore")
                        .addAdditionalProperty("moduleName", "Petstore")
                        .toClientOptInput();
        new DefaultGenerator(false).opts(input).generate();

        TestUtils.assertFileContains(
                target.resolve("lib/petstore/api/things.rb"),
                "query: [Petstore::QueryParams.explode('filter', filter),"
                    + " Petstore::QueryParams.explode('defaultFilter', default_filter),"
                    + " Petstore::QueryParams.join('flatFilter', flat_filter),"
                    + " Petstore::QueryParams.deep_object('deepFilter', deep_filter),"
                    + " { 'limit' => limit }.compact,"
                    + " Petstore::QueryParams.delimited('tags', tags, ','),"
                    + " { 'explodedTags' => exploded_tags }.compact,"
                    + " { 'formTags' => form_tags }.compact,"
                    + " Petstore::QueryParams.delimited('spaceTags', space_tags, ' '),"
                    + " Petstore::QueryParams.delimited('pipeTags', pipe_tags, '|'),"
                    + " Petstore::QueryParams.delimited('defaultPipeTags', default_pipe_tags, '|'),"
                    + " Petstore::QueryParams.json('contentFilter', content_filter),"
                    + " Petstore::QueryParams.json('contentTags', content_tags),"
                    + " Petstore::QueryParams.json('contentColor', content_color),"
                    + " Petstore::QueryParams.json('contentName', content_name),"
                    + " Petstore::QueryParams.json('vendorFilter', vendor_filter),"
                    + " Petstore::QueryParams.json('patchFilter', patch_filter)].reduce({}, :merge)");
        // Models are serialized like maps: by their properties, never as one opaque value.
        // A referenced schema that is not an object (anyOf of scalars, enum, allOf wrapper
        // around one of those) stays a plain value, and a quote in a name is escaped.
        TestUtils.assertFileContains(
                target.resolve("lib/petstore/api/widgets.rb"),
                "query: [Petstore::QueryParams.explode('color', color),"
                    + " Petstore::QueryParams.join('flatColor', flat_color),"
                    + " Petstore::QueryParams.explode('shape', shape),"
                    + " Petstore::QueryParams.join('flatShape', flat_shape),"
                    + " Petstore::QueryParams.deep_object('deepColor', deep_color),"
                    + " { 'consistency' => consistency }.compact, { 'level' => level }.compact,"
                    + " Petstore::QueryParams.explode('defaultColor', default_color),"
                    + " { 'wrappedConsistency' => wrapped_consistency }.compact,"
                    + " { 'it\\'s' => its }.compact].reduce({}, :merge)");
        TestUtils.assertFileExists(target.resolve("lib/petstore/query_params.rb"));
    }

    @Test
    public void testQueryWithoutSerializedParametersStaysAPlainHash() throws Exception {
        Path target = Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        ClientOptInput input =
                new CodegenConfigurator()
                        .setGeneratorName("ruby-nextgen")
                        .setInputSpec("src/test/resources/3_0/petstore.yaml")
                        .setOutputDir(target.toString())
                        .addAdditionalProperty("gemName", "petstore")
                        .addAdditionalProperty("moduleName", "Petstore")
                        .toClientOptInput();
        new DefaultGenerator(false).opts(input).generate();

        // Scalar query parameters only: the query stays a Hash literal.
        TestUtils.assertFileContains(
                target.resolve("lib/petstore/api/user.rb"),
                "query: { 'username' => username, 'password' => password }");
        // `status` is an array declared with `style: form, explode: false`: one delimited value.
        TestUtils.assertFileContains(
                target.resolve("lib/petstore/api/pet.rb"),
                "query: [Petstore::QueryParams.delimited('status', status, ',')].reduce({}, :merge)");
    }

    @Test
    public void testJsonStringBodyResponseIsDeserializedOnce() throws Exception {
        Path target = Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        ClientOptInput input =
                new CodegenConfigurator()
                        .setGeneratorName("ruby-nextgen")
                        .setInputSpec("src/test/resources/3_0/ruby-nextgen/json-string-body.yaml")
                        .setOutputDir(target.toString())
                        .addAdditionalProperty("gemName", "petstore")
                        .addAdditionalProperty("moduleName", "Petstore")
                        .toClientOptInput();
        new DefaultGenerator(false).opts(input).generate();

        TestUtils.assertFileNotContains(
                target.resolve("lib/petstore/configuration.rb"),
                "conn.response :json");
        TestUtils.assertFileContains(target.resolve("lib/petstore/connection.rb"), "JSON.parse(body)");
    }

    @Test
    public void testGeneratorName() {
        RubyNextgenClientCodegen gen = new RubyNextgenClientCodegen();
        assertEquals(gen.getName(), "ruby-nextgen");
        assertEquals(gen.getTag().toString(), "CLIENT");
    }

    @Test
    public void testModelNameAvoidsInfraCollision() {
        RubyNextgenClientCodegen gen = new RubyNextgenClientCodegen();
        assertEquals(gen.toModelName("Client"), "ModelClient");
        assertEquals(gen.toModelName("Pet"), "Pet");
        assertEquals(gen.toModelFilename("ApiResponse"), "api_response");
    }

    @Test
    public void testApiNamespacedNames() {
        RubyNextgenClientCodegen gen = new RubyNextgenClientCodegen();
        assertEquals(gen.toApiFilename("dcim/cable-terminations"), "dcim/cable_terminations");
        assertEquals(gen.toApiName("dcim/cable-terminations"), "Dcim::CableTerminations");
    }

    @Test
    public void testNumericEnumValueNotQuoted() {
        RubyNextgenClientCodegen g = new RubyNextgenClientCodegen();
        org.testng.Assert.assertEquals(g.toEnumValue("1", "Integer"), "1");
        org.testng.Assert.assertEquals(g.toEnumValue("1.5", "Float"), "1.5");
        org.testng.Assert.assertEquals(g.toEnumValue("available", "String"), "'available'");
    }

    @Test
    public void testNumericEnumVarNameIsValidConstant() {
        RubyNextgenClientCodegen g = new RubyNextgenClientCodegen();
        // Ruby 3.0+ reserves _1.._9 as numbered block parameters, so a bare "_" + digit
        // prefix (DefaultCodegen's behavior) emits an illegal constant: `_1 = '1'` raises
        // "_1 is reserved for numbered parameters". Numeric enum values must instead get a
        // letter prefix so the constant is legal (mirrors the stock ruby generator's `N`).
        assertEquals(g.toEnumVarName("1", "String"), "N1");
        assertEquals(g.toEnumVarName("9", "String"), "N9");
        assertEquals(g.toEnumVarName("10", "String"), "N10");
        assertEquals(g.toEnumVarName("100", "String"), "N100");
        assertEquals(g.toEnumVarName("1", "Integer"), "N1");
        assertEquals(g.toEnumVarName("1.5", "Float"), "N1_DOT_5");
        assertEquals(g.toEnumVarName("unknown_default_open_api", "Integer"), "UNKNOWN_DEFAULT_OPEN_API");
        assertEquals(g.toEnumVarName("unknown_default_open_api", "Float"), "UNKNOWN_DEFAULT_OPEN_API");
        // non-numeric values are unaffected
        assertEquals(g.toEnumVarName("available", "String"), "AVAILABLE");
        assertEquals(g.toEnumVarName("", "String"), "EMPTY");
        // purely symbolic values (telephony IVR keys) sanitize to empty/illegal constants
        // with the naive rule; translate them to their word names instead.
        assertEquals(g.toEnumVarName("#", "String"), "HASH");
        assertEquals(g.toEnumVarName("*", "String"), "STAR");
        // the reserved forms must never leak out
        for (int i = 1; i <= 9; i++) {
            org.testng.Assert.assertNotEquals(g.toEnumVarName(String.valueOf(i), "String"), "_" + i);
        }
    }

    @Test
    public void testLongModelNameIsTruncatedForTar() {
        RubyNextgenClientCodegen g = new RubyNextgenClientCodegen();
        // Real OVH inline body models concatenate the whole deep path, producing 120+ char
        // file names. The tar ustar format caps each path component at 100 bytes, so
        // `gem build` raises Gem::Package::TooLongFileName. The model file name -- including
        // the "_spec.rb" test variant -- must stay comfortably under that limit.
        String longName = "TelephonyBillingAccountOvhPabxServiceNameDialplanDialplanIdExtension"
                + "ExtensionIdConditionScreenListPostRequest";
        String file = g.toModelFilename(longName);
        org.testng.Assert.assertTrue((file + "_spec.rb").length() < 100,
                "file name too long for tar: " + file + " (" + file.length() + " chars)");

        // deterministic: identical input yields identical output on every call
        assertEquals(g.toModelName(longName), g.toModelName(longName));

        // collision-free: two distinct long names sharing a truncated head must differ
        String sibling = "TelephonyBillingAccountOvhPabxServiceNameDialplanDialplanIdExtension"
                + "ExtensionIdConditionTimePostRequest";
        org.testng.Assert.assertNotEquals(g.toModelName(longName), g.toModelName(sibling));

        // Zeitwerk consistency: the file name is exactly underscore(class name)
        assertEquals(g.toModelFilename(longName),
                org.openapitools.codegen.utils.StringUtils.underscore(g.toModelName(longName)));

        // short names are left completely untouched
        assertEquals(g.toModelName("Pet"), "Pet");
        assertEquals(g.toModelName("ApiResponse"), "ApiResponse");
    }

    @Test
    public void testLeadingDigitOperationIdIsPrefixed() {
        RubyNextgenClientCodegen g = new RubyNextgenClientCodegen();
        // Ruby method names cannot begin with a digit; OVH price-plan path segments like
        // "2013v1_bhs1a_filer_hourly" would otherwise emit `def 2013v1...` (SyntaxError).
        // Prefix with "call_" as the stock ruby generator does.
        assertEquals(g.toOperationId("2013v1_bhs1a_filer_hourly"), "call_2013v1_bhs1a_filer_hourly");
        assertEquals(g.toOperationId("2fa"), "call_2fa");
        // ordinary names are untouched (delegated to the parent behavior)
        assertEquals(g.toOperationId("getPets"), "get_pets");
        assertEquals(g.toOperationId("list"), "list");
    }

    @Test
    public void testOperationGroupingBuildsNamespaces() {
        io.swagger.v3.oas.models.OpenAPI openAPI = org.openapitools.codegen.TestUtils
                .parseSpec("src/test/resources/3_0/petstore.yaml");
        RubyNextgenClientCodegen codegen = new RubyNextgenClientCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.preprocessOpenAPI(openAPI);

        io.swagger.v3.oas.models.Operation op = openAPI.getPaths().get("/pet/{petId}").getGet();
        org.openapitools.codegen.CodegenOperation co = codegen.fromOperation(
                "/pet/{petId}", "GET", op, null);
        java.util.Map<String, java.util.List<org.openapitools.codegen.CodegenOperation>> groups = new java.util.HashMap<>();
        codegen.addOperationToGroup("pet", "/pet/{petId}", op, co, groups);

        assertEquals(co.vendorExtensions.get("x-rb-namespace"), "pet");
        assertEquals(co.operationId, "get");
    }

    @Test
    public void testSupportingFilesRespectSelectiveApiGeneration() {
        io.swagger.v3.oas.models.OpenAPI openAPI = org.openapitools.codegen.TestUtils
                .parseSpec("src/test/resources/3_0/petstore.yaml");
        RubyNextgenClientCodegen codegen = new RubyNextgenClientCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.preprocessOpenAPI(openAPI);

        java.util.Map<String, java.util.List<org.openapitools.codegen.CodegenOperation>> groups =
                new java.util.TreeMap<>();
        for (java.util.Map.Entry<String, io.swagger.v3.oas.models.PathItem> pathEntry
                : openAPI.getPaths().entrySet()) {
            for (java.util.Map.Entry<io.swagger.v3.oas.models.PathItem.HttpMethod,
                    io.swagger.v3.oas.models.Operation> operationEntry
                    : pathEntry.getValue().readOperationsMap().entrySet()) {
                org.openapitools.codegen.CodegenOperation operation = codegen.fromOperation(
                        pathEntry.getKey(), operationEntry.getKey().name(), operationEntry.getValue(), null);
                codegen.addOperationToGroup(null, pathEntry.getKey(), operationEntry.getValue(), operation, groups);
            }
        }

        org.openapitools.codegen.model.OperationMap generatedOperations =
                new org.openapitools.codegen.model.OperationMap();
        generatedOperations.setClassname(codegen.toApiName("pet"));
        org.openapitools.codegen.model.OperationsMap generatedApi =
                new org.openapitools.codegen.model.OperationsMap();
        generatedApi.setOperation(generatedOperations);
        org.openapitools.codegen.model.ApiInfoMap apiInfo =
                new org.openapitools.codegen.model.ApiInfoMap();
        apiInfo.setApis(java.util.Collections.singletonList(generatedApi));

        java.util.Map<String, Object> supportingData = new java.util.HashMap<>();
        supportingData.put("apiInfo", apiInfo);
        codegen.postProcessSupportingFileData(supportingData);

        java.util.List<java.util.Map<String, Object>> namespaces =
                (java.util.List<java.util.Map<String, Object>>) supportingData.get("rbNamespaces");
        assertEquals(namespaces.size(), 1);
        assertEquals(namespaces.get(0).get("routeName"), "pet");
    }

    @Test
    public void testOperationIdCollisionIsDeduped() {
        io.swagger.v3.oas.models.OpenAPI openAPI = org.openapitools.codegen.TestUtils
                .parseSpec("src/test/resources/3_0/petstore.yaml");
        RubyNextgenClientCodegen codegen = new RubyNextgenClientCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.preprocessOpenAPI(openAPI);

        // POST /pet (addPet) and POST /pet/{petId} (updatePetWithForm) both route to
        // action "create" within the "pet" group; the second must not silently overwrite
        // the first's operationId.
        io.swagger.v3.oas.models.Operation addPetOp = openAPI.getPaths().get("/pet").getPost();
        org.openapitools.codegen.CodegenOperation addPetCo = codegen.fromOperation(
                "/pet", "POST", addPetOp, null);
        io.swagger.v3.oas.models.Operation updatePetWithFormOp = openAPI.getPaths().get("/pet/{petId}").getPost();
        org.openapitools.codegen.CodegenOperation updatePetWithFormCo = codegen.fromOperation(
                "/pet/{petId}", "POST", updatePetWithFormOp, null);

        java.util.Map<String, java.util.List<org.openapitools.codegen.CodegenOperation>> groups = new java.util.HashMap<>();
        codegen.addOperationToGroup("pet", "/pet", addPetOp, addPetCo, groups);
        codegen.addOperationToGroup("pet", "/pet/{petId}", updatePetWithFormOp, updatePetWithFormCo, groups);

        java.util.List<org.openapitools.codegen.CodegenOperation> petOps = groups.get("pet");
        org.testng.Assert.assertEquals(petOps.size(), 2);
        org.testng.Assert.assertNotEquals(addPetCo.operationId, updatePetWithFormCo.operationId);
        assertEquals(addPetCo.operationId, "create");
        assertEquals(updatePetWithFormCo.operationId, "create_post");
    }

    @Test
    public void testMultiTagOperationNotDuplicated() {
        io.swagger.v3.oas.models.OpenAPI openAPI = org.openapitools.codegen.TestUtils
                .parseSpec("src/test/resources/3_0/crystal/qdrant.json");
        RubyNextgenClientCodegen codegen = new RubyNextgenClientCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.preprocessOpenAPI(openAPI);

        // GET /collections/{collection_name}/cluster carries tags ["collections", "cluster"],
        // so the core delivers it to addOperationToGroup once per tag. Because we group by
        // path (not tag), both deliveries land in the same group -- and must NOT produce two
        // methods (`cluster` and `cluster_get`).
        io.swagger.v3.oas.models.Operation op = openAPI.getPaths()
                .get("/collections/{collection_name}/cluster").getGet();
        org.openapitools.codegen.CodegenOperation co = codegen.fromOperation(
                "/collections/{collection_name}/cluster", "GET", op, null);

        java.util.Map<String, java.util.List<org.openapitools.codegen.CodegenOperation>> groups = new java.util.HashMap<>();
        codegen.addOperationToGroup("collections", "/collections/{collection_name}/cluster", op, co, groups);
        codegen.addOperationToGroup("cluster", "/collections/{collection_name}/cluster", op, co, groups);

        int total = groups.values().stream().mapToInt(java.util.List::size).sum();
        org.testng.Assert.assertEquals(total, 1, "multi-tag operation must be emitted once");
    }

    @Test
    public void testModelPropertyValidationFlags() {
        io.swagger.v3.oas.models.OpenAPI openAPI = org.openapitools.codegen.TestUtils
                .parseSpec("src/test/resources/3_0/petstore.yaml");
        RubyNextgenClientCodegen codegen = new RubyNextgenClientCodegen();
        codegen.setOpenAPI(openAPI);
        org.openapitools.codegen.CodegenModel cm = codegen.fromModel("Pet",
                openAPI.getComponents().getSchemas().get("Pet"));
        org.openapitools.codegen.model.ModelsMap mm = org.openapitools.codegen.TestUtils
                .createCodegenModelWrapper(cm);
        codegen.postProcessModels(mm);
        org.openapitools.codegen.CodegenProperty status = cm.vars.stream()
                .filter(v -> v.baseName.equals("status")).findFirst().orElseThrow(RuntimeException::new);
        org.testng.Assert.assertEquals(status.vendorExtensions.get("x-rb-validated"), Boolean.TRUE);
    }

    @Test
    public void testArrayItemsValidation() {
        io.swagger.v3.oas.models.OpenAPI openAPI = org.openapitools.codegen.TestUtils
                .parseSpec("src/test/resources/3_0/petstore-with-fake-endpoints-models-for-testing.yaml");
        RubyNextgenClientCodegen codegen = new RubyNextgenClientCodegen();
        codegen.setOpenAPI(openAPI);
        org.openapitools.codegen.CodegenModel cm = codegen.fromModel("ArrayTest",
                openAPI.getComponents().getSchemas().get("ArrayTest"));
        org.openapitools.codegen.model.ModelsMap mm = org.openapitools.codegen.TestUtils
                .createCodegenModelWrapper(cm);
        codegen.postProcessModels(mm);
        org.openapitools.codegen.CodegenProperty arrayOfString = cm.vars.stream()
                .filter(v -> v.baseName.equals("array_of_string")).findFirst().orElseThrow(RuntimeException::new);
        org.testng.Assert.assertTrue(arrayOfString.isArray);
        org.testng.Assert.assertEquals(arrayOfString.maxItems, Integer.valueOf(3));
        org.testng.Assert.assertEquals(arrayOfString.vendorExtensions.get("x-rb-validated"), Boolean.TRUE);
    }

    @Test
    public void testAdditionalPropertiesExtension() {
        io.swagger.v3.oas.models.OpenAPI openAPI = org.openapitools.codegen.TestUtils
                .parseSpec("src/test/resources/3_0/petstore-with-fake-endpoints-models-for-testing.yaml");
        RubyNextgenClientCodegen codegen = new RubyNextgenClientCodegen();
        codegen.setOpenAPI(openAPI);

        // FreeFormObject is `additionalProperties: true` with no declared properties --
        // exercises isAdditionalPropertiesTrue.
        org.openapitools.codegen.CodegenModel freeForm = codegen.fromModel("FreeFormObject",
                openAPI.getComponents().getSchemas().get("FreeFormObject"));
        org.openapitools.codegen.model.ModelsMap freeFormMap = org.openapitools.codegen.TestUtils
                .createCodegenModelWrapper(freeForm);
        codegen.postProcessModels(freeFormMap);
        assertEquals(freeForm.vendorExtensions.get("x-rb-additional-properties"), Boolean.TRUE);

        // Pet has no additionalProperties at all -- the extension must be absent so
        // partial_model_generic.mustache does not emit the overflow accessor.
        org.openapitools.codegen.CodegenModel pet = codegen.fromModel("Pet",
                openAPI.getComponents().getSchemas().get("Pet"));
        org.openapitools.codegen.model.ModelsMap petMap = org.openapitools.codegen.TestUtils
                .createCodegenModelWrapper(pet);
        codegen.postProcessModels(petMap);
        org.testng.Assert.assertNull(pet.vendorExtensions.get("x-rb-additional-properties"));
    }

    @Test
    public void testApiNamespaceOption() {
        RubyNextgenClientCodegen gen = new RubyNextgenClientCodegen();
        gen.additionalProperties().put(org.openapitools.codegen.CodegenConstants.GEM_NAME, "petstore");
        gen.processOpts();
        assertEquals(gen.additionalProperties().get("apiNamespacePresent"), Boolean.TRUE);
        assertEquals(gen.additionalProperties().get("apiNamespace"), "Api");

        RubyNextgenClientCodegen disabled = new RubyNextgenClientCodegen();
        disabled.additionalProperties().put(org.openapitools.codegen.CodegenConstants.GEM_NAME, "petstore");
        disabled.additionalProperties().put("apiNamespace", "");
        disabled.processOpts();
        assertEquals(disabled.additionalProperties().get("apiNamespacePresent"), Boolean.FALSE);
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testNestedModuleName() {
        // Single-level module: nesting flags off, no parents to pre-define.
        RubyNextgenClientCodegen simple = new RubyNextgenClientCodegen();
        simple.additionalProperties().put(org.openapitools.codegen.CodegenConstants.MODULE_NAME, "Petstore");
        simple.processOpts();
        assertEquals(simple.additionalProperties().get("moduleNameNested"), Boolean.FALSE);

        // Two-level module: parent must be pre-defined so `module A::B` doesn't raise.
        RubyNextgenClientCodegen nested = new RubyNextgenClientCodegen();
        nested.additionalProperties().put(org.openapitools.codegen.CodegenConstants.MODULE_NAME, "Dolibarr::Api");
        nested.processOpts();
        assertEquals(nested.additionalProperties().get("moduleNameNested"), Boolean.TRUE);
        assertEquals(nested.additionalProperties().get("moduleNameParents"),
                java.util.Arrays.asList("Dolibarr"));

        // Three-level module: cumulative parent prefixes, deepest-but-one last.
        RubyNextgenClientCodegen deep = new RubyNextgenClientCodegen();
        deep.additionalProperties().put(org.openapitools.codegen.CodegenConstants.MODULE_NAME, "A::B::C");
        deep.processOpts();
        assertEquals(deep.additionalProperties().get("moduleNameParents"),
                java.util.Arrays.asList("A", "A::B"));
    }

    @Test
    public void testLicenseMitFlag() {
        RubyNextgenClientCodegen mit = new RubyNextgenClientCodegen();
        mit.additionalProperties().put(org.openapitools.codegen.CodegenConstants.GEM_NAME, "petstore");
        mit.additionalProperties().put("gemLicense", "MIT");
        mit.processOpts();
        assertEquals(mit.additionalProperties().get("isLicenseMIT"), Boolean.TRUE);

        RubyNextgenClientCodegen def = new RubyNextgenClientCodegen();
        def.additionalProperties().put(org.openapitools.codegen.CodegenConstants.GEM_NAME, "petstore");
        def.processOpts();
        assertEquals(def.additionalProperties().get("isLicenseMIT"), Boolean.FALSE);
    }

    @Test
    public void testModelReturnTypeIsModelsQualified() {
        RubyNextgenClientCodegen gen = new RubyNextgenClientCodegen();
        gen.additionalProperties().put(org.openapitools.codegen.CodegenConstants.GEM_NAME, "petstore");
        gen.processOpts(); // sets moduleName = Petstore

        org.openapitools.codegen.CodegenOperation modelOp = new org.openapitools.codegen.CodegenOperation();
        modelOp.returnBaseType = "Pet";
        modelOp.returnType = "Pet";
        org.openapitools.codegen.CodegenOperation arrayOp = new org.openapitools.codegen.CodegenOperation();
        arrayOp.returnBaseType = "Pet";
        arrayOp.returnType = "Array<Pet>";
        arrayOp.isArray = true;
        org.openapitools.codegen.CodegenOperation intOp = new org.openapitools.codegen.CodegenOperation();
        intOp.returnBaseType = "integer";
        intOp.returnType = "Integer";

        org.openapitools.codegen.model.OperationMap opMap = new org.openapitools.codegen.model.OperationMap();
        opMap.setOperation(java.util.Arrays.asList(modelOp, arrayOp, intOp));
        org.openapitools.codegen.model.OperationsMap ops = new org.openapitools.codegen.model.OperationsMap();
        ops.setOperation(opMap);

        gen.postProcessOperationsWithModels(ops, java.util.Collections.emptyList());

        // Models live under Petstore::Models:: -- a bare Petstore::Pet would raise NameError at call time.
        assertEquals(modelOp.vendorExtensions.get("x-rb-return-type"), "Petstore::Models::Pet");
        assertEquals(arrayOp.vendorExtensions.get("x-rb-return-type"), "[Petstore::Models::Pet]");
        // Primitives pass through as nil (Integer is a core class, not a dispatchable model).
        assertEquals(intOp.vendorExtensions.get("x-rb-return-type"), "nil");
    }

    @Test
    public void testSupportingFilesRegistered() {
        RubyNextgenClientCodegen gen = new RubyNextgenClientCodegen();
        gen.additionalProperties().put(org.openapitools.codegen.CodegenConstants.GEM_NAME, "petstore");
        gen.processOpts();
        java.util.Set<String> names = new java.util.HashSet<>();
        for (org.openapitools.codegen.SupportingFile sf : gen.supportingFiles()) names.add(sf.getTemplateFile());
        org.testng.Assert.assertTrue(names.contains("gem.mustache"));
        org.testng.Assert.assertTrue(names.contains("connection.mustache"));
        org.testng.Assert.assertTrue(names.contains("serializable.mustache"));
        org.testng.Assert.assertTrue(names.contains("validations.mustache"));
    }

    @Test
    public void testConfigurationExposesMiddlewareSeam() throws Exception {
        java.nio.file.Path target = java.nio.file.Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        org.openapitools.codegen.ClientOptInput input =
                new org.openapitools.codegen.config.CodegenConfigurator()
                        .setGeneratorName("ruby-nextgen")
                        .setInputSpec("src/test/resources/3_0/petstore.yaml")
                        .setOutputDir(target.toString())
                        .addAdditionalProperty("gemName", "petstore")
                        .addAdditionalProperty("moduleName", "Petstore")
                        .toClientOptInput();
        new org.openapitools.codegen.DefaultGenerator(false).opts(input).generate();
        org.openapitools.codegen.TestUtils.assertFileContains(
                target.resolve("lib/petstore/configuration.rb"),
                "def use(", "@middlewares.each",
                "*args, **kwargs, &block", "*mw_args, **mw_kwargs, &mw_block");
    }

    @Test
    public void testAcronymModelsGetZeitwerkInflections() throws Exception {
        java.nio.file.Path target = java.nio.file.Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        org.openapitools.codegen.ClientOptInput input =
                new org.openapitools.codegen.config.CodegenConfigurator()
                        .setGeneratorName("ruby-nextgen")
                        .setInputSpec("src/test/resources/3_0/ruby-nextgen/acronym.yaml")
                        .setOutputDir(target.toString())
                        .addAdditionalProperty("gemName", "acme")
                        .addAdditionalProperty("moduleName", "Acme")
                        .toClientOptInput();
        new org.openapitools.codegen.DefaultGenerator(false).opts(input).generate();
        // gem.rb must register the acronym exception so Zeitwerk can autoload it: the model
        // class is HTTPConfig but the file is http_config.rb, which Zeitwerk would otherwise
        // expect to define HttpConfig.
        org.openapitools.codegen.TestUtils.assertFileContains(
                target.resolve("lib/acme.rb"),
                "@loader.inflector.inflect(", "\"http_config\" => \"HTTPConfig\"");
        // and the model file itself must define the acronym-cased constant
        org.openapitools.codegen.TestUtils.assertFileContains(
                target.resolve("lib/acme/models/http_config.rb"), "HTTPConfig");
        // Acronyms in API resource classes must be registered too. Namespace and resource
        // classes use separate files so Zeitwerk sees one constant per path.
        org.openapitools.codegen.TestUtils.assertFileContains(
                target.resolve("lib/acme.rb"), "\"two_fa_whitelist\" => \"TwoFAWhitelist\"");
        org.openapitools.codegen.TestUtils.assertFileContains(
                target.resolve("lib/acme/api/dedicated_cloud/two_fa_whitelist.rb"), "class DedicatedCloud::TwoFAWhitelist");
        org.openapitools.codegen.TestUtils.assertFileContains(
                target.resolve("lib/acme/api/dedicated_cloud.rb"),
                "class DedicatedCloud", "def two_fa_whitelist",
                "@two_fa_whitelist ||= DedicatedCloud::TwoFAWhitelist.new(@connection)");
    }

    @Test
    public void testZeitwerkLoaderWhenModuleNameDiffersFromGemName() throws Exception {
        java.nio.file.Path target = java.nio.file.Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        org.openapitools.codegen.ClientOptInput input =
                new org.openapitools.codegen.config.CodegenConfigurator()
                        .setGeneratorName("ruby-nextgen")
                        .setInputSpec("src/test/resources/3_0/ruby-nextgen/acronym.yaml")
                        .setOutputDir(target.toString())
                        // camelized gemName would be ThingsApi, but the namespace is Things:
                        // Zeitwerk::Loader.for_gem would target ThingsApi and autoload nothing
                        .addAdditionalProperty("gemName", "things_api")
                        .addAdditionalProperty("moduleName", "Things")
                        .toClientOptInput();
        new org.openapitools.codegen.DefaultGenerator(false).opts(input).generate();

        // the explicit loader targets the moduleName namespace regardless of gemName
        org.openapitools.codegen.TestUtils.assertFileContains(
                target.resolve("lib/things_api.rb"),
                "Zeitwerk::Loader.new",
                "@loader.push_dir(\"#{__dir__}/things_api\", namespace: self)");
        org.openapitools.codegen.TestUtils.assertFileNotContains(
                target.resolve("lib/things_api.rb"), "Zeitwerk::Loader.for_gem");
    }

    @Test
    public void testNestedResourcesAreReachableFromClient() throws Exception {
        java.nio.file.Path target = java.nio.file.Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        org.openapitools.codegen.ClientOptInput input =
                new org.openapitools.codegen.config.CodegenConfigurator()
                        .setGeneratorName("ruby-nextgen")
                        .setInputSpec("src/test/resources/3_0/ruby-nextgen/nested-resources.yaml")
                        .setOutputDir(target.toString())
                        .addAdditionalProperty("gemName", "petstore")
                        .addAdditionalProperty("moduleName", "Petstore")
                        .toClientOptInput();
        new org.openapitools.codegen.DefaultGenerator(false).opts(input).generate();

        org.openapitools.codegen.TestUtils.assertFileContains(
                target.resolve("lib/petstore/client.rb"), "def stables", "Petstore::Api::Stables.new",
                "def only", "Petstore::Api::Only.new");
        org.openapitools.codegen.TestUtils.assertFileContains(
                target.resolve("lib/petstore/api/stables.rb"),
                "def ponies", "@ponies ||= Stables::Ponies.new(@connection)");
        org.openapitools.codegen.TestUtils.assertFileExists(
                target.resolve("lib/petstore/api/stables/ponies.rb"));

        java.nio.file.Path namespaceOnly = target.resolve("lib/petstore/api/only.rb");
        org.openapitools.codegen.TestUtils.assertFileContains(
                namespaceOnly, "class Only", "def children", "@children ||= Only::Children.new(@connection)",
                "def siblings", "@siblings ||= Only::Siblings.new(@connection)");
        org.openapitools.codegen.TestUtils.assertFileNotContains(
                namespaceOnly, "class Only::Children", "class Only::Siblings");
        assertEquals(java.nio.file.Files.readString(namespaceOnly),
                "# frozen_string_literal: true\n"
                        + "\n"
                        + "module Petstore\n"
                        + "  module Api\n"
                        + "    class Only\n"
                        + "      def initialize(connection)\n"
                        + "        @connection = connection\n"
                        + "      end\n"
                        + "\n"
                        + "      def children\n"
                        + "        @children ||= Only::Children.new(@connection)\n"
                        + "      end\n"
                        + "\n"
                        + "      def siblings\n"
                        + "        @siblings ||= Only::Siblings.new(@connection)\n"
                        + "      end\n"
                        + "    end\n"
                        + "  end\n"
                        + "end\n");
        org.openapitools.codegen.TestUtils.assertFileContains(
                target.resolve("spec/api/only_spec.rb"),
                "exposes children through the namespace client",
                "exposes siblings through the namespace client");
        org.openapitools.codegen.TestUtils.assertFileContains(
                target.resolve("lib/petstore/api/only/children.rb"), "class Only::Children");
        org.openapitools.codegen.TestUtils.assertFileExists(
                target.resolve("lib/petstore/api/only/siblings.rb"));
    }

    @Test
    public void testResourceAccessorsUseFinalOperationIdsAndAvoidObjectMethods() throws Exception {
        java.nio.file.Path target = java.nio.file.Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        java.util.Map<String, String> mappings = new java.util.HashMap<>();
        mappings.put("stablesStats", "stables_ponies");
        org.openapitools.codegen.ClientOptInput input =
                new org.openapitools.codegen.config.CodegenConfigurator()
                        .setGeneratorName("ruby-nextgen")
                        .setInputSpec("src/test/resources/3_0/ruby-nextgen/resource-accessor-collisions.yaml")
                        .setOutputDir(target.toString())
                        .setOperationIdNameMappings(mappings)
                        .addAdditionalProperty("gemName", "petstore")
                        .addAdditionalProperty("moduleName", "Petstore")
                        .toClientOptInput();
        new org.openapitools.codegen.DefaultGenerator(false).opts(input).generate();

        java.nio.file.Path stables = target.resolve("lib/petstore/api/stables.rb");
        org.openapitools.codegen.TestUtils.assertFileContains(
                stables, "def ponies(stable:", "def ponies_api", "def class_api", "def hash_api");
        org.openapitools.codegen.TestUtils.assertFileContains(
                target.resolve("lib/petstore/api/stables/ponies.rb"), "class Stables::Ponies");
    }

    @Test
    public void testPatternValidationGuardsNonStringValue() throws Exception {
        Path target = Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        ClientOptInput input =
                new CodegenConfigurator()
                        .setGeneratorName("ruby-nextgen")
                        .setInputSpec(
                                "src/test/resources/3_0/ruby-nextgen/pattern-validation.yaml")
                        .setOutputDir(target.toString())
                        .addAdditionalProperty("gemName", "petstore")
                        .addAdditionalProperty("moduleName", "Petstore")
                        .toClientOptInput();
        new DefaultGenerator(false).opts(input).generate();

        TestUtils.assertFileContains(
                target.resolve("lib/petstore/validations.rb"),
                "out << \"\\\"#{name}\\\" does not match #{rules[:pattern]}\" if"
                    + " rules[:pattern] && (!value.is_a?(String) || value !~"
                    + " rules[:pattern])");
        TestUtils.assertFileContains(
                target.resolve("lib/petstore/models/pet.rb"), "pattern: /^[a-z]+$/");
    }

    @Test
    public void testPolymorphismTimeBranchParsesRfc3339Strictly() throws Exception {
        java.nio.file.Path target = java.nio.file.Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        org.openapitools.codegen.ClientOptInput input =
                new org.openapitools.codegen.config.CodegenConfigurator()
                        .setGeneratorName("ruby-nextgen")
                        .setInputSpec("src/test/resources/3_0/ruby-nextgen/object-query-parameters.yaml")
                        .setOutputDir(target.toString())
                        .addAdditionalProperty("gemName", "petstore")
                        .addAdditionalProperty("moduleName", "Petstore")
                        .toClientOptInput();
        new org.openapitools.codegen.DefaultGenerator(false).opts(input).generate();

        // A `format: date-time` candidate must only match RFC 3339 date-time strings:
        // lenient Time.parse turns "12" or "may" into a Time, so the Time branch of an
        // anyOf/oneOf swallows values that belong to its sibling candidates.
        java.nio.file.Path polymorphism = target.resolve("lib/petstore/polymorphism.rb");
        org.openapitools.codegen.TestUtils.assertFileContains(polymorphism, "Time.iso8601(data)");
        org.openapitools.codegen.TestUtils.assertFileNotContains(polymorphism, "Time.parse(data)");
    }

    @Test
    public void testEnumUnknownDefaultCaseGeneratesBuildMethod() throws Exception {
        java.nio.file.Path target = java.nio.file.Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        org.openapitools.codegen.ClientOptInput input =
                new org.openapitools.codegen.config.CodegenConfigurator()
                        .setGeneratorName("ruby-nextgen")
                        .setInputSpec("src/test/resources/3_0/petstore-with-fake-endpoints-models-for-testing.yaml")
                        .setOutputDir(target.toString())
                        .addAdditionalProperty("gemName", "petstore")
                        .addAdditionalProperty("moduleName", "Petstore")
                        .addAdditionalProperty("enumUnknownDefaultCase", true)
                        .toClientOptInput();
        new org.openapitools.codegen.DefaultGenerator(false).opts(input).generate();
        org.openapitools.codegen.TestUtils.assertFileContains(
                target.resolve("lib/petstore/models/enum_class.rb"),
                "UNKNOWN_DEFAULT_OPEN_API = 'unknown_default_open_api'",
                "def self.build(value)",
                "valid?(value) ? value : UNKNOWN_DEFAULT_OPEN_API");
        org.openapitools.codegen.TestUtils.assertFileContains(
                target.resolve("lib/petstore/models/outer_enum_integer.rb"),
                "UNKNOWN_DEFAULT_OPEN_API = 11184809",
                "def self.build(value)",
                "valid?(value) ? value : UNKNOWN_DEFAULT_OPEN_API");
    }

    @Test
    public void testResponseDoesNotAdvertiseToHashWithoutHashData() throws Exception {
        java.nio.file.Path target = java.nio.file.Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        org.openapitools.codegen.ClientOptInput input =
                new org.openapitools.codegen.config.CodegenConfigurator()
                        .setGeneratorName("ruby-nextgen")
                        .setInputSpec("src/test/resources/3_0/petstore.yaml")
                        .setOutputDir(target.toString())
                        .addAdditionalProperty("gemName", "petstore")
                        .addAdditionalProperty("moduleName", "Petstore")
                        .toClientOptInput();
        new org.openapitools.codegen.DefaultGenerator(false).opts(input).generate();

        java.nio.file.Path response = target.resolve("lib/petstore/response.rb");
        org.openapitools.codegen.TestUtils.assertFileNotContains(response,
                "def_delegators :data, :[], :each, :map, :to_a, :to_hash, :dig");
        org.openapitools.codegen.TestUtils.assertFileContains(response,
                "def respond_to_missing?(name, include_private = false)",
                "def method_missing(name, ...)",
                "(name == :to_hash && data.respond_to?(:to_hash)) || super",
                "return data.to_hash(...) if name == :to_hash && data.respond_to?(:to_hash)");
    }

    @Test
    public void testDateBranchRequiresStrictFullDate() throws Exception {
        java.nio.file.Path target = java.nio.file.Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        org.openapitools.codegen.ClientOptInput input =
                new org.openapitools.codegen.config.CodegenConfigurator()
                        .setGeneratorName("ruby-nextgen")
                        .setInputSpec("src/test/resources/3_0/ruby-nextgen/date-polymorphism.yaml")
                        .setOutputDir(target.toString())
                        .addAdditionalProperty("gemName", "date_polymorphism")
                        .addAdditionalProperty("moduleName", "DatePolymorphism")
                        .toClientOptInput();
        new org.openapitools.codegen.DefaultGenerator(false).opts(input).generate();

        // A Date branch of an anyOf/oneOf must only match RFC 3339 full-date strings:
        // Date.parse is lenient ("12", "may", date-time strings), so it grabbed values
        // belonging to other branches (PR #25760 review).
        java.nio.file.Path polymorphism = target.resolve("lib/date_polymorphism/polymorphism.rb");
        org.openapitools.codegen.TestUtils.assertFileContains(
                polymorphism,
                "FULL_DATE = /\\A\\d{4}-\\d{2}-\\d{2}\\z/",
                "Date.iso8601(data)");
        org.openapitools.codegen.TestUtils.assertFileNotContains(polymorphism, "Date.parse(data)");

        // An already-typed Date is a match as-is (to_hash keeps Date objects, so a
        // from_hash round trip hands one back to cast), and the full-date guard cannot
        // raise past the runtime: a String of an unusable encoding makes the match
        // itself fail and falls back like any other value the branch does not take.
        org.openapitools.codegen.TestUtils.assertFileContains(
                polymorphism,
                "return data if data.is_a?(Date) return NO_MATCH unless data.is_a?(String)",
                "rescue ArgumentError, TypeError, Encoding::CompatibilityError NO_MATCH",
                "return data unless data.is_a?(String) begin",
                "return data unless FULL_DATE.match?(data) Date.iso8601(data) rescue ArgumentError,"
                    + " TypeError, Encoding::CompatibilityError data end");
        org.openapitools.codegen.TestUtils.assertFileNotContains(
                polymorphism, "return data unless data.is_a?(String) && FULL_DATE.match?(data)");

        // coerce never rejects data: a payload no nested anyOf/oneOf candidate matches
        // falls back to the raw value instead of raising out of from_hash.
        org.openapitools.codegen.TestUtils.assertFileContains(
                polymorphism,
                "elsif const.respond_to?(:build) const.build(data) else data end",
                "rescue NameError, TypeError, ArgumentError data end private_class_method :coerce_model");
        org.openapitools.codegen.TestUtils.assertFileNotContains(polymorphism, "rescue NameError data end");

        // The probe unions from the review stay wired: anyOf(Date | String) and
        // oneOf(Date | Time), and Pet carries a property typed as the anyOf.
        org.openapitools.codegen.TestUtils.assertFileContains(
                target.resolve("lib/date_polymorphism/models/date_or_code.rb"),
                "'Date',", "'String',");
        org.openapitools.codegen.TestUtils.assertFileContains(
                target.resolve("lib/date_polymorphism/models/date_or_time.rb"),
                "'Date',", "'Time',");
        org.openapitools.codegen.TestUtils.assertFileContains(
                target.resolve("lib/date_polymorphism/models/pet.rb"),
                "attribute :marked_on, type: 'DateOrCode', json_key: 'marked_on'");
    }
}
