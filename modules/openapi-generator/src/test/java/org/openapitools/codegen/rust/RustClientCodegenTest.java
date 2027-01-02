/*
 * Copyright 2018 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 * Copyright 2018 SmartBear Software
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

package org.openapitools.codegen.rust;

import io.swagger.v3.oas.models.media.IntegerSchema;
import io.swagger.v3.oas.models.media.JsonSchema;
import org.openapitools.codegen.ClientOptInput;
import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.RustClientCodegen;
import org.testng.Assert;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.math.BigDecimal;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashSet;
import java.util.List;

import static org.openapitools.codegen.TestUtils.linearize;

public class RustClientCodegenTest {

    @Test
    public void testOpenAPI31IntegerFormatWithoutLegacyType() {
        RustClientCodegen codegen = new RustClientCodegen();
        codegen.processOpts();
        for (List<String> types : List.of(List.of("integer"), List.of("null", "integer"), List.of("integer", "null"))) {
            JsonSchema schema = new JsonSchema();
            schema.setTypes(new LinkedHashSet<>(types));
            Assert.assertNull(schema.getType());
            schema.setFormat("uint64");
            Assert.assertEquals(codegen.getSchemaType(schema), "u64");
            schema.setFormat("int64");
            Assert.assertEquals(codegen.getSchemaType(schema), "i64");
        }
    }

    @Test
    public void testComposedIntegerFormats() throws IOException {
        Path target = Files.createTempDirectory("rust-composed-integers");
        new DefaultGenerator().opts(new CodegenConfigurator()
                .setGeneratorName("rust")
                .setInputSpec("src/test/resources/3_1/rust-composed-integer-formats.yaml")
                .setOutputDir(target.toString()).toClientOptInput()).generate();
        for (String model : List.of("file_metadata", "tagged_file_metadata")) {
            TestUtils.assertFileContains(target.resolve("src/models/" + model + ".rs"),
                    "pub size: Option<u64>", "pub offset: Option<i64>");
        }
    }

    @Test
    public void testJsonContentHeaders() throws IOException {
        for (String library : List.of("reqwest", "reqwest-trait")) {
            Path target = Files.createTempDirectory("rust-json-headers");
            new DefaultGenerator().opts(new CodegenConfigurator()
                    .setGeneratorName("rust").setLibrary(library)
                    .setInputSpec("src/test/resources/3_0/rust/json-content-headers.yaml")
                    .setOutputDir(target.toString()).toClientOptInput()).generate();
            Path api = target.resolve("src/apis/default_api.rs");
            String prefix = library.equals("reqwest") ? "p_header_" : "";
            TestUtils.assertFileContains(api,
                    "x_composed_json: models::ComposedHeaderArg",
                    ".header(\"X-Composed-Json\", crate::apis::parameter_to_json_header(&" + prefix + "x_composed_json)?)",
                    ".header(\"X-Json\", crate::apis::parameter_to_json_header(&" + prefix + "x_json)?)",
                    ".header(\"X-Nullable-Json\", crate::apis::parameter_to_json_header(&" + prefix + "x_nullable_json)?)",
                    ".header(\"X-Optional-Json\", crate::apis::parameter_to_json_header(&param_value)?)",
                    ".header(\"X-Vendor-Json\", crate::apis::parameter_to_json_header(&param_value)?)",
                    ".header(\"X-Plain\", " + prefix + "x_plain.to_string())");
            TestUtils.assertFileNotContains(api, prefix + "x_json.to_string()", prefix + "x_nullable_json.to_string()");
            TestUtils.assertFileContains(target.resolve("src/apis/mod.rs"),
                    "fn parameter_to_json_header", "serde_json::to_string(value)?", "encode_utf16");
        }
    }

    @Test
    public void testJsonHeaderHelperDoesNotLeakAcrossGenerations() throws IOException {
        RustClientCodegen codegen = new RustClientCodegen();
        for (String spec : List.of("src/test/resources/3_0/rust/json-content-headers.yaml",
                "src/test/resources/3_0/rust/petstore.yaml")) {
            Path target = Files.createTempDirectory("rust-json-header-reuse");
            codegen.setOutputDir(target.toString());
            new DefaultGenerator().opts(new ClientOptInput()
                    .config(codegen).openAPI(TestUtils.parseFlattenSpec(spec))).generate();
            Path api = target.resolve("src/apis/mod.rs");
            if (spec.contains("json-content")) {
                TestUtils.assertFileContains(api, "fn parameter_to_json_header");
            } else {
                TestUtils.assertFileNotContains(api, "fn parameter_to_json_header");
            }
        }
    }

    @Test
    public void testBinaryBodyUsesDeclaredContentType() throws IOException {
        for (boolean supportAsync : List.of(false, true)) {
            Path target = Files.createTempDirectory("rust-binary-content-type");
            new DefaultGenerator().opts(new CodegenConfigurator()
                    .setGeneratorName("rust").setLibrary("reqwest")
                    .addAdditionalProperty("supportAsync", supportAsync)
                    .setInputSpec("src/test/resources/3_0/rust/binary-body-content-type.yaml")
                    .setOutputDir(target.toString()).toClientOptInput()).generate();
            TestUtils.assertFileContains(target.resolve("src/apis/default_api.rs"),
                    "req_builder.header(reqwest::header::CONTENT_TYPE, \"application/octet-stream\")",
                    "req_builder.header(reqwest::header::CONTENT_TYPE, \"application/pdf\")",
                    "req_builder.header(reqwest::header::CONTENT_TYPE, \"application/octet-stream; profile=\\\"foo\\\\\\\\bar\\\\\\\"baz\\\"\")");
            TestUtils.assertFileContains(target.resolve("src/apis/default_api.rs"),
                    "if p_body_body.is_some() {\n        req_builder = req_builder.header(reqwest::header::CONTENT_TYPE, \"application/octet-stream; profile=\\\"foo\\\\\\\\bar\\\\\\\"baz\\\"\");\n    }");
        }
    }

    @Test
    public void testBlockingBinaryBodyReadsFile() throws IOException {
        Path target = Files.createTempDirectory("rust-blocking-binary-body");
        new DefaultGenerator().opts(new CodegenConfigurator()
                .setGeneratorName("rust").setLibrary("reqwest")
                .addAdditionalProperty("supportAsync", false)
                .setInputSpec("src/test/resources/3_0/rust/binary-body-content-type.yaml")
                .setOutputDir(target.toString()).toClientOptInput()).generate();
        Path api = target.resolve("src/apis/default_api.rs");
        TestUtils.assertFileContains(api,
                "req_builder.body(std::fs::File::open(p_body_body)?)",
                "if let Some(param_value) = p_body_body {\n        req_builder = req_builder.body(std::fs::File::open(param_value)?);\n    }");
        TestUtils.assertFileNotContains(api, "req_builder.body(p_body_body)");
        String nullableOperation = Files.readString(api).split("pub fn upload_nullable", 2)[1].split("\npub fn ", 2)[0];
        Assert.assertTrue(nullableOperation.contains("body: Option<std::path::PathBuf>"));
        Assert.assertTrue(nullableOperation.contains("if let Some(param_value) = p_body_body {"));
        Assert.assertFalse(nullableOperation.contains("File::open(p_body_body)"));
    }

    @Test
    public void testInitialConfigValues() throws Exception {
        final RustClientCodegen codegen = new RustClientCodegen();
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.TRUE);
        Assert.assertTrue(codegen.isHideGenerationTimestamp());

        Assert.assertEquals(codegen.additionalProperties().get(RustClientCodegen.PREFER_UNSIGNED_INT), Boolean.FALSE);
        Assert.assertFalse(codegen.getPreferUnsignedInt());

        Assert.assertEquals(codegen.additionalProperties().get(RustClientCodegen.BEST_FIT_INT), Boolean.FALSE);
        Assert.assertFalse(codegen.getBestFitInt());
    }

    @Test
    public void testSettersForConfigValues() throws Exception {
        final RustClientCodegen codegen = new RustClientCodegen();
        codegen.setHideGenerationTimestamp(false);
        codegen.setPreferUnsignedInt(true);
        codegen.setBestFitInt(true);
        codegen.setAvoidBoxedModels(true);
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.FALSE);
        Assert.assertFalse(codegen.isHideGenerationTimestamp());

        Assert.assertEquals(codegen.additionalProperties().get(RustClientCodegen.PREFER_UNSIGNED_INT), Boolean.TRUE);
        Assert.assertTrue(codegen.getPreferUnsignedInt());

        Assert.assertEquals(codegen.additionalProperties().get(RustClientCodegen.BEST_FIT_INT), Boolean.TRUE);
        Assert.assertTrue(codegen.getBestFitInt());

        Assert.assertEquals(codegen.additionalProperties().get(RustClientCodegen.AVOID_BOXED_MODELS), Boolean.TRUE);
        Assert.assertTrue(codegen.getAvoidBoxedModels());
    }

    @Test
    public void testAdditionalPropertiesPutForConfigValues() throws Exception {
        final RustClientCodegen codegen = new RustClientCodegen();
        codegen.additionalProperties().put(CodegenConstants.HIDE_GENERATION_TIMESTAMP, false);
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.FALSE);
        Assert.assertFalse(codegen.isHideGenerationTimestamp());
    }

    @Test
    public void testLowercaseParameterName() throws Exception {
        final RustClientCodegen codegen = new RustClientCodegen();

        Assert.assertEquals(codegen.toParamName("TESTING"), "testing");
    }

    @Test
    public void testWithIntegerDefaults() {
        final IntegerSchema s = new IntegerSchema();
        final RustClientCodegen codegen = new RustClientCodegen();
        codegen.setBestFitInt(false);
        codegen.setPreferUnsignedInt(false);
        codegen.processOpts();

        s.setMinimum(BigDecimal.valueOf(0));
        s.setMaximum(BigDecimal.valueOf(1));

        s.setFormat("int8");
        Assert.assertEquals(codegen.getSchemaType(s), "i8");

        s.setFormat("int16");
        Assert.assertEquals(codegen.getSchemaType(s), "i16");

        s.setFormat("int32");
        Assert.assertEquals(codegen.getSchemaType(s), "i32");

        s.setFormat("int64");
        Assert.assertEquals(codegen.getSchemaType(s), "i64");

        s.setFormat("uint8");
        Assert.assertEquals(codegen.getSchemaType(s), "u8");

        s.setFormat("uint16");
        Assert.assertEquals(codegen.getSchemaType(s), "u16");

        s.setFormat("uint32");
        Assert.assertEquals(codegen.getSchemaType(s), "u32");

        s.setFormat("uint64");
        Assert.assertEquals(codegen.getSchemaType(s), "u64");

        // Clear format - should use default of i32
        s.setFormat(null);

        s.setMaximum(BigDecimal.valueOf(Byte.MAX_VALUE));
        Assert.assertEquals(codegen.getSchemaType(s), "i32");

        s.setMaximum(BigDecimal.valueOf(Short.MAX_VALUE));
        Assert.assertEquals(codegen.getSchemaType(s), "i32");

        s.setMaximum(BigDecimal.valueOf(Integer.MAX_VALUE));
        Assert.assertEquals(codegen.getSchemaType(s), "i32");

        s.setMaximum(BigDecimal.valueOf(Long.MAX_VALUE));
        Assert.assertEquals(codegen.getSchemaType(s), "i32");
    }

    @Test
    public void testWithIntegerFitting() {
        final IntegerSchema s = new IntegerSchema();
        final RustClientCodegen codegen = new RustClientCodegen();
        codegen.setBestFitInt(true);
        codegen.setPreferUnsignedInt(false);
        codegen.processOpts();

        // No bounds
        Assert.assertEquals(codegen.getSchemaType(s), "i32");

        // Set Bounds
        s.setMinimum(BigDecimal.valueOf(0));
        s.setMaximum(BigDecimal.valueOf(1));

        // Should respect hardcoded format
        s.setFormat("int32");
        Assert.assertEquals(codegen.getSchemaType(s), "i32");

        // Should respect hardcoded format
        s.setFormat("int64");
        Assert.assertEquals(codegen.getSchemaType(s), "i64");

        // No format - use best fitting
        s.setFormat(null);

        s.setMaximum(BigDecimal.valueOf(Byte.MAX_VALUE));
        Assert.assertEquals(codegen.getSchemaType(s), "i8");

        s.setMaximum(BigDecimal.valueOf(Short.MAX_VALUE));
        Assert.assertEquals(codegen.getSchemaType(s), "i16");

        s.setMaximum(BigDecimal.valueOf(Integer.MAX_VALUE));
        Assert.assertEquals(codegen.getSchemaType(s), "i32");

        s.setMaximum(BigDecimal.valueOf(Long.MAX_VALUE));
        Assert.assertEquals(codegen.getSchemaType(s), "i64");
    }

    @Test
    public void testWithPreferUnsigned() {
        final IntegerSchema s = new IntegerSchema();
        final RustClientCodegen codegen = new RustClientCodegen();
        codegen.setBestFitInt(false);
        codegen.setPreferUnsignedInt(true);
        codegen.processOpts();

        // Minimum of zero, should fit in unsigned
        s.setMinimum(BigDecimal.valueOf(0));

        // No integer fitting, but prefer unsigned
        s.setMaximum(BigDecimal.valueOf(Byte.MAX_VALUE));
        Assert.assertEquals(codegen.getSchemaType(s), "u32");

        s.setMaximum(BigDecimal.valueOf(Long.MAX_VALUE));
        Assert.assertEquals(codegen.getSchemaType(s), "u32");

        // Should respect hardcoded 8-bits, but prefer unsigned
        s.setFormat("int8");
        Assert.assertEquals(codegen.getSchemaType(s), "u8");

        // Should respect hardcoded 16-bits, but prefer unsigned
        s.setFormat("int16");
        Assert.assertEquals(codegen.getSchemaType(s), "u16");

        // Should respect hardcoded 32-bits, but prefer unsigned
        s.setFormat("int32");
        Assert.assertEquals(codegen.getSchemaType(s), "u32");

        // Should respect hardcoded 64-bits, but prefer unsigned
        s.setFormat("int64");
        Assert.assertEquals(codegen.getSchemaType(s), "u64");

        // Unknown minimum - should not use unsigned
        s.setMinimum(null);

        s.setFormat(null);
        Assert.assertEquals(codegen.getSchemaType(s), "i32");

        s.setFormat("int32");
        Assert.assertEquals(codegen.getSchemaType(s), "i32");

        s.setFormat("int64");
        Assert.assertEquals(codegen.getSchemaType(s), "i64");
    }

    @Test
    public void testWithIntegerFittingAndPreferUnsigned() {
        final IntegerSchema s = new IntegerSchema();
        final RustClientCodegen codegen = new RustClientCodegen();
        codegen.setBestFitInt(true);
        codegen.setPreferUnsignedInt(true);
        codegen.processOpts();

        // Minimum of zero, should fit in unsigned
        s.setMinimum(BigDecimal.valueOf(0));
        s.setMaximum(BigDecimal.valueOf(1));

        // Should respect hardcoded 32-bits, but prefer unsigned
        s.setFormat("int32");
        Assert.assertEquals(codegen.getSchemaType(s), "u32");

        // Should respect hardcoded 64-bits, but prefer unsigned
        s.setFormat("int64");
        Assert.assertEquals(codegen.getSchemaType(s), "u64");

        // No format - use best fitting
        s.setFormat(null);

        s.setMaximum(BigDecimal.valueOf(Byte.MAX_VALUE));
        Assert.assertEquals(codegen.getSchemaType(s), "u8");

        s.setMaximum(BigDecimal.valueOf(Short.MAX_VALUE));
        Assert.assertEquals(codegen.getSchemaType(s), "u16");

        s.setMaximum(BigDecimal.valueOf(Integer.MAX_VALUE));
        Assert.assertEquals(codegen.getSchemaType(s), "u32");

        s.setMaximum(BigDecimal.valueOf(Long.MAX_VALUE));
        Assert.assertEquals(codegen.getSchemaType(s), "u64");

        // Unknown minimum - unable to use unsigned
        s.setMinimum(null);

        s.setMaximum(BigDecimal.valueOf(Integer.MAX_VALUE));
        Assert.assertEquals(codegen.getSchemaType(s), "i32");

        s.setMaximum(BigDecimal.valueOf(Long.MAX_VALUE));
        Assert.assertEquals(codegen.getSchemaType(s), "i64");

        s.setFormat("int32");
        Assert.assertEquals(codegen.getSchemaType(s), "i32");

        s.setFormat("int64");
        Assert.assertEquals(codegen.getSchemaType(s), "i64");
    }

    @Test
    public void testMultipleArrayTypesEnum() throws IOException {
        Path target = Files.createTempDirectory("test");
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("rust")
                .setInputSpec("src/test/resources/3_1/issue_18527.yaml")
                .setSkipOverwrite(false)
                .setOutputDir(target.toAbsolutePath().toString().replace("\\", "/"));
        List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);
        Path outputPath = Path.of(target.toString(), "/src/models/option1_or_option2_options.rs");
        String enumSpec = linearize("pub enum Option1OrOption2Options { " +
                "ArrayVecString(Vec<String>), " +
                "ArrayVeci32(Vec<i32>)," +
                "}");
        TestUtils.assertFileExists(outputPath);
        TestUtils.assertFileContains(outputPath, enumSpec);
    }

    @Test
    public void testDiscriminatedUnionKeepsChildFields() throws IOException {
        Path target = Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("rust")
                .setInputSpec("src/test/resources/3_0/rust/discriminated-union.yaml")
                .setSkipOverwrite(false)
                .setOutputDir(target.toAbsolutePath().toString().replace("\\", "/"));
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate();

        // newtype variants, so the child's own fields survive
        Path unionPath = Path.of(target.toString(), "/src/models/api_error.rs");
        TestUtils.assertFileContains(unionPath, "#[serde(tag = \"type\")]");
        TestUtils.assertFileContains(unionPath, "ObjectExists(Box<models::ObjectExists>),");
        TestUtils.assertFileContains(unionPath, "ValidationError(Box<models::ValidationError>),");
        TestUtils.assertFileContains(unionPath, "Self::ObjectExists(Default::default())");
        TestUtils.assertFileNotContains(unionPath, "ObjectExists {");

        // the consumed tag key defaults and is skipped while unset; standalone field and new() unchanged
        Path childPath = Path.of(target.toString(), "/src/models/object_exists.rs");
        TestUtils.assertFileContains(childPath,
                "#[serde(rename = \"type\", default, skip_serializing_if = \"String::is_empty\")]",
                "pub identifier: String,",
                "pub fn new(r#type: String, message: String, identifier: String) -> ObjectExists {");
        TestUtils.assertFileContains(Path.of(target.toString(), "/src/models/alpha.rs"),
                "#[serde(rename = \"kind\", default, skip_serializing_if = \"Option::is_none\")]");
        // an enum-typed tag would be written twice, the child's copy keeping its default: inline variants, children untouched
        TestUtils.assertFileContains(Path.of(target.toString(), "/src/models/pet.rs"),
                "#[serde(rename=\"Cat\")]\n    Cat {", "#[serde(rename=\"Dog\")]\n    Dog {");
        TestUtils.assertFileNotContains(Path.of(target.toString(), "/src/models/pet.rs"), "Box<models::Cat>");
        TestUtils.assertFileContains(Path.of(target.toString(), "/src/models/cat.rs"), "#[serde(rename = \"petType\")]\n    pub pet_type: PetType,");
        TestUtils.assertFileContains(Path.of(target.toString(), "/src/models/shape.rs"), "#[serde(rename=\"circle\")]\n    Circle {");
        TestUtils.assertFileContains(Path.of(target.toString(), "/src/models/circle.rs"), "#[serde(rename = \"kind\")]\n    pub kind: models::ShapeKind,");

        // a mapping that names the base itself leaves no struct to wrap (E0275): inline variants, children untouched
        TestUtils.assertFileContains(Path.of(target.toString(), "/src/models/creature.rs"),
                "#[serde(rename=\"Creature\")]\n    Creature {", "#[serde(rename=\"Bird\")]\n    Bird {");
        TestUtils.assertFileNotContains(Path.of(target.toString(), "/src/models/creature.rs"), "Box<models::Creature>");
        TestUtils.assertFileContains(Path.of(target.toString(), "/src/models/creature.rs"), "#[serde(tag = \"kind\")]");
        TestUtils.assertFileContains(Path.of(target.toString(), "/src/models/bird.rs"), "#[serde(rename = \"kind\")]\n    pub kind: String,");
    }

    @Test
    public void testOneOfEnumDiscriminatorKeepsTagInContent() throws IOException {
        for (String spec : List.of("3_0/rust/oneof-enum-discriminator.yaml", "3_1/rust/oneof-enum-discriminator.yaml")) {
            Path target = Files.createTempDirectory("test");
            target.toFile().deleteOnExit();
            final CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("rust")
                    .setInputSpec("src/test/resources/" + spec)
                    .setSkipOverwrite(false)
                    .setOutputDir(target.toAbsolutePath().toString().replace("\\", "/"));
            new DefaultGenerator().opts(configurator.toClientOptInput()).generate();

            // an enum tag would be written twice by serde(tag): the variants serialize themselves and
            // deserialize from the content the tag stays in
            Path renderPath = Path.of(target.toString(), "/src/models/pet.rs");
            TestUtils.assertFileNotContains(renderPath, "#[serde(tag", "#[serde(rename=", "Serialize, Deserialize)]");
            TestUtils.assertFileContains(renderPath,
                    "#[derive(Clone, Debug, PartialEq)]\npub enum Pet {",
                    "Cat(Box<models::Cat>),",
                    "Self::Cat(x) => (\"cat\", serde_json::to_value(x)),",
                    "map.insert(\"petType\".to_owned(), serde_json::Value::String(tag.to_owned()));",
                    "match value.get(\"petType\").and_then(serde_json::Value::as_str) {",
                    "Some(\"cat\") => serde_json::from_value(value).map(Self::Cat)",
                    "Some(\"dog\") => serde_json::from_value(value).map(Self::Dog)",
                    "unknown_variant(tag, &[\"cat\", \"dog\"])",
                    "missing_field(\"petType\")");
            // an optional enum tag left unset is still written by the union
            TestUtils.assertFileContains(Path.of(target.toString(), "/src/models/note.rs"),
                    "Self::Text(x) => (\"text\", serde_json::to_value(x)),");
            TestUtils.assertFileContains(Path.of(target.toString(), "/src/models/text_note.rs"),
                    "pub kind: Option<Kind>,");
            Path shapePath = Path.of(target.toString(), "/src/models/shape.rs");
            TestUtils.assertFileNotContains(shapePath, "#[serde(tag");
            TestUtils.assertFileContains(shapePath, "Some(\"circle\") => serde_json::from_value(value).map(Self::Circle)");

            // the variant structs are untouched
            TestUtils.assertFileContains(Path.of(target.toString(), "/src/models/cat.rs"),
                    "#[serde(rename = \"petType\")]\n    pub pet_type: PetType,",
                    "pub fn new(pet_type: PetType, name: String) -> Cat {");
            TestUtils.assertFileContains(Path.of(target.toString(), "/src/models/circle.rs"),
                    "#[serde(rename = \"kind\")]\n    pub kind: models::ShapeKind,");

            // a plain string tag keeps the serde tag and the defaulted child field
            TestUtils.assertFileContains(Path.of(target.toString(), "/src/models/event.rs"),
                    "#[serde(tag = \"type\")]", "#[serde(rename=\"click\")]");
            TestUtils.assertFileNotContains(Path.of(target.toString(), "/src/models/event.rs"), "fn deserialize");
            TestUtils.assertFileContains(Path.of(target.toString(), "/src/models/click.rs"),
                    "#[serde(rename = \"type\", default, skip_serializing_if = \"String::is_empty\")]");
        }
    }

    @Test
    public void testIntegerPropertyEnum() throws IOException {
        Path target = Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("rust")
                .setInputSpec("src/test/resources/3_1/rust_integer_property_enum.yaml")
                .setSkipOverwrite(false)
                .setOutputDir(target.toAbsolutePath().toString().replace("\\", "/"));
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        Path outputPath = Path.of(target.toString(), "/src/models/signed_message_signature.rs");
        TestUtils.assertFileExists(outputPath);
        // The integer-enum property must use serde_repr (not string rename)
        TestUtils.assertFileContains(outputPath, "use serde_repr::{Serialize_repr,Deserialize_repr}");
        TestUtils.assertFileContains(outputPath, "Serialize_repr, Deserialize_repr");
        TestUtils.assertFileContains(outputPath, "= 0");
        TestUtils.assertFileContains(outputPath, "= 1");
        // Must NOT contain a string rename for an integer variant
        TestUtils.assertFileNotContains(outputPath, linearize("#[serde(rename = \"0\")]"));
    }

    @Test
    public void testFreeFormObjectParams() throws IOException {
        for (String library : List.of("reqwest", "hyper", "hyper0x", "reqwest-trait")) {
            Path target = Files.createTempDirectory("test");
            target.toFile().deleteOnExit();
            final CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("rust")
                    .setLibrary(library)
                    .setInputSpec("src/test/resources/3_0/rust/free-form-object-params.yaml")
                    .setSkipOverwrite(false)
                    .setOutputDir(target.toAbsolutePath().toString().replace("\\", "/"));
            List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
            files.forEach(File::deleteOnExit);
            Path outputPath = Path.of(target.toString(), "/src/apis/default_api.rs");
            TestUtils.assertFileExists(outputPath);
            // A free-form object query, path or header parameter maps to `serde_json::Value`, which lives
            // outside of the `models` module.
            TestUtils.assertFileContains(outputPath, "filter: Option<serde_json::Value>");
            TestUtils.assertFileContains(outputPath, "selector: serde_json::Value");
            TestUtils.assertFileContains(outputPath, "x_filter: Option<serde_json::Value>");
            TestUtils.assertFileNotContains(outputPath, "models::serde_json");
            // A free-form object with additionalProperties stays a map.
            TestUtils.assertFileContains(outputPath, "tags: Option<std::collections::HashMap<String, String>>");
            TestUtils.assertFileContains(outputPath, "meta: Option<std::collections::HashMap<String, serde_json::Value>>");
            if (library.equals("reqwest")) {
                // Maps keep their JSON serialization (`HashMap` does not implement `Display`).
                TestUtils.assertFileContains(outputPath, "req_builder.query(&[(\"meta\", &serde_json::to_string(param_value)?)])");
            }
        }
    }

    @Test
    public void testExplodedDeepObjectMapQueryParams() throws IOException {
        // exploded deepObject maps (typed or free-form) go through parse_deep_object like the non-explode branch
        for (String library : new String[] {"reqwest", "reqwest-trait"}) {
            Path target = Files.createTempDirectory("test");
            target.toFile().deleteOnExit();
            final CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("rust")
                    .setLibrary(library)
                    .setInputSpec("src/test/resources/3_0/rust/deep-object-free-form-query-param.yaml")
                    .setSkipOverwrite(false)
                    .setOutputDir(target.toAbsolutePath().toString().replace("\\", "/"));
            List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
            files.forEach(File::deleteOnExit);
            Path outputPath = Path.of(target.toString(), "/src/apis/default_api.rs");
            TestUtils.assertFileExists(outputPath);
            // optional typed map, optional free-form object, required-nullable typed map
            TestUtils.assertFileContains(outputPath, "crate::apis::parse_deep_object(\"filter\"");
            TestUtils.assertFileContains(outputPath, "crate::apis::parse_deep_object(\"extra\"");
            TestUtils.assertFileContains(outputPath, "crate::apis::parse_deep_object(\"scope\"");
            TestUtils.assertFileNotContains(outputPath, "param_value.len()");
            TestUtils.assertFileNotContains(outputPath, "param_value.iter()");
        }
    }

    @Test
    public void testArrayWithObjectEnumValues() throws IOException {
        Path target = Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("rust")
                .setInputSpec("src/test/resources/3_1/issue_23278.yaml")
                .setSkipOverwrite(false)
                .setOutputDir(target.toAbsolutePath().toString().replace("\\", "/"));
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        Path outputPath = Path.of(target.toString(), "/src/models/object_arrays_options.rs");
        String enumSpec = linearize("pub enum ObjectArraysOptions { " +
                "ArrayVecTestObject(Vec<models::TestObject>), " +
                "ArrayVecTestArray(Vec<models::TestArray>)," +
                "}");
        TestUtils.assertFileExists(outputPath);
        TestUtils.assertFileContains(outputPath, enumSpec);
    }

    @Test
    public void testReqwestBonBuilderIsOptIn() throws IOException {
        for (String option : List.of("default", "false", "true")) {
            Path target = Files.createTempDirectory("test");
            target.toFile().deleteOnExit();
            CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("rust")
                    .setLibrary("reqwest")
                    .setInputSpec("src/test/resources/3_0/rust/reqwest-trait-uuid-params.yaml")
                    .addAdditionalProperty(CodegenConstants.USE_SINGLE_REQUEST_PARAMETER, true)
                    .setOutputDir(target.toString());
            if (!"default".equals(option)) {
                configurator.addAdditionalProperty(RustClientCodegen.BON_BUILDER, option);
            }
            new DefaultGenerator().opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);
            Path api = target.resolve("src/apis/widget_api.rs");
            Path manifest = target.resolve("Cargo.toml");
            TestUtils.assertFileContains(api, "pub struct ListWidgetItemsParams");
            if ("true".equals(option)) {
                TestUtils.assertFileContains(api, "#[cfg_attr(feature = \"bon\", derive(::bon::Builder))]");
                TestUtils.assertFileContains(manifest, "bon = { version =", "bon = [\"dep:bon\"]");
            } else {
                TestUtils.assertFileNotContains(api, "bon::Builder");
                TestUtils.assertFileNotContains(manifest, "bon =");
            }
        }
    }

    @Test
    public void testReqwestTraitUuidParamsUseNamedLifetimes() throws IOException {
        Path target = Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("rust")
                .setLibrary("reqwest-trait")
                .addAdditionalProperty("mockall", true)
                .setInputSpec("src/test/resources/3_0/rust/reqwest-trait-uuid-params.yaml")
                .setSkipOverwrite(false)
                .setOutputDir(target.toAbsolutePath().toString().replace("\\", "/"));
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        Path outputPath = Path.of(target.toString(), "/src/apis/widget_api.rs");
        TestUtils.assertFileExists(outputPath);
        // mockall's #[automock] cannot elide the lifetime of a reference nested in Option<..>
        TestUtils.assertFileContains(outputPath,
                "async fn list_widget_items<'id, 'run_id>(&self, id: &'id str, run_id: Option<&'run_id str>)");
        TestUtils.assertFileNotContains(outputPath, "Option<&str>");
    }

    @Test
    public void testReqwestConfigurationDebugRedactsCredentials() throws IOException {
        for (String library : new String[]{"reqwest", "reqwest-trait"}) {
            Path outputPath = generateReqwestConfiguration(library, false);
            TestUtils.assertFileNotContains(outputPath, "#[derive(Debug, Clone)]");
            TestUtils.assertFileContains(outputPath,
                    ".field(\"basic_auth\", &self.basic_auth.as_ref().map(|(username, password)| (username, password.as_ref().map(|_| \"[REDACTED]\"))))",
                    ".field(\"oauth_access_token\", &self.oauth_access_token.as_ref().map(|_| \"[REDACTED]\"))",
                    ".field(\"bearer_access_token\", &self.bearer_access_token.as_ref().map(|_| \"[REDACTED]\"))",
                    ".field(\"api_key\", &self.api_key)",
                    ".field(\"key\", &\"[REDACTED]\")");

            Path tokenSourcePath = generateReqwestConfiguration(library, true);
            TestUtils.assertFileNotContains(tokenSourcePath, "#[derive(Debug, Clone)]", "&self.token_source");
            TestUtils.assertFileContains(tokenSourcePath, ".field(\"token_source\", &\"[REDACTED]\")");
        }
    }

    private Path generateReqwestConfiguration(String library, boolean supportTokenSource) throws IOException {
        Path target = Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("rust")
                .setLibrary(library)
                .addAdditionalProperty("supportAsync", true)
                .addAdditionalProperty("supportTokenSource", supportTokenSource)
                .setInputSpec("src/test/resources/3_0/rust/petstore.yaml")
                .setSkipOverwrite(false)
                .setOutputDir(target.toAbsolutePath().toString().replace("\\", "/"));
        List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);
        Path outputPath = Path.of(target.toString(), "/src/apis/configuration.rs");
        TestUtils.assertFileExists(outputPath);
        return outputPath;
    }

    @Test
    public void testMapQueryParamsSerializeAsJson() throws IOException {
        // HashMap has no Display: map-typed query params must serialize via serde_json::to_string
        for (String library : new String[] {"reqwest", "reqwest-trait"}) {
            Path target = Files.createTempDirectory("test");
            target.toFile().deleteOnExit();
            final CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("rust")
                    .setLibrary(library)
                    .setInputSpec("src/test/resources/3_0/rust/map-query-params.yaml")
                    .setSkipOverwrite(false)
                    .setOutputDir(target.toAbsolutePath().toString().replace("\\", "/"));
            new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
            Path outputPath = Path.of(target.toString(), "/src/apis/default_api.rs");
            TestUtils.assertFileExists(outputPath);
            TestUtils.assertFileContains(outputPath, "(\"labels\", &serde_json::to_string(&");
            TestUtils.assertFileContains(outputPath, "(\"counts\", &serde_json::to_string(param_value)?)");
            TestUtils.assertFileNotContains(outputPath, "labels.to_string()");
            TestUtils.assertFileNotContains(outputPath, "param_value.to_string()");
        }
    }

    @Test
    public void testChronoDateTimeParamsSerializeAsRfc3339() throws IOException {
        // chrono's Display for DateTime is "2024-01-02 03:04:05 +00:00", not RFC 3339
        // each row: library, then the expected path, query, header and nullable query/header sites
        String[][] expected = {
                {"reqwest", "since=p_path_since.to_rfc3339()", "(\"createdAfter\", &p_query_created_after.to_rfc3339())",
                        "(\"day\", &param_value.to_string())",
                        "(\"updatedAfter\", &param_value.to_rfc3339())", "header(\"X-Updated-At\", param_value.to_rfc3339())"},
                {"reqwest-trait", "since=since.to_rfc3339()", "(\"createdAfter\", &created_after.to_rfc3339())",
                        "(\"day\", &param_value.to_string())",
                        "(\"updatedAfter\", &param_value.to_rfc3339())", "header(\"X-Updated-At\", local_var_param_value.to_rfc3339())"},
                {"hyper", "(\"since\".to_string(), since.to_rfc3339())", "(\"createdAfter\".to_string(), created_after.to_rfc3339())",
                        "let query_value = s.to_string();",
                        "(\"updatedAfter\".to_string(), param_value.to_rfc3339())", "(\"X-Updated-At\".to_string(), param_value.to_rfc3339())"},
                {"hyper0x", "(\"since\".to_string(), since.to_rfc3339())", "(\"createdAfter\".to_string(), created_after.to_rfc3339())",
                        "let query_value = s.to_string();",
                        "(\"updatedAfter\".to_string(), param_value.to_rfc3339())", "(\"X-Updated-At\".to_string(), param_value.to_rfc3339())"},
        };
        for (String[] e : expected) {
            Path outputPath = generateDateTimeParamsApi(e[0], true);
            // NaiveDate's Display is already ISO 8601, so date params keep to_string()
            TestUtils.assertFileContains(outputPath, e[1], e[2], e[3], e[4], e[5], "param_value.to_rfc3339()");
            TestUtils.assertFileNotContains(outputPath, "since.to_string()", "created_after.to_string()",
                    "updated_after.to_string()", "param_value.to_string()); },", "\"X-Request-Time\", param_value.to_string()");
        }

        // without chrono, date-time params are plain Strings
        for (String library : new String[] {"reqwest", "reqwest-trait", "hyper", "hyper0x"}) {
            TestUtils.assertFileNotContains(generateDateTimeParamsApi(library, false), "to_rfc3339");
        }
    }

    private Path generateDateTimeParamsApi(String library, boolean useChrono) throws IOException {
        Path target = Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("rust")
                .setLibrary(library)
                .addAdditionalProperty("useChrono", useChrono)
                .setInputSpec("src/test/resources/3_0/rust/date-time-params.yaml")
                .setSkipOverwrite(false)
                .setOutputDir(target.toAbsolutePath().toString().replace("\\", "/"));
        List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);
        Path outputPath = Path.of(target.toString(), "/src/apis/default_api.rs");
        TestUtils.assertFileExists(outputPath);
        return outputPath;
    }

    @Test
    public void testFromPropertyReturnsNullForNullSchema() {
        Assert.assertNull(new RustClientCodegen().fromProperty("test", null, false, false));
    }

    @Test
    public void testOpenapi31NullablePropertiesAreOptions() throws IOException {
        Path target = Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("rust")
                .setLibrary("reqwest")
                .addAdditionalProperty("supportAsync", true)
                .addAdditionalProperty("avoidBoxedModels", true)
                .setInputSpec("src/test/resources/3_1/rust_nullable.yaml")
                .setSkipOverwrite(false)
                .setOutputDir(target.toAbsolutePath().toString().replace("\\", "/"));
        List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path outputPath = Path.of(target.toString(), "/src/models/order_item.rs");
        TestUtils.assertFileExists(outputPath);
        TestUtils.assertFileContains(outputPath,
                "pub seller_any_of: Option<models::Seller>,",
                "pub seller_one_of: Option<models::Seller>,",
                "pub string_type_array: Option<String>,",
                "pub string_any_of: Option<String>,",
                "pub string_one_of: Option<String>,",
                "pub seller_ref_nullable: Option<models::Seller>,",
                "pub string_nullable: Option<String>,",
                "pub inline_object_nullable: Option<models::OrderItemInlineObjectNullable>,",
                "pub fn new(seller_any_of: Option<models::Seller>",
                "seller_ref_nullable: Option<models::Seller>, string_nullable: Option<String>, inline_object_nullable: Option<models::OrderItemInlineObjectNullable>) -> OrderItem {");
    }

    @Test
    public void testOneOfMemberWithoutTitleOrType() throws IOException {
        Path target = Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("rust")
                .setInputSpec("src/test/resources/3_0/rust/oneof-member-without-type.yaml")
                .setSkipOverwrite(false)
                .setOutputDir(target.toAbsolutePath().toString().replace("\\", "/"));
        List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);
        Path outputPath = Path.of(target.toString(), "/src/models/conditions.rs");
        TestUtils.assertFileExists(outputPath);
        TestUtils.assertFileContains(outputPath, "WorkflowPathCondition(Box<models::WorkflowPathCondition>)");
    }

    @Test
    public void testReqwestPathParameterSpaceEncoding() throws IOException {
        for (String library : new String[]{"reqwest", "reqwest-trait"}) {
            Path target = Files.createTempDirectory("test");
            target.toFile().deleteOnExit();
            final CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("rust")
                    .setLibrary(library)
                    .setInputSpec("src/test/resources/3_0/rust/reqwest-path-parameter-space-encoding.yaml")
                    .setSkipOverwrite(false)
                    .setOutputDir(target.toAbsolutePath().toString().replace("\\", "/"));
            List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
            files.forEach(File::deleteOnExit);
            Path outputPath = Path.of(target.toString(), "/src/apis/mod.rs");
            TestUtils.assertFileExists(outputPath);
            TestUtils.assertFileContains(outputPath, "percent_encoding::utf8_percent_encode(s.as_ref(), PATH_ENCODING_SET).to_string()");
            TestUtils.assertFileContains(Path.of(target.toString(), "/Cargo.toml"), "percent-encoding");
        }
    }

    @Test
    public void testEnumUnknownDefaultCaseUsesSerdeOther() throws IOException {
        Path target = Files.createTempDirectory("test");
        target.toFile().deleteOnExit();
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("rust")
                .addAdditionalProperty(CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE, true)
                .setInputSpec("src/test/resources/3_0/rust/enum-unknown-default-case.yaml")
                .setSkipOverwrite(false)
                .setOutputDir(target.toAbsolutePath().toString().replace("\\", "/"));
        List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        // string enum schema
        Path petKindPath = Path.of(target.toString(), "/src/models/pet_kind.rs");
        TestUtils.assertFileExists(petKindPath);
        TestUtils.assertFileContains(petKindPath,
                "#[serde(rename = \"unknown_default_open_api\")] #[serde(other)] UnknownDefaultOpenApi,");

        // inline string and integer property enums
        Path petPath = Path.of(target.toString(), "/src/models/pet.rs");
        TestUtils.assertFileExists(petPath);
        TestUtils.assertFileContains(petPath,
                "#[serde(rename = \"unknown_default_open_api\")] #[serde(other)] UnknownDefaultOpenApi,",
                "#[serde(other)] UnknownDefaultOpenApi = 11184809,");
    }

    @Test
    public void testRequiredNullableParamsAndModelFormFields() throws IOException {
        for (String library : List.of("reqwest", "hyper", "hyper0x", "reqwest-trait")) {
            Path target = Files.createTempDirectory("test");
            target.toFile().deleteOnExit();
            final CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("rust")
                    .setLibrary(library)
                    .setInputSpec("src/test/resources/3_0/rust/required-nullable-and-form-params.yaml")
                    .setSkipOverwrite(false)
                    .setOutputDir(target.toAbsolutePath().toString().replace("\\", "/"));
            List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
            files.forEach(File::deleteOnExit);
            Path outputPath = Path.of(target.toString(), "/src/apis/default_api.rs");
            TestUtils.assertFileExists(outputPath);
            // A form field that is a model already has the `models::` prefix.
            TestUtils.assertFileContains(outputPath, "Option<models::CreateImportRequestConfiguration>");
            TestUtils.assertFileNotContains(outputPath, "models::models::");
            if (library.equals("reqwest")) {
                // `configuration` is the first argument of every function, so the form field is renamed.
                TestUtils.assertFileContains(outputPath,
                        "pub async fn create_import(configuration: &configuration::Configuration, param_configuration: Option<models::CreateImportRequestConfiguration>, color: Option<models::Color>, pets: Option<Vec<models::Pet>>)");
                // Required nullable parameters are `Option`s.
                TestUtils.assertFileContains(outputPath,
                        "pub async fn delete_variables(configuration: &configuration::Configuration, paths: Option<Vec<String>>)",
                        "if let Some(ref param_value) = p_query_paths {",
                        "pub async fn upload(configuration: &configuration::Configuration, file: Option<std::path::PathBuf>)",
                        "if let Some(ref param_value) = p_form_file {");
                // Models and arrays of models in a urlencoded form are sent as JSON, since they don't implement Display.
                // Other types, such as enums, keep using Display.
                TestUtils.assertFileContains(outputPath,
                        "multipart_form_params.insert(\"configuration\", serde_json::to_string(&param_value)?);",
                        "multipart_form_params.insert(\"pets\", serde_json::to_string(&param_value)?);",
                        "multipart_form_params.insert(\"color\", param_value.to_string());");
            }
        }
    }
}