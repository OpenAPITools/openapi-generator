/*
 * Copyright 2021 OpenAPI-Generator Contributors (https://openapi-generator.tech)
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

package org.openapitools.codegen.dart.dio;

import org.openapitools.codegen.*;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.AbstractDartCodegen;
import org.openapitools.codegen.languages.DartDioClientCodegen;
import org.testng.Assert;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.io.*;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;

public class DartDioClientCodegenTest {

    @DataProvider
    public Object[][] enumDiscriminatorSpecs() {
        return new Object[][] {
                {"enum-discriminator.yaml", "MerchantTypeEnum"},
                {"enum-discriminator-inline.yaml", "MerchantDetailsDtoMerchantTypeEnum"},
        };
    }

    @Test(dataProvider = "enumDiscriminatorSpecs")
    public void verifyEnumDiscriminatorDefaults(String spec, String enumType) throws IOException {
        Path output = Files.createTempDirectory("dart-dio-enum-discriminator");
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec("src/test/resources/3_0/dart-dio/" + spec)
                .setOutputDir(output.toString())
                .addAdditionalProperty(CodegenConstants.LEGACY_DISCRIMINATOR_BEHAVIOR, false);
        List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileContains(output.resolve("lib/src/model/merchant_details_dto.dart"),
                "String? get discriminatorValue", "r'type-a'", "r'type/b'",
                "Map<String, Type> discriminatorMapping");
        for (String child : new String[] {"a", "b"}) {
            String contents = Files.readString(output.resolve(
                    "lib/src/model/merchant_details_type_" + child + "_dto.dart"), StandardCharsets.UTF_8);
            Assert.assertTrue(contents.contains("..merchantType = b.discriminatorValue == null ? null : ("
                    + enumType + ".serializer as PrimitiveSerializer<" + enumType + ">)"
                    + ".deserialize(Serializers(), b.discriminatorValue!)"));
            Assert.assertFalse(contents.contains("..merchantType=b.discriminatorValue"));
        }
    }

    @DataProvider
    public Object[][] nullableEnumDiscriminatorOptions() {
        return new Object[][] {{false}, {true}};
    }

    @Test(dataProvider = "nullableEnumDiscriminatorOptions")
    public void verifyNullableEnumDiscriminatorDefaults(boolean useOptional) throws IOException {
        Path output = Files.createTempDirectory("dart-dio-nullable-enum-discriminator");
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec("src/test/resources/3_0/dart-dio/enum-discriminator-nullable.yaml")
                .setOutputDir(output.toString())
                .addAdditionalProperty("useOptional", useOptional)
                .addAdditionalProperty("useEnumExtension", true)
                .addAdditionalProperty("enumUnknownDefaultCase", true);
        List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        // Optional schema properties use nullable fields unless useOptional wraps them.
        TestUtils.assertFileContains(output.resolve("lib/src/model/entity.dart"),
                useOptional ? "Optional<EntityKind?> get kind" : "EntityKind? get kind",
                "String? get discriminatorValue",
                "Map<String, Type> discriminatorMapping");
        for (String model : new String[] {"document_entity", "image_entity"}) {
            String contents = Files.readString(output.resolve("lib/src/model/" + model + ".dart"),
                    StandardCharsets.UTF_8);
            if (useOptional) {
                Assert.assertTrue(contents.contains("..kind = Optional.absent()"));
                Assert.assertFalse(contents.contains("..kind = b.discriminatorValue"));
                Assert.assertFalse(contents.contains("Optional<EntityKind?>.serializer"));
            } else {
                Assert.assertTrue(contents.contains("..kind = b.discriminatorValue == null ? null : ("
                        + "EntityKind.serializer as PrimitiveSerializer<EntityKind>)"
                        + ".deserialize(Serializers(), b.discriminatorValue!)"));
            }
            Assert.assertFalse(contents.contains("..kind=b.discriminatorValue;"));
        }
        TestUtils.assertFileContains(output.resolve("lib/src/model/entity_kind.dart"),
                "fallback: true", "EntityKind unknownDefaultOpenApi");
    }

    @Test
    public void testInitialConfigValues() throws Exception {
        final DartDioClientCodegen codegen = new DartDioClientCodegen();
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.TRUE);
        Assert.assertTrue(codegen.isHideGenerationTimestamp());
    }

    @Test
    public void testInitialFeatures() {
        final DartDioClientCodegen codegen = new DartDioClientCodegen();
        codegen.processOpts();

        Assert.assertNotNull(codegen.getFeatureSet().getSecurityFeatures());
        Assert.assertFalse(codegen.getFeatureSet().getSecurityFeatures().isEmpty());
    }

    @Test
    public void testSettersForConfigValues() throws Exception {
        final DartDioClientCodegen codegen = new DartDioClientCodegen();
        codegen.setHideGenerationTimestamp(false);
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.FALSE);
        Assert.assertFalse(codegen.isHideGenerationTimestamp());
    }

    @Test
    public void testAdditionalPropertiesPutForConfigValues() throws Exception {
        final DartDioClientCodegen codegen = new DartDioClientCodegen();
        codegen.additionalProperties().put(CodegenConstants.HIDE_GENERATION_TIMESTAMP, false);
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.FALSE);
        Assert.assertFalse(codegen.isHideGenerationTimestamp());
    }

    @Test
    public void testKeywords() {
        final DartDioClientCodegen codegen = new DartDioClientCodegen();

        List<String> reservedWordsList = new ArrayList<>();
        try {
            BufferedReader reader = new BufferedReader(new InputStreamReader(new FileInputStream("src/main/resources/dart/dart-keywords.txt"), StandardCharsets.UTF_8));
            while (reader.ready()) {
                reservedWordsList.add(reader.readLine());
            }
            reader.close();
        } catch (Exception e) {
            String errorString = String.format(Locale.ROOT, "Error reading dart keywords: %s", e);
            Assert.fail(errorString, e);
        }

        Assert.assertTrue(reservedWordsList.size() > 20);
        Assert.assertEquals(codegen.reservedWords().size(), reservedWordsList.size());
        for (String keyword : reservedWordsList) {
            // reserved words are stored in lowercase
            Assert.assertTrue(codegen.reservedWords().contains(keyword.toLowerCase(Locale.ROOT)), String.format(Locale.ROOT, "%s, part of %s, was not found in %s", keyword, reservedWordsList, codegen.reservedWords().toString()));
        }
    }

    @Test
    public void testImportMappingsInSerializersAndBarrelFile() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final String pubName = "my_api";
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setGitUserId("my-user")
                .setGitRepoId("my-repo")
                .setInputSpec("src/test/resources/3_0/dart-dio/import_mapping.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        configurator.addAdditionalProperty("pubName", pubName);
        configurator.addTypeMapping("Address", "CustomAddress");
        configurator.addImportMapping("CustomAddress", "package:my_api/src/custom_models/custom_address.dart");

        ClientOptInput opts = configurator.toClientOptInput();

        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        // The model file for the mapped type should NOT be generated
        TestUtils.assertFileNotExists(output.toPath().resolve("lib/src/model/custom_address.dart"));

        // order_out.dart should use the custom import path (this already works per the issue report)
        Path orderOutPath = output.toPath().resolve("lib/src/model/order_out.dart");
        TestUtils.assertFileContains(orderOutPath,
                "package:my_api/src/custom_models/custom_address.dart");
        TestUtils.assertFileNotContains(orderOutPath,
                "package:my_api/src/model/custom_address.dart");

        // serializers.dart should use the custom import path, not the hardcoded model/ path
        Path serializersPath = output.toPath().resolve("lib/src/serializers.dart");
        TestUtils.assertFileContains(serializersPath,
                "package:my_api/src/custom_models/custom_address.dart");
        TestUtils.assertFileNotContains(serializersPath,
                "package:my_api/src/model/custom_address.dart");

        // The barrel file should use the custom export path, not the hardcoded model/ path
        Path barrelPath = output.toPath().resolve("lib/my_api.dart");
        TestUtils.assertFileContains(barrelPath,
                "package:my_api/src/custom_models/custom_address.dart");
        TestUtils.assertFileNotContains(barrelPath,
                "package:my_api/src/model/custom_address.dart");
    }

    /**
     * Regression test for the dart-dio built_value generator's handling
     * of optional non-nullable model properties.
     *
     * Before the fix, the generator emitted a Dart getter typed as
     * {@code String?} (because in Dart, an optional field can always be
     * absent, which is observably {@code null}) but the matching
     * deserializer used {@code FullType(String)} and cast the result
     * {@code as String}. As a consequence, the moment the JSON payload
     * carried the field as an explicit {@code null} the cast threw and
     * the entire enclosing object failed to deserialize -- silently in
     * many call paths.
     *
     * The fix: in {@code deserialize_properties.mustache} the cast
     * follows the same rule that {@code class_members.mustache} already
     * uses for the getter type, i.e. nullable when
     * {@code isNullable || !required}. This test asserts that.
     */
    @Test
    public void testOptionalNonNullablePropertyDeserializesAsNullable() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec("src/test/resources/3_0/dart-dio/built_value_optional_nullable.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        Path widget = output.toPath().resolve("lib/src/model/widget.dart");

        // Required fields stay strict: cast as a non-nullable type with a
        // non-nullable FullType. Otherwise the existing behaviour for
        // required fields would change.
        TestUtils.assertFileContains(widget,
                "case r'id':",
                "specifiedType: const FullType(int),",
                "as int;");
        TestUtils.assertFileContains(widget,
                "case r'name':",
                "specifiedType: const FullType(String),",
                "as String;");

        // Optional non-nullable: getter is `String?` (existing), and the
        // deserializer now matches -- FullType.nullable + cast as `T?`
        // + skip-on-null guard so we never reach `result.x = valueDes`
        // with a null.
        TestUtils.assertFileContains(widget, "String? get iconUrl;");
        TestUtils.assertFileContains(widget,
                "case r'iconUrl':",
                "specifiedType: const FullType.nullable(String),",
                "as String?;",
                "if (valueDes == null) continue;");

        TestUtils.assertFileContains(widget, "int? get priority;");
        TestUtils.assertFileContains(widget,
                "case r'priority':",
                "specifiedType: const FullType.nullable(int),",
                "as int?;",
                "if (valueDes == null) continue;");

        // Explicitly nullable still works (regression guard).
        TestUtils.assertFileContains(widget,
                "case r'explicitlyNullable':",
                "specifiedType: const FullType.nullable(String),",
                "as String?;",
                "if (valueDes == null) continue;");
    }

    @Test
    public void testQueryParameterNullGuardsFollowRequiredness() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec("src/test/resources/3_1/dart-dio/optional_nullable_query_parameter.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        Path defaultApi = output.toPath().resolve("lib/src/api/default_api.dart");

        TestUtils.assertFileContains(defaultApi,
                "int? activityId,",
                "int? categoryId,",
                "required int requiredId,",
                "final _queryParameters = <String, dynamic>{");

        // Optional query parameters use nullable Dart arguments. Null means the
        // caller omitted the parameter, so the generated request must omit it.
        TestUtils.assertFileContains(defaultApi,
                "if (activityId != null)",
                "r'activity_id': encodeParameter(_serializers, activityId, const FullType(int)),",
                "if (categoryId != null)",
                "r'category_id': encodeParameter(_serializers, categoryId, const FullType(int)),");

        // Required query parameters are always emitted. If the schema is
        // nullable, null is an explicit supplied value rather than omission.
        TestUtils.assertFileContains(defaultApi,
                "r'required_id': encodeParameter(_serializers, requiredId, const FullType(int)),",
                "r'required_nullable_id': encodeParameter(_serializers, requiredNullableId, const FullType(int)),");
        TestUtils.assertFileNotContains(defaultApi,
                "if (requiredId != null)",
                "if (requiredNullableId != null)",
                "final _queryParameters = <String, dynamic>{\n      r'activity_id': encodeParameter(_serializers, activityId, const FullType(int)),",
                "final _queryParameters = <String, dynamic>{\n      r'category_id': encodeParameter(_serializers, categoryId, const FullType(int)),");
    }

    /**
     * Regression test for dart-dio built_value anyOf serialization.
     *
     * The one_of AnyOf implementation stores selected values by the index of
     * the matching declared schema. Before the fix, generated serializers built
     * the FullType parameters from anyOf.valueTypes, which only contains the
     * selected value's type. A value stored at index 1 therefore tried to read
     * specifiedType.parameters[1] from a one-element parameter list and threw a
     * RangeError during serialization.
     */
    @Test
    public void testAnyOfSerializationUsesDeclaredTypeIndexes() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec("src/test/resources/3_0/dart-dio/built_value_anyof_primitive.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        Path fieldValue = output.toPath().resolve("lib/src/model/field_value.dart");

        TestUtils.assertFileContains(fieldValue,
                "FullType(AnyOf, anyOf.types.map((type) => FullType(type)).toList())");
        TestUtils.assertFileNotContains(fieldValue,
                "FullType(AnyOf, anyOf.valueTypes.map((type) => FullType(type)).toList())");
    }

    @Test
    public void verifyDartDioGeneratorRuns() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setGitUserId("my-user")
                .setGitRepoId("my-repo")
                .setPackageName("my-package")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        ClientOptInput opts = configurator.toClientOptInput();

        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        TestUtils.ensureContainsFile(files, output, "README.md");
        TestUtils.ensureContainsFile(files, output, "lib/src/api.dart");
    }

    @Test
    public void verifyWebhookImports() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setGitUserId("my-user")
                .setGitRepoId("my-repo")
                .setPackageName("my-package")
                .setInputSpec("src/test/resources/3_1/webhooks.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));
        configurator.addAdditionalProperty("pubName", "my_api");

        ClientOptInput opts = configurator.toClientOptInput();

        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        // Find webhook API file (default_api.dart for 'newPet' webhook)
        File apiDir = new File(output, "lib/src/api");
        Assert.assertTrue(apiDir.exists() && apiDir.isDirectory(), "API directory should exist");

        File apiFile = new File(apiDir, "default_api.dart");
        Assert.assertTrue(apiFile.exists(), "default_api.dart should be generated for webhook");

        String apiContent = Files.readString(apiFile.toPath(), StandardCharsets.UTF_8);

        // Bug symptom #22586: Map-style import with HTML entity encoding
        // Before fix: import '{import&#x3D;model.Pet, classname&#x3D;Pet}';
        Assert.assertFalse(apiContent.contains("import '{"),
                "Webhook should not contain Map-style imports");
        Assert.assertFalse(apiContent.contains("&#x3D;"),
                "Webhook imports should not contain HTML entity encoding");
        Assert.assertTrue(
                apiContent.contains("import 'package:my_api/src/model/pet.dart';"),
                "Webhook should import the Pet model using a valid Dart package import");
    }

   /**
     * Regression test for missing BuilderFactory entries on container
     * types reachable only via {@code additionalProperties}.
     *
     * Before the fix, a property like
     * {@code Map<String, List<Widget>>} (an object schema with
     * {@code additionalProperties: { type: array, items: ... }}) ended
     * up in the generated Dart class but no
     * {@code addBuilderFactory(BuiltList<Widget>, ...)} call was
     * emitted in {@code serializers.dart}. built_value then failed at
     * runtime with
     * {@code Bad state: No builder factory for BuiltList<Widget>}.
     *
     * The fix walks every model property's container tree and registers
     * a factory for each nested layer.
     */
    @Test
    public void testNestedAdditionalPropertiesGetBuilderFactories() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec("src/test/resources/3_0/dart-dio/built_value_additional_properties_factory.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        Path serializers = output.toPath().resolve("lib/src/serializers.dart");

        // Inner container: List<Widget>.
        TestUtils.assertFileContains(serializers,
                "const FullType(BuiltList, [FullType(Widget)]),",
                "() => ListBuilder<Widget>(),");

        // Outer container: Map<String, List<Widget>>.
        TestUtils.assertFileContains(serializers,
                "const FullType(BuiltMap, [FullType(String), FullType(BuiltList, [FullType(Widget)])]),",
                "() => MapBuilder<String, BuiltList<Widget>>(),");
    }

    /**
     * Regression test for nullable collection item types in serializers.dart.
     *
     * <p>When a list or set property has a nullable item type (e.g.
     * {@code items: { type: number, nullable: true }}), the generated
     * {@code addBuilderFactory} call must use {@code ListBuilder<double?>()}
     * (or {@code SetBuilder<String?>()}) to match the emitted
     * {@code FullType.nullable(double)} / {@code FullType.nullable(String)}.
     *
     * <p>Before the fix, the builder instantiation was
     * {@code ListBuilder<double>()} — without the {@code ?} — causing a
     * {@code FullType} mismatch at runtime.
     */
    @Test
    public void testNullableCollectionItemsGetNullableBuilderFactory() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec("src/test/resources/3_0/dart-dio/built_value_nullable_collection_items.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        Path serializers = output.toPath().resolve("lib/src/serializers.dart");
        Path defaultApi = output.toPath().resolve("lib/src/api/default_api.dart");
        Path apiUtil = output.toPath().resolve("lib/src/api_util.dart");

        // BuiltList with nullable double items: FullType must be .nullable and
        // the builder factory must carry the ? on the type argument.
        TestUtils.assertFileContains(serializers,
                "const FullType(BuiltList, [FullType.nullable(double)]),",
                "() => ListBuilder<double?>(),");

        // BuiltSet with nullable String items.
        TestUtils.assertFileContains(serializers,
                "const FullType(BuiltSet, [FullType.nullable(String)]),",
                "() => SetBuilder<String?>(),");

        // BuiltMap with nullable String values.
        TestUtils.assertFileContains(serializers,
                "const FullType(BuiltMap, [FullType(String), FullType.nullable(String)]),",
                "() => MapBuilder<String, String?>(),");

        // Negative: non-nullable builder variants must NOT appear.
        TestUtils.assertFileNotContains(serializers,
                "() => ListBuilder<double>(),");
        TestUtils.assertFileNotContains(serializers,
                "() => SetBuilder<String>(),");

        // Query collection types must preserve nullable items so built_value
        // serializes them with the same FullType used by the generated model.
        // ListFormat then maps the OpenAPI wire style to Dio: repeated keys,
        // comma-separated, space-separated, and pipe-separated values.
        TestUtils.assertFileContains(defaultApi,
                "encodeParameter<String?>(_serializers, repeated, const FullType(BuiltList, [FullType.nullable(String)]), omitNullCollectionItems: true, format: ListFormat.multi)",
                "encodeParameter<String?>(_serializers, commaSeparated, const FullType(BuiltList, [FullType.nullable(String)]), omitNullCollectionItems: true, format: ListFormat.csv)",
                "encodeParameter<String?>(_serializers, spaceSeparated, const FullType(BuiltList, [FullType.nullable(String)]), omitNullCollectionItems: true, format: ListFormat.ssv)",
                "encodeParameter<String?>(_serializers, pipeSeparated, const FullType(BuiltList, [FullType.nullable(String)]), omitNullCollectionItems: true, format: ListFormat.pipes)",
                "encodeParameter<String>(_serializers, nonNullable, const FullType(BuiltList, [FullType(String)]), omitNullCollectionItems: true, format: ListFormat.csv)");

        // The query-only null filter must not make non-nullable item types
        // nullable in either the generic argument or the FullType metadata.
        TestUtils.assertFileNotContains(defaultApi,
                "encodeParameter<String?>(_serializers, nonNullable",
                "encodeParameter<String>(_serializers, nonNullable, const FullType(BuiltList, [FullType.nullable(String)])");

        // Collection detection must not depend on an exact reified generic
        // match, otherwise nullable-item collections bypass ListParam.
        TestUtils.assertFileContains(apiUtil,
                "if (value is BuiltList || value is BuiltSet)",
                "if (omitNullCollectionItems)",
                "values.removeWhere((item) => item == null);",
                "return ListParam(values, format);");
    }

    /**
     * Regression test: path parameters whose type is an enum must use
     * {@code encodeParameter} (which calls the built_value serializer and
     * returns the wire name) rather than a bare {@code .toString()} call (which
     * returns the Dart identifier name and differs when the wire name contains
     * underscores, e.g. {@code unknown_default_open_api} vs the Dart identifier
     * {@code unknownDefaultOpenApi}).
     *
     * <p>Both required enum path params must emit
     * {@code encodePathParameter(_serializers, param, const FullType(EnumType))},
     * never {@code param.toString()} directly.
     */
    @Test
    public void testEnumPathParamsUseSerializerNotToString() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec("src/test/resources/3_0/dart-dio/path_param_enum_encoding.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        Path defaultApi = output.toPath().resolve("lib/src/api/default_api.dart");

        // Both enum path params must route through the serializer, which returns
        // the wire name (e.g. "unknown_default_open_api"), not .toString() which
        // returns the Dart identifier name (e.g. "unknownDefaultOpenApi").
        TestUtils.assertFileContains(defaultApi,
                "encodePathParameter(_serializers, status, const FullType(OrderStatus))");
        TestUtils.assertFileContains(defaultApi,
                "encodePathParameter(_serializers, category, const FullType(CategoryType))");

        // No param should fall back to a bare .toString() call on the enum value.
        TestUtils.assertFileNotContains(defaultApi,
                "status.toString()",
                "category.toString()");
    }

    /**
     * Regression test: built_value collection serializers may return an
     * {@code Iterable} that is not a {@code List}, notably for set-valued path
     * parameters. Both the top-level and recursive path encoders must handle
     * those values as collections instead of encoding their debug strings.
     */
    @Test
    public void testBuiltValuePathHelperHandlesIterableCollections() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec("src/test/resources/3_0/dart-dio/path_param_enum_encoding.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        Path apiUtil = output.toPath().resolve("lib/src/api_util.dart");
        TestUtils.assertFileContains(apiUtil,
                "if (serialized is Iterable) {",
                "if (value is Iterable) {");
    }

    @Test
    public void testJsonSerializablePathHelperDelegatesValueEncoding() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec("src/test/resources/3_0/dart/petstore-with-fake-endpoints-models-for-testing.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY,
                        DartDioClientCodegen.SERIALIZATION_LIBRARY_JSON_SERIALIZABLE);

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        Path apiUtil = output.toPath().resolve("lib/src/api_util.dart");
        TestUtils.assertFileContains(apiUtil,
                "if (value == null) {\n"
                        + "    return '';\n"
                        + "  }\n"
                        + "  return _encodePathValue(value, format);\n"
                        + "}");
    }

    @Test
    public void testJsonSerializableModelPathParameterUsesJsonMap() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec("src/test/resources/3_0/dart-dio/path_param_enum_encoding.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY,
                        DartDioClientCodegen.SERIALIZATION_LIBRARY_JSON_SERIALIZABLE);

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        Path defaultApi = output.toPath().resolve("lib/src/api/default_api.dart");
        TestUtils.assertFileContains(defaultApi,
                "encodePathParameter(category.toJson())");
    }

    /**
     * Regression test: built_value form array params need both the call site
     * and helper definition. Without encodeParameter in api_util,
     * generated APIs compile-fail on the form array path.
     */
    @Test
    public void testCollectionFormParameterHelperIsGenerated() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec("src/test/resources/3_0/dart/petstore-with-fake-endpoints-models-for-testing.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        Path apiUtil = output.toPath().resolve("lib/src/api_util.dart");
        Path fakeApi = output.toPath().resolve("lib/src/api/fake_api.dart");

        TestUtils.assertFileContains(apiUtil,
                "dynamic encodeParameter<T>(",
                "bool asString = false,",
                "bool forMultipart = false,",
                "import 'dart:convert';",
                "if (asString && value is! BuiltMap && serialized is! String)",
                "return jsonEncode(serialized);",
                "case ListFormat.multiCompatible:",
                "return ListParam(values, format);");
        TestUtils.assertFileContains(fakeApi,
                "encodeParameter<String>(_serializers, enumFormStringArray, const FullType(BuiltList, [FullType(String)]),",
                "asString: true");
    }

    @Test
    public void testDefaultMultiFormArrayUsesCollectionEncoding() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec("src/test/resources/3_0/issue_10865_default_values.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        Path defaultApi = output.toPath().resolve("lib/src/api/default_api.dart");

        TestUtils.assertFileContains(defaultApi,
                "r'fn4': encodeParameter",
                "const FullType(BuiltList, [FullType(String)])");
        String generatedApi = Files.readString(defaultApi);
        int fn4Start = generatedApi.indexOf("r'fn4':");
        Assert.assertTrue(fn4Start >= 0, "Generated API should contain the fn4 form parameter");
        int fn4End = generatedApi.indexOf('\n', fn4Start);
        String fn4Entry = generatedApi.substring(fn4Start, fn4End >= 0 ? fn4End : generatedApi.length());
        Assert.assertFalse(fn4Entry.contains("asString: true"),
                "fn4 should use collection encoding rather than string encoding");
    }

    @Test
    public void testRequiredNullableFormParametersArePreserved() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        Path spec = Files.createTempFile("dart-dio-required-nullable-form", ".yaml");
        Files.writeString(spec,
                "swagger: '2.0'\n"
                        + "info:\n"
                        + "  title: Form nullability\n"
                        + "  version: 1.0.0\n"
                        + "consumes:\n"
                        + "  - application/x-www-form-urlencoded\n"
                        + "paths:\n"
                        + "  /test:\n"
                        + "    post:\n"
                        + "      operationId: testForm\n"
                        + "      parameters:\n"
                        + "        - name: requiredNullable\n"
                        + "          in: formData\n"
                        + "          required: true\n"
                        + "          type: string\n"
                        + "          x-nullable: true\n"
                        + "        - name: optionalNullable\n"
                        + "          in: formData\n"
                        + "          required: false\n"
                        + "          type: string\n"
                        + "          x-nullable: true\n"
                        + "      responses:\n"
                        + "        '200':\n"
                        + "          description: ok\n");
        spec.toFile().deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec(spec.toAbsolutePath().toString())
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        Path defaultApi = output.toPath().resolve("lib/src/api/default_api.dart");

        TestUtils.assertFileContains(defaultApi,
                "removeNullParametersExcept(",
                "r'requiredNullable',");
    }

    @Test
    public void testRequiredNullableQueryParametersUseEmptyValues() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        Path spec = Files.createTempFile("dart-dio-required-nullable-query", ".yaml");
        Files.writeString(spec,
                "swagger: '2.0'\n"
                        + "info:\n"
                        + "  title: Query nullability\n"
                        + "  version: 1.0.0\n"
                        + "paths:\n"
                        + "  /test:\n"
                        + "    get:\n"
                        + "      operationId: testQuery\n"
                        + "      parameters:\n"
                        + "        - name: requiredNullable\n"
                        + "          in: query\n"
                        + "          required: true\n"
                        + "          type: string\n"
                        + "          x-nullable: true\n"
                        + "        - name: optionalNullable\n"
                        + "          in: query\n"
                        + "          required: false\n"
                        + "          type: string\n"
                        + "          x-nullable: true\n"
                        + "      responses:\n"
                        + "        '200':\n"
                        + "          description: ok\n");
        spec.toFile().deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec(spec.toAbsolutePath().toString())
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        Path defaultApi = output.toPath().resolve("lib/src/api/default_api.dart");
        Path apiUtil = output.toPath().resolve("lib/src/api_util.dart");

        TestUtils.assertFileContains(defaultApi,
                "String? requiredNullable,",
                "r'requiredNullable': encodeParameter(_serializers, requiredNullable, const FullType(String)),",
                "if (optionalNullable != null) r'optionalNullable': encodeParameter(_serializers, optionalNullable, const FullType(String)),");
        TestUtils.assertFileContains(apiUtil,
                "if (value == null) {\n"
                        + "    return '';\n"
                        + "  }");
    }

    @Test
    public void testFreezedSerializationLibraryGeneratesModels() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setGitUserId("my-user")
                .setGitRepoId("my-repo")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        configurator.addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, DartDioClientCodegen.SERIALIZATION_LIBRARY_FREEZED);

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        // A model file should be generated for Pet
        Path petModel = output.toPath().resolve("lib/src/model/pet.dart");
        TestUtils.assertFileExists(petModel);

        // The generated model should contain freezed annotations and factory constructor
        TestUtils.assertFileContains(petModel,
                "@freezed",
                "with _$",
                "factory Pet.fromJson");
    }

    @Test
    public void testFreezedInlineEnumDefaultValue() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec("src/test/resources/3_0/dart/petstore-with-fake-endpoints-models-for-testing.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        configurator.addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, DartDioClientCodegen.SERIALIZATION_LIBRARY_FREEZED);

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        Path model = output.toPath().resolve("lib/src/model/object_with_inline_enum_default_value.dart");
        TestUtils.assertFileContains(model,
                "@Default(ObjectWithInlineEnumDefaultValueAttributeEnum.valueOne) ObjectWithInlineEnumDefaultValueAttributeEnum attribute,");
    }

    @Test
    public void testFreezedIgnoresUseOptional() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        configurator.addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, DartDioClientCodegen.SERIALIZATION_LIBRARY_FREEZED);
        configurator.addAdditionalProperty(AbstractDartCodegen.USE_OPTIONAL, true);

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        Assert.assertFalse(output.toPath().resolve("lib/src/optional.dart").toFile().exists());
        TestUtils.assertFileNotContains(output.toPath().resolve("lib/src/model/pet.dart"), "Optional<");
    }

    @Test
    public void testUseOptionalWrapsContainerProperties() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec("src/test/resources/3_0/dart-dio/built_value_use_optional_containers.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));
        configurator.addAdditionalProperty(AbstractDartCodegen.USE_OPTIONAL, true);

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        Path widget = output.toPath().resolve("lib/src/model/widget.dart");

        TestUtils.assertFileContains(widget,
                "Optional<BuiltList<String>?> get tags;",
                "Optional<BuiltSet<String>?> get uniqueTags;",
                "Optional<BuiltMap<String, String>?> get labels;",
                "Optional<BuiltList<BuiltList<int>>?> get matrix;",
                "Optional<BuiltList<WidgetColorsEnum>?> get colors;",
                "Optional<BuiltList<String?>?> get nullableItems;",
                "specifiedType: const FullType.nullable(BuiltList, [FullType(String)]),",
                "specifiedType: const FullType.nullable(BuiltSet, [FullType(String)]),",
                "specifiedType: const FullType.nullable(BuiltMap, [FullType(String), FullType(String)]),",
                "specifiedType: const FullType.nullable(BuiltList, [FullType(BuiltList, [FullType(int)])]),",
                ") as BuiltList<String>?;",
                ") as BuiltSet<String>?;",
                ") as BuiltMap<String, String>?;",
                ") as BuiltList<BuiltList<int>>?;",
                ") as BuiltList<WidgetColorsEnum>?;",
                ") as BuiltList<String?>?;",
                "result.tags = Optional.present(valueDes);",
                "specifiedType: const FullType.nullable(WidgetStatusEnum),",
                ") as WidgetStatusEnum?;");

        Path serializers = output.toPath().resolve("lib/src/serializers.dart");

        TestUtils.assertFileContains(serializers,
                "  WidgetStatusEnum,",
                "  WidgetColorsEnum,",
                "  WidgetModesEnum,",
                "const FullType(BuiltList, [FullType(WidgetColorsEnum)]),",
                "() => ListBuilder<WidgetColorsEnum>(),",
                "const FullType(BuiltMap, [FullType(String), FullType(WidgetModesEnum)]),",
                "() => MapBuilder<String, WidgetModesEnum>(),",
                "const FullType(BuiltList, [FullType.nullable(BuiltList, [FullType(String)])]),",
                "() => ListBuilder<BuiltList<String>?>(),");
    }

    /**
     * Path parameters must be URI-encoded as path components: the query_param helpers pass
     * strings through unchanged, so a value containing '/' or spaces would otherwise break
     * the request path. Every path substitution must therefore go through
     * a path encoder that applies Uri.encodeComponent.
     */
    @Test
    public void testPathParamsAreUriEncoded() throws IOException {
        for (Object[] libraryOption : serializationLibraries()) {
            String serializationLibrary = (String) libraryOption[0];
            File output = Files.createTempDirectory("test").toFile();
            output.deleteOnExit();

            final CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("dart-dio")
                    .setInputSpec("src/test/resources/3_0/petstore.yaml")
                    .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                    .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, serializationLibrary);

            ClientOptInput opts = configurator.toClientOptInput();
            Generator generator = new DefaultGenerator().opts(opts);
            List<File> files = generator.generate();
            files.forEach(File::deleteOnExit);

            // check every generated api class, not just one
            Path apiDir = output.toPath().resolve("lib/src/api");
            try (var apiFiles = Files.list(apiDir)) {
                for (Path apiFile : apiFiles.filter(p -> p.getFileName().toString().endsWith("_api.dart"))
                        .collect(java.util.stream.Collectors.toList())) {
                    String content = Files.readString(apiFile, StandardCharsets.UTF_8);
                    int substitutions = content.split("\\.replaceAll\\(", -1).length - 1;
                    Assert.assertTrue(substitutions > 0,
                            "expected path substitutions in " + apiFile + ": " + content);
                    String encoder = DartDioClientCodegen.SERIALIZATION_LIBRARY_FREEZED.equals(serializationLibrary)
                            ? "Uri\\.encodeComponent\\(" : "encodePathParameter\\(";
                    int encodings = content.split(encoder, -1).length - 1;
                    Assert.assertEquals(encodings, substitutions,
                            "every path substitution in " + apiFile + " must be URI-encoded: " + content);
                }
            }
        }
    }

    private Path generateFormParamsClient(String serializationLibrary) throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("dart-dio")
                .setInputSpec("src/test/resources/3_0/dart-dio/form_params.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        configurator.addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, serializationLibrary);

        ClientOptInput opts = configurator.toClientOptInput();
        Generator generator = new DefaultGenerator().opts(opts);
        List<File> files = generator.generate();
        files.forEach(File::deleteOnExit);

        return output.toPath().resolve("lib/src/api/default_api.dart");
    }

    @DataProvider(name = "serializationLibraries")
    public Object[][] serializationLibraries() {
        return new Object[][]{
                {DartDioClientCodegen.SERIALIZATION_LIBRARY_BUILT_VALUE},
                {DartDioClientCodegen.SERIALIZATION_LIBRARY_JSON_SERIALIZABLE},
                {DartDioClientCodegen.SERIALIZATION_LIBRARY_FREEZED},
        };
    }

    /**
     * Optional form params must be omitted when null, including nullable ones.
     * Dio encodes a null map value as an empty string, which overwrites existing
     * values on the server (https://github.com/OpenAPITools/openapi-generator/issues/10295).
     */
    @Test(dataProvider = "serializationLibraries")
    public void testOptionalNullableFormParamsAreSkippedWhenNull(String serializationLibrary) throws IOException {
        Path api = generateFormParamsClient(serializationLibrary);

        // multipart (updateDish) and x-www-form-urlencoded (createDishForm) both guard the nullable `note`
        String content = Files.readString(api);
        Assert.assertEquals(content.split("if \\(note != null\\) r'note': ", -1).length - 1, 2, content);
        TestUtils.assertFileContains(api, "if (tag != null) r'tag': ", "if (photo != null) r'photo': photo,");
        // required params are always sent
        TestUtils.assertFileNotContains(api, "if (name != null)");
    }

    /**
     * Dio stringifies non-MultipartFile form values, so model params must be sent as JSON,
     * not as the model's toString().
     */
    @Test
    public void testModelFormParamsAreJsonEncoded() throws IOException {
        for (String serializationLibrary : List.of(
                DartDioClientCodegen.SERIALIZATION_LIBRARY_JSON_SERIALIZABLE,
                DartDioClientCodegen.SERIALIZATION_LIBRARY_FREEZED)) {
            Path api = generateFormParamsClient(serializationLibrary);
            TestUtils.assertFileContains(api,
                    "if (assets != null) r'assets': jsonEncode(assets),",
                    "if (assetList != null) r'assetList': jsonEncode(assetList),",
                    // jsonEncode cannot encode a Set, so uniqueItems arrays are converted first
                    "if (assetSet != null) r'assetSet': jsonEncode(assetSet.toList()),");
            // primitives and files are passed through unchanged
            TestUtils.assertFileContains(api, "if (tag != null) r'tag': tag,", "if (photo != null) r'photo': photo,");
        }
    }
}
