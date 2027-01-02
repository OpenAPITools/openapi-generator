package org.openapitools.codegen.typescript.axios;

import org.openapitools.codegen.CliOption;
import org.openapitools.codegen.ClientOptInput;
import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.SupportingFile;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.TypeScriptAxiosClientCodegen;
import org.openapitools.codegen.typescript.TypeScriptGroups;
import org.testng.annotations.Test;
import org.testng.annotations.DataProvider;

import java.io.File;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.testng.Assert.assertEquals;

@Test(groups = {TypeScriptGroups.TYPESCRIPT, TypeScriptGroups.TYPESCRIPT_AXIOS})
public class TypeScriptAxiosClientCodegenTest {

    TypeScriptAxiosClientCodegen codegen = new TypeScriptAxiosClientCodegen();

    @DataProvider
    public Object[][] oneOfSiblingPropertiesOptions() {
        return new Object[][] {{false, false}, {true, false}, {false, true}, {true, true}};
    }

    @Test(dataProvider = "oneOfSiblingPropertiesOptions")
    public void testMixedAllOfOneOf(boolean separateModels, boolean stringEnums) throws Exception {
        Path output = Files.createTempDirectory("typescript_axios_mixed_");
        CodegenConfigurator config = new CodegenConfigurator()
                .setGeneratorName("typescript-axios")
                .setInputSpec("src/test/resources/3_0/mixed-allof-oneof.yaml")
                .setOutputDir(output.toString())
                .addAdditionalProperty("withSeparateModelsAndApi", separateModels)
                .addAdditionalProperty("apiPackage", "api")
                .addAdditionalProperty("modelPackage", "model")
                .addAdditionalProperty("stringEnums", stringEnums);
        new DefaultGenerator().opts(config.toClientOptInput()).generate().forEach(File::deleteOnExit);

        Path api = output.resolve("api.ts");
        TestUtils.assertFileContains(separateModels ? output.resolve("model/maybe-pet.ts") : api,
                "export type MaybePet = MaybeBase & (Dog | MaybeCat) & {", "} | null;");
        TestUtils.assertFileContains(separateModels ? output.resolve("api/default-api.ts") : api,
                "if (maybePet !== null)");
        TestUtils.assertFileContains(separateModels ? output.resolve("model/pet.ts") : api,
                "export type Pet = Base & (Cat | Dog);");
        TestUtils.assertFileContains(separateModels ? output.resolve("model/inline-base.ts") : api,
                "export type InlineBase = Base & (Cat | Dog) & {", "'label': string;");
        String named = Files.readString(separateModels ? output.resolve("model/named-pet.ts") : api);
        assertThat(named).contains("export type NamedPet = Base & (Cat | Dog) & {", "'name': string;",
                "'note'?: string | null;", "'state'?: NamedPetStateEnum;",
                stringEnums ? "export enum NamedPetStateEnum" : "export const NamedPetStateEnum");
        if (separateModels) {
            assertThat(named).contains("import type { Base }", "import type { Cat }", "import type { Dog }");
        }
    }

    @Test(dataProvider = "oneOfSiblingPropertiesOptions")
    public void testOneOfSiblingProperties(boolean separateModels, boolean stringEnums) throws Exception {
        final File output = Files.createTempDirectory("typescript_axios_oneof_properties_").toFile();
        output.deleteOnExit();
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-axios")
                .setInputSpec("src/test/resources/3_0/typescript-axios/oneof-sibling-properties.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty("withSeparateModelsAndApi", separateModels)
                .addAdditionalProperty("apiPackage", "api")
                .addAdditionalProperty("modelPackage", "model")
                .addAdditionalProperty("stringEnums", stringEnums);
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        Path receiptFile = output.toPath().resolve(separateModels ? "model/receipt.ts" : "api.ts");
        String receipt = Files.readString(receiptFile);
        assertThat(receipt).contains("export type Receipt = (LinkSubmission | TextSubmission) & {");
        String receiptProperties = receipt.substring(receipt.indexOf("export type Receipt ="));
        receiptProperties = receiptProperties.substring(0, receiptProperties.indexOf("\n};"));
        assertThat(receiptProperties)
                .contains("'id': string;", "'state': ReceiptStateEnum;", "'owner': Owner;",
                        "'note'?: string | null;", "@deprecated")
                .doesNotContain("'kind'", "'text'", "'url'");
        assertThat(receipt).contains(stringEnums ? "export enum ReceiptStateEnum" : "export const ReceiptStateEnum");
        if (separateModels) {
            assertThat(receipt).containsOnlyOnce("import type { Owner } from './owner';")
                    .containsOnlyOnce("import type { TextSubmission } from './text-submission';")
                    .containsOnlyOnce("import type { LinkSubmission } from './link-submission';");
        }

        Path submissionFile = output.toPath().resolve(separateModels ? "model/submission.ts" : "api.ts");
        TestUtils.assertFileContains(submissionFile, "export type Submission = LinkSubmission | TextSubmission;");
        Path identifiedFile = output.toPath().resolve(separateModels ? "model/identified-submission.ts" : "api.ts");
        TestUtils.assertFileContains(identifiedFile,
                "export type IdentifiedSubmission = (LinkSubmission | TextSubmission) & {\n    'id': unknown;\n};");
        Path taggedFile = output.toPath().resolve(separateModels ? "model/tagged-receipt.ts" : "api.ts");
        TestUtils.assertFileContains(taggedFile,
                "export type TaggedReceipt = ({ kind: 'link' } & LinkSubmission | { kind: 'text' } & TextSubmission) & {\n    'id': string;\n};");
    }

    @DataProvider
    public Object[][] stringEnumsOptions() {
        return new Object[][] {{false}, {true}};
    }

    @Test(dataProvider = "stringEnumsOptions")
    public void testAllOfOwnPropertiesInSeparateModels(boolean stringEnums) throws Exception {
        final File output = Files.createTempDirectory("typescript_axios_allof_properties_").toFile();
        output.deleteOnExit();
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-axios")
                .setInputSpec("src/test/resources/3_0/typescript-axios/allof-own-properties.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty("withSeparateModelsAndApi", true)
                .addAdditionalProperty("apiPackage", "api")
                .addAdditionalProperty("modelPackage", "model")
                .addAdditionalProperty("stringEnums", stringEnums);
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        Path models = output.toPath().resolve("model");
        assertThat(models.resolve("plain.ts")).content().contains("export type Plain = Base & Owner;");
        assertThat(models.resolve("item.ts")).content()
                .containsOnlyOnce("import type { Owner } from './owner';")
                .contains("export type Item = Base & {\n    'kind': ItemKindEnum;\n    'owner'?: Owner;\n"
                        + "    'extra'?: string | null;\n    'note': {} | null;\n};")
                .contains(stringEnums ? "export enum ItemKindEnum" : "export const ItemKindEnum");
        // Narrowing an inherited string enum would turn the whole type into never.
        assertThat(models.resolve("open-item.ts")).content().contains("export type OpenItem = Base & {\n    'state': "
                + (stringEnums ? "{} | null" : "OpenItemStateEnum") + ";\n};");
        assertThat(models.resolve("open-items.ts")).content().contains("export type OpenItems = Base"
                + (stringEnums ? ";" : " & {\n    'states'?: Array<OpenItemsStatesEnum>;\n};"));
        // Pet adds { petType: 'cat' }, which is not compatible with a string enum either.
        assertThat(models.resolve("cat.ts")).content().contains("export type Cat = Base & {\n    'petType': "
                + (stringEnums ? "string" : "CatPetTypeEnum") + ";\n};");
    }

    @Test
    public void testToEnumVarNameOriginalNamingType() {
        codegen.additionalProperties().put(CodegenConstants.ENUM_PROPERTY_NAMING, CodegenConstants.ENUM_PROPERTY_NAMING_TYPE.original.name());
        codegen.processOpts();
        assertEquals(codegen.toEnumVarName("SCIENCE", "string"), "SCIENCE");
        assertEquals(codegen.toEnumVarName("SCIENCE_FICTION", "string"), "SCIENCE_FICTION");
        assertEquals(codegen.toEnumVarName("science", "string"), "science");
        assertEquals(codegen.toEnumVarName("science_fiction", "string"), "science_fiction");
        assertEquals(codegen.toEnumVarName("scienceFiction", "string"), "scienceFiction");
        assertEquals(codegen.toEnumVarName("ScienceFiction", "string"), "ScienceFiction");
        assertEquals(codegen.toEnumVarName("A", "string"), "A");
        assertEquals(codegen.toEnumVarName("b", "string"), "b");
    }

    @Test
    public void testToEnumVarNameCamelCaseNamingType() {
        codegen.additionalProperties().put(CodegenConstants.ENUM_PROPERTY_NAMING, CodegenConstants.ENUM_PROPERTY_NAMING_TYPE.camelCase.name());
        codegen.processOpts();
        assertEquals(codegen.toEnumVarName("SCIENCE", "string"), "science");
        assertEquals(codegen.toEnumVarName("SCIENCE_FICTION", "string"), "scienceFiction");
        assertEquals(codegen.toEnumVarName("science", "string"), "science");
        assertEquals(codegen.toEnumVarName("science_fiction", "string"), "scienceFiction");
        assertEquals(codegen.toEnumVarName("scienceFiction", "string"), "scienceFiction");
        assertEquals(codegen.toEnumVarName("ScienceFiction", "string"), "scienceFiction");
    }

    @Test
    public void testToEnumVarNamePascalCaseNamingType() {
        codegen.additionalProperties().put(CodegenConstants.ENUM_PROPERTY_NAMING, CodegenConstants.ENUM_PROPERTY_NAMING_TYPE.PascalCase.name());
        codegen.processOpts();
        assertEquals(codegen.toEnumVarName("SCIENCE", "string"), "Science");
        assertEquals(codegen.toEnumVarName("SCIENCE_FICTION", "string"), "ScienceFiction");
        assertEquals(codegen.toEnumVarName("science", "string"), "Science");
        assertEquals(codegen.toEnumVarName("science_fiction", "string"), "ScienceFiction");
        assertEquals(codegen.toEnumVarName("scienceFiction", "string"), "ScienceFiction");
        assertEquals(codegen.toEnumVarName("ScienceFiction", "string"), "ScienceFiction");
        assertEquals(codegen.toEnumVarName("A", "string"), "A");
        assertEquals(codegen.toEnumVarName("b", "string"), "B");
    }

    @Test
    public void testToEnumVarNameSnakeCaseNamingType() {
        codegen.additionalProperties().put(CodegenConstants.ENUM_PROPERTY_NAMING, CodegenConstants.ENUM_PROPERTY_NAMING_TYPE.snake_case.name());
        codegen.processOpts();
        assertEquals(codegen.toEnumVarName("SCIENCE", "string"), "science");
        assertEquals(codegen.toEnumVarName("SCIENCE_FICTION", "string"), "science_fiction");
        assertEquals(codegen.toEnumVarName("science", "string"), "science");
        assertEquals(codegen.toEnumVarName("science_fiction", "string"), "science_fiction");
        assertEquals(codegen.toEnumVarName("scienceFiction", "string"), "science_fiction");
        assertEquals(codegen.toEnumVarName("ScienceFiction", "string"), "science_fiction");
        assertEquals(codegen.toEnumVarName("A", "string"), "a");
        assertEquals(codegen.toEnumVarName("b", "string"), "b");
    }

    @Test
    public void testToEnumVarNameUpperCaseNamingType() {
        codegen.additionalProperties().put(CodegenConstants.ENUM_PROPERTY_NAMING, CodegenConstants.ENUM_PROPERTY_NAMING_TYPE.UPPERCASE.name());
        codegen.processOpts();
        assertEquals(codegen.toEnumVarName("SCIENCE", "string"), "SCIENCE");
        assertEquals(codegen.toEnumVarName("SCIENCE_FICTION", "string"), "SCIENCE_FICTION");
        assertEquals(codegen.toEnumVarName("science", "string"), "SCIENCE");
        assertEquals(codegen.toEnumVarName("science_fiction", "string"), "SCIENCE_FICTION");
        assertEquals(codegen.toEnumVarName("scienceFiction", "string"), "SCIENCE_FICTION");
        assertEquals(codegen.toEnumVarName("ScienceFiction", "string"), "SCIENCE_FICTION");
        assertEquals(codegen.toEnumVarName("A", "string"), "A");
        assertEquals(codegen.toEnumVarName("b", "string"), "B");
    }

    @Test(description = "enum values made of symbols get a name, issues #15375 and #20561")
    public void testToEnumVarNameOfSymbols() {
        TypeScriptAxiosClientCodegen codegen = new TypeScriptAxiosClientCodegen();
        codegen.processOpts();
        assertEquals(codegen.toEnumVarName("*", "string"), "Star");
        assertEquals(codegen.toEnumVarName("*/*", "string"), "StarSlashStar");
        assertEquals(codegen.toEnumVarName("text/*", "string"), "Text");
        assertEquals(codegen.toEnumVarName(" ", "string"), "Space");
        assertEquals(codegen.toEnumVarName(", ", "string"), "CommaSpace");
        assertEquals(codegen.toEnumVarName("\uD83D\uDE00", "string"), "Symbol");

        codegen.additionalProperties().put(CodegenConstants.ENUM_PROPERTY_NAMING, CodegenConstants.ENUM_PROPERTY_NAMING_TYPE.UPPERCASE.name());
        codegen.processOpts();
        assertEquals(codegen.toEnumVarName("*/*", "string"), "STAR_SLASH_STAR");
    }

    @Test
    public void containsESMTSConfigFileInCaseOfES6AndNPM() {
        TypeScriptAxiosClientCodegen codegen = new TypeScriptAxiosClientCodegen();

        codegen.additionalProperties().put("npmName", "@openapi/typescript-axios-petstore");
        codegen.additionalProperties().put("snapshot", false);
        codegen.additionalProperties().put("npmVersion", "1.0.0-SNAPSHOT");
        codegen.additionalProperties().put("supportsES6", true);

        codegen.processOpts();

        assertThat(codegen.supportingFiles()).contains(new SupportingFile("tsconfig.mustache", "", "tsconfig.json"));
        assertThat(codegen.supportingFiles()).contains(new SupportingFile("tsconfig.esm.mustache", "", "tsconfig.esm.json"));
    }

    @Test
    public void doesNotContainESMTSConfigFileInCaseOfES5AndNPM() {
        TypeScriptAxiosClientCodegen codegen = new TypeScriptAxiosClientCodegen();

        codegen.additionalProperties().put("npmName", "@openapi/typescript-axios-petstore");
        codegen.additionalProperties().put("snapshot", false);
        codegen.additionalProperties().put("npmVersion", "1.0.0-SNAPSHOT");
        codegen.additionalProperties().put("supportsES6", false);

        codegen.processOpts();

        assertThat(codegen.supportingFiles()).contains(new SupportingFile("tsconfig.mustache", "", "tsconfig.json"));
        assertThat(codegen.supportingFiles()).doesNotContain(new SupportingFile("tsconfig.esm.mustache", "", "tsconfig.esm.json"));
    }

    @Test
    public void testAppliesDefaultAxiosVersion() {
        TypeScriptAxiosClientCodegen codegen = new TypeScriptAxiosClientCodegen();

        codegen.processOpts();

        assertEquals(codegen.additionalProperties().get("axiosVersion"), TypeScriptAxiosClientCodegen.DEFAULT_AXIOS_VERSION);
    }

    @Test
    public void testAppliesCustomAxiosVersion() {
        TypeScriptAxiosClientCodegen codegen = new TypeScriptAxiosClientCodegen();
        codegen.additionalProperties().put("axiosVersion", "^1.2.3");

        codegen.processOpts();

        assertEquals(codegen.additionalProperties().get("axiosVersion"), "^1.2.3");
    }

    @Test(description = "Verify @deprecated annotation is generated for array-type properties")
    public void testDeprecatedArrayAttribute() throws Exception {
        final File output = Files.createTempDirectory("typescript_axios_deprecated_array_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-axios")
                .setInputSpec("src/test/resources/3_1/typescript-axios/deprecated-array-attribute.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        final DefaultGenerator generator = new DefaultGenerator();
        final List<File> files = generator.opts(clientOptInput).generate();
        files.forEach(File::deleteOnExit);

        Path file = Paths.get(output + "/api.ts");
        String content = Files.readString(file);

        // The model has three deprecated properties:
        //   'age' (integer), 'tags' (array of strings), 'oldTags' (array of $ref Tag objects)
        // and one non-deprecated array property: 'nicknames'
        // There should be exactly 3 occurrences of @deprecated in the model file
        assertEquals(TestUtils.countOccurrences(content, "@deprecated"), 3,
                "Expected @deprecated on 'age' (scalar), 'tags' (array of strings), and 'oldTags' (array of $ref objects)");

        // Verify the @deprecated annotation appears in the generated output
        TestUtils.assertFileContains(file, "* @deprecated");

        // Verify the deprecated array property 'tags' (array of primitives) is present with correct type
        TestUtils.assertFileContains(file, "'tags'?: Array<string>");

        // Verify the deprecated array property 'oldTags' (array of $ref objects) is present with correct type
        TestUtils.assertFileContains(file, "'oldTags'?: Array<Tag>");

        // Verify the non-deprecated array property 'nicknames' is also present
        TestUtils.assertFileContains(file, "'nicknames'?: Array<string>");
    }

    @Test(description = "Nullable oneOf references do not make other uses of the referenced schema nullable")
    public void testNullableReferenceDoesNotLeakIntoModelProperty() throws Exception {
        final File output = Files.createTempDirectory("typescript_axios_nullable_reference_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-axios")
                .setInputSpec("src/test/resources/3_1/issue_23340.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path api = Paths.get(output + "/api.ts");
        TestUtils.assertFileContains(api,
                "export interface TitleGroupHierarchyLite {",
                "'content_type': ContentType;");
        TestUtils.assertFileNotContains(api, "'content_type': ContentType | null;");
        TestUtils.assertFileContains(api, "search: async (contentType?: ContentType | null");
    }

    @Test(description = "Explode query params that are not objects at runtime are sent as a single value")
    public void testExplodeQueryParamWithOneOfPrimitives() throws Exception {
        final File output = Files.createTempDirectory("typescript_axios_explode_oneof_primitives_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-axios")
                .setInputSpec("src/test/resources/3_0/typescript-axios/explode-query-param-oneof-primitives.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path api = Paths.get(output + "/api.ts");
        TestUtils.assertFileContains(api,
                "if (typeof cursor === 'object' && cursor !== null && !Array.isArray(cursor)) {",
                "localVarQueryParameter['cursor'] = cursor;");
        TestUtils.assertFileContains(api,
                "if (typeof filter === 'object' && filter !== null && !Array.isArray(filter)) {",
                "for (const [localVarKey, localVarValue] of Object.entries(filter)) {");
    }

    @Test(description = "Params named configuration, basePath, key etc. don't clash with the generated code")
    public void testParamNamesDoNotClashWithGeneratedCode() throws Exception {
        final File output = Files.createTempDirectory("typescript_axios_param_name_clash_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-axios")
                .setInputSpec("src/test/resources/3_0/typescript-axios/param-name-clash.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path api = Paths.get(output + "/api.ts");
        TestUtils.assertFileContains(api,
                // the params keep their names
                "updateConfig: async (configuration: string, baseOptions?: string, basePath?: string, axios?: string, globalAxios?: string, headersFromBaseOptions?: string, operationServerMap?: string, key?: Filter, value?: Filter, mapped?: Array<string>, options: RawAxiosRequestConfig = {})",
                "const localVarConfiguration = configuration;",
                "const localVarGetGlobalAxios = () => globalAxios;",
                "const localVarGetOperationServerMap = () => operationServerMap;",
                "const localVarBasePath = basePath;",
                "const localVarAxios = axios;",
                "localVarBaseOptions = localVarConfiguration.baseOptions;",
                "for (const [localVarKey, localVarValue] of Object.entries(key)) {",
                "for (const [localVarKey, localVarValue] of Object.entries(value)) {",
                "let localVarMapped = mapped.map(",
                "{...localVarHeaderParameter, ...localVarHeadersFromBaseOptions, ...options.headers}",
                "createRequestFunction(localVarAxiosArgs, localVarGetGlobalAxios(), BASE_PATH, localVarConfiguration)",
                "localVarGetOperationServerMap()['DefaultApi.updateConfig']",
                "=> request(localVarAxios, localVarBasePath))");
    }

    @Test(description = "Verify multipart file arrays use repeated form fields")
    public void testMultipartFileArrayUsesRepeatedFormFields() throws Exception {
        final File output = Files.createTempDirectory("typescript_axios_multipart_file_array_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-axios")
                .setInputSpec("src/test/resources/3_0/form-multipart-binary-array.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        final DefaultGenerator generator = new DefaultGenerator();
        final List<File> files = generator.opts(clientOptInput).generate();
        files.forEach(File::deleteOnExit);

        Path api = Paths.get(output + "/api.ts");
        TestUtils.assertFileExists(api);
        TestUtils.assertFileContains(api, "files?: Array<File>");
        TestUtils.assertFileContains(api, "files.forEach((element) => {");
        TestUtils.assertFileContains(api, "localVarFormParams.append('files', element as any);");
        TestUtils.assertFileNotContains(api, "files.join(COLLECTION_FORMATS.csv)");
    }

    @Test
    public void generatesNullUnionsForOpenApi31NullableContainers() throws Exception {
        final File output = Files.createTempDirectory("typescript_axios_nullable_container_types_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-axios")
                .setInputSpec("src/test/resources/3_1/typescript-axios/nullable-container-types.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        final DefaultGenerator generator = new DefaultGenerator();
        final List<File> files = generator.opts(clientOptInput).generate();
        files.forEach(File::deleteOnExit);

        Path file = Paths.get(output + "/api.ts");

        TestUtils.assertFileContains(file, "'validation'?: { [key: string]: string; } | null;");
        TestUtils.assertFileContains(file, "'requirements'?: Array<string> | null;");
        TestUtils.assertFileContains(file, "'settings': MappingItemResourceSettings | null;");
    }

    @Test
    public void generatesTrailingCommasInAsConstEnumObjects() throws Exception {
        final File output = Files.createTempDirectory("typescript_axios_trailing_commas_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-axios")
                .setInputSpec("src/test/resources/3_0/java/petstore-with-fake-endpoints-models-for-testing-with-http-signature.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        final DefaultGenerator generator = new DefaultGenerator();
        final List<File> files = generator.opts(clientOptInput).generate();
        files.forEach(File::deleteOnExit);

        Path file = Paths.get(output + "/api.ts");
        String content = Files.readString(file);

        assertThat(content).contains(
                "export const ChildCatPetTypeEnum = {\n" +
                        "    ChildCat: 'ChildCat',\n" +
                        "} as const;");
        assertThat(content).contains(
                "export const OuterEnum = {\n" +
                        "    Placed: 'placed',\n" +
                        "    Approved: 'approved',\n" +
                        "    Delivered: 'delivered',\n" +
                        "} as const;");
        assertThat(content).contains(
                "export const TestEnumParametersEnumHeaderStringEnum = {\n" +
                        "    Abc: '_abc',\n" +
                        "    Efg: '-efg',\n" +
                        "    Xyz: '(xyz)',\n" +
                        "} as const;");
    }


    @Test(description = "Generated package.json supports TypeScript 6")
    public void testGeneratedPackageJsonSupportsTypeScript6() throws Exception {
        final File output = Files.createTempDirectory("typescript_axios_typescript_6_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-axios")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .addAdditionalProperty("npmName", "@openapi/typescript-axios-petstore")
                .addAdditionalProperty("snapshot", false)
                .addAdditionalProperty("npmVersion", "1.0.0-SNAPSHOT")
                .addAdditionalProperty("supportsES6", true)
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileContains(Paths.get(output + "/package.json"),
                "\"typescript\": \"^4.9 || ^5.0 || ^6.0\"",
                "\"@types/node\": \"^20.0.0\"");
        final String tsconfig = Files.readString(Paths.get(output + "/tsconfig.json"));
        assertThat(tsconfig).doesNotContain("\"moduleResolution\": \"node\"");
        // TypeScript 6 no longer loads every package under node_modules/@types by default,
        // so @types/node must be listed explicitly for Object.entries and the "url" import,
        // without pinning typeRoots to a local node_modules/@types directory (which breaks hoisted monorepos).
        assertThat(tsconfig).contains("\"types\": [\n      \"node\"\n    ]");
        assertThat(tsconfig).doesNotContain("\"typeRoots\"");
    }

    @Test(description = "Generated package.json keeps TypeScript 5 for the ES5 target")
    public void testGeneratedPackageJsonKeepsTypeScript5ForEs5Target() throws Exception {
        final File output = Files.createTempDirectory("typescript_axios_es5_typescript_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-axios")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .addAdditionalProperty("npmName", "@openapi/typescript-axios-petstore")
                .addAdditionalProperty("snapshot", false)
                .addAdditionalProperty("npmVersion", "1.0.0-SNAPSHOT")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        // TypeScript 6 rejects target ES5 unless ignoreDeprecations is "6.0", a value TypeScript 5 rejects.
        TestUtils.assertFileContains(Paths.get(output + "/package.json"),
                "\"typescript\": \"^4.9 || ^5.0\"",
                "\"@types/node\": \"^20.0.0\"");
        TestUtils.assertFileNotContains(Paths.get(output + "/package.json"), "^6.0");
    }

    @Test(description = "generateAnyOfAsUnion is an opt-in option that is off by default")
    public void testGenerateAnyOfAsUnionOption() {
        final CliOption option = codegen.cliOptions().stream()
                .filter(o -> TypeScriptAxiosClientCodegen.GENERATE_ANY_OF_AS_UNION.equals(o.getOpt()))
                .findFirst()
                .orElseThrow(() -> new AssertionError("generateAnyOfAsUnion option is not registered"));
        assertEquals(option.getDefault(), "false");

        codegen.processOpts();
        assertThat(codegen.isGenerateAnyOfAsUnion()).isFalse();

        final TypeScriptAxiosClientCodegen enabled = new TypeScriptAxiosClientCodegen();
        enabled.additionalProperties().put(TypeScriptAxiosClientCodegen.GENERATE_ANY_OF_AS_UNION, "true");
        enabled.processOpts();
        assertThat(enabled.isGenerateAnyOfAsUnion()).isTrue();
    }

    @Test(description = "Without generateAnyOfAsUnion an anyOf keeps being rendered as one merged interface")
    public void testAnyOfIsAMergedInterfaceByDefault() throws Exception {
        final Path output = generateAnyOfUnionSample(null, false);

        final Path api = output.resolve("api.ts");
        TestUtils.assertFileContains(api,
                "export interface ListItems200ResponseItemsInner {",
                "export interface GetSettings200ResponseListUnion {",
                "export interface ListItems422Response {");
        TestUtils.assertFileNotContains(api,
                "export type ListItems200ResponseItemsInner",
                "export type ListItems422Response");
    }

    @Test(description = "generateAnyOfAsUnion renders anyOf as a union type with separate models and api")
    public void testAnyOfAsUnionWithSeparateModelsAndApi() throws Exception {
        final Path output = generateAnyOfUnionSample(true, true);
        final Path models = output.resolve("models");

        // anyOf of objects: before, one interface requiring the fields of every member
        TestUtils.assertFileContains(models.resolve("list-items200-response-items-inner.ts"),
                "import type { Detailed } from './detailed';",
                "import type { Summary } from './summary';",
                "export type ListItems200ResponseItemsInner = Detailed | Summary;");
        TestUtils.assertFileNotContains(models.resolve("list-items200-response-items-inner.ts"), "'size': number;");
        // anyOf of an object and a dictionary: before, the dictionary was lost
        TestUtils.assertFileContains(models.resolve("get-settings200-response-meta.ts"),
                "export type GetSettings200ResponseMeta = Known | { [key: string]: string; };");
        // anyOf of a value or a list of values: before, an empty interface
        TestUtils.assertFileContains(models.resolve("get-settings200-response-overrides-value.ts"),
                "export type GetSettings200ResponseOverridesValue = Array<string> | string;");
        // anyOf of two lists: before, an empty interface
        TestUtils.assertFileContains(models.resolve("get-settings200-response-list-union.ts"),
                "export type GetSettings200ResponseListUnion = Array<Detailed> | Array<Summary>;");
        // anyOf of two error bodies: before, one interface requiring the fields of both
        TestUtils.assertFileContains(models.resolve("list-items422-response.ts"),
                "export type ListItems422Response = ActionError | Message;");
        // anyOf of primitives and a dictionary; nullability is kept where the schema is referenced
        TestUtils.assertFileContains(models.resolve("mixed-value.ts"),
                "export type MixedValue = boolean | number | string | { [key: string]: object; };");
        TestUtils.assertFileContains(models.resolve("holder.ts"), "'value': MixedValue | null;");
        // an anyOf that declares its own properties stays an interface
        TestUtils.assertFileContains(models.resolve("labelled.ts"),
                "export interface Labelled {",
                "'label'?: string;");
    }

    @Test(description = "generateAnyOfAsUnion renders anyOf as a union type when models are generated in api.ts")
    public void testAnyOfAsUnionInSingleApiFile() throws Exception {
        final Path output = generateAnyOfUnionSample(true, false);

        TestUtils.assertFileContains(output.resolve("api.ts"),
                "export type ListItems200ResponseItemsInner = Detailed | Summary;",
                "export type GetSettings200ResponseMeta = Known | { [key: string]: string; };",
                "export type GetSettings200ResponseOverridesValue = Array<string> | string;",
                "export type GetSettings200ResponseListUnion = Array<Detailed> | Array<Summary>;",
                "export type ListItems422Response = ActionError | Message;",
                "export type MixedValue = boolean | number | string | { [key: string]: object; };",
                "export interface Labelled {");
        TestUtils.assertFileNotContains(output.resolve("api.ts"),
                "export interface ListItems200ResponseItemsInner",
                "export interface ListItems422Response");
    }

    @Test(description = "generateAnyOfAsUnion renders an anyOf with a discriminator as a discriminated union")
    public void testAnyOfWithDiscriminatorAsUnion() throws Exception {
        final String discriminatedUnion = "export type Pet = { petType: 'cat' } & Cat | { petType: 'dog' } & Dog;";

        // separate models
        TestUtils.assertFileContains(generateAnyOfUnionSample(true, true).resolve("models/pet.ts"),
                "import type { Cat } from './cat';",
                "import type { Dog } from './dog';",
                discriminatedUnion);
        // models in api.ts
        final Path api = generateAnyOfUnionSample(true, false).resolve("api.ts");
        TestUtils.assertFileContains(api, discriminatedUnion);
        TestUtils.assertFileNotContains(api, "export interface Pet {");
        // without the option the anyOf is still one interface merging the members
        TestUtils.assertFileContains(generateAnyOfUnionSample(null, false).resolve("api.ts"), "export interface Pet {");
    }

    @Test(description = "generateAnyOfAsUnion keeps an anyOf combined with other keywords as an interface")
    public void testAnyOfCombinedWithOtherKeywordsStaysAnInterface() throws Exception {
        for (boolean separateModelsAndApi : new boolean[]{true, false}) {
            final Path output = generateAnyOfUnionSample(true, separateModelsAndApi);
            final Path[] files = separateModelsAndApi
                    ? new Path[]{output.resolve("models/all-of-with-any-of.ts"), output.resolve("models/one-of-with-any-of.ts"),
                    output.resolve("models/dictionary-with-any-of.ts"), output.resolve("models/required-with-any-of.ts")}
                    : new Path[]{output.resolve("api.ts")};
            for (Path file : files) {
                // allOf or oneOf members would be dropped, and so would additionalProperties and required
                TestUtils.assertFileNotContains(file,
                        "export type AllOfWithAnyOf",
                        "export type OneOfWithAnyOf",
                        "export type DictionaryWithAnyOf",
                        "export type RequiredWithAnyOf");
            }
        }
        final Path models = generateAnyOfUnionSample(true, true).resolve("models");
        TestUtils.assertFileContains(models.resolve("all-of-with-any-of.ts"), "export interface AllOfWithAnyOf {");
        TestUtils.assertFileContains(models.resolve("dictionary-with-any-of.ts"),
                "export interface DictionaryWithAnyOf {",
                "[key: string]: string | any;");
        TestUtils.assertFileContains(models.resolve("required-with-any-of.ts"),
                "export interface RequiredWithAnyOf {",
                "'message': string;");
        TestUtils.assertFileContains(models.resolve("one-of-with-any-of.ts"), "export interface OneOfWithAnyOf {");
        // models in api.ts: the schemas must be present as interfaces, not only absent as types
        TestUtils.assertFileContains(generateAnyOfUnionSample(true, false).resolve("api.ts"),
                "export interface AllOfWithAnyOf {",
                "export interface OneOfWithAnyOf {",
                "export interface DictionaryWithAnyOf {",
                "export interface RequiredWithAnyOf {");
    }

    @Test(description = "generateAnyOfAsUnion skips enum schemas to avoid duplicate declarations and allows additionalProperties: false")
    public void testAnyOfWithEnumAndAdditionalPropertiesFalse() throws Exception {
        final Path spec = Files.createTempFile("typescript_axios_anyof_edge_", ".yaml");
        spec.toFile().deleteOnExit();
        Files.writeString(spec, String.join("\n",
                "openapi: 3.0.3",
                "info: { title: anyOf edge cases, version: 1.0.0 }",
                "paths: {}",
                "components:",
                "  schemas:",
                "    EnumWithAnyOf:",
                "      type: string",
                "      enum: [a, b]",
                "      anyOf:",
                "        - type: string",
                "        - type: number",
                "    StrictAnyOf:",
                "      additionalProperties: false",
                "      anyOf:",
                "        - type: string",
                "        - type: number",
                ""));

        final File output = Files.createTempDirectory("typescript_axios_anyof_edge_out_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-axios")
                .setInputSpec(spec.toAbsolutePath().toString().replace("\\", "/"))
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(TypeScriptAxiosClientCodegen.GENERATE_ANY_OF_AS_UNION, true)
                .addAdditionalProperty(TypeScriptAxiosClientCodegen.SEPARATE_MODELS_AND_API, true)
                .addAdditionalProperty(CodegenConstants.MODEL_PACKAGE, "models")
                .addAdditionalProperty(CodegenConstants.API_PACKAGE, "api");

        final List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        final String enumModel = Files.readString(output.toPath().resolve("models/enum-with-any-of.ts"));
        assertThat(enumModel).contains("export const EnumWithAnyOf =");
        assertThat(enumModel).doesNotContain("export type EnumWithAnyOf = number | string;");

        TestUtils.assertFileContains(output.toPath().resolve("models/strict-any-of.ts"),
                "export type StrictAnyOf = number | string;");
    }

    @Test(description = "every item of an exploded array is sent in url-encoded forms")
    public void testExplodedArrayInUrlEncodedForm() throws Exception {
        final File output = Files.createTempDirectory("typescript_axios_form_array_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-axios")
                .setInputSpec("src/test/resources/3_0/typescript-axios/form-urlencoded-array.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        final Path api = output.toPath().resolve("api.ts");
        TestUtils.assertFileContains(api, "new URLSearchParams()", "localVarFormParams.append('tags', element as any);");
        TestUtils.assertFileNotContains(api, "localVarFormParams.set('tags'");
    }

    @Test(description = "enum values made of symbols do not generate an empty key, issues #15375 and #20561")
    public void testEnumWithSymbolValues() throws Exception {
        final File output = Files.createTempDirectory("typescript_axios_enum_symbols_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-axios")
                .setInputSpec("src/test/resources/3_0/typescript-axios/enum-symbol-values.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        final Path api = output.toPath().resolve("api.ts");
        TestUtils.assertFileContains(api,
                "StarSlashStar: '*/*',", "Text: 'text/*',", "Star: '*',",
                "Space: ' ',", "CommaSpace: ', ',", "Comma: ',',");
        assertThat(Files.readString(api)).doesNotContainPattern("(?m)^\\s+: '");
    }

    private Path generateAnyOfUnionSample(Boolean generateAnyOfAsUnion, boolean separateModelsAndApi) throws Exception {
        final File output = Files.createTempDirectory("typescript_axios_any_of_union_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-axios")
                .setInputSpec("src/test/resources/3_0/typescript-axios/any-of-union.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));
        if (generateAnyOfAsUnion != null) {
            configurator.addAdditionalProperty(TypeScriptAxiosClientCodegen.GENERATE_ANY_OF_AS_UNION, generateAnyOfAsUnion);
        }
        if (separateModelsAndApi) {
            configurator.addAdditionalProperty(TypeScriptAxiosClientCodegen.SEPARATE_MODELS_AND_API, true)
                    .addAdditionalProperty(CodegenConstants.MODEL_PACKAGE, "models")
                    .addAdditionalProperty(CodegenConstants.API_PACKAGE, "api");
        }

        final List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);
        return output.toPath();
    }
}
