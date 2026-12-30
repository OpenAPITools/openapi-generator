package org.openapitools.codegen.typescript.rxjs;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.typescript.TypeScriptGroups;
import org.testng.annotations.Test;

import java.io.File;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.List;

@Test(groups = {TypeScriptGroups.TYPESCRIPT})
public class TypeScriptRxjsClientCodegenTest {

    @Test(description = "Issue #18506 - multipart file arrays must use repeated form fields")
    public void testMultipartFileArrayUsesRepeatedFormFields() throws Exception {
        final File output = Files.createTempDirectory("typescript_rxjs_file_array_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-rxjs")
                .setInputSpec("src/test/resources/3_0/form-multipart-binary-array.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        final Path api = Paths.get(output + "/apis/MultipartApi.ts");
        TestUtils.assertFileContains(api, "files.forEach((element) => formData.append('files', element as any))");
        TestUtils.assertFileNotContains(api, "files.join(");
    }

    @Test(description = "Issue #22113 - an npm package must not fall back to .gitignore, which excludes dist")
    public void testNpmPackageHasNpmignore() throws Exception {
        final File output = Files.createTempDirectory("typescript_rxjs_npmignore_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-rxjs")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .addAdditionalProperty("npmName", "@openapitools/typescript-rxjs-petstore")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileExists(Paths.get(output + "/package.json"));
        TestUtils.assertFileExists(Paths.get(output + "/.npmignore"));
    }

    @Test(description = "Date query params are typed as string, so a string must not reach toISOString")
    public void testDateQueryParamsAcceptStrings() throws Exception {
        final File output = Files.createTempDirectory("typescript_rxjs_date_query_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-rxjs")
                .setInputSpec("src/test/resources/3_0/typescript-rxjs/date-query-params.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        final Path api = Paths.get(output + "/apis/DefaultApi.ts");
        TestUtils.assertFileContains(api,
                "'since': (since as any) instanceof Date ? (since as any).toISOString() : since,",
                "'day': (day as any) instanceof Date ? (day as any).toISOString().split('T')[0] : day,",
                "query['until'] = (until as any) instanceof Date ? (until as any).toISOString() : until;",
                "query['lastDay'] = (lastDay as any) instanceof Date ? (lastDay as any).toISOString().split('T')[0] : lastDay;");
    }

    @Test
    public void testAllOfOwnProperties() throws Exception {
        final File output = Files.createTempDirectory("typescript_rxjs_allof_properties_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-rxjs")
                .setInputSpec("src/test/resources/3_0/typescript-axios/allof-own-properties.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileContains(Paths.get(output + "/models/Plain.ts"), "export type Plain = Base & Owner;");
        final Path item = Paths.get(output + "/models/Item.ts");
        TestUtils.assertFileContains(item,
                "export type Item = Base & {",
                "    kind: ItemKindEnum;",
                "    owner?: Owner;",
                "    extra?: string | null;",
                "    note: {} | null;",
                "export enum ItemKindEnum {");
        TestUtils.assertFileNotContains(item, "    id: number;");
        // Narrowing an inherited enum would turn the property into never, so only required is applied.
        final Path openItem = Paths.get(output + "/models/OpenItem.ts");
        TestUtils.assertFileContains(openItem, "export type OpenItem = Base & {", "    state: {} | null;");
        TestUtils.assertFileNotContains(openItem, "OpenItemStateEnum");
        TestUtils.assertFileContains(Paths.get(output + "/models/OpenItems.ts"), "export type OpenItems = Base;");
        TestUtils.assertFileContains(Paths.get(output + "/models/Car.ts"),
                "export type Car = Vehicle & {\n    [key: string]: string | any;\n", "    wheels: {} | null;");
    }
}
