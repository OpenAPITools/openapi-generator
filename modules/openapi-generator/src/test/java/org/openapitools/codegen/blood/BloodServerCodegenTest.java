package org.openapitools.codegen.blood;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.BeforeClass;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;

import static org.openapitools.codegen.TestUtils.assertFileContains;

public class BloodServerCodegenTest {
    private Path output;

    @BeforeClass
    public void generate() throws IOException {
        File folder = Files.createTempDirectory("blood-server").toFile();
        folder.deleteOnExit();
        output = folder.toPath();

        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("blood-server")
                .setInputSpec("src/test/resources/3_0/blood-server/features.yaml")
                .setOutputDir(folder.getAbsolutePath().replace("\\", "/"));
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
    }

    @Test
    public void namesThePackage() {
        assertFileContains(output.resolve("package.blood"),
                "name: \"openapi_server\"",
                "entry: \"openapi_server.main\"");
    }

    @Test
    public void declaresRoutes() {
        assertFileContains(output.resolve("service.blood"),
                "/// Find a widget.",
                "@http.get(path: \"/widgets/{widget_id}\")",
                "fn get_widget(widget_id: i64) -> Widget fails { NotImplemented, NotFoundError }",
                "@http.delete(path: \"/widgets/{widget_id}\", status: 200)",
                "@http.query_params(color: \"color\")",
                "fn list_widgets(color: Option<ListWidgetsColor>) -> Vec<Widget> fails { NotImplemented }",
                "@http.form(body)",
                "fn login(body: LoginForm) -> str fails { NotImplemented }",
                "@http.raw_body(body)",
                "@http.post(path: \"/upload\", status: 204)");
    }

    @Test
    public void declaresModelsAndEnums() {
        assertFileContains(output.resolve("Models/Widget.blood"),
                "name: str,",
                "@std.Json(rename: \"type\", omit_empty: true) type_: Option<str> = .None,",
                "kind: Option<Kind> = .None,",
                "labels: Option<std.Map<str, str>> = .None,",
                "state: Option<WidgetState> = .None,",
                "enum WidgetState {");
        assertFileContains(output.resolve("Models/Kind.blood"),
                "enum Kind {",
                "@std.Json(rename: \"small\") @http.ParamValue(name: \"small\") Small,");
    }

    @Test
    public void declaresParameterTypesAndErrors() {
        assertFileContains(output.resolve("params.blood"),
                "enum ListWidgetsColor {",
                "@http.ParamValue(name: \"dark-green\") DarkGreen,",
                "struct LoginForm {",
                "user: str,",
                "@http.Query(name: \"remember-me\") remember_me: Option<bool>,");
        assertFileContains(output.resolve("errors.blood"),
                "struct NotFoundError {}",
                "fn status(_e: Self) -> u16 { 404 }");
    }
}
