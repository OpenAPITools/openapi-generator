package org.openapitools.codegen.cmd;

import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;

import static org.testng.Assert.assertEquals;
import static org.testng.Assert.assertTrue;

public class ValidateTest {

    @Test
    public void validateReadsOas32DocumentsThroughTheCompatLoader() throws IOException {
        // generate reads the input spec through SpecLoader; validate used to
        // call OpenAPIParser.readLocation directly, so a 3.2 document
        // generated fine but failed validation on the released parser's
        // version check, exiting with status 1. The validation itself is
        // exercised through Validate.validate(), which returns the outcome
        // instead of exiting the JVM (SecurityManager-based exit trapping
        // is disallowed on modern JDKs).
        Path spec = Files.createTempFile("ValidateTest", ".yaml");
        try {
            Files.writeString(spec, "openapi: 3.2.0\n"
                    + "info:\n  title: t\n  version: '1'\n"
                    + "paths:\n"
                    + "  /t:\n"
                    + "    get:\n"
                    + "      operationId: g\n"
                    + "      responses:\n"
                    + "        '200':\n"
                    + "          description: ok\n"
                    + "    query:\n"
                    + "      operationId: q\n"
                    + "      parameters:\n"
                    + "        - name: X_Test\n"
                    + "          in: header\n"
                    + "          schema:\n"
                    + "            type: string\n"
                    + "      responses:\n"
                    + "        '200':\n"
                    + "          description: ok\n");

            Validate.ValidationOutcome outcome =
                    Validate.validate(spec.toString(), null, true);

            assertEquals(outcome.exitCode(), 0,
                    "validate on an OpenAPI 3.2 document must report no errors: "
                            + outcome.errors());
            // the run really evaluated the document, including the
            // restored query operation: its underscore header parameter
            // produces the same recommendation a fixed operation would
            assertTrue(outcome.warnings().stream()
                            .anyMatch(m -> m.contains("X_Test")),
                    "the X_Test header recommendation must fire: "
                            + outcome.warnings());
        } finally {
            Files.deleteIfExists(spec);
        }
    }
}
