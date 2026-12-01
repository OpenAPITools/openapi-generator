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
        Path fixedSpec = Files.createTempFile("ValidateTestFixed", ".yaml");
        try {
            Files.writeString(spec, specWithHeaderOn("query"));
            Files.writeString(fixedSpec, specWithHeaderOn("get"));

            Validate.ValidationOutcome outcome =
                    Validate.validate(spec.toString(), null, true);
            Validate.ValidationOutcome fixedOutcome =
                    Validate.validate(fixedSpec.toString(), null, true);

            assertEquals(outcome.exitCode(), 0,
                    "validate on an OpenAPI 3.2 document must report no errors: "
                            + outcome.errors());
            // the run really evaluated the document, including the
            // restored query operation. A warning's message is the rule's
            // failure text — it never names the parameter — so the
            // underscore-header recommendation is matched by its text
            assertTrue(outcome.warnings().stream()
                            .anyMatch(m -> m.contains("Apache and Nginx webservers may fail")),
                    "the underscore-header recommendation must fire: "
                            + outcome.warnings());
            // a fixed operation carrying the same header produces the same
            // warning set, proving the restored operation was validated
            assertEquals(outcome.warnings(), fixedOutcome.warnings(),
                    "restored query operation must yield the same warnings as "
                            + "the same header on a fixed get operation");
        } finally {
            Files.deleteIfExists(spec);
            Files.deleteIfExists(fixedSpec);
        }
    }

    private static String specWithHeaderOn(String method) {
        return "openapi: 3.2.0\n"
                + "info:\n  title: t\n  version: '1'\n"
                + "paths:\n"
                + "  /t:\n"
                + "    " + method + ":\n"
                + "      operationId: " + method + "1\n"
                + "      parameters:\n"
                + "        - name: X_Test\n"
                + "          in: header\n"
                + "          schema:\n"
                + "            type: string\n"
                + "      responses:\n"
                + "        '200':\n"
                + "          description: ok\n";
    }
}
