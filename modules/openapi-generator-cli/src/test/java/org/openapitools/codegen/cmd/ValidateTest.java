/*
 * Copyright 2026 OpenAPI-Generator Contributors (https://openapi-generator.tech)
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

package org.openapitools.codegen.cmd;

import io.airlift.airline.Cli;
import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.Permission;
import java.util.concurrent.atomic.AtomicInteger;

import static org.testng.Assert.assertEquals;
import static org.testng.Assert.fail;

public class ValidateTest {

    @Test
    public void validateReadsOas32DocumentsThroughTheCompatLoader() throws IOException {
        // generate reads the input spec through SpecLoader; validate used to
        // call OpenAPIParser.readLocation directly, so a 3.2 document
        // generated fine but failed validation on the released parser's
        // version check, exiting with status 1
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
                    + "      responses:\n"
                    + "        '200':\n"
                    + "          description: ok\n");

            AtomicInteger exitStatus = new AtomicInteger(-1);
            SecurityManager previous = System.getSecurityManager();
            System.setSecurityManager(new SecurityManager() {
                @Override
                public void checkPermission(Permission permission) {
                }

                @Override
                public void checkExit(int status) {
                    exitStatus.set(status);
                    throw new SecurityException("System.exit(" + status + ")");
                }
            });
            try {
                Cli.<Runnable>builder("openapi-generator-cli")
                        .withCommands(Validate.class)
                        .build()
                        .parse("validate", "-i", spec.toString())
                        .run();
            } catch (SecurityException e) {
                fail("validate must not exit on an OpenAPI 3.2 document: " + e.getMessage());
            } finally {
                System.setSecurityManager(previous);
            }
            assertEquals(exitStatus.get(), -1,
                    "validate on an OpenAPI 3.2 document must not call System.exit");
        } finally {
            Files.deleteIfExists(spec);
        }
    }
}
