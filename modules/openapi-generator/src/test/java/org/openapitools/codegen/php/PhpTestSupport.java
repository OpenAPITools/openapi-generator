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

package org.openapitools.codegen.php;

import org.testng.Assert;

import java.util.List;
import java.util.Locale;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;

/**
 * Shared helpers for the PHP client generator test classes.
 */
public final class PhpTestSupport {

    private PhpTestSupport() {
    }

    /**
     * Extracts the source of a single PHP method (from its declaration up to, but not
     * including, the next method declaration) so per-operation assertions don't leak
     * across operations sharing the same generated file.
     */
    static String extractMethod(String content, String methodName) {
        int start = content.indexOf("function " + methodName + "(");
        Assert.assertTrue(start >= 0, "Expected to find method " + methodName + " in generated API");
        int end = Stream.of("\n    public function ", "\n    protected function ", "\n    private function ")
                .mapToInt(nextDeclaration -> content.indexOf(nextDeclaration, start + 1))
                .filter(index -> index >= 0)
                .min()
                .orElse(content.length());
        return content.substring(start, end);
    }

    /**
     * Returns the names of all methods declared in the given PHP source, in lowercase because PHP method names
     * are case-insensitive.
     */
    static List<String> extractMethodNames(String content) {
        return Pattern.compile("(?m)^    (?:public|protected|private) (?:static )?function (\\w+)\\(").matcher(content).results()
                .map(match -> match.group(1).toLowerCase(Locale.ROOT))
                .collect(Collectors.toList());
    }

    /**
     * Extracts a single PHP method like {@link #extractMethod(String, String)} and returns its trimmed lines.
     */
    static List<String> extractMethodLines(String content, String methodName) {
        return extractMethod(content, methodName).lines()
                .map(String::trim)
                .collect(Collectors.toList());
    }
}
