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

package org.openapitools.codegen.templating.mustache;

import com.samskivert.mustache.Mustache;
import com.samskivert.mustache.Template;

import java.io.IOException;
import java.io.Writer;
import java.nio.charset.StandardCharsets;
import java.util.Locale;

/**
 * Escapes text that is interpolated into a C++ string literal.
 */
public class EscapeCppStringLambda implements Mustache.Lambda {
    @Override
    public void execute(Template.Fragment fragment, Writer writer) throws IOException {
        // convert first: a lone surrogate has no UTF-8 form and becomes "?", which has to be escaped too
        String text = new String(fragment.execute().getBytes(StandardCharsets.UTF_8), StandardCharsets.UTF_8)
                // no "??" may remain: before C++17, "??/" is a trigraph for a backslash
                .replace("\\", "\\\\")
                .replace("\"", "\\\"")
                .replaceAll("(?<=\\?)\\?", "\\\\?");
        for (byte b : text.getBytes(StandardCharsets.UTF_8)) {
            int c = b & 0xff;
            // control characters and non-ASCII bytes; an octal escape ends after three digits,
            // so a digit that follows stays separate
            writer.write(c < ' ' || c >= 0x7f ? String.format(Locale.ROOT, "\\%03o", c) : String.valueOf((char) c));
        }
    }
}
