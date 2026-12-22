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

package org.openapitools.codegen.cmd;

import io.airlift.airline.Command;
import io.airlift.airline.Option;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.parser.core.models.AuthorizationValue;
import io.swagger.v3.parser.core.models.ParseOptions;
import io.swagger.v3.parser.core.models.SwaggerParseResult;
import org.apache.commons.text.WordUtils;
import org.openapitools.codegen.auth.AuthParser;
import org.openapitools.codegen.config.SpecLoader;
import org.openapitools.codegen.validation.ValidationResult;
import org.openapitools.codegen.validations.oas.OpenApiEvaluator;
import org.openapitools.codegen.validations.oas.RuleConfiguration;

import java.util.HashSet;
import java.util.List;
import java.util.Set;

@SuppressWarnings({"unused", "java:S106"})
@Command(name = "validate", description = "Validate specification")
public class Validate extends OpenApiGeneratorCommand {

    @Option(name = {"-i", "--input-spec"}, title = "spec file", required = true,
            description = "location of the OpenAPI spec, as URL or file (required)")
    private String spec;

    @Option(name = {"--recommend"}, title = "recommend spec improvements")
    private Boolean recommend;

    @Option(
            name = {"-a", "--auth"},
            title = "authorization",
            description = "adds authorization headers when fetching the OpenAPI definitions remotely. "
                    + "Pass in a URL-encoded string of name:header with a comma separating multiple values")
    private String auth;

    @Override
    public void execute() {
        // the process exit stays at this outermost edge: the whole
        // parse-evaluate-report path lives in validate(), callable
        // without taking the JVM down (tests, embedded runs)
        int exitCode = validate(spec, auth, recommend).exitCode();
        if (exitCode != 0) {
            System.exit(exitCode);
        }
    }

    /**
     * Validates {@code spec} and prints the report. Specs read through
     * {@link SpecLoader} — the same loader generate uses — so an OpenAPI
     * 3.2 document validates through the compatibility read instead of
     * failing the released parser's version check.
     *
     * @return the collected errors and warnings, with the exit code a
     *         CLI caller maps them to
     */
    static ValidationOutcome validate(String spec, String auth, Boolean recommend) {
        System.out.println("Validating spec (" + spec + ")");
        ParseOptions options = new ParseOptions();
        options.setResolve(true);
        final List<AuthorizationValue> authorizationValues = AuthParser.parse(auth);
        SwaggerParseResult result = SpecLoader.forInputSpec(spec)
                .load(spec, authorizationValues, options);
        List<String> messageList = result.getMessages();
        Set<String> errors = new HashSet<>(messageList);
        Set<String> warnings = new HashSet<>();

        StringBuilder sb = new StringBuilder();
        OpenAPI specification = result.getOpenAPI();

        RuleConfiguration ruleConfiguration = new RuleConfiguration();

        if (recommend != null) ruleConfiguration.setEnableRecommendations(recommend);
        else ruleConfiguration.setEnableRecommendations(false);

        OpenApiEvaluator evaluator = new OpenApiEvaluator(ruleConfiguration);
        ValidationResult validationResult = evaluator.validate(specification);

        // TODO: We could also provide description here along with getMessage. getMessage is either a "generic" message or specific (e.g. Model 'Cat' has issues).
        //       This would require that we parse the messageList coming from swagger-parser into a better structure.
        validationResult.getWarnings().forEach(invalid -> warnings.add(invalid.getMessage()));
        validationResult.getErrors().forEach(invalid -> errors.add(invalid.getMessage()));

        if (!errors.isEmpty()) {
            sb.append("Errors:").append(System.lineSeparator());
            errors.forEach(msg ->
                    sb.append("\t- ").append(WordUtils.wrap(msg, 90).replace(System.lineSeparator(), System.lineSeparator() + "\t  ")).append(System.lineSeparator())
            );
        }

        if (!warnings.isEmpty()) {
            sb.append("Warnings: ").append(System.lineSeparator());
            warnings.forEach(msg ->
                    sb.append("\t- ").append(WordUtils.wrap(msg, 90).replace(System.lineSeparator(), System.lineSeparator() + "\t  ")).append(System.lineSeparator())
            );
        }

        if (!errors.isEmpty()) {
            sb.append(System.lineSeparator());
            sb.append("[error] Spec has ").append(errors.size()).append(" errors.");
            System.err.println(sb.toString());
        } else {
            if (!warnings.isEmpty()) {
                sb.append(System.lineSeparator());
                sb.append("[info] Spec has ").append(warnings.size()).append(" recommendation(s).");
            } else {
                // we say "issues" here rather than "errors" to account for both errors and issues.
                sb.append("No validation issues detected.");
            }
            System.out.println(sb.toString());
        }

        return new ValidationOutcome(errors, warnings);
    }

    /** The outcome of {@link #validate}: what the CLI exit encodes. */
    static final class ValidationOutcome {
        private final Set<String> errors;
        private final Set<String> warnings;

        ValidationOutcome(Set<String> errors, Set<String> warnings) {
            this.errors = errors;
            this.warnings = warnings;
        }

        /** @return the exit code {@link #execute()} maps this outcome to */
        int exitCode() {
            return errors.isEmpty() ? 0 : 1;
        }

        Set<String> errors() {
            return errors;
        }

        Set<String> warnings() {
            return warnings;
        }
    }
}
