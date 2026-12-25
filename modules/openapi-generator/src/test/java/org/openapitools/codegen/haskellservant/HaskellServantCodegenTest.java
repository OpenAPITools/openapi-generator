/*
 * Copyright 2019 OpenAPI-Generator Contributors (https://openapi-generator.tech)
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

package org.openapitools.codegen.haskellservant;

import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.security.SecurityRequirement;
import io.swagger.v3.oas.models.security.SecurityScheme;
import org.openapitools.codegen.ClientOptInput;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.languages.HaskellServantCodegen;
import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

public class HaskellServantCodegenTest {

    /** A public root route needs neither a path segment nor authentication. */
    @Test
    public void testGenerateRootEndpoint() throws IOException {
        String api = generateApi(TestUtils.parseSpec("src/test/resources/3_0/rootOperation.yaml"));
        assertThat(api).doesNotContain("\"\" :>", "AuthProtect", "clientAuth")
                .contains("serverContext = EmptyContext");
    }

    /** Generate the actual Servant module including the shared supporting-file context. */
    private String generateApi(OpenAPI api) throws IOException {
        Path output = Files.createTempDirectory("servant");
        output.toFile().deleteOnExit();
        HaskellServantCodegen codegen = new HaskellServantCodegen();
        codegen.setOutputDir(output.toString());
        new DefaultGenerator().opts(new ClientOptInput().config(codegen).openAPI(api)).generate();
        return Files.readString(output.resolve("lib").resolve(codegen.additionalProperties().get("title").toString())
                .resolve("API.hs"));
    }

    /** The issue declares two schemes but does not secure the sole operation. */
    @Test
    public void unusedSchemesDoNotProtectPublicRoutes() throws IOException {
        String api = generateApi(TestUtils.parseSpec("src/test/resources/3_0/haskell/issue-13031.yaml"));
        assertThat(api).contains("testGet :: m NoContent", "serverContext = EmptyContext")
                .doesNotContain("data MyAuth", "AuthProtect", "clientAuth");
    }

    /** The original single-scheme API stays usable without changing client or server code. */
    @Test
    public void singleSchemeRetainsAuthApi() throws IOException {
        OpenAPI spec = TestUtils.parseSpec("src/test/resources/3_0/haskell/issue-13031.yaml");
        spec.getComponents().getSecuritySchemes().remove("bearerAuth");
        spec.setSecurity(List.of(new SecurityRequirement().addList("basicAuth")));
        assertThat(generateApi(spec)).contains("Protected :> \"test\"", "testGet :: a -> m NoContent",
                "type Protected = AuthProtect \"basic\"", "lookupUser :: BasicAuthData -> Handler AuthServer",
                "clientAuth :: BasicAuthData -> AuthClient", "authHandler auth :. EmptyContext");
    }

    /** Existing clients importing the single-scheme helpers still compile for public APIs. */
    @Test
    public void unusedSingleSchemeKeepsHelpersAndPublicRoute() throws IOException {
        OpenAPI spec = TestUtils.parseSpec("src/test/resources/3_0/haskell/issue-13031.yaml");
        spec.getComponents().getSecuritySchemes().remove("basicAuth");
        assertThat(generateApi(spec)).contains("clientAuth :: Text -> AuthClient", "testGet :: m NoContent")
                .doesNotContain("Protected :> \"test\"");
    }

    /** Route, backend, client and server context must agree on each operation's requirements. */
    @Test
    public void operationSecurityOverridesAndCombinations() throws IOException {
        String api = generateApi(TestUtils.parseSpec("src/test/resources/3_0/haskell/security-requirements.yaml"));
        assertThat(api).containsOnlyOnce("data MyAuth = MyAuth")
                .contains("publicGet :: m NoContent", "anonymousGet :: m NoContent",
                        "Protected1 :> \"basic\"", "basicGet :: a Protected1 -> m NoContent",
                        "Protected2 :> \"bearer\"", "bearerGet :: a Protected2 -> m NoContent",
                        "authHandler1 auth :. authHandler2 auth :.", "AuthServer Protected1", "AuthServer Protected2",
                        "Auth4ViaBearerAuth Text", "Auth3ViaBearerAuthAndApiKey Text Text",
                        "sequence [checkBasicAuth auth req] `orElse` sequence [checkBearerAuth auth req]",
                        "sequence [checkBearerAuth auth req, checkApiKey auth req]",
                        "sequence [checkBearerAuth auth req] `orElse` sequence []",
                        "addHeader \"Authorization\" (\"Bearer \" <> key1)", ". addHeader \"X-Api-Key\" key2");
    }

    /** Distinct API keys may have the same normalized name and the same credential type. */
    @Test
    public void repeatedApiKeysUseDistinctValidators() throws IOException {
        OpenAPI spec = TestUtils.parseSpec("src/test/resources/3_0/haskell/issue-13031.yaml");
        spec.getComponents().addSecuritySchemes("api-key",
                new SecurityScheme().type(SecurityScheme.Type.APIKEY).in(SecurityScheme.In.HEADER).name("X-First"));
        spec.getComponents().addSecuritySchemes("api_key",
                new SecurityScheme().type(SecurityScheme.Type.APIKEY).in(SecurityScheme.In.HEADER).name("X-Second"));
        spec.setSecurity(List.of(new SecurityRequirement().addList("api-key").addList("api_key"),
                new SecurityRequirement().addList("bearerAuth")));
        assertThat(generateApi(spec)).contains("lookupApiKey :: ByteString", "lookupApiKey2 :: ByteString",
                "sequence [checkApiKey auth req, checkApiKey2 auth req] `orElse` sequence [checkBearerAuth auth req]",
                "addHeader \"X-First\" key1", "addHeader \"X-Second\" key2");
    }

    /** Punctuation-only scheme names need unique identifiers while retaining the original principal labels. */
    @Test
    public void punctuationOnlySecurityNames() throws IOException {
        String api = generateApi(TestUtils.parseSpec("src/test/resources/3_0/haskell/punctuation-security-schemes.yaml"));
        assertThat(api).containsOnlyOnce("lookupScheme :: BasicAuthData")
                .containsOnlyOnce("lookupScheme2 :: ByteString")
                .containsOnlyOnce("lookupScheme3 :: ByteString")
                .contains("Auth1ViaScheme BasicAuthData", "Auth1ViaScheme2 Text", "Auth1ViaScheme3 Text",
                        "sequence [checkScheme auth req] `orElse` sequence [checkScheme2 auth req] `orElse` sequence [checkScheme3 auth req]",
                        "pure (\"---\", user)", "pure (\"...\", user)", "pure (\"___\", user)",
                        "addHeader \"X-First\" key1", "addHeader \"X-Second\" key1");
    }

    /** The Petstore sample uses two OAuth scope sets and an independent API key. */
    @Test
    public void oauthScopesReachTheMatchingValidator() throws IOException {
        String api = generateApi(TestUtils.parseSpec("src/test/resources/3_0/haskell/petstore.yaml"));
        assertThat(api).contains("lookupPetstoreAuth :: [Text] -> ByteString -> Handler OpenAPIPetstoreUser",
                "checkPetstoreAuth auth req [\"write:pets\", \"read:pets\"]",
                "checkPetstoreAuth auth req [\"read:pets\"]", "sequence [checkApiKey auth req]")
                .containsOnlyOnce("data AuthPolicy3").doesNotContain("data AuthPolicy4");
    }

    /** Two distinct authorization values cannot share the same request header in one AND group. */
    @Test
    public void conflictingHeadersAreRejected() {
        OpenAPI spec = TestUtils.parseSpec("src/test/resources/3_0/haskell/issue-13031.yaml");
        spec.setSecurity(List.of(new SecurityRequirement().addList("basicAuth").addList("bearerAuth")));
        assertThatThrownBy(() -> generateApi(spec)).hasMessageContaining("Authorization");
    }

    /** Never drop unsupported schemes or reinterpret query keys as header keys. */
    @Test
    public void unsupportedRequirementIsRejected() {
        OpenAPI spec = TestUtils.parseSpec("src/test/resources/3_0/haskell/issue-13031.yaml");
        spec.getComponents().addSecuritySchemes("queryKey",
                new SecurityScheme().type(SecurityScheme.Type.APIKEY).in(SecurityScheme.In.QUERY).name("key"));
        spec.setSecurity(List.of(new SecurityRequirement().addList("basicAuth").addList("queryKey")));
        assertThatThrownBy(() -> generateApi(spec)).hasMessageContaining("queryKey");
    }
}
