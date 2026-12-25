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
package org.openapitools.codegen.templating;

import com.samskivert.mustache.Mustache;
import org.testng.SkipException;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Map;

import static org.testng.Assert.*;

public class GitPushScriptTest {
    private static final String TEST_TOKEN = "unit-test-token-not-a-real-credential";

    private static class Result {
        final int exit;
        final String[] arguments;
        final String origin;
        final String token;
        final String username;
        final String pushUrls;

        Result(int exit, String[] arguments, String origin, String token, String username, String pushUrls) {
            this.exit = exit;
            this.arguments = arguments;
            this.origin = origin;
            this.token = token;
            this.username = username;
            this.pushUrls = pushUrls;
        }
    }

    private Result runScript(boolean token, int pushResult) throws Exception {
        return runScript(token, pushResult, null);
    }

    private Result runScript(boolean token, int pushResult, String origin) throws Exception {
        return runScript(token, pushResult, origin, new String[0]);
    }

    private String runGit(Path directory, String... arguments) throws Exception {
        java.util.List<String> command = new java.util.ArrayList<>(Arrays.asList("git"));
        command.addAll(Arrays.asList(arguments));
        ProcessBuilder builder = new ProcessBuilder(command).directory(directory.toFile()).redirectErrorStream(true);
        builder.environment().put("GIT_CONFIG_GLOBAL", "/dev/null");
        builder.environment().put("GIT_CONFIG_SYSTEM", "/dev/null");
        Process process = builder.start();
        String output = new String(process.getInputStream().readAllBytes(), StandardCharsets.UTF_8).trim();
        int exit = process.waitFor();
        assertTrue(exit == 0 || (exit == 1 && arguments[0].equals("config")));
        return output;
    }

    private Result runScript(boolean token, int pushResult, String origin, String... pushUrls) throws Exception {
        return runScriptWithHelper(token, pushResult, origin, null, pushUrls);
    }

    private Result runScriptWithHelper(boolean token, int pushResult, String origin, String helper, String... pushUrls) throws Exception {
        if (!Files.isExecutable(Path.of("/bin/sh"))) {
            throw new SkipException("The generated POSIX shell script requires /bin/sh");
        }
        Path directory = Files.createTempDirectory("git-push-script");
        runGit(directory, "init", "--quiet");
        if (origin != null) runGit(directory, "remote", "add", "origin", origin);
        if (helper != null) runGit(directory, "config", "credential.helper", helper);
        for (String pushUrl : pushUrls) runGit(directory, "config", "--add", "remote.origin.pushurl", pushUrl);
        Path bin = Files.createDirectory(directory.resolve("bin"));
        Path git = bin.resolve("git");
        Files.writeString(git, "#!/bin/sh\n"
                + "printf '%s\\0' \"$@\" >> \"$COMMAND_LOG\"\n"
                + "subcommand() { while [ \"${1:-}\" = -c ]; do shift 2; done; printf '%s' \"${1:-}\"; }\n"
                + "case \"$(subcommand \"$@\")\" in\n"
                + "init|add|commit|pull) exit 0 ;;\n"
                + "push)\n"
                + "  printf '%s' \"${GIT_TOKEN:-}\" > \"$TOKEN_FILE\"\n"
                + "  printf '%s' \"${OPENAPI_GIT_USERNAME:-}\" > \"$USERNAME_FILE\"\n"
                + "  echo 'To https://example.invalid/review-user/example.git'\n"
                + "  if [ \"$PUSH_RESULT\" != 0 ]; then echo 'error: rejected'; fi\n"
                + "  exit \"$PUSH_RESULT\" ;;\n"
                + "*) exec \"$REAL_GIT\" \"$@\" ;;\nesac\n");
        assertTrue(git.toFile().setExecutable(true));
        Path script = directory.resolve("git_push.sh");
        String template = Files.readString(Path.of("src/main/resources/_common/git_push.sh.mustache"));
        Files.writeString(script, Mustache.compiler().compile(template).execute(Map.of(
                "gitHost", "example.invalid", "gitUserId", "review-user",
                "gitRepoId", "example", "releaseNote", "test update")));
        ProcessBuilder command = new ProcessBuilder("/bin/sh", script.toString());
        command.directory(directory.toFile()).redirectErrorStream(true);
        command.environment().put("PATH", bin + java.io.File.pathSeparator + System.getenv("PATH"));
        command.environment().put("COMMAND_LOG", directory.resolve("arguments").toString());
        command.environment().put("PUSH_RESULT", Integer.toString(pushResult));
        command.environment().put("TOKEN_FILE", directory.resolve("token").toString());
        command.environment().put("USERNAME_FILE", directory.resolve("username").toString());
        command.environment().put("GIT_CONFIG_GLOBAL", "/dev/null");
        command.environment().put("GIT_CONFIG_SYSTEM", "/dev/null");
        command.environment().put("GIT_TERMINAL_PROMPT", "0");
        command.environment().remove("OPENAPI_GIT_USERNAME");
        Process gitPath = new ProcessBuilder("/bin/sh", "-c", "command -v git").start();
        command.environment().put("REAL_GIT", new String(gitPath.getInputStream().readAllBytes(), StandardCharsets.UTF_8).trim());
        assertEquals(gitPath.waitFor(), 0);
        if (token) command.environment().put("GIT_TOKEN", TEST_TOKEN);
        else command.environment().remove("GIT_TOKEN");
        Process process = command.start();
        String output = new String(process.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
        int exit = process.waitFor();
        assertFalse(output.contains(TEST_TOKEN));
        String[] arguments = Files.readString(directory.resolve("arguments")).split(String.valueOf((char) 0));
        return new Result(exit, arguments, runGit(directory, "remote", "get-url", "origin"),
                Files.exists(directory.resolve("token")) ? Files.readString(directory.resolve("token")) : "",
                Files.exists(directory.resolve("username")) ? Files.readString(directory.resolve("username")) : "",
                runGit(directory, "config", "--get-all", "remote.origin.pushurl"));
    }

    @DataProvider
    public Object[][] pushResults() {
        return new Object[][]{{false, 0}, {true, 0}, {false, 7}, {true, 7}};
    }

    @Test(dataProvider = "pushResults")
    public void preservesPushExitStatus(boolean token, int expected) throws Exception {
        assertEquals(runScript(token, expected).exit, expected);
    }

    @Test
    public void keepsTokenOutOfRemoteUrlAndArguments() throws Exception {
        Result result = runScript(true, 0);
        assertTrue(Arrays.asList(result.arguments).contains("https://example.invalid/review-user/example.git"));
        for (String argument : result.arguments) assertFalse(argument.contains(TEST_TOKEN));
    }

    @DataProvider
    public Object[][] legacyTokenOptions() {
        return new Object[][]{{false}, {true}};
    }

    @Test(dataProvider = "legacyTokenOptions")
    public void migratesLegacyOriginWithoutChangingRepository(boolean explicitToken) throws Exception {
        Result result = runScript(explicitToken, 0, "https://legacy-user:old-dummy-token@example.invalid/keep/repository.git");
        assertEquals(result.exit, 0);
        assertEquals(result.origin, "https://example.invalid/keep/repository.git");
        assertTrue(Arrays.stream(result.arguments).anyMatch(a -> a.contains(".helper=!")));
        for (String argument : result.arguments) assertFalse(argument.contains("old-dummy-token"));
        if (!explicitToken) assertEquals(result.username, "legacy-user");
    }

    @Test
    public void decodesLegacyUrlCredentialsBeforeUsingHelper() throws Exception {
        Result result = runScript(false, 0, "https://legacy%40user:old%40dummy%2Ftoken@example.invalid/keep.git");
        assertEquals(result.exit, 0);
        assertEquals(result.origin, "https://example.invalid/keep.git");
        assertEquals(result.token, "old@dummy/token");
        assertEquals(result.username, "legacy@user");
    }

    @Test
    public void preservesCustomOrigins() throws Exception {
        for (String origin : Arrays.asList("https://other.invalid/keep.git", "git@example.invalid:keep.git",
                "http://example.invalid/keep.git")) {
            assertEquals(runScript(true, 0, origin).origin, origin);
        }
    }

    @DataProvider
    public Object[][] legacyUrlForms() {
        return new Object[][]{
                {"HTTPS://legacy-user:old-dummy-token@example.invalid/keep.git", "https://example.invalid/keep.git", "legacy-user", "old-dummy-token"},
                {"hTtPs://legacy-user:old-dummy-token@example.invalid/keep.git", "https://example.invalid/keep.git", "legacy-user", "old-dummy-token"},
                {"https://legacy-user:@example.invalid/keep.git", "https://example.invalid/keep.git", "legacy-user", ""},
                {"https://legacy-user:old-dummy-token@EXAMPLE.INVALID/keep.git", "https://EXAMPLE.INVALID/keep.git", "legacy-user", "old-dummy-token"},
                {"https://legacy-user:old-dummy-token@example.invalid:443/keep.git", "https://example.invalid:443/keep.git", "legacy-user", "old-dummy-token"}
        };
    }

    @Test(dataProvider = "legacyUrlForms")
    public void migratesAllLegacyUrlForms(String origin, String cleaned, String username, String password) throws Exception {
        for (boolean explicitToken : new boolean[]{false, true}) {
            Result result = runScript(explicitToken, 0, origin);
            assertEquals(result.exit, 0);
            assertEquals(result.origin, cleaned);
            assertEquals(result.username, explicitToken ? "review-user" : username);
            assertEquals(result.token, explicitToken ? TEST_TOKEN : password);
            for (String argument : result.arguments) {
                assertFalse(argument.contains("old-dummy-token"));
                assertFalse(argument.contains("old%40dummy%2Ftoken"));
                assertFalse(argument.contains("old@dummy/token"));
            }
        }
    }

    @Test
    public void stripsForeignCredentialsWithoutReusingThem() throws Exception {
        for (String host : Arrays.asList("other.invalid", "example.invalid:8443")) {
            Result result = runScript(false, 0, "https://legacy-user:old-dummy-token@" + host + "/keep.git");
            assertEquals(result.exit, 0);
            assertEquals(result.origin, "https://" + host + "/keep.git");
            assertEquals(result.token, "");
            assertFalse(Arrays.stream(result.arguments).anyMatch(a -> a.contains(".helper=!")));
        }
    }

    @Test
    public void preservesUsernameOnlyCredentialLookup() throws Exception {
        Result result = runScriptWithHelper(false, 0, "https://hint-user@example.invalid/keep.git",
                "!f() { printf 'password=stored-dummy-password\n'; }; f");
        assertEquals(result.exit, 0);
        assertEquals(result.origin, "https://example.invalid/keep.git");
        assertEquals(result.username, "hint-user");
        assertEquals(result.token, "stored-dummy-password");
    }

    @Test
    public void rejectsUnresolvedUsernameOnlyCredentialsAfterSanitizing() throws Exception {
        for (String username : Arrays.asList("hint-user", "old%40dummy%2Ftoken")) {
            String origin = "https://" + username + "@example.invalid/keep.git";
            Result result = runScript(false, 0, origin);
            assertNotEquals(result.exit, 0);
            assertEquals(result.origin, "https://example.invalid/keep.git");
            assertFalse(Arrays.asList(result.arguments).contains("push"));
            Result overridden = runScript(true, 0, origin);
            assertEquals(overridden.exit, 0);
            assertEquals(overridden.origin, "https://example.invalid/keep.git");
            assertEquals(overridden.token, TEST_TOKEN);
        }
    }

    @Test
    public void sanitizesAllPushUrls() throws Exception {
        Result result = runScript(true, 0, "https://example.invalid/keep.git",
                "https://legacy-user:old-dummy-token@example.invalid/push.git",
                "https://old-dummy-token@other.invalid/other.git");
        assertEquals(result.exit, 0);
        assertEquals(result.pushUrls, "https://example.invalid/push.git\nhttps://other.invalid/other.git");
        assertEquals(result.origin, "https://example.invalid/keep.git");
        for (String argument : result.arguments) assertFalse(argument.contains("old-dummy-token"));
    }

    @Test
    public void reusesPushUrlCredentialsWhenNoNewTokenIsSupplied() throws Exception {
        Result result = runScript(false, 0, "https://example.invalid/keep.git",
                "https://legacy-user:old-dummy-token@example.invalid/push.git");
        assertEquals(result.exit, 0);
        assertEquals(result.pushUrls, "https://example.invalid/push.git");
        assertEquals(result.username, "legacy-user");
        assertEquals(result.token, "old-dummy-token");
    }

    @Test
    public void rejectsConflictingLegacyCredentialsAfterSanitizingUrls() throws Exception {
        Result result = runScript(false, 0, "https://fetch-user:fetch-dummy@example.invalid/keep.git",
                "https://push-user:push-dummy@example.invalid/push.git");
        assertNotEquals(result.exit, 0);
        assertEquals(result.origin, "https://example.invalid/keep.git");
        assertEquals(result.pushUrls, "https://example.invalid/push.git");
        assertFalse(Arrays.asList(result.arguments).contains("push"));
    }

    @Test
    public void explicitTokenOverridesConflictingLegacyCredentials() throws Exception {
        Result result = runScript(true, 0, "https://fetch-user:fetch-dummy@example.invalid/keep.git",
                "https://push-user:push-dummy@example.invalid/push.git");
        assertEquals(result.exit, 0);
        assertEquals(result.token, TEST_TOKEN);
        assertEquals(result.origin, "https://example.invalid/keep.git");
        assertEquals(result.pushUrls, "https://example.invalid/push.git");
    }

    @Test
    public void reusesIdenticalFetchAndPushCredentials() throws Exception {
        Result result = runScript(false, 0, "https://legacy-user:old-dummy-token@example.invalid/keep.git",
                "https://legacy-user:old-dummy-token@example.invalid/push.git");
        assertEquals(result.exit, 0);
        assertEquals(result.username, "legacy-user");
        assertEquals(result.token, "old-dummy-token");
    }

    @Test
    public void credentialHelperIsTemporaryAndHostScoped() throws Exception {
        Result result = runScript(true, 0);
        String helper = Arrays.stream(result.arguments).filter(a -> a.contains(".helper=!")).findFirst().orElseThrow();
        String reset = "credential.https://example.invalid.helper=";
        assertTrue(Arrays.asList(result.arguments).contains(reset));
        String storedHelper = "!f() { printf 'username=stored-user\\npassword=stored-password\\n'; }; f";
        for (boolean stored : new boolean[]{false, true}) {
            for (String[] target : new String[][]{{"https", "example.invalid"}, {"https", "other.invalid"}, {"http", "example.invalid"}}) {
                java.util.List<String> args = new java.util.ArrayList<>(Arrays.asList("git"));
                if (stored) args.addAll(Arrays.asList("-c", "credential.helper=" + storedHelper,
                        "-c", "credential.https://example.invalid.helper=" + storedHelper));
                args.addAll(Arrays.asList("-c", reset, "-c", helper, "credential", "fill"));
                ProcessBuilder command = new ProcessBuilder(args).redirectErrorStream(true);
                command.environment().put("GIT_TOKEN", TEST_TOKEN);
                command.environment().put("OPENAPI_GIT_USERNAME", "review-user");
                command.environment().put("GIT_TERMINAL_PROMPT", "0");
                command.environment().put("GIT_CONFIG_GLOBAL", "/dev/null");
                command.environment().put("GIT_CONFIG_SYSTEM", "/dev/null");
                Process process = command.start();
                process.getOutputStream().write(("protocol=" + target[0] + "\nhost=" + target[1] + "\n\n").getBytes(StandardCharsets.UTF_8));
                process.getOutputStream().close();
                String output = new String(process.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
                int exit = process.waitFor();
                if (target[0].equals("https") && target[1].equals("example.invalid")) {
                    assertEquals(exit, 0);
                    assertTrue(output.contains("password=" + TEST_TOKEN));
                } else {
                    assertFalse(output.contains(TEST_TOKEN));
                    if (stored) {
                        assertEquals(exit, 0);
                        assertTrue(output.contains("password=stored-password"));
                    } else {
                        assertNotEquals(exit, 0);
                    }
                }
            }
        }
    }
}
