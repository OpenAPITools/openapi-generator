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

        Result(int exit, String[] arguments, String origin, String token) {
            this.exit = exit;
            this.arguments = arguments;
            this.origin = origin;
            this.token = token;
        }
    }

    private Result runScript(boolean token, int pushResult) throws Exception {
        return runScript(token, pushResult, null);
    }

    private Result runScript(boolean token, int pushResult, String origin) throws Exception {
        if (!Files.isExecutable(Path.of("/bin/sh"))) {
            throw new SkipException("The generated POSIX shell script requires /bin/sh");
        }
        Path directory = Files.createTempDirectory("git-push-script");
        Path originFile = directory.resolve("origin");
        if (origin != null) Files.writeString(originFile, origin);
        Path bin = Files.createDirectory(directory.resolve("bin"));
        Path git = bin.resolve("git");
        Files.writeString(git, "#!/bin/sh\n"
                + "printf '%s\\0' \"$@\" >> \"$COMMAND_LOG\"\n"
                + "while [ \"$1\" = -c ]; do shift 2; done\n"
                + "if [ \"$1\" = remote ]; then\n"
                + "  if [ \"$2\" = get-url ]; then [ -f \"$ORIGIN_FILE\" ] || exit 2; cat \"$ORIGIN_FILE\"; exit 0; fi\n"
                + "  if [ \"$2\" = add ] || [ \"$2\" = set-url ]; then printf '%s' \"$4\" > \"$ORIGIN_FILE\"; exit 0; fi\n"
                + "fi\n"
                + "if [ \"$1\" = config ] && [ \"$2\" = --get ]; then cat \"$ORIGIN_FILE\"; exit 0; fi\n"
                + "if [ \"$1\" = credential ]; then exec \"$REAL_GIT\" \"$@\"; fi\n"
                + "if [ \"$1\" = push ]; then\n"
                + "  printf '%s' \"${GIT_TOKEN:-}\" > \"$TOKEN_FILE\"\n"
                + "  echo 'To https://example.invalid/review-user/example.git'\n"
                + "  if [ \"$PUSH_RESULT\" != 0 ]; then echo 'error: rejected'; fi\n"
                + "  exit \"$PUSH_RESULT\"\n"
                + "fi\nexit 0\n");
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
        command.environment().put("ORIGIN_FILE", originFile.toString());
        command.environment().put("PUSH_RESULT", Integer.toString(pushResult));
        command.environment().put("TOKEN_FILE", directory.resolve("token").toString());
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
        return new Result(exit, arguments, Files.readString(originFile), Files.readString(directory.resolve("token")));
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
        if (!explicitToken) assertTrue(Arrays.asList(result.arguments).contains("credential.https://example.invalid.username=legacy-user"));
    }

    @Test
    public void decodesLegacyUrlCredentialsBeforeUsingHelper() throws Exception {
        Result result = runScript(false, 0, "https://legacy%40user:old%40dummy%2Ftoken@example.invalid/keep.git");
        assertEquals(result.exit, 0);
        assertEquals(result.origin, "https://example.invalid/keep.git");
        assertEquals(result.token, "old@dummy/token");
        assertTrue(Arrays.asList(result.arguments).contains("credential.https://example.invalid.username=legacy@user"));
    }

    @Test
    public void preservesCustomOrigins() throws Exception {
        for (String origin : Arrays.asList("https://other.invalid/keep.git", "git@example.invalid:keep.git",
                "http://example.invalid/keep.git", "https://user@example.invalid/keep.git")) {
            assertEquals(runScript(true, 0, origin).origin, origin);
        }
    }

    @Test
    public void credentialHelperIsTemporaryAndHostScoped() throws Exception {
        Result result = runScript(true, 0);
        String helper = Arrays.stream(result.arguments).filter(a -> a.contains(".helper=!")).findFirst().orElseThrow();
        String username = Arrays.stream(result.arguments).filter(a -> a.contains(".username=")).findFirst().orElseThrow();
        String reset = "credential.https://example.invalid.helper=";
        assertTrue(Arrays.asList(result.arguments).contains(reset));
        String storedHelper = "!f() { printf 'username=stored-user\\npassword=stored-password\\n'; }; f";
        for (boolean stored : new boolean[]{false, true}) {
            for (String[] target : new String[][]{{"https", "example.invalid"}, {"https", "other.invalid"}, {"http", "example.invalid"}}) {
                java.util.List<String> args = new java.util.ArrayList<>(Arrays.asList("git"));
                if (stored) args.addAll(Arrays.asList("-c", "credential.helper=" + storedHelper,
                        "-c", "credential.https://example.invalid.helper=" + storedHelper));
                args.addAll(Arrays.asList("-c", reset, "-c", username, "-c", helper, "credential", "fill"));
                ProcessBuilder command = new ProcessBuilder(args).redirectErrorStream(true);
                command.environment().put("GIT_TOKEN", TEST_TOKEN);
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
