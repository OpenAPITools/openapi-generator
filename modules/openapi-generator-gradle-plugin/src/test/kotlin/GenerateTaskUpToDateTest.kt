package org.openapitools.generator.gradle.plugin

import org.gradle.testkit.runner.TaskOutcome
import org.testng.annotations.DataProvider
import org.testng.annotations.Test
import java.io.File
import kotlin.test.assertEquals

class GenerateTaskUpToDateTest : TestBase() {

    @DataProvider(name = "gradle_version_provider")
    private fun gradleVersionProviderWithConfigurationCache(): Array<Array<String>> =
        getCompatibleGradleVersions().flatMap { version ->
            listOf(
                arrayOf(version, "STRING"),
                arrayOf(version, "FILE")
            )
        }.toTypedArray()

    // inputSpec tests

    private fun inputSpecExtensionContents(format: PropertyFormat) = """
        generatorName = "kotlin"
        inputSpec = ${"spec.yaml".toPropertyReference(format)}
        """.trimIndent()

    @Test(dataProvider = "gradle_version_provider")
    fun `inputSpec - no file changes - should be up-to-date`(gradleVersion: String, format: String) {
        val propertyFormat = PropertyFormat.valueOf(format)
        runShouldBeUpToDateTest(gradleVersion, inputSpecExtensionContents(propertyFormat))
    }

    @Test(dataProvider = "gradle_version_provider")
    fun `inputSpec - has file changes - should execute`(gradleVersion: String, format: String) {
        val propertyFormat = PropertyFormat.valueOf(format)
        runShouldExecuteTest(gradleVersion, inputSpecExtensionContents(propertyFormat)) {
            val inputSpec = File(temp, "spec.yaml")
            val newContents = inputSpec.readText().replace("version: 1.0.0", "version: 1.0.1")
            inputSpec.writeText(newContents)
        }
    }

    // templateDir tests

    private fun templateDirExtensionContents(format: PropertyFormat) = """
        generatorName = "kotlin"
        inputSpec = ${"spec.yaml".toPropertyReference(format)}
        templateDir = ${"templateDir".toPropertyReference(format)}
        """.trimIndent()

    private fun initializeTemplateDirTest(): File {
        val templateDir = temp.resolve("templateDir")
        templateDir.mkdir()
        return templateDir.resolve("templateFile").apply { writeText("contents") }
    }

    @Test(dataProvider = "gradle_version_provider")
    fun `templateDir - no file changes - should be up-to-date`(gradleVersion: String, format: String) {
        val propertyFormat = PropertyFormat.valueOf(format)
        initializeTemplateDirTest()
        runShouldBeUpToDateTest(gradleVersion, templateDirExtensionContents(propertyFormat))
    }

    @Test(dataProvider = "gradle_version_provider")
    fun `templateDir - has file changes - should execute`(gradleVersion: String, format: String) {
        val propertyFormat = PropertyFormat.valueOf(format)
        val templateFile = initializeTemplateDirTest()
        runShouldExecuteTest(gradleVersion, templateDirExtensionContents(propertyFormat)) {
            templateFile.writeText("new contents")
        }
    }

    // schemaLocation tests

    private fun schemaLocationExtensionContents(format: PropertyFormat) = """
        generatorName = "kotlin"
        inputSpec = ${"spec.yaml".toPropertyReference(format)}
        schemaLocation = ${"schemaDir".toPropertyReference(format)}
        """.trimIndent()

    private fun initializeSchemaLocationTest(): File {
        val schemaDir = temp.resolve("schemaDir")
        schemaDir.mkdir()
        return schemaDir.resolve("schema.yaml").apply { writeText("type: object") }
    }

    @Test(dataProvider = "gradle_version_provider")
    fun `schemaLocation - no file changes - should be up-to-date`(gradleVersion: String, format: String) {
        val propertyFormat = PropertyFormat.valueOf(format)
        initializeSchemaLocationTest()
        runShouldBeUpToDateTest(gradleVersion, schemaLocationExtensionContents(propertyFormat))
    }

    @Test(dataProvider = "gradle_version_provider")
    fun `schemaLocation - has file changes - should execute`(gradleVersion: String, format: String) {
        val propertyFormat = PropertyFormat.valueOf(format)
        val schemaFile = initializeSchemaLocationTest()
        runShouldExecuteTest(gradleVersion, schemaLocationExtensionContents(propertyFormat)) {
            schemaFile.writeText("type: object\nadditionalProperties: false")
        }
    }

    // schemaLocations tests

    private fun schemaLocationsExtensionContents(format: PropertyFormat) = """
        generatorName = "kotlin"
        inputSpec = ${"spec.yaml".toPropertyReference(format)}
        schemaLocations.from(${"schemaLocationsDir/schema.yaml".toPropertyReference(format)})
        """.trimIndent()

    private fun initializeSchemaLocationsTest(): File {
        val schemaDir = temp.resolve("schemaLocationsDir")
        schemaDir.mkdir()
        return schemaDir.resolve("schema.yaml").apply { writeText("type: object") }
    }

    @Test(dataProvider = "gradle_version_provider")
    fun `schemaLocations - no file changes - should be up-to-date`(gradleVersion: String, format: String) {
        val propertyFormat = PropertyFormat.valueOf(format)
        initializeSchemaLocationsTest()
        runShouldBeUpToDateTest(gradleVersion, schemaLocationsExtensionContents(propertyFormat))
    }

    @Test(dataProvider = "gradle_version_provider")
    fun `schemaLocations - has file changes - should execute`(gradleVersion: String, format: String) {
        val propertyFormat = PropertyFormat.valueOf(format)
        val schemaFile = initializeSchemaLocationsTest()
        runShouldExecuteTest(gradleVersion, schemaLocationsExtensionContents(propertyFormat)) {
            schemaFile.writeText("type: object\nadditionalProperties: false")
        }
    }

    // configFile tests

    private fun configFileExtensionContents(format: PropertyFormat) = """
        generatorName = "kotlin"
        inputSpec = ${"spec.yaml".toPropertyReference(format)}
        configFile = ${"configFile".toPropertyReference(format)}
        """.trimIndent()

    private fun initializeConfigFileTest(): File {
        return temp.resolve("configFile").apply { writeText("""{"foo":"bar"}""") }
    }

    @Test(dataProvider = "gradle_version_provider")
    fun `configFile - no file changes - should be up-to-date`(gradleVersion: String, format: String) {
        val propertyFormat = PropertyFormat.valueOf(format)
        initializeConfigFileTest()
        runShouldBeUpToDateTest(gradleVersion, configFileExtensionContents(propertyFormat))
    }

    @Test(dataProvider = "gradle_version_provider")
    fun `configFile - has file changes - should execute`(gradleVersion: String, format: String) {
        val propertyFormat = PropertyFormat.valueOf(format)
        val configFile = initializeConfigFileTest()
        runShouldExecuteTest(gradleVersion, configFileExtensionContents(propertyFormat)) {
            configFile.writeText("""{"foo":"baz"}""")
        }
    }

    // ignoreFileOverride tests

    private fun ignoreFileOverrideExtensionContents(format: PropertyFormat) = """
        generatorName = "kotlin"
        inputSpec = ${"spec.yaml".toPropertyReference(format)}
        ignoreFileOverride = ${".openapi-generator-ignore".toPropertyReference(format)}
        """.trimIndent()

    private fun initializeIgnoreFileTest(): File {
        return temp.resolve(".openapi-generator-ignore").apply { writeText(".some_file_to_ignore") }
    }

    @Test(dataProvider = "gradle_version_provider")
    fun `ignoreFileOverride - no file changes - should be up-to-date`(gradleVersion: String, format: String) {
        val propertyFormat = PropertyFormat.valueOf(format)
        initializeIgnoreFileTest()
        runShouldBeUpToDateTest(gradleVersion, ignoreFileOverrideExtensionContents(propertyFormat))
    }

    @Test(dataProvider = "gradle_version_provider")
    fun `ignoreFileOverride - has file changes - should execute`(gradleVersion: String, format: String) {
        val propertyFormat = PropertyFormat.valueOf(format)
        val ignoreFileOverride = initializeIgnoreFileTest()
        runShouldExecuteTest(gradleVersion, ignoreFileOverrideExtensionContents(propertyFormat)) {
            ignoreFileOverride.writeText(".new_file_to_ignore")
        }
    }

    // Helper methods & test fixtures

    private fun runShouldBeUpToDateTest(gradleVersion: String, extensionContents: String) {
        // Arrange
        withProject(extensionContents)

        // Act
        val result1 = build {
            withArguments("clean", "openApiGenerate")
            withGradleVersion(gradleVersion)
        }

        val result2 = build {
            withArguments("openApiGenerate")
            withGradleVersion(gradleVersion)
        }

        // Assert
        assertEquals(TaskOutcome.SUCCESS, result1.task(":openApiGenerate")?.outcome)
        assertEquals(TaskOutcome.UP_TO_DATE, result2.task(":openApiGenerate")?.outcome)
    }

    private fun runShouldExecuteTest(gradleVersion: String, extensionContents: String, action: () -> Unit) {
        // Arrange
        withProject(extensionContents)

        // Act
        val result1 = build {
            withArguments("clean", "openApiGenerate")
            withGradleVersion(gradleVersion)
        }

        action()

        val result2 = build {
            withArguments("openApiGenerate")
            withGradleVersion(gradleVersion)
        }

        // Assert
        assertEquals(TaskOutcome.SUCCESS, result1.task(":openApiGenerate")?.outcome)
        assertEquals(TaskOutcome.SUCCESS, result2.task(":openApiGenerate")?.outcome)
    }

    private fun withProject(extensionContents: String) {
        val buildContents = """
            plugins {
              id 'base'
              id 'org.openapi.generator'
            }
            openApiGenerate {
                $extensionContents
            }
            """.trimIndent()
        File(temp, "build.gradle").writeText(buildContents)
        File(javaClass.classLoader.getResource("specs/petstore-v3.0.yaml")!!.toURI())
            .copyTo(File(temp, "spec.yaml"))
    }
}
