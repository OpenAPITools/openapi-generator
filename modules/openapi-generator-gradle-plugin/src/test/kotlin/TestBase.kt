package org.openapitools.generator.gradle.plugin

import org.gradle.testkit.runner.GradleRunner
import org.testng.annotations.AfterMethod
import org.testng.annotations.BeforeMethod
import java.io.File
import java.io.InputStream
import java.nio.file.Files.createTempDirectory

abstract class TestBase {
    protected open lateinit var temp: File

    @BeforeMethod
    protected open fun before() {
        initialize()
    }

    protected fun initialize() {
        temp = createTempDirectory(javaClass.simpleName).toFile()
        temp.deleteOnExit()
    }
    
    protected fun getCompatibleGradleVersions(): Array<String> =
    when (Runtime.version().feature()) {
        11 -> arrayOf("8.14.4", "8.5", "8.14.8")
        17, 21 -> arrayOf("9.9.3", "8.14.4", "8.5", "8.14.8")
        else -> arrayOf("9.9.3") // JDK 22 and above (so incl. JDK25)
    }

    @AfterMethod
    protected fun after() {
        temp.deleteRecursively()
    }

    protected fun withProject(
        buildContents: String,
        projectFiles: Map<String, InputStream> = mapOf(),
        projectDir: File? = temp,
        settingsContents: String? = null
    ) {
        File(projectDir, "build.gradle").writeText(buildContents)
        if (!settingsContents.isNullOrEmpty()) {
            File(projectDir, "settings.gradle").writeText(settingsContents)
        }

        projectFiles.forEach { entry ->
            val target = File(projectDir, entry.key)
            entry.value.copyTo(target.outputStream())
        }
    }

    protected fun build(configure: GradleRunner.() -> Unit = {}) =
        GradleRunner.create()
            .withProjectDir(temp)
            .withPluginClasspath()
            .forwardOutput()
            .apply(configure)
            .build()!!
}

enum class PropertyFormat {
    STRING,
    FILE
}

/**
 * Converts a file path to a Gradle property reference based on format.
 * @param format The property format to use
 * @return Formatted property value (either "path" for STRING or file("path") for FILE)
 */
fun String.toPropertyReference(format: PropertyFormat): String {
    return when (format) {
        PropertyFormat.STRING -> """"$this""""
        PropertyFormat.FILE -> """file("$this")"""
    }
}