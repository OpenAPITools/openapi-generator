package org.openapitools.generator.gradle.plugin

import com.sun.net.httpserver.HttpServer
import org.gradle.testkit.runner.GradleRunner
import org.testng.annotations.AfterMethod
import org.testng.annotations.BeforeMethod
import java.io.File
import java.io.InputStream
import java.net.InetAddress
import java.net.InetSocketAddress
import java.nio.file.Files.createTempDirectory

abstract class TestBase {
    protected open lateinit var temp: File

    private val specServers = mutableListOf<HttpServer>()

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
        specServers.forEach { it.stop(0) }
        specServers.clear()
        temp.deleteRecursively()
    }

    /**
     * Serves a file of `src/test/resources/specs` via HTTP until the end of the test,
     * so that tests of remote specs do not fail when GitHub is slow or limits the requests.
     *
     * @return the URL of the spec
     */
    protected fun serveSpec(fileName: String): String {
        val spec = checkNotNull(javaClass.classLoader.getResource("specs/$fileName")).readBytes()
        val server = HttpServer.create(InetSocketAddress(InetAddress.getLoopbackAddress(), 0), 0)
        server.createContext("/$fileName") { exchange ->
            exchange.sendResponseHeaders(200, spec.size.toLong())
            exchange.responseBody.write(spec)
            exchange.close()
        }
        server.start()
        specServers += server
        return "http://${server.address.hostString}:${server.address.port}/$fileName"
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