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

package org.openapitools.generator.gradle.plugin.extensions

import org.gradle.api.Project
import org.gradle.api.file.ConfigurableFileCollection
import org.gradle.api.file.DirectoryProperty
import org.gradle.api.file.RegularFile
import org.gradle.api.file.RegularFileProperty
import org.openapitools.generator.gradle.plugin.utils.isRemoteUri
import java.io.File

/**
 * Gradle project level extension object definition for the `generate` task
 *
 * @author Jim Schubert
 */
open class OpenApiGeneratorGenerateExtension(private val project: Project) {
    /**
     * The verbosity of generation
     */
    val verbose = project.objects.property(Boolean::class.javaObjectTypeObjectType)

    /**
     * Whether generation should run in quiet mode.
     */
    val quiet = project.objects.property(Boolean::class.javaObjectTypeObjectType)

    /**
     * Whether an input specification should be validated upon generation.
     * Defaults to `true`.
     */
    val validateSpec = project.objects.property(Boolean::class.javaObjectTypeObjectType)

    /**
     * The name of the generator which will handle codegen. (see "openApiGenerators" task)
     */
    val generatorName = project.objects.property(String::class.java)

    /**
     * The output target directory into which code will be generated.
     */
    val outputDir: DirectoryProperty = project.objects.directoryProperty()

    /**
     * The Open API 2.0/3.x specification location.
     *
     * Be default, Gradle will treat the openApiGenerate task as up-to-date based only on this file, regardless of
     * changes to any $ref referenced files. Use the `inputSpecRootDirectory` property to have Gradle track changes to
     * an entire directory of spec files.
     */
    val inputSpec: RegularFileProperty = project.objects.fileProperty()

    /**
     * Local root folder with spec files.
     *
     * By default, a merged spec file will be generated based on the contents of the directory. To disable this, set the
     * `inputSpecRootDirectorySkipMerge` property.
     */
    val inputSpecRootDirectory: DirectoryProperty = project.objects.directoryProperty()

    /**
     * An explicit ordered list of spec files to merge.
     *
     * When set, the generator merges exactly these files in the given order, rather than scanning a
     * directory. Use with [mergeMode] and [mergeConflictStrategy]. The merged output is written to
     * [mergedFileOutputDir]. Takes precedence over [inputSpecRootDirectory] if both are set.
     */
    val inputSpecFiles: ConfigurableFileCollection = project.objects.fileCollection()

    /**
     * Optional directory containing additional schema files referenced via `$ref` in the input
     * specification, tracked for up-to-date checks.
     *
     * Declaring this directory tells Gradle to track all files inside it for up-to-date checks.
     * Without it, changes to `$ref`-referenced schemas will not trigger re-generation because
     * Gradle only watches [inputSpec] by default.
     *
     * For schemas that aren't all under one directory, use [schemaLocations] instead.
     */
    val schemaLocation: DirectoryProperty = project.objects.directoryProperty()

    /**
     * Optional collection of additional schema files/directories referenced via `$ref` in the input
     * specification, tracked for up-to-date checks.
     *
     * Unlike [schemaLocation], which only accepts a single whole directory, this accepts any
     * combination of individual files, multiple directories, or filtered file trees, e.g.:
     * ```kotlin
     * schemaLocations.from("schemas/user.yaml", "schemas/order.yaml")
     * ```
     */
    val schemaLocations: ConfigurableFileCollection = project.objects.fileCollection()

    /**
     * Directory where the merged spec file is written when [inputSpecFiles] is used.
     * Must be set when [inputSpecFiles] is non-empty.
     */
    val mergedFileOutputDir: DirectoryProperty = project.objects.directoryProperty()

    /**
     * Skip bundling all spec files into a merged spec file, if true.
     *
     * Default false.
     */
    val inputSpecRootDirectorySkipMerge = project.objects.property(Boolean::class.javaObjectType)

    /**
     * The name of the merged spec file produced when [inputSpecRootDirectory] is used.
     * Defaults to `"merged"`.
     */
    val mergedFileName = project.objects.property(String::class.java)

    /**
     * Title placed in the `info.title` field of the merged spec. Defaults to `"merged spec"`.
     * Only used when [inputSpecRootDirectory] is set.
     */
    val mergedFileInfoName = project.objects.property(String::class.java)

    /**
     * Description placed in the `info.description` field of the merged spec. Defaults to `"merged spec"`.
     * Only used when [inputSpecRootDirectory] is set.
     */
    val mergedFileInfoDescription = project.objects.property(String::class.java)

    /**
     * Version placed in the `info.version` field of the merged spec. Defaults to `"1.0.0"`.
     * Only used when [inputSpecRootDirectory] is set.
     */
    val mergedFileInfoVersion = project.objects.property(String::class.java)

    /**
     * How multiple spec files are merged. Accepted values: "REF" (default, original $ref-based
     * shallow merge, backward-compatible) or "DEEP" (full inline merge with component
     * deduplication and conflict detection).
     */
    val mergeMode = project.objects.property(String::class.java)

    /**
     * Strategy when two specs define the same component name or path+method with conflicting
     * (non-identical) definitions. Accepted values: "WARN" (default, keep first definition and
     * log a warning) or "FAIL" (throw an exception and abort the build). Only applies when
     * mergeMode is "DEEP".
     */
    val mergeConflictStrategy = project.objects.property(String::class.java)

    /**
     * The remote Open API 2.0/3.x specification URL location.
     */
    val remoteInputSpec = project.objects.property(String::class.java)

    /**
     * The template directory holding a custom template.
     */
    val templateDir: DirectoryProperty = project.objects.directoryProperty()

    /**
     * The template location (which may be a directory or a classpath location) holding custom templates.
     */
    val templateResourcePath = project.objects.property(String::class.java)

    /**
     * Adds authorization headers when fetching the OpenAPI definitions remotely.
     * Pass in a URL-encoded string of name:header with a comma separating multiple values
     */
    val auth = project.objects.property(String::class.java)

    /**
     * Sets specified global properties.
     */
    val globalProperties = project.objects.mapProperty(String::class.java, String::class.java)

    /**
     * Path to json configuration file.
     * File content should be in a json format { "optionKey":"optionValue", "optionKey1":"optionValue1"...}
     * Supported options can be different for each language. Run config-help -g {generator name} command for language specific config options.
     */
    val configFile: RegularFileProperty = project.objects.fileProperty()

    /**
     * Specifies if the existing files should be overwritten during the generation.
     */
    val skipOverwrite = project.objects.property(Boolean::class.javaObjectType)

    /**
     * Package for generated classes (where supported)
     */
    val packageName = project.objects.property(String::class.java)

    /**
     * Package for generated api classes
     */
    val apiPackage = project.objects.property(String::class.java)

    /**
     * Package for generated models
     */
    val modelPackage = project.objects.property(String::class.java)

    /**
     * Prefix that will be prepended to all model names. Default is the empty string.
     */
    val modelNamePrefix = project.objects.property(String::class.java)

    /**
     * Suffix that will be appended to all model names. Default is the empty string.
     */
    val modelNameSuffix = project.objects.property(String::class.java)

    /**
     * Suffix that will be appended to all api names. Default is the empty string.
     */
    val apiNameSuffix = project.objects.property(String::class.java)

    /**
     * Sets instantiation type mappings.
     */
    val instantiationTypes = project.objects.mapProperty(String::class.java, String::class.java)

    /**
     * Sets mappings between OpenAPI spec types and generated code types.
     */
    val typeMappings = project.objects.mapProperty(String::class.java, String::class.java)

    /**
     * Sets additional properties that can be referenced by the mustache templates.
     */
    val additionalProperties = project.objects.mapProperty(String::class.java, Any::class.java)

    /**
     * Sets server variable for server URL template substitution, in the format of name=value,name=value.
     */
    val serverVariables = project.objects.mapProperty(String::class.java, String::class.java)

    /**
     * Specifies additional language specific primitive types in the format of type1,type2,type3,type3. For example: String,boolean,Boolean,Double.
     */
    val languageSpecificPrimitives = project.objects.listProperty(String::class.java)

    /**
     * Specifies .openapi-generator-ignore list in the form of relative/path/to/file1,relative/path/to/file2. For example: README.md,pom.xml.
     */
    val openapiGeneratorIgnoreList = project.objects.listProperty(String::class.java)

    /**
     * Specifies mappings between a given class and the import that should be used for that class.
     */
    val importMappings = project.objects.mapProperty(String::class.java, String::class.java)

    /**
     * Specifies mappings between a given schema and the new one
     */
    val schemaMappings = project.objects.mapProperty(String::class.java, String::class.java)

    /**
     * Specifies mappings between an inline schema name and the new name
     */
    val inlineSchemaNameMappings = project.objects.mapProperty(String::class.java, String::class.java)

    /**
     * Key/value options controlling how inline schemas are handled during generation.
     *
     * Common keys: `RESOLVE_INLINE_ENUMS` (promote inline enums to top-level models),
     * `ARRAY_ITEMS_SUFFIX`, `MAP_ITEMS_SUFFIX`. Run `config-help -g {generatorName}` for the
     * full list of supported options.
     */
    val inlineSchemaOptions = project.objects.mapProperty(String::class.java, String::class.java)

    /**
     * Specifies mappings between a property name and the new name
     */
    val nameMappings = project.objects.mapProperty(String::class.java, String::class.java)

    /**
     * Specifies mappings between a parameter name and the new name
     */
    val parameterNameMappings = project.objects.mapProperty(String::class.java, String::class.java)

    /**
     * Specifies mappings between a model name and the new name
     */
    val modelNameMappings = project.objects.mapProperty(String::class.java, String::class.java)

    /**
     * Specifies mappings between an enum name and the new name
     */
    val enumNameMappings = project.objects.mapProperty(String::class.java, String::class.java)

    /**
     * Specifies mappings between an operation id name and the new name
     */
    val operationIdNameMappings = project.objects.mapProperty(String::class.java, String::class.java)

    /**
     * Key/value rules passed to the OpenAPI normalizer, which pre-processes the parsed spec
     * before code generation begins.
     *
     * Example rules: `REFACTOR_ALLOF_WITH_PROPERTIES_ONLY=true`,
     * `REMOVE_ANYOF_ONEOF_AND_KEEP_PROPERTIES_ONLY=true`. See the OpenAPI Generator docs for
     * the full list of normalizer rules.
     *
     * For the `NORMALIZER_CLASS` rule (a custom class extending `OpenAPINormalizer`), the class
     * must be added to the [generatorClasspath] (or the `openApiGeneratorExtra` dependency
     * configuration) so it is resolvable by the code generation worker in both `workerIsolation`
     * modes; otherwise it will fail to load with a `ClassNotFoundException`.
     */
    val openapiNormalizer = project.objects.mapProperty(String::class.java, String::class.java)

    /**
     * Root package for generated code.
     */
    val invokerPackage = project.objects.property(String::class.java)

    /**
     * GroupId in generated pom.xml/build.gradle.kts or other build script. Language-specific conversions occur in non-jvm generators.
     */
    val groupId = project.objects.property(String::class.java)

    /**
     * ArtifactId in generated pom.xml/build.gradle.kts or other build script. Language-specific conversions occur in non-jvm generators.
     */
    val id = project.objects.property(String::class.java)

    /**
     * Artifact version in generated pom.xml/build.gradle.kts or other build script. Language-specific conversions occur in non-jvm generators.
     */
    val version = project.objects.property(String::class.java)

    /**
     * Reference the library template (sub-template) of a generator.
     */
    val library = project.objects.property(String::class.java)

    /**
     * Git host, e.g. gitlab.com.
     */
    val gitHost = project.objects.property(String::class.java)

    /**
     * Git user ID, e.g. openapitools.
     */
    val gitUserId = project.objects.property(String::class.java)

    /**
     * Git repo ID, e.g. openapi-generator.
     */
    val gitRepoId = project.objects.property(String::class.java)

    /**
     * Release note, default to 'Minor update'.
     */
    val releaseNote = project.objects.property(String::class.java)

    /**
     * HTTP user agent, e.g. codegen_csharp_api_client, default to 'OpenAPI-Generator/{packageVersion}/{language}'
     */
    val httpUserAgent = project.objects.property(String::class.java)

    /**
     * Specifies how a reserved name should be escaped to. Otherwise, the default _<name> is used.
     */
    val reservedWordsMappings = project.objects.mapProperty(String::class.java, String::class.java)

    /**
     * Specifies an override location for the .openapi-generator-ignore file. Most useful on initial generation.
     */
    val ignoreFileOverride: RegularFileProperty = project.objects.fileProperty()

    /**
     * Remove prefix of operationId, e.g. config_getId => getId
     */
    val removeOperationIdPrefix = project.objects.property(Boolean::class.javaObjectType)

    /**
     * Skip examples defined in the operation
     */
    val skipOperationExample = project.objects.property(Boolean::class.javaObjectType)

    /**
     * Defines which API-related files should be generated. This allows you to create a subset of generated files (or none at all).
     *
     * NOTE: Configuring any one of [apiFilesConstrainedTo], [modelFilesConstrainedTo], or [supportingFilesConstrainedTo] results
     *   in others being disabled. That is, OpenAPI Generator considers any one of these to define a subset of generation.
     *   For more control over generation of individual files, configure an ignore file and refer to it via [ignoreFileOverride].
     */
    val apiFilesConstrainedTo = project.objects.listProperty(String::class.java)

    /**
     * Defines which model-related files should be generated. This allows you to create a subset of generated files (or none at all).
     *
     * NOTE: Configuring any one of [apiFilesConstrainedTo], [modelFilesConstrainedTo], or [supportingFilesConstrainedTo] results
     *   in others being disabled. That is, OpenAPI Generator considers any one of these to define a subset of generation.
     *   For more control over generation of individual files, configure an ignore file and refer to it via [ignoreFileOverride].
     */
    val modelFilesConstrainedTo = project.objects.listProperty(String::class.java)

    /**
     * Defines which supporting files should be generated. This allows you to create a subset of generated files (or none at all).
     *
     * Supporting files are those related to `projects/frameworks` which may be modified
     * by consumers.
     *
     * NOTE: Configuring any one of [apiFilesConstrainedTo], [modelFilesConstrainedTo], or [supportingFilesConstrainedTo] results
     *   in others being disabled. That is, OpenAPI Generator considers any one of these to define a subset of generation.
     *   For more control over generation of individual files, configure an ignore file and refer to it via [ignoreFileOverride].
     */
    val supportingFilesConstrainedTo = project.objects.listProperty(String::class.java)

    /**
     * Defines whether model-related _test_ files should be generated.
     *
     * This option enables/disables generation of ALL model-related _test_ files.
     *
     * For more control over generation of individual files, configure an ignore file and
     * refer to it via [ignoreFileOverride].
     * Defaults to `true`.
     */
    val generateModelTests = project.objects.property(Boolean::class.javaObjectType)

    /**
     * Defines whether model-related _documentation_ files should be generated.
     *
     * This option enables/disables generation of ALL model-related _documentation_ files.
     *
     * For more control over generation of individual files, configure an ignore file and
     * refer to it via [ignoreFileOverride].
     * Defaults to `true`.
     */
    val generateModelDocumentation = project.objects.property(Boolean::class.javaObjectType)

    /**
     * Defines whether api-related _test_ files should be generated.
     *
     * This option enables/disables generation of ALL api-related _test_ files.
     *
     * For more control over generation of individual files, configure an ignore file and
     * refer to it via [ignoreFileOverride].
     * Defaults to `true`.
     */
    val generateApiTests = project.objects.property(Boolean::class.javaObjectType)

    /**
     * Defines whether api-related _documentation_ files should be generated.
     *
     * This option enables/disables generation of ALL api-related _documentation_ files.
     *
     * For more control over generation of individual files, configure an ignore file and
     * refer to it via [ignoreFileOverride].
     * Defaults to `true`.
     */
    val generateApiDocumentation = project.objects.property(Boolean::class.javaObjectType)

    /**
     * To write all log messages (not just errors) to STDERR. Defaults to `false`.
     */
    val logToStderr = project.objects.property(Boolean::class.javaObjectType)

    /**
     * To enable the file post-processing hook. This enables executing an external post-processor (usually a linter program).
     * This only enables the post-processor. To define the post-processing command, define an environment variable such as
     * LANG_POST_PROCESS_FILE (e.g. GO_POST_PROCESS_FILE, SCALA_POST_PROCESS_FILE). Please open an issue if your target
     * generator does not support this functionality.
     * Defaults to `false`.
     */
    val enablePostProcessFile = project.objects.property(Boolean::class.javaObjectType)

    /**
     * To skip spec validation. When true, we will skip the default behavior of validating a spec before generation.
     * Defaults to `false`.
     */
    val skipValidateSpec = project.objects.property(Boolean::class.javaObjectType)

    /**
     * To generate alias (array, list, map) as model. When false, top-level objects defined as array, list, or map will result in those
     * definitions generated as top-level Array-of-items, List-of-items, Map-of-items definitions.
     * When true, A model representation either containing or extending the array,list,map (depending on specific generator implementation) will be generated.
     * Defaults to `false`.
     */
    val generateAliasAsModel = project.objects.property(Boolean::class.javaObjectType)

    /**
     * A map of options specific to a generator.
     */
    val configOptions = project.objects.mapProperty(String::class.java, String::class.java)

    /**
     * Templating engine: "mustache" (default) or "handlebars" (beta)
     */
    val engine = project.objects.property(String::class.java)

    /**
     * Defines whether the output dir should be cleaned up before generating the output.
     * Defaults to `false`.
     */
    val cleanupOutput = project.objects.property(Boolean::class.javaObjectType)

    /**
     * Defines whether the generator should run in dry-run mode.
     * Defaults to `false`.
     */
    val dryRun = project.objects.property(Boolean::class.javaObjectType)

    /**
     * When `true`, applies strict validation against the OpenAPI specification, failing on any deviation.
     * When not set, any value from [configFile] is used; the generator's own default is `false`.
     */
    val strictSpec = project.objects.property(Boolean::class.javaObjectType)

    /**
     * When `true`, only writes output files that have changed relative to an existing generated output.
     * Reduces unnecessary file churn in version control.
     * When not set, any value from [configFile] is used; the generator's own default is `false`.
     */
    val minimalUpdate = project.objects.property(Boolean::class.javaObjectType)

    /**
     * When `true`, recursively generates all models that the selected models depend on,
     * even if those dependent models were not explicitly listed for generation.
     * Only relevant when [modelFilesConstrainedTo] is configured.
     * When not set, any value from [configFile] is used; the generator's own default is `false`.
     */
    val generateRecursiveDependentModels = project.objects.property(Boolean::class.javaObjectType)

    /**
     * Controls how the code generation worker is isolated from the Gradle daemon.
     *
     * - "classloader" (default): runs inside the Gradle daemon JVM with a separate ClassLoader. No process
     *   startup overhead, but generator classes accumulate in daemon Metaspace. Suitable for projects
     *   with very few generation tasks.
     *
     * - "process": runs in a separate JVM. Metaspace is isolated from the daemon and freed
     *   when the worker exits. Gradle reuses the worker process across tasks that share the same
     *   classpath, so the JVM startup cost is typically paid only once per parallel slot.
     *   Best for projects with many generation tasks.
     */
    val workerIsolation = project.objects.property(String::class.java)

    /**
     * Maximum heap size for the worker process when [workerIsolation] is "process" (e.g. "512m", "1g").
     * Has no effect when [workerIsolation] is "classloader".
     * When not set, the JVM uses ergonomic defaults (typically based on available system memory).
     * Only set this if you hit OutOfMemoryError during generation of unusually large specs.
     */
    val maxWorkerHeapSize = project.objects.property(String::class.java)

    /**
     * Additional classpath entries (jars, class directories, project outputs) made visible to the
     * code generation worker in *both* [workerIsolation] modes (`process` and `classloader`).
     *
     * This is the mechanism by which custom classes referenced by name in generator options -
     * most notably a custom `NORMALIZER_CLASS` in [openapiNormalizer] - are resolved: such classes
     * are not on the plugin's own runtime classpath, so without contributing them here the worker
     * (particularly under `process` isolation, which runs in an isolated JVM) cannot load them.
     *
     * For the common case of depending on a published artifact or another project's output, prefer
     * adding a dependency to the `openApiGeneratorExtra` configuration created by this plugin, e.g.:
     * ```kotlin
     * dependencies {
     *     openApiGeneratorExtra("com.acme:my-normalizer:1.0.0")
     *     openApiGeneratorExtra(project(":my-normalizer-module"))
     * }
     * ```
     * Entries resolved from `openApiGeneratorExtra` are always included automatically; this
     * property is an additional, lower-level escape hatch for ad hoc files or directories, e.g.:
     * ```kotlin
     * openApiGenerate {
     *     generatorClasspath.from(files("libs/my-normalizer.jar"))
     * }
     * ```
     */
    val generatorClasspath: ConfigurableFileCollection = project.objects.fileCollection()

    init {
        applyDefaults()
    }

    @Suppress("MemberVisibilityCanBePrivate")
    fun applyDefaults() {
        releaseNote.convention("Minor update")
        inputSpecRootDirectorySkipMerge.convention(false)
        mergedFileName.convention("merged")
        mergeMode.convention("REF")
        mergeConflictStrategy.convention("WARN")
        modelNamePrefix.convention("")
        modelNameSuffix.convention("")
        apiNameSuffix.convention("")
        generateModelTests.convention(true)
        generateModelDocumentation.convention(true)
        generateApiTests.convention(true)
        generateApiDocumentation.convention(true)
        configOptions.convention(mapOf())
        validateSpec.convention(true)
        quiet.convention(false)
        logToStderr.convention(false)
        enablePostProcessFile.convention(false)
        skipValidateSpec.convention(false)
        generateAliasAsModel.convention(false)
        cleanupOutput.convention(false)
        dryRun.convention(false)
        mergedFileInfoName.convention("merged spec")
        mergedFileInfoDescription.convention("merged spec")
        mergedFileInfoVersion.convention("1.0.0")
        // No convention for strictSpec/minimalUpdate/generateRecursiveDependentModels:
        // the worker uses orNull?.let to skip calling the configurator when these are unset,
        // allowing config-file values to win. A convention(false) would make orNull always
        // return false and unconditionally override any config-file setting.
    }

    // ========================================================================
    // Backwards-compatibility bridge setters for Groovy DSL
    // These allow Groovy users to use assignment syntax: inputSpec = "path"
    // For Kotlin DSL, use the extension functions below instead.
    // ========================================================================

    /** Backwards-compatibility bridge for outputDir */
    fun setOutputDir(path: String) {
        outputDir.set(project.layout.projectDirectory.dir(path))
    }

    /** Backwards-compatibility bridge for inputSpec */
    fun setInputSpec(path: String) {
        if (path.isRemoteUri()) {
            remoteInputSpec.set(path)
            inputSpec.set(null as RegularFile?)  // Clear local file to prevent conflicts
        } else {
            inputSpec.set(project.layout.projectDirectory.file(path))
            remoteInputSpec.set(null as String?)  // Clear remote URL to prevent conflicts
        }
    }

    /** Backwards-compatibility bridge for inputSpecRootDirectory */
    fun setInputSpecRootDirectory(path: String) {
        inputSpecRootDirectory.set(project.layout.projectDirectory.dir(path))
    }

    /** Backwards-compatibility bridge for templateDir */
    fun setTemplateDir(path: String) {
        templateDir.set(project.layout.projectDirectory.dir(path))
    }

    /** Backwards-compatibility bridge for configFile */
    fun setConfigFile(path: String) {
        configFile.set(project.layout.projectDirectory.file(path))
    }

    /** Backwards-compatibility bridge for ignoreFileOverride */
    fun setIgnoreFileOverride(path: String) {
        ignoreFileOverride.set(project.layout.projectDirectory.file(path))
    }

    /** Backwards-compatibility bridge for schemaLocation */
    fun setSchemaLocation(path: String) {
        schemaLocation.set(project.layout.projectDirectory.dir(path))
    }

    /**
     * Groovy-compatible helper for schemaLocations.
     *
     * [schemaLocations] is a [ConfigurableFileCollection], which does not support Groovy `=`
     * assignment (it isn't a [org.gradle.api.provider.Property]). Use this method instead:
     * ```groovy
     * setSchemaLocationsAsStrings("schemas/user.yaml", "schemas/order.yaml")
     * ```
     */
    fun setSchemaLocationsAsStrings(vararg paths: String) {
        schemaLocations.setFrom(paths.map { project.layout.projectDirectory.asFile.resolve(it) })
    }

    // ========================================================================
    // Kotlin DSL extension functions for property setters
    // These allow Kotlin DSL users to call .set(String) on file/directory properties
    // ========================================================================

    /**
     * Extension function to allow setting inputSpec with a String path in Kotlin DSL.
     * Example: inputSpec.set("$rootDir/api.yaml")
     */
    fun RegularFileProperty.set(path: String) {
        if (this === inputSpec) {
            setInputSpec(path)
        } else if (this === configFile) {
            setConfigFile(path)
        } else if (this === ignoreFileOverride) {
            setIgnoreFileOverride(path)
        } else {
            // Fallback for any other RegularFileProperty
            this.set(project.layout.projectDirectory.file(path))
        }
    }

    /**
     * Extension function to allow setting directory properties with a String path in Kotlin DSL.
     * Example: outputDir.set("$buildDir/generated")
     */
    fun DirectoryProperty.set(path: String) {
        if (this === outputDir) {
            setOutputDir(path)
        } else if (this === inputSpecRootDirectory) {
            setInputSpecRootDirectory(path)
        } else if (this === templateDir) {
            setTemplateDir(path)
        } else if (this === schemaLocation) {
            setSchemaLocation(path)
        } else {
            // Fallback for any other DirectoryProperty
            this.set(project.layout.projectDirectory.dir(path))
        }
    }
}