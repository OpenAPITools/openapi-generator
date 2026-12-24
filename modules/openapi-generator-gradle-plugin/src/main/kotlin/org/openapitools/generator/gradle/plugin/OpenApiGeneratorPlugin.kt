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

package org.openapitools.generator.gradle.plugin

import org.gradle.api.Plugin
import org.gradle.api.Project
import org.openapitools.generator.gradle.plugin.extensions.OpenApiGeneratorGenerateExtension
import org.openapitools.generator.gradle.plugin.extensions.OpenApiGeneratorGeneratorsExtension
import org.openapitools.generator.gradle.plugin.extensions.OpenApiGeneratorMetaExtension
import org.openapitools.generator.gradle.plugin.extensions.OpenApiGeneratorValidateExtension
import org.openapitools.generator.gradle.plugin.tasks.GenerateTask
import org.openapitools.generator.gradle.plugin.tasks.GeneratorsTask
import org.openapitools.generator.gradle.plugin.tasks.MetaTask
import org.openapitools.generator.gradle.plugin.tasks.ValidateTask

/**
 * A plugin providing common Open API Generator use cases.
 *
 * @author Jim Schubert
 */
@Suppress("unused")
class OpenApiGeneratorPlugin : Plugin<Project> {
    override fun apply(project: Project) {
        project.run {
            val meta = extensions.create(
                "openApiMeta",
                OpenApiGeneratorMetaExtension::class.java,
                project
            )

            val validate = extensions.create(
                "openApiValidate",
                OpenApiGeneratorValidateExtension::class.java,
                project
            )

            val generate = extensions.create(
                "openApiGenerate",
                OpenApiGeneratorGenerateExtension::class.java,
                project
            )

            val generators = extensions.create(
                "openApiGenerators",
                OpenApiGeneratorGeneratorsExtension::class.java,
                project
            )

            generate.outputDir.convention(layout.buildDirectory.dir("generate-resources/main"))

            // A dependency configuration users can add custom classes to (e.g. a jar containing a
            // custom NORMALIZER_CLASS) so they are forwarded to the code generation worker's
            // classpath, in both "process" and "classloader" workerIsolation modes. Not consumed or
            // published; only resolved by this plugin.
            val generatorExtraClasspath = configurations.create("openApiGeneratorExtra").apply {
                isCanBeConsumed = false
                isCanBeResolved = true
                description = "Additional classpath entries (e.g. custom NORMALIZER_CLASS jars) " +
                    "forwarded to the openApiGenerate worker in both process and classloader isolation."
            }

            tasks.apply {
                register("openApiGenerators", GeneratorsTask::class.java).configure { task ->
                    task.apply {
                        group = pluginGroup
                        description = "Lists generators available via Open API Generators."
                        include.set(generators.include)
                    }
                }

                register("openApiMeta", MetaTask::class.java).configure { task ->
                    task.apply {
                        group = pluginGroup
                        description = "Generates a new generator to be consumed via Open API Generator."

                        generatorName.set(meta.generatorName)
                        packageName.set(meta.packageName)
                        outputFolder.set(meta.outputFolder)
                    }
                }

                register("openApiValidate", ValidateTask::class.java).configure { task ->
                    task.apply {
                        group = pluginGroup
                        description = "Validates an Open API 2.0 or 3.x specification document."

                        inputSpec.set(validate.inputSpec)
                        remoteInputSpec.set(validate.remoteInputSpec)
                        recommend.set(validate.recommend)
                        treatWarningsAsErrors.set(validate.treatWarningsAsErrors)
                    }
                }

                register("openApiGenerate", GenerateTask::class.java).configure { task ->
                task.apply {
                    group = pluginGroup
                    description =
                        "Generate code via Open API Tools Generator for Open API 2.0 or 3.x specification documents."

                    verbose.set(generate.verbose)
                    quiet.set(generate.quiet)
                    validateSpec.set(generate.validateSpec)
                    generatorName.set(generate.generatorName)
                    outputDir.set(generate.outputDir)
                    inputSpec.set(generate.inputSpec)
                    inputSpecRootDirectory.set(generate.inputSpecRootDirectory)
                    inputSpecRootDirectorySkipMerge.set(generate.inputSpecRootDirectorySkipMerge)
                    inputSpecFiles.from(generate.inputSpecFiles)
                    schemaLocation.set(generate.schemaLocation)
                    schemaLocations.from(generate.schemaLocations)
                    mergedFileOutputDir.set(generate.mergedFileOutputDir)
                    mergedFileName.set(generate.mergedFileName)
                    mergedFileInfoName.set(generate.mergedFileInfoName)
                    mergedFileInfoDescription.set(generate.mergedFileInfoDescription)
                    mergedFileInfoVersion.set(generate.mergedFileInfoVersion)
                    mergeMode.set(generate.mergeMode)
                    mergeConflictStrategy.set(generate.mergeConflictStrategy)
                    remoteInputSpec.set(generate.remoteInputSpec)
                    templateDir.set(generate.templateDir)
                    templateResourcePath.set(generate.templateResourcePath)
                    auth.set(generate.auth)
                    globalProperties.set(generate.globalProperties)
                    configFile.set(generate.configFile)
                    skipOverwrite.set(generate.skipOverwrite)
                    packageName.set(generate.packageName)
                    apiPackage.set(generate.apiPackage)
                    modelPackage.set(generate.modelPackage)
                    modelNamePrefix.set(generate.modelNamePrefix)
                    modelNameSuffix.set(generate.modelNameSuffix)
                    apiNameSuffix.set(generate.apiNameSuffix)
                    instantiationTypes.set(generate.instantiationTypes)
                    typeMappings.set(generate.typeMappings)
                    additionalProperties.set(generate.additionalProperties)
                    serverVariables.set(generate.serverVariables)
                    languageSpecificPrimitives.set(generate.languageSpecificPrimitives)
                    openapiGeneratorIgnoreList.set(generate.openapiGeneratorIgnoreList)
                    importMappings.set(generate.importMappings)
                    schemaMappings.set(generate.schemaMappings)
                    inlineSchemaNameMappings.set(generate.inlineSchemaNameMappings)
                    inlineSchemaOptions.set(generate.inlineSchemaOptions)
                    nameMappings.set(generate.nameMappings)
                    modelNameMappings.set(generate.modelNameMappings)
                    parameterNameMappings.set(generate.parameterNameMappings)
                    enumNameMappings.set(generate.enumNameMappings)
                    operationIdNameMappings.set(generate.operationIdNameMappings)
                    openapiNormalizer.set(generate.openapiNormalizer)
                    invokerPackage.set(generate.invokerPackage)
                    groupId.set(generate.groupId)
                    id.set(generate.id)
                    version.set(generate.version)
                    library.set(generate.library)
                    gitHost.set(generate.gitHost)
                    gitUserId.set(generate.gitUserId)
                    gitRepoId.set(generate.gitRepoId)
                    releaseNote.set(generate.releaseNote)
                    httpUserAgent.set(generate.httpUserAgent)
                    reservedWordsMappings.set(generate.reservedWordsMappings)
                    ignoreFileOverride.set(generate.ignoreFileOverride)
                    removeOperationIdPrefix.set(generate.removeOperationIdPrefix)
                    skipOperationExample.set(generate.skipOperationExample)
                    apiFilesConstrainedTo.set(generate.apiFilesConstrainedTo)
                    modelFilesConstrainedTo.set(generate.modelFilesConstrainedTo)
                    supportingFilesConstrainedTo.set(generate.supportingFilesConstrainedTo)
                    generateModelTests.set(generate.generateModelTests)
                    generateModelDocumentation.set(generate.generateModelDocumentation)
                    generateApiTests.set(generate.generateApiTests)
                    generateApiDocumentation.set(generate.generateApiDocumentation)
                    configOptions.set(generate.configOptions)
                    logToStderr.set(generate.logToStderr)
                    enablePostProcessFile.set(generate.enablePostProcessFile)
                    skipValidateSpec.set(generate.skipValidateSpec)
                    generateAliasAsModel.set(generate.generateAliasAsModel)
                    engine.set(generate.engine)
                    cleanupOutput.set(generate.cleanupOutput)
                    dryRun.set(generate.dryRun)
                    strictSpec.set(generate.strictSpec)
                    minimalUpdate.set(generate.minimalUpdate)
                    generateRecursiveDependentModels.set(generate.generateRecursiveDependentModels)
                    workerIsolation.set(generate.workerIsolation)
                    maxWorkerHeapSize.set(generate.maxWorkerHeapSize)

                    generatorClasspath.from(generatorExtraClasspath)
                    generatorClasspath.from(generate.generatorClasspath)
                    }   
                }
            }
        }
    }

    companion object {
        const val pluginGroup = "OpenAPI Tools"
    }
}


