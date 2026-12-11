package Delft3D.windows

import jetbrains.buildServer.configs.kotlin.*
import jetbrains.buildServer.configs.kotlin.buildFeatures.*
import jetbrains.buildServer.configs.kotlin.buildSteps.*
import jetbrains.buildServer.configs.kotlin.triggers.*
import jetbrains.buildServer.configs.kotlin.triggers.schedule
import Delft3D.template.*
import Delft3D.step.*

object WindowsBuildEnvironment : BuildType({

    id("WindowsBuildEnvironmentI24")
    description = "Images used to compile Delft3D on Windows."

    templates(
        TemplateMergeRequest,
        TemplatePublishStatus,
        TemplateMonitorPerformance,
        TemplateDockerRegistry,
        TemplateBuildConcurrency
    )

    name = "Build environment"
    buildNumberPattern = "%build.vcs.number%"

    params {
        param("dockerfile", "ci/dockerfiles/windows/Dockerfile-dhydro-vs2026-i26")
        param("toolchain.share", "\\\\directory.intra\\project\\d-hydro\\dsc-tools\\toolchain2026")
        param("container.tag", "vs2026-intel2026-ltsc2025")
    }

    vcs {
        root(DslContext.settingsRoot)
        cleanCheckout = true
    }

    steps {
        powerShell {
            name = "Initialize build parameters"
            platform = PowerShellStep.Platform.x64
            scriptMode = script {
                val script = File(DslContext.baseDir, "windows/scripts/buildEnvironmentSetParams.ps1")
                content = Util.readScript(script)
            }
        }
        powerShell {
            name = "Get tooling from network share"
            platform = PowerShellStep.Platform.x64
            workingDir = "ci/dockerfiles/windows"
            scriptMode = script {
                content = """
                    # Define the source directory
                    ${'$'}sourceDir = "%toolchain.share%"

                    # Get the current working directory
                    ${'$'}destinationDir = Get-Location

                    # Copy the files from the source to the destination
                    Copy-Item -Path ${'$'}sourceDir\* -Destination ${'$'}destinationDir -Recurse

                    # List all the files in the destination directory
                    Get-ChildItem -Path ${'$'}destinationDir -Recurse
                """.trimIndent()
            }
        }
        dockerCommand {
            name = "Docker build dhydro"
            commandType = build {
                source = file {
                    path = "%dockerfile%"
                }
                contextDir = "ci/dockerfiles/windows"
                platform = DockerCommandStep.ImagePlatform.Windows
                namesAndTags = """
                    containers.deltares.nl/delft3d-dev/delft3d-buildtools-windows:%container.tag%
                    containers.deltares.nl/delft3d-dev/delft3d-buildtools-windows:i26-%build.vcs.number%
                """.trimIndent()
                commandArgs = "--no-cache"
            }
        }
        dockerCommand {
            name = "Docker push"
            commandType = push {
                namesAndTags = """
                    containers.deltares.nl/delft3d-dev/delft3d-buildtools-windows:i26-%build.vcs.number%
                """.trimIndent()
            }
        }
        dockerCommand {
            name = "Docker push tag"
            enabled = DslContext.getParameter("enable_environment_container_publishing").lowercase() == "true"
            commandType = push {
                namesAndTags = """
                    containers.deltares.nl/delft3d-dev/delft3d-buildtools-windows:%container.tag%
                """.trimIndent()
            }
            conditions {
                equals("teamcity.build.branch.is_default", "true")
            }
        }
    }

    triggers {
        vcs {
            triggerRules = """
                +:ci/dockerfiles/windows/Dockerfile-dhydro-vs2026-i26
                +:ci/dockerfiles/windows/set-env.cmd
                +:ci/teamcity/Delft3D/windows/buildEnvironment.kt
            """.trimIndent()
            branchFilter = "+:<default>".trimIndent()
        }
        schedule {
            schedulingPolicy = weekly {
                dayOfWeek = ScheduleTrigger.DAY.Sunday
                hour = 10
                minute = 0
            }
            branchFilter = "+:<default>"
            triggerBuild = always()
            withPendingChangesOnly = false
        }
    }

    failureConditions {
        executionTimeoutMin = 360
    }
})
