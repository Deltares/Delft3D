package Delft3D.linux

import jetbrains.buildServer.configs.kotlin.*
import jetbrains.buildServer.configs.kotlin.buildFeatures.*
import jetbrains.buildServer.configs.kotlin.buildSteps.*
import jetbrains.buildServer.configs.kotlin.failureConditions.*
import jetbrains.buildServer.configs.kotlin.triggers.*
import Delft3D.template.*
import Delft3D.step.*
import Delft3D.linux.containers.*

object LinuxConanPackages : BuildType({

    description = "Build Conan packages and push them to Nexus."

    templates(
        TemplateLinuxAgent,
        TemplateMergeRequest,
        TemplatePublishStatus,
        TemplateMonitorPerformance,
        TemplateFailureCondition,
        TemplateDockerRegistry,
        TemplateBuildConcurrency
    )

    name = "Conan packages"
    buildNumberPattern = "%build.vcs.number%"
    allowExternalStatus = true

    params {
        param("reverse.dep.${LinuxBuildTools.id}.intel_oneapi_version", "2026")
        param("nexus_conan_username", DslContext.getParameter("nexus_conan_username"))
        password("nexus_conan_password", DslContext.getParameter("nexus_conan_password"))
        param("conan_build_option", "--build-missing")
        param("env.CONAN_HOME", "/conan-cache")
    }

    vcs {
        root(DslContext.settingsRoot)
        cleanCheckout = true
        checkoutDir = "ossbuild-lnx64"
    }

    steps {
        script {
            name = "Build and upload all packages"
            scriptContent = """
                #!/usr/bin/env bash
                source /etc/bashrc
                set -eo pipefail

                uv sync
                uv run run-conan initialize deltares --ci
                uv run conan remote disable deltares-conan-center-proxy
                uv run run-conan install %conan_build_option% --ci --output-folder build
                uv run run-conan upload --remote=delft3d-conan-dev --ci
            """.trimIndent()
            dockerImage = "%dep.${LinuxBuildTools.id}.harbor_repo%:%dep.${LinuxBuildTools.id}.env.IMAGE_TAG%"
            dockerImagePlatform = ScriptBuildStep.ImagePlatform.Linux
            dockerRunParameters = """
                --rm
                --mount type=volume,source=uv-cache-build-tools,target=/uv-cache
                --env UV_PROJECT=tools/build-tools
                --env UV_LOCKED=1
                --env UV_CACHE_DIR=/uv-cache
                --env UV_LINK_MODE=copy
                --env CONAN_LOGIN_USERNAME_DELFT3D_CONAN_DEV=%nexus_conan_username%
                --env CONAN_PASSWORD_DELFT3D_CONAN_DEV=%nexus_conan_password%
            """.trimIndent()
            dockerPull = true
        }
    }

    triggers {
        schedule {
            schedulingPolicy = weekly {
                dayOfWeek = ScheduleTrigger.DAY.Thursday
                hour = 0
                minute = 0
            }
            branchFilter = "+:<default>"
            triggerBuild = always()
            withPendingChangesOnly = false
            buildParams {
                param("conan_build_option", "--rebuild-packages")
            }
        }
    }

    failureConditions {
        executionTimeoutMin = 600
    }

    dependencies {
        dependency(LinuxBuildTools) {
            snapshot {
                onDependencyFailure = FailureAction.FAIL_TO_START
                onDependencyCancel = FailureAction.CANCEL
            }
        }
    }
})
