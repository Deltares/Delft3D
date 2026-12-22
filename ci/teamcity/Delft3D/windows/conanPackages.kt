package Delft3D.windows

import jetbrains.buildServer.configs.kotlin.*
import jetbrains.buildServer.configs.kotlin.buildFeatures.*
import jetbrains.buildServer.configs.kotlin.buildSteps.*
import jetbrains.buildServer.configs.kotlin.failureConditions.*
import jetbrains.buildServer.configs.kotlin.triggers.*
import Delft3D.template.*
import Delft3D.step.*

object WindowsConanPackages : BuildType({

    description = "Build Conan packages and push them to Nexus."

    templates(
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
        param("container.tag", "vs2026-intel2026-ltsc2025")
        param("nexus_conan_username", DslContext.getParameter("nexus_conan_username"))
        password("nexus_conan_password", DslContext.getParameter("nexus_conan_password"))
        param("conan_build_option", "--build-missing")
        param("env.CONAN_HOME", "C:/conan-cache")
    }

    vcs {
        root(DslContext.settingsRoot)
        cleanCheckout = true
        checkoutDir = "ossbuild-win"
    }

    steps {
        script {
            name = "Build and upload all packages"
            scriptContent = """
                call C:\set-env.cmd

                uv sync
                if %%errorlevel%% neq 0 exit /b %%errorlevel%%

                uv run run-conan initialize deltares --ci
                if %%errorlevel%% neq 0 exit /b %%errorlevel%%

                uv run conan remote disable deltares-conan-center-proxy
                if %%errorlevel%% neq 0 exit /b %%errorlevel%%

                uv run run-conan install %conan_build_option% --ci --output-folder build
                if %%errorlevel%% neq 0 exit /b %%errorlevel%%

                uv run run-conan upload --remote=delft3d-conan-dev --ci
                if %%errorlevel%% neq 0 exit /b %%errorlevel%%
            """.trimIndent()
            dockerImage = "containers.deltares.nl/delft3d-dev/delft3d-buildtools-windows:%container.tag%"
            dockerImagePlatform = ScriptBuildStep.ImagePlatform.Windows
            dockerRunParameters = """
                --memory %teamcity.agent.hardware.memorySizeMb%m
                --cpus %teamcity.agent.hardware.cpuCount%
                --mount type=volume,source=uv-cache-build-tools,target=C:/uv-cache
                --env UV_PROJECT=tools/build-tools
                --env UV_LOCKED=1
                --env UV_CACHE_DIR=C:/uv-cache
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

    requirements {
        doesNotEqual("teamcity.agent.jvm.os.name", "Windows Server 2022")
    }
})
