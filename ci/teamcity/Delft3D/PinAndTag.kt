import jetbrains.buildServer.configs.kotlin.*
import jetbrains.buildServer.configs.kotlin.buildSteps.*
import jetbrains.buildServer.configs.kotlin.buildFeatures.*
import jetbrains.buildServer.configs.kotlin.triggers.finishBuildTrigger

import Delft3D.template.*

object PinAndTag : BuildType({

    templates(
        TemplateMonitorPerformance,
        TemplateDockerRegistry,
        TemplateBuildConcurrency
    )

    name = "Pin and tag"
    description = "Pin and tag all builds in the chain."
    buildNumberPattern = "%build.vcs.number%"
    maxRunningBuilds = 1

    val branchFilters = """
        +:<default>
        +:main
        +:all/release/*
    """.trimIndent()

    vcs {
        root(DslContext.settingsRoot)
        branchFilter = branchFilters
    }

    requirements {
        contains("teamcity.agent.jvm.os.name", "Linux")
    }

    params {
        param("docker_image", "containers.deltares.nl/delft3d-dev/delft3d-python:alma8-python3.14")
        param("deps_installed", "false")  // Keeps track of whether or not the python depencencies have been installed.
        param("release_version", "%dep.${Publish.id}.release_version%")
        param("DIMRset_ver", "%dep.${Publish.id}.release_version%")
        param("dimrbakker_username", DslContext.getParameter("dimrbakker_username"))
        password("dimrbakker_password", DslContext.getParameter("dimrbakker_password"))
        password("dimrbakker_jira_pat", DslContext.getParameter("dimrbakker_jira_pat"))
        param("dry_run", if (DslContext.getParameter("enable_pin_and_tag").lowercase() == "true") "" else "--dry-run")
    }

    steps {
        // Creates ci/python/.venv, which the following steps reuse through `uv run --no-sync`.
        script {
            name = "Install dependencies"
            workingDir = "ci/python"
            scriptContent = """
                #!/usr/bin/env bash
                set -eo pipefail

                uv sync --locked --extra dimrset_delivery
                echo "##teamcity[setParameter name='deps_installed' value='true']"
            """.trimIndent()
            dockerImage = "%docker_image%"
            dockerImagePlatform = ScriptBuildStep.ImagePlatform.Linux
            dockerPull = true
            dockerRunParameters = """
                --mount type=volume,source=uv-cache-python-ci-tools,destination=/root/.cache/uv
                --env UV_LINK_MODE=copy
                --rm
            """.trimIndent()
        }
        // The steps below use ExecutionMode.ALWAYS so the pipeline continues even if an earlier step fails,
        // but only run if the dependencies were installed.
        script {
            name = "Pin and tag TeamCity builds"
            conditions { equals("deps_installed", "true") }
            workingDir = "ci/python"
            scriptContent = """
                #!/usr/bin/env bash
                uv run --no-sync python -m ci_tools.dimrset_delivery.pin_and_tag_builds %dry_run% \
                    --build_id '%teamcity.build.id%' \
                    --teamcity-username '%dimrbakker_username%' \
                    --teamcity-password '%dimrbakker_password%'
            """.trimIndent()
            dockerImage = "%docker_image%"
            dockerImagePlatform = ScriptBuildStep.ImagePlatform.Linux
            executionMode = BuildStep.ExecutionMode.ALWAYS
        }
        script {
            name = "Tag DIMRset release in Git"
            conditions { equals("deps_installed", "true") }
            workingDir = "ci/python"
            scriptContent = """
                #!/usr/bin/env bash
                uv run --no-sync python -m ci_tools.dimrset_delivery.git_tagging %dry_run% \
                    --build_id '%teamcity.build.id%' \
                    --teamcity-username '%dimrbakker_username%' \
                    --teamcity-password '%dimrbakker_password%' \
                    --git-username 'deltares-service-account' \
                    --git-PAT '%github_deltares-service-account_access_token%'
            """.trimIndent()
            dockerImage = "%docker_image%"
            dockerImagePlatform = ScriptBuildStep.ImagePlatform.Linux
            executionMode = BuildStep.ExecutionMode.ALWAYS
        }
    }
    dependencies {
        dependency(Publish) {
            snapshot {
                onDependencyFailure = FailureAction.FAIL_TO_START
                onDependencyCancel = FailureAction.CANCEL
            }
        }
    }
    if (DslContext.getParameter("enable_release_publisher").lowercase() == "true") {
        triggers {
            finishBuildTrigger {
                buildType = "Delft3D_Publish"
                successfulOnly = true
                branchFilter = branchFilters
            }
        }
    }   
})
