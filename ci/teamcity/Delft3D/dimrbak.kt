import jetbrains.buildServer.configs.kotlin.*
import jetbrains.buildServer.configs.kotlin.buildSteps.*
import jetbrains.buildServer.configs.kotlin.buildFeatures.*

import Delft3D.template.*
import PublishToGui

object DIMRbak : BuildType({

    templates(
        TemplateMonitorPerformance,
        TemplateDockerRegistry,
        TemplateBuildConcurrency
    )

    name = "Publish DIMRset"
    description = "Distribute to P-drive, publish release notes, and prepare the DIMRset email."
    buildNumberPattern = "%build.vcs.number%"
    maxRunningBuilds = 1

    features {
        approval {
            approvalRules = "group:DIMR_BAKKERS:1"
        }
    }

    artifactRules = """
        +:ci/python/ci_tools/dimrset_delivery/output/*.html
        +:ci/python/ci_tools/dimrset_delivery/output/*.txt
        +:ci/python/*.xlsx
        +:ci/python/*.txt
    """.trimIndent()

    vcs {
        root(DslContext.settingsRoot)
        branchFilter = """
            +:<default>
            +:main
            +:all/release/*
        """.trimIndent()
    }

    if (DslContext.getParameter("enable_release_publisher").lowercase() == "true") {
        dependencies {
            dependency(PublishToGui) {
                snapshot {
                    onDependencyFailure = FailureAction.FAIL_TO_START
                    onDependencyCancel = FailureAction.CANCEL
                }
            }
        }
    }

    requirements {
        contains("teamcity.agent.jvm.os.name", "Linux")
    }

    params {
        text("release_version", "2.29.xx",
            label = "Release version",
            description = "e.g. '2.29.03' or '2025.02'",
            display = ParameterDisplay.PROMPT)
        param("DIMRset_ver", "%release_version%")
        param("dimrbakker_username", DslContext.getParameter("dimrbakker_username"))
        password("dimrbakker_password", DslContext.getParameter("dimrbakker_password"))
        password("dimrbakker_jira_pat", DslContext.getParameter("dimrbakker_jira_pat"))
        param("dry_run", if (DslContext.getParameter("enable_dimrbak").lowercase() == "true") "" else "--dry-run")
        param("docker_image", "containers.deltares.nl/delft3d-dev/delft3d-python:alma8-python3.14")
        param("deps_installed", "false")  // Keeps track of whether or not the python depencencies have been installed.
    }

    steps {
        // Creates ci/python/.venv, which the following steps reuse through `uv run --no-sync`.
        script {
            name = "Install dependencies"
            dockerImage = "%docker_image%"
            dockerImagePlatform = ScriptBuildStep.ImagePlatform.Linux
            dockerPull = true
            dockerRunParameters = """
                --mount type=volume,source=uv-cache-python-ci-tools,destination=/root/.cache/uv
                --env UV_LINK_MODE=copy
                --rm
            """.trimIndent()
            workingDir = "ci/python"
            scriptContent = """
                #!/usr/bin/env bash
                set -eo pipefail

                uv sync --locked --extra dimrset_delivery
                echo "##teamcity[setParameter name='deps_installed' value='true']"
            """.trimIndent()
        }
        // The steps below all use ExecutionMode.ALWAYS so the pipeline continues even if an earlier step fails,
        // but only run if the dependencies were installed.
        script {
            name = "Assert access rights"
            conditions { equals("deps_installed", "true") }
            dockerImage = "%docker_image%"
            dockerImagePlatform = ScriptBuildStep.ImagePlatform.Linux
            workingDir = "ci/python"
            scriptContent = """
                #!/usr/bin/env bash
                uv run --no-sync python -m ci_tools.dimrset_delivery.assert_preconditions %dry_run% \
                    --build_id '%teamcity.build.id%' \
                    --teamcity-username '%dimrbakker_username%' \
                    --teamcity-password '%dimrbakker_password%' \
                    --jira-PAT '%dimrbakker_jira_pat%' \
                    --ssh-username '%dimrbakker_username%' \
                    --ssh-password '%dimrbakker_password%' \
                    --git-username 'deltares-service-account' \
                    --git-PAT '%github_deltares-service-account_access_token%'
            """.trimIndent()
            executionMode = BuildStep.ExecutionMode.ALWAYS
        }
        script {
            name = "Download artifacts from TeamCity and deliver on file share using H7"
            conditions { equals("deps_installed", "true") }
            dockerImage = "%docker_image%"
            dockerImagePlatform = ScriptBuildStep.ImagePlatform.Linux
            workingDir = "ci/python"
            scriptContent = """
                #!/usr/bin/env bash
                uv run --no-sync python -m ci_tools.dimrset_delivery.download_and_install_artifacts %dry_run% \
                    --build_id '%teamcity.build.id%' \
                    --teamcity-username '%dimrbakker_username%' \
                    --teamcity-password '%dimrbakker_password%' \
                    --ssh-username '%dimrbakker_username%' \
                    --ssh-password '%dimrbakker_password%'
            """.trimIndent()
            executionMode = BuildStep.ExecutionMode.ALWAYS
        }
        script {
            name = "Generate test report summary"
            conditions { equals("deps_installed", "true") }
            dockerImage = "%docker_image%"
            dockerImagePlatform = ScriptBuildStep.ImagePlatform.Linux
            workingDir = "ci/python"
            scriptContent = """
                #!/usr/bin/env bash
                uv run --no-sync python -m ci_tools.dimrset_delivery.teamcity_test_results %dry_run% \
                    --build_id '%teamcity.build.id%' \
                    --teamcity-username '%dimrbakker_username%' \
                    --teamcity-password '%dimrbakker_password%'
            """.trimIndent()
            executionMode = BuildStep.ExecutionMode.ALWAYS
        }
        script {
            name = "Update Excel sheet"
            conditions { equals("deps_installed", "true") }
            dockerImage = "%docker_image%"
            dockerImagePlatform = ScriptBuildStep.ImagePlatform.Linux
            workingDir = "ci/python"
            scriptContent = """
                #!/usr/bin/env bash
                uv run --no-sync python -m ci_tools.dimrset_delivery.update_excel_sheet %dry_run% \
                    --build_id '%teamcity.build.id%' \
                    --teamcity-username '%dimrbakker_username%' \
                    --teamcity-password '%dimrbakker_password%' \
                    --ssh-username '%dimrbakker_username%' \
                    --ssh-password '%dimrbakker_password%'
            """.trimIndent()
            executionMode = BuildStep.ExecutionMode.ALWAYS
        }
        script {
            name = "Prepare email template"
            conditions { equals("deps_installed", "true") }
            dockerImage = "%docker_image%"
            dockerImagePlatform = ScriptBuildStep.ImagePlatform.Linux
            workingDir = "ci/python"
            scriptContent = """
                #!/usr/bin/env bash
                uv run --no-sync python -m ci_tools.dimrset_delivery.prepare_email %dry_run% \
                    --build_id '%teamcity.build.id%' \
                    --teamcity-username '%dimrbakker_username%' \
                    --teamcity-password '%dimrbakker_password%'
            """.trimIndent()
            executionMode = BuildStep.ExecutionMode.ALWAYS
        }
        script {
            name = "Generate DIMRset release notes"
            conditions { equals("deps_installed", "true") }
            dockerImage = "%docker_image%"
            dockerImagePlatform = ScriptBuildStep.ImagePlatform.Linux
            workingDir = "ci/python"
            scriptContent = """
                #!/usr/bin/env bash
                uv run --no-sync python -m ci_tools.dimrset_delivery.publish_release_changelog %dry_run% \
                    --build_id '%teamcity.build.id%' \
                    --jira-PAT '%dimrbakker_jira_pat%' \
                    --git-username 'deltares-service-account' \
                    --git-PAT '%github_deltares-service-account_access_token%' \
                    --ssh-username '%dimrbakker_username%' \
                    --ssh-password '%dimrbakker_password%'
            """.trimIndent()
            executionMode = BuildStep.ExecutionMode.ALWAYS
        }
    }
})
