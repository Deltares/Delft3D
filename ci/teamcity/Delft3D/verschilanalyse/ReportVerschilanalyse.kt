package Delft3D.verschilanalyse

import jetbrains.buildServer.configs.kotlin.*
import jetbrains.buildServer.configs.kotlin.buildSteps.*
import jetbrains.buildServer.configs.kotlin.buildFeatures.*
import Delft3D.template.*
import java.io.File

object ReportVerschilanalyse: BuildType({
    name = "Report"
    description = "Report verschilanalyse results and send email."
    maxRunningBuilds = 1

    artifactRules = """
        current_logs.zip
        reference_logs.zip
        verschillen.zip
        summaries
    """.trimIndent()

    params {
        param("current_prefix", "output/weekly/development")
        param("reference_prefix", "output/release/2025.01")
        param("send_email", "true")
        param("docker_image", "containers.deltares.nl/delft3d-dev/delft3d-python:alma8-python3.14")
        param("deps_installed", "false")  // Keeps track of whether or not the python depencencies have been installed.

        param("env.TEAMCITY_SERVER_URL", DslContext.serverUrl.replace(Regex("/+$"), ""))
        param("env.EMAIL_SERVER", "smtp.directory.intra")
        param("env.EMAIL_PORT", "25")
        param("env.EMAIL_FROM", "black-ops@deltares.nl")
        param("env.EMAIL_TO", "dflowfm-verschilanalyse@deltares.nl")
    }

    vcs {
        root(DslContext.settingsRoot)
        cleanCheckout = true
    }

    steps {
        script {
            name = "Download logs and verschillentool output"
            val script = File(DslContext.baseDir, "verschilanalyse/scripts/download_reports.sh")
            scriptContent = Util.readScript(script)
            dockerImage = "containers.deltares.nl/docker-proxy/amazon/aws-cli:2.32.14"
            dockerImagePlatform = ScriptBuildStep.ImagePlatform.Linux
            dockerRunParameters = """
                --rm
                --entrypoint=/bin/bash
                -e AWS_ACCESS_KEY_ID="%env.AWS_ACCESS_KEY_ID%"
                -e AWS_SECRET_ACCESS_KEY="%env.AWS_SECRET_ACCESS_KEY%"
                -e AWS_CA_BUNDLE="/etc/pki/tls/cert.pem" 
            """.trimIndent()
        }
        script {
            name = "Unzip logs and verschillentool output"
            val script = File(DslContext.baseDir, "verschilanalyse/scripts/unzip_reports.sh")
            scriptContent = Util.readScript(script)
        }
        script {
            name = "Install dependencies"
            scriptContent = """
                #!/usr/bin/env bash
                set -eo pipefail

                uv sync --locked --project ci/python --extra verschilanalyse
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
        script {
            name = "Generate summaries"
            scriptContent = """
                #!/usr/bin/env bash
                set -eo pipefail

                uv run --no-sync --project ci/python python -m ci_tools.verschilanalyse.generate_summaries \
                    --current-log-dir=current_logs \
                    --reference-log-dir=reference_logs \
                    --verschillen-dir=verschillen \
                    --output-dir=summaries \
                    --s3-current-prefix=s3://devops-test-verschilanalyse/%current_prefix% \
                    --s3-reference-prefix=s3://devops-test-verschilanalyse/%reference_prefix% \
                    --report-build-url=%env.TEAMCITY_SERVER_URL%/buildConfiguration/%system.teamcity.buildType.id%/%teamcity.build.id% \
                    --artifact-base-url=%env.TEAMCITY_SERVER_URL%/repository/download/%system.teamcity.buildType.id%/%teamcity.build.id%:id
            """.trimIndent()
            dockerImage = "%docker_image%"
            dockerImagePlatform = ScriptBuildStep.ImagePlatform.Linux
        }
        // This step reuses the virtual environment that "Install dependencies" created in ci/python/.venv.
        // It runs when an earlier step failed, but only if the dependencies were installed.
        script {
            name = "Send email"
            executionMode = BuildStep.ExecutionMode.RUN_ON_FAILURE
            conditions {
                equals("send_email", "true")
                equals("deps_installed", "true")
            }
            scriptContent = """
                #!/usr/bin/env bash
                uv run --no-sync --project ci/python python -m ci_tools.verschilanalyse.send_verschilanalyse_email \
                    --email-server=%env.EMAIL_SERVER% \
                    --email-port=%env.EMAIL_PORT% \
                    --email-from=%env.EMAIL_FROM% \
                    --email-to=%env.EMAIL_TO% \
                    --email-content=summaries/email_content.html \
                    --attachment=summaries/verschillentool_summary.xlsx
            """.trimIndent()
            dockerImage = "%docker_image%"
            dockerImagePlatform = ScriptBuildStep.ImagePlatform.Linux
        }
    }

    dependencies {
        snapshot(StartVerschilanalyse) {}
    }

    features {
        perfmon {}
        swabra {}
        dockerRegistryConnections {
            loginToRegistry = on {
                dockerRegistryId = "DOCKER_REGISTRY_DELFT3D"
            }
        }
        xmlReport {
            reportType = XmlReport.XmlReportType.JUNIT
            rules = """
                +:summaries/verschilanalyse_junit.xml
            """.trimIndent()
        }
    }

    requirements {
        contains("teamcity.agent.jvm.os.name", "Linux")
    }
})
