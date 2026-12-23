package Delft3D.verschilanalyse

import java.io.File
import jetbrains.buildServer.configs.kotlin.*
import jetbrains.buildServer.configs.kotlin.buildSteps.*
import jetbrains.buildServer.configs.kotlin.buildFeatures.*

import Delft3D.verschilanalyse.ReportVerschilanalyse


object StartVerschilanalyse : BuildType({
    name = "Submit"
    description = "Submit verschilanalyse models to H7."
    maxRunningBuilds = 1

    vcs {
        root(DslContext.settingsRoot)
        cleanCheckout = true
    }

    params {
        text("harbor_webhook.image.tag", "development", display = ParameterDisplay.PROMPT)
        param("va_harbor_protocol", "docker")
        param("docker_image", "containers.deltares.nl/delft3d-dev/delft3d-python:alma8-python3.14")
        text(
            "harbor_webhook.image.url", 
            sequenceOf(
                "containers.deltares.nl",
                DslContext.getParameter("va_harbor_project"),
                "${DslContext.getParameter("va_harbor_repository")}:development"
            ).joinToString(separator="/"),
            display = ParameterDisplay.PROMPT
        ) 
        text("reference_prefix", "output/release/2025.01", display = ParameterDisplay.PROMPT)
        checkbox(
            "use_latest_weekly_reference_output",
            "true",
            display = ParameterDisplay.PROMPT,
            label = "Use latest weekly reference output",
            description = "Use the output of the latest successful weekly verschilanalyse as a reference for this verschilanalyse.",
            checked = "true", 
            unchecked = "false",
        )
        text("current_prefix", "output/weekly/development", display = ParameterDisplay.PROMPT)
        text("models_path", "input_2d3d", display = ParameterDisplay.PROMPT)
        text("model_filter", "", display = ParameterDisplay.PROMPT)
        text("json_configs_path", "config_2d3d", display = ParameterDisplay.PROMPT)
        checkbox(
            "run_models",
            "true",
            display = ParameterDisplay.PROMPT,
            label = "Run models on H7",
            description = "Run models on Slurm before running Verschillentool. Disable to reuse existing output at current_prefix.",
            checked = "true",
            unchecked = "false",
        )
        checkbox(
            "send_email",
            "true",
            display = ParameterDisplay.PROMPT,
            label = "Send email report",
            description = "Send email with verschilanalyse results after completion.",
            checked = "true", 
            unchecked = "false",
        )
    }

    triggers {
        if (DslContext.getParameter("enable_verschilanalyse_trigger").lowercase() == "true") {
            // TeamCity webhook plugin docs: https://github.com/tcplugins/tcWebHookTrigger
            // I couldn't find a webhook event payload example in the Harbor documentation,
            // but this GitHub issue comment has an example:
            // https://github.com/keel-hq/keel/issues/510#issuecomment-647014097
            trigger {
                type = "webhookBuildTrigger"
                param("webhook.build.trigger.path.mappings", """
                    name=harbor_webhook.type::path=${'$'}.type::required=true
                    name=harbor_webhook.image.digest::path=${'$'}.event_data.resources[0].digest::required=true
                    name=harbor_webhook.image.tag::path=${'$'}.event_data.resources[0].tag::required=true
                    name=harbor_webhook.image.url::path=${'$'}.event_data.resources[0].resource_url::required=true
                    name=harbor_webhook.repository::path=${'$'}.event_data.repository.name::required=true
                    name=harbor_webhook.project::path=${'$'}.event_data.repository.namespace::required=true
                """.trimIndent())
                param("webhook.build.trigger.path.filters", """
                    name=harbor_webhook.type::template=${'$'}{harbor_webhook.type}::regex=PUSH_ARTIFACT
                    name=harbor_webhook.project::template=${'$'}{harbor_webhook.project}::regex=${DslContext.getParameter("va_harbor_project")}
                    name=harbor_webhook.repository::template=${'$'}{harbor_webhook.repository}::regex=${DslContext.getParameter("va_harbor_repository")}
                    name=harbor_webhook.image.tag::template=${'$'}{harbor_webhook.image.tag}::regex=${DslContext.getParameter("va_harbor_webhook_image_tag_regex")}
                    name=current_prefix::template=output/weekly/${'$'}{harbor_webhook.image.tag}::regex=output/weekly/${DslContext.getParameter("va_harbor_webhook_image_tag_regex")}
                """.trimIndent())
                param("webhook.build.trigger.include.payload", "true")
            }
        }
    }

    steps {
        script {
            name = "Use the latest weekly verschilanalyse output as reference"
            conditions { 
                equals("use_latest_weekly_reference_output", "true")
            }
            scriptContent = """
                #!/usr/bin/env bash
                set -eo pipefail

                uv sync --locked --project ci/python --extra verschilanalyse
                uv run --no-sync --project ci/python python -m ci_tools.verschilanalyse.find_latest_weekly_output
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
        sshUpload { 
            name = "Upload bundle"
            transportProtocol = SSHUpload.TransportProtocol.SCP
            sourcePath = """
                ci/teamcity/Delft3D/verschilanalyse/bundle => bundle-%teamcity.build.id%.tar.gz
            """.trimIndent()
            targetUrl = "h7.directory.intra"
            authMethod = password {
                username = "%h7_account_username%"
                password = "%h7_account_password%"
            }
        }
        sshExec {
            name = "Schedule verschilanalyse run"
            commands = """
                set -eo pipefail

                export TEAMCITY_SERVER_URL='${DslContext.serverUrl.replace(Regex("/+$"), "")}'
                export VCS_ROOT_ID='${DslContext.settingsRoot.id}'
                export VCS_REVISION='%build.vcs.number%'
                export REPORT_BUILD_TYPE_ID='${ReportVerschilanalyse.id}'
                export START_BUILD_TYPE_ID='${StartVerschilanalyse.id}'
                export BUILD_ID='%teamcity.build.id%'
                export BRANCH_NAME='%teamcity.build.branch%'
                export SEND_EMAIL='%send_email%'
                export RUN_MODELS='%run_models%'

                # Create the builds dir if it does not exist
                builds_dir="/p/devops-dsc/verschilanalyse/builds"
                mkdir -p "${'$'}{builds_dir}"
                # remove old build directories to clear space
                find "${'$'}{builds_dir}" -mindepth 1 -maxdepth 1 -type d -mtime +7 -execdir rm -rf {} +

                # Create new build directory
                va_home="${'$'}{builds_dir}/%teamcity.build.id%"
                mkdir -p "${'$'}{va_home}"

                # Extract the bundle to the build dir
                bundle_dir="${'$'}{va_home}/bundle"
                echo "bundle dir: ${'$'}{bundle_dir}"
                rm -rf "${'$'}{bundle_dir}"
                mkdir "${'$'}{bundle_dir}"
                tar -xzvf bundle-%teamcity.build.id%.tar.gz -C "${'$'}{bundle_dir}"
                rm -f bundle-%teamcity.build.id%.tar.gz

                # start the VA
                pushd "${'$'}{bundle_dir}"
                ./start_verschilanalyse.sh \
                    --apptainer='%va_harbor_protocol%://%harbor_webhook.image.url%' \
                    --current-prefix='%current_prefix%' \
                    --reference-prefix='%reference_prefix%' \
                    --models-path='%models_path%' \
                    --model-filter='%model_filter%' \
                    --json-configs-path='%json_configs_path%' \
                    --run-models='%run_models%' \
                    --va-home="${'$'}{va_home}"
                popd
            """.trimIndent()
            targetUrl = "h7.directory.intra"
            authMethod = password {
                username = "%h7_account_username%"
                password = "%h7_account_password%"
            }
        }
    }

    features {
        swabra {}
        dockerRegistryConnections {
            loginToRegistry = on {
                dockerRegistryId = "DOCKER_REGISTRY_DELFT3D"
            }
        }
    }

    requirements {
        contains("teamcity.agent.jvm.os.name", "Linux")
    }
})
