#!/usr/bin/env bash
set -eo pipefail

# Globals to be set by parse_args
SOURCE_BRANCH=
TARGET_BRANCH=
declare -a FILTERS=()

function usage() {
	cat <<EOF
Determine (and optionally filter) all files that have been changed between the source and target revisions (typically branches).

Usage: determineChangedFileNames.sh [OPTIONS]

Options:
	--target-branch <branch_name>: required, the name or ref of the target branch you want to compare 
	--source-branch <branch_name>: required, the name or ref of the source branch to compare to target
	--filter=<pattern>: a git pathspec that files much match to be returned; can be specified multiple times to create an OR operation.  example: --filter "*.md" --filter "doc/*" will show only markdown or any changed file in the doc directory. You can also exclude globs by using the ':!pathspec'. example --filter ":!conan/**" will exclude any files in the conan directory

EOF

}

function parse_args() {
	local long_options="help,target-branch:,source-branch:,filter:"
	local parsed_options
	if ! parsed_options=$(getopt --name "$(basename "$0")" --options "" --long "${long_options}" -- "$@"); then
		printf "parse_args: failed to parse arguments.\n" >&2
		return 1
	fi
	eval set -- "${parsed_options}"

	while true; do
		case "$1" in
		--help)
			usage
			exit 0
			;;
		--source-branch)
			SOURCE_BRANCH="$2"
			shift 2
			;;
		--target-branch)
			TARGET_BRANCH="$2"
			shift 2
			;;
		--filter)
			# we don't want to add empty filters
			if [[ -n "$2" ]]; then
				FILTERS+=("$2")
			fi
			shift 2
			;;
		--)
			shift
			break
			;;
		*)
			printf "Parsing error!\n" >&2
			usage
			exit 1
			;;
		esac
	done

	# Validate required params
	if [[ -z "${SOURCE_BRANCH}" ]]; then
		printf "Source branch was not specified.\n" >&2
		usage
		exit 1
	fi

	if [[ -z "${TARGET_BRANCH}" ]]; then
		printf "Target branch was not specified.\n" >&2
		usage
		exit 1
	fi
}

function main() {
	parse_args "$@"

	if ((${#FILTERS[@]} > 0)); then
		git diff "$TARGET_BRANCH...$SOURCE_BRANCH" --name-only -- "${FILTERS[@]}"
	else
		git diff "$TARGET_BRANCH...$SOURCE_BRANCH" --name-only
	fi
}

main "$@"
