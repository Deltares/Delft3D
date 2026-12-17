#!/bin/bash
# Run D-Flow FM and D-Waves coupled through preCICE.
# Usage: run_precice.sh [install-dir]
# Environment overrides: CLEANUP_ONLY_OVERRIDE, USE_PRECICE_OVERRIDE, START_FM_OVERRIDE, START_DWAVES_OVERRIDE

cleanupOnly=${CLEANUP_ONLY_OVERRIDE:-0}
usePreCICE=${USE_PRECICE_OVERRIDE:-1}
startFM=${START_FM_OVERRIDE:-1}
startDWaves=${START_DWAVES_OVERRIDE:-1}
installDir=${1:-build_fm-suite_debug/install}

scriptdir=$(dirname "$(readlink -f "$0")")
cd "$scriptdir" || exit 1

bindir=$(readlink -f "../../../${installDir}/bin")
libdir=$(readlink -f "../../../${installDir}/lib")
export PATH=$bindir:$PATH
export LD_LIBRARY_PATH=$libdir:$LD_LIBRARY_PATH

echo "Cleaning ..."
rm -rf dflowfm/DFM_OUTPUT_FlowFM
rm -f dflowfm/FlowFM_*.mdu dflowfm/*.dia dflowfm/fort.*
rm -rf dflowfm/precice-exports
rm -f dflowfm/precice-profiling/*.txt
rm -f dwaves/*.dia
rm -rf dwaves/precice-exports
rm -f dwaves/precice-profiling/*.txt
rm -f dwaves/precice_debug_output.txt
rm -f precice_debug_output.txt
rm -f precice-profiling/*
rm -rf precice-run
echo "... Cleaning done"
if [ "$cleanupOnly" = "1" ]; then
    exit 0
fi

if [ "$usePreCICE" = "1" ]; then
    echo "Start computation using preCICE ..."
    if [ "$startDWaves" = "1" ]; then
        # The preCICE config file (../precice_config.xml) is hardcoded in wave_init_precice, so it is not passed here.
        (cd dwaves && exec "$bindir/wave" f34_precice.mdw --online=precice) &
        dwaves_pid=$!
    else
        echo "Please start D-Waves"
    fi

    if [ "$startFM" = "1" ]; then
        (cd dflowfm && exec "$bindir/run_dflowfm.sh" f34.mdu --precice:coupling=d-waves)
        dflowfm_status=$?
        if [ $dflowfm_status -ne 0 ]; then
            echo "D-Flow FM failed with exit code $dflowfm_status" >&2
            # D-Waves may still be waiting for a preCICE connection to D-Flow FM.
            [ -n "$dwaves_pid" ] && kill "$dwaves_pid" 2>/dev/null
            exit $dflowfm_status
        fi
    else
        echo "Please start D-Flow FM"
    fi

    if [ -n "$dwaves_pid" ]; then
        wait "$dwaves_pid"
        dwaves_status=$?
        if [ $dwaves_status -ne 0 ]; then
            echo "D-Waves failed with exit code $dwaves_status" >&2
            exit $dwaves_status
        fi
    fi
    echo "... Computation using preCICE done"
else
    echo "Start computation using DIMR ..."
    "$bindir/run_dimr.sh" -m dimr_config.xml
    echo "... Computation using DIMR done"
fi
