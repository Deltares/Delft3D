#!/bin/bash
# Regenerates the C++/Tree data binding code in ../src/dataBinding from the schemas in this folder.
# Requires the CodeSynthesis XSD compiler, version 4.2.0, matching the codesynthesis-xsd Conan package:
#   https://www.codesynthesis.com/products/xsd/download.xhtml
# Set XSD to the full path of the compiler, or put xsd on the PATH.
set -eo pipefail
XSD="${XSD:-xsd}"
cd "$(dirname "$0")"
echo "Creating xsd-cxx and xsd-hxx in directory src/dataBinding for schemas in xsd/"
OPTIONS=(cxx-tree --std c++11 --type-naming ucc --function-naming java --char-type char --char-encoding lcp --generate-doxygen --output-dir ../src/dataBinding)
"$XSD" "${OPTIONS[@]}" --generate-serialization ./rtcSharedTypes.xsd
"$XSD" "${OPTIONS[@]}" --generate-serialization ./rtcDataConfig.xsd
"$XSD" "${OPTIONS[@]}" --generate-serialization ./rtcObjectiveConfig.xsd
"$XSD" "${OPTIONS[@]}" --generate-serialization ./rtcRuntimeConfig.xsd
"$XSD" "${OPTIONS[@]}" --generate-serialization ./rtcToolsConfig.xsd
"$XSD" "${OPTIONS[@]}"                          ./pi_sharedtypes.xsd
"$XSD" "${OPTIONS[@]}" --generate-serialization ./pi_diag.xsd
"$XSD" "${OPTIONS[@]}" --generate-serialization ./pi_modelparameters.xsd
"$XSD" "${OPTIONS[@]}" --generate-serialization ./pi_run.xsd
"$XSD" "${OPTIONS[@]}" --generate-serialization ./pi_state.xsd
"$XSD" "${OPTIONS[@]}"                          ./pi_timeseries.xsd
"$XSD" "${OPTIONS[@]}" --generate-serialization --namespace-map http://www.openda.org=openda ./treeVector.xsd
