@echo off
rem Regenerates the C++/Tree data binding code in ..\src\dataBinding from the schemas in this folder.
rem Requires the CodeSynthesis XSD compiler, version 4.2.0, matching the codesynthesis-xsd Conan package:
rem   https://www.codesynthesis.com/products/xsd/download.xhtml
rem Set XSD to the full path of xsd.exe, or put xsd.exe on the PATH.
setlocal
if "%XSD%"=="" set XSD=xsd
pushd "%~dp0"
echo Creating xsd-cxx and xsd-hxx in directory src\dataBinding for schemas in xsd/
set OPTIONS=cxx-tree --std c++11 --type-naming ucc --function-naming java --char-type char --char-encoding lcp --generate-doxygen --output-dir ../src/dataBinding
"%XSD%" %OPTIONS% --generate-serialization ./rtcSharedTypes.xsd || goto :error
"%XSD%" %OPTIONS% --generate-serialization ./rtcDataConfig.xsd || goto :error
"%XSD%" %OPTIONS% --generate-serialization ./rtcObjectiveConfig.xsd || goto :error
"%XSD%" %OPTIONS% --generate-serialization ./rtcRuntimeConfig.xsd || goto :error
"%XSD%" %OPTIONS% --generate-serialization ./rtcToolsConfig.xsd || goto :error
"%XSD%" %OPTIONS%                          ./pi_sharedtypes.xsd || goto :error
"%XSD%" %OPTIONS% --generate-serialization ./pi_diag.xsd || goto :error
"%XSD%" %OPTIONS% --generate-serialization ./pi_modelparameters.xsd || goto :error
"%XSD%" %OPTIONS% --generate-serialization ./pi_run.xsd || goto :error
"%XSD%" %OPTIONS% --generate-serialization ./pi_state.xsd || goto :error
"%XSD%" %OPTIONS%                          ./pi_timeseries.xsd || goto :error
"%XSD%" %OPTIONS% --generate-serialization --namespace-map http://www.openda.org=openda ./treeVector.xsd || goto :error
popd
exit /b 0

:error
popd
exit /b 1
