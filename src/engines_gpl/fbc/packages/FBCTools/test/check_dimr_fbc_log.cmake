file(MAKE_DIRECTORY "${CASE_DIR}/rtc")
file(REMOVE "${CASE_DIR}/dimr.log")
file(WRITE "${CASE_DIR}/dimr_config.xml" [=[
<dimrConfig xmlns="http://schemas.deltares.nl/dimr">
  <documentation><fileVersion>1.00</fileVersion></documentation>
  <control><start name="RTC"/></control>
  <component name="RTC">
    <library>FBCTools_BMI</library>
    <workingDir>rtc</workingDir>
    <inputFile>.</inputFile>
  </component>
</dimrConfig>
]=])

execute_process(
    COMMAND "${DIMR}" -l dimr.log dimr_config.xml
    WORKING_DIRECTORY "${CASE_DIR}"
    RESULT_VARIABLE result
    OUTPUT_VARIABLE stdout
    ERROR_VARIABLE stderr
    TIMEOUT 20
)

if(NOT result STREQUAL "1" OR NOT EXISTS "${CASE_DIR}/dimr.log")
    message(FATAL_ERROR "Expected DIMR initialization failure (exit 1), got ${result}.\n${stdout}\n${stderr}")
endif()

file(READ "${CASE_DIR}/dimr.log" log)
cmake_path(SET settings_file "${CASE_DIR}/rtc/settings.json")
cmake_path(NATIVE_PATH settings_file settings_path)
string(FIND "${log}" ">> RTC initialization failed: cannot read '${settings_path}'" diagnostic)
if(diagnostic EQUAL -1 OR "${stdout}${stderr}" MATCHES "RTC initialization failed:")
    message(FATAL_ERROR "Expected the RTC error in the DIMR log file, not stdout or stderr.\n${log}\n${stdout}\n${stderr}")
endif()
