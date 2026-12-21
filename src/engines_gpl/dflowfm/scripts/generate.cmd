set SAVEDIR=%CD%
cd ..\packages\dflowfm_lib\include\
uv run --project ..\..\..\..\..\..\tools\build-tools generate-bmi --fortranfiles-dir=..\..\..\scripts\fortranfiles.txt --template-dir=..\..\dflowfm_lib\templates\ --verbose
cd %SAVEDIR%
