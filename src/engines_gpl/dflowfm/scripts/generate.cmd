set SAVEDIR=%CD%
cd ..\packages\dflowfm_lib\include\
uv run generate-bmi --fortranfiles-dir=..\..\..\scripts\fortranfiles.txt --template-dir=..\..\dflowfm_lib\templates\ --verbose
cd %SAVEDIR%
