@echo off
rem Builds the test suite (Win32 Debug) and nothing else; run the exe from
rem ..\build\Win32\Debug\ afterwards. Override the Delphi installation root
rem with VITTIX_DELPHI_ROOT if your studio version differs from the default
rem (Delphi 13 Florence = 37.0).
if "%VITTIX_DELPHI_ROOT%"=="" set "VITTIX_DELPHI_ROOT=C:\Program Files (x86)\Embarcadero\Studio\37.0"
call "%VITTIX_DELPHI_ROOT%\bin\rsvars.bat" >nul 2>&1
cd /d "%~dp0"
msbuild VittixDBGridTests.dproj /p:Config=Debug /p:Platform=Win32 /v:minimal /nologo
if errorlevel 1 exit /b %ERRORLEVEL%
echo.
echo Test executable: %~dp0..\build\Win32\Debug\VittixDBGridTests.exe
exit /b 0
