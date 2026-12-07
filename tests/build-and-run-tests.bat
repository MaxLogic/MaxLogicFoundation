@echo off
rem Builds the madExcept crash fixture, then builds and runs MaxLogic.Tests and MaxLogic.Vcl.Tests
rem (Debug, Win32) with Delphi 13 through DelphiAIKit (DAK). Each step runs only if the previous one passed.
rem find-dak.bat explains how DAK and the Delphi version are chosen.
setlocal
set "MAXLOGIC_MADEXCEPT_AI=1"
call "%~dp0find-dak.bat"
if errorlevel 1 exit /b 2

"%DAK%" build --project "%~dp0fixtures\MaxLogic.MadExcept.AiRunner.CrashFixture.dproj" --delphi %DAK_DELPHI% --platform Win32 --config Debug --format text
if errorlevel 1 exit /b %ERRORLEVEL%

"%DAK%" test --project "%~dp0MaxLogic.Tests.dproj" --delphi %DAK_DELPHI% --platform Win32 --config Debug --format text
if errorlevel 1 exit /b %ERRORLEVEL%

call "%~dp0build-and-run-vcl-tests.bat"
exit /b %ERRORLEVEL%
