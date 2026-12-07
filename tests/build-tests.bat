@echo off
rem Builds the madExcept crash fixture, MaxLogic.Tests and MaxLogic.Vcl.Tests (Debug, Win32) with Delphi 13
rem through DelphiAIKit (DAK), without running them. Stops at the first failed build.
rem find-dak.bat explains how DAK and the Delphi version are chosen.
setlocal
call "%~dp0find-dak.bat"
if errorlevel 1 exit /b 2

"%DAK%" build --project "%~dp0fixtures\MaxLogic.MadExcept.AiRunner.CrashFixture.dproj" --delphi %DAK_DELPHI% --platform Win32 --config Debug --format text
if errorlevel 1 exit /b %ERRORLEVEL%

"%DAK%" build --project "%~dp0MaxLogic.Tests.dproj" --delphi %DAK_DELPHI% --platform Win32 --config Debug --format text
if errorlevel 1 exit /b %ERRORLEVEL%

"%DAK%" build --project "%~dp0MaxLogic.Vcl.Tests.dproj" --delphi %DAK_DELPHI% --platform Win32 --config Debug --format text
exit /b %ERRORLEVEL%
