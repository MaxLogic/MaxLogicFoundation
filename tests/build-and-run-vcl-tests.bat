@echo off
rem Builds MaxLogic.Vcl.Tests (Debug, Win32) with Delphi 13 through DelphiAIKit (DAK) and runs it.
rem DAK reports a failed build, failed tests, or a run without tests as a non-zero exit code.
rem Arguments are passed to "DelphiAIKit test", for example --run MaxLogic.Vcl.ImageCollectionTransfer.Tests.
rem find-dak.bat explains how DAK and the Delphi version are chosen.
setlocal
set "MAXLOGIC_MADEXCEPT_AI=1"
call "%~dp0find-dak.bat"
if errorlevel 1 exit /b 2

"%DAK%" test --project "%~dp0MaxLogic.Vcl.Tests.dproj" --delphi %DAK_DELPHI% --platform Win32 --config Debug --format text %*
exit /b %ERRORLEVEL%
