@echo off
rem Builds MaxLogic.Vcl.Tests with Delphi 13 through DelphiAIKit (DAK) and runs it.
rem DAK reports a failed build, failed tests, or a run without tests as a non-zero exit code.
rem Arguments are passed to "DelphiAIKit test", for example --run MaxLogic.Vcl.ImageCollectionTransfer.Tests.
rem DAK is found as DAK_EXE, then on PATH, then at F:\projects\MaxLogic\DelphiAIKit\bin\DelphiAIKit.exe.
setlocal
set "MAXLOGIC_MADEXCEPT_AI=1"

set "DAK="
if defined DAK_EXE (
  if not exist "%DAK_EXE%" (
    echo ERROR: DAK_EXE points to a missing file: %DAK_EXE%
    exit /b 2
  )
  set "DAK=%DAK_EXE%"
)
if not defined DAK for /f "delims=" %%I in ('where DelphiAIKit.exe 2^>nul') do if not defined DAK set "DAK=%%I"
if not defined DAK if exist "F:\projects\MaxLogic\DelphiAIKit\bin\DelphiAIKit.exe" set "DAK=F:\projects\MaxLogic\DelphiAIKit\bin\DelphiAIKit.exe"
if not defined DAK (
  echo ERROR: DelphiAIKit.exe not found. Set DAK_EXE to its full path or add it to PATH.
  exit /b 2
)

pushd "%~dp0"
"%DAK%" test --project "%~dp0MaxLogic.Vcl.Tests.dproj" --delphi 37.0 --platform Win32 --config Debug --format text %*
set "EXITCODE=%ERRORLEVEL%"
popd
exit /b %EXITCODE%
