@echo off
rem Sets DAK to the DelphiAIKit.exe the test scripts use and DAK_DELPHI to the Delphi version they build with.
rem Use it with "call" from another script and stop when it returns errorlevel 2 (DAK not found).
rem DAK is found as DAK_EXE, then on PATH, then at F:\projects\MaxLogic\DelphiAIKit\bin\DelphiAIKit.exe.
rem DAK_DELPHI defaults to 37.0 (Delphi 13); set it beforehand to build with another version.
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
if not defined DAK_DELPHI set "DAK_DELPHI=37.0"
exit /b 0
