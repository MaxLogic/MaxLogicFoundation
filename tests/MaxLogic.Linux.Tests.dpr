program MaxLogicLinuxTests;

{$APPTYPE CONSOLE}
{$STRONGLINKTYPES ON}

uses
  System.IOUtils,
  System.SysUtils,
  DUnitX.TestFramework,
  DUnitX.Loggers.Console,
  DUnitX.Loggers.Xml.NUnit,
  MaxLogic.DotEnv.Tests in 'unit\MaxLogic.DotEnv.Tests.pas',
  maxlogic.DotEnv in '..\maxlogic.DotEnv.pas',
  MaxLogic.FreedMemoryWriteDetector in 'unit\MaxLogic.FreedMemoryWriteDetector.pas',
  MaxLogic.RichIniFile in '..\MaxLogic.RichIniFile.pas',
  MaxLogic.RichIniFile.Utf8 in '..\MaxLogic.RichIniFile.Utf8.pas',
  MaxLogic.RichIniFiles.Tests in 'unit\MaxLogic.RichIniFiles.Tests.pas',
  MaxLogic.RichIniFile.Utf8.Tests in 'unit\MaxLogic.RichIniFile.Utf8.Tests.pas',
  MaxLogic.StrUtils in '..\MaxLogic.StrUtils.pas',
  MaxLogic.StrUtils.Tests in 'unit\MaxLogic.StrUtils.Tests.pas';

var
  Runner: ITestRunner;
  Results: IRunResults;
  Logger: ITestLogger;
  XMLLogger: ITestLogger;
begin
  ReportMemoryLeaksOnShutdown := True;
  try
    TDUnitX.CheckCommandLine;
    Runner := TDUnitX.CreateRunner;
    Runner.UseRTTI := True;
    Runner.FailsOnNoAsserts := False;

    Logger := TDUnitXConsoleLogger.Create(True);
    Runner.AddLogger(Logger);

    XMLLogger := TDUnitXXMLNUnitFileLogger.Create(
      TPath.Combine(ExtractFilePath(ParamStr(0)), 'dunitx-linux-results.xml'));
    Runner.AddLogger(XMLLogger);

    Results := Runner.Execute;
    if not Results.AllPassed then
      System.ExitCode := 1
    else
      System.ExitCode := 0;
  except
    on E: Exception do
    begin
      Writeln(E.ClassName, ': ', E.Message);
      System.ExitCode := 1;
    end;
  end;
end.
