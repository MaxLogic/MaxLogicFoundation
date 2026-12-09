program MaxLogicVclTests;

{$APPTYPE GUI}
{$STRONGLINKTYPES ON}

uses
   madExcept,
  madLinkDisAsm,
  madListHardware,
  madListProcesses,
  madListModules,
  {$IFDEF madExcept}
  MaxLogic.MadExcept.AiRunner in '..\MaxLogic.MadExcept.AiRunner.pas',
  {$ENDIF}
  Vcl.Forms,
  System.SysUtils,
  DUnitX.TestFramework,
  DUnitX.Loggers.Xml.NUnit,
  maxAsync in '..\maxAsync.pas',
  MaxLogic.Async.Waiter.Vcl.Tests in 'unit\MaxLogic.Async.Waiter.Vcl.Tests.pas',
  MaxLogic.Vcl.HighDpi.Tests in 'unit\MaxLogic.Vcl.HighDpi.Tests.pas',
  MaxLogic.vcl.highDpi in '..\MaxLogic.vcl.highDpi.pas',
  MaxLogic.Vcl.ImageListConverter in '..\MaxLogic.Vcl.ImageListConverter.pas',
  MaxLogic.Vcl.ImageListConverter.Tests in 'unit\MaxLogic.Vcl.ImageListConverter.Tests.pas',
  MaxLogic.Vcl.UiScale in '..\MaxLogic.Vcl.UiScale.pas',
  MaxLogic.Vcl.UiScale.Tests in 'unit\MaxLogic.Vcl.UiScale.Tests.pas',
  MaxLogic.Vcl.ImageCollectionTools in '..\MaxLogic.Vcl.ImageCollectionTools.pas',
  MaxLogic.Vcl.ImageCollectionTools.Tests in 'unit\MaxLogic.Vcl.ImageCollectionTools.Tests.pas',
  MaxLogic.Vcl.ButtonImage in '..\MaxLogic.Vcl.ButtonImage.pas',
  MaxLogic.Vcl.ButtonImage.Tests in 'unit\MaxLogic.Vcl.ButtonImage.Tests.pas',
  MaxLogic.Vcl.ImageCollectionTransfer in '..\MaxLogic.Vcl.ImageCollectionTransfer.pas',
  MaxLogic.Vcl.ImageCollectionTransfer.Tests in 'unit\MaxLogic.Vcl.ImageCollectionTransfer.Tests.pas',
  MaxLogic.Vcl.ImageCollectionShare in '..\MaxLogic.Vcl.ImageCollectionShare.pas',
  MaxLogic.Vcl.ImageCollectionShare.Tests in 'unit\MaxLogic.Vcl.ImageCollectionShare.Tests.pas',
  MaxLogic.Vcl.ThemeMode in '..\MaxLogic.Vcl.ThemeMode.pas',
  MaxLogic.Vcl.ThemeMode.Tests in 'unit\MaxLogic.Vcl.ThemeMode.Tests.pas';

// The project resource carries the Common Controls 6 manifest that the image-list converter tests need.
{$R MaxLogic.Vcl.Tests.res}

var
  lRunner: ITestRunner;
  lResults: IRunResults;
  lXmlLogger: ITestLogger;
  lXmlFile: string;

begin
  ReportMemoryLeaksOnShutdown := False;
  {$IFDEF madExcept}
  MaxLogic.MadExcept.AiRunner.ConfigureMadExceptForAiRunner;
  {$ENDIF}
  Application.Initialize;
  Application.ShowMainForm := False;
  try
    TDUnitX.CheckCommandLine;
    lRunner := TDUnitX.CreateRunner;
    lRunner.UseRTTI := True;
    lRunner.FailsOnNoAsserts := False;

    // --xmlfile (as DAK passes it) wins; otherwise the report lands beside the exe
    lXmlFile := TDUnitX.Options.XMLOutputFile;
    if lXmlFile = '' then
      lXmlFile := ExtractFilePath(ParamStr(0)) + 'dunitx-vcl-results.xml';
    lXmlLogger := TDUnitXXMLNUnitFileLogger.Create(lXmlFile);
    lRunner.AddLogger(lXmlLogger);

    lResults := lRunner.Execute;
    if not lResults.AllPassed then
      System.ExitCode := 1
    else
      System.ExitCode := 0;
  except
    on lException: Exception do
    begin
      Writeln(lException.ClassName, ': ', lException.Message);
      System.ExitCode := 1;
    end;
  end;
end.
