program ImageListConverter;

{ Converts design-time TImageList components in text DFM/PAS pairs into TImageCollection + TVirtualImageList, and
  optionally TBitBtn/TSpeedButton glyphs into a TVirtualImageList per form and TImage pictures into TVirtualImage
  controls over a TImageCollection per form.
  Dry run by default; see ..\..\readme.ImageListConverter.md. }

{$APPTYPE CONSOLE}

uses
  System.Classes,
  System.IOUtils,
  System.StrUtils,
  System.SysUtils,
  MaxLogic.Vcl.ImageListConverter in '..\..\MaxLogic.Vcl.ImageListConverter.pas';

{$R *.res}

const
  cExitOk = 0;
  cExitErrors = 1;
  cExitUsage = 2;

procedure PrintUsage;
begin
  Writeln('Usage: ImageListConverter [options] <folder-or-file> [<folder-or-file> ...]');
  Writeln;
  Writeln('Scans text .dfm files (recursively for folders) and their .pas units and converts every');
  Writeln('TImageList that is safe to convert into a TVirtualImageList (same name) plus a TImageCollection.');
  Writeln('Without --apply nothing is written (dry run); every convertible list is still verified in memory.');
  Writeln;
  Writeln('Options:');
  Writeln('  --apply                write the converted DFM/PAS pairs (all-or-nothing per pair)');
  Writeln('  --backup               with --apply: keep <file>.ilconv.bak copies of the originals');
  Writeln('  --report <file>        write a report; .json gives JSON, anything else Markdown');
  Writeln('  --include <mask>       only convert DFMs matching the mask (repeatable, ";" separates masks)');
  Writeln('  --exclude <mask>       never convert DFMs matching the mask (repeatable, ";" separates masks)');
  Writeln('  --allow-unknown-refs   convert lists referenced by unknown/third-party properties (reported)');
  Writeln('  --glyphs               also move TBitBtn/TSpeedButton glyphs into a TVirtualImageList per form');
  Writeln('  --images               also turn TImage pictures into TVirtualImage controls over a TImageCollection');
  Writeln('  --no-imagelists        do not convert TImageList components (use with --glyphs or --images)');
  Writeln('  --force-glyph <Form.Button>  convert a reviewed button despite code uses (repeatable, ";" separates)');
  Writeln('  --force-image <Form.Image>   convert a reviewed image despite code uses (repeatable, ";" separates)');
  Writeln('  --help                 show this help');
  Writeln;
  Writeln('Exit codes: 0 = no errors, 1 = conversion or verification errors, 2 = usage or fatal error.');
end;

procedure AddMasks(var aMasks: TArray<string>; const aValue: string);
begin
  for var lMask in aValue.Split([';'], TStringSplitOptions.ExcludeEmpty) do
    aMasks := aMasks + [Trim(lMask)];
end;

function Run: Integer;
var
  lOptions: TImageListConverterOptions;
  lConverter: TImageListConverter;
  lInputs: TStringList;
  lReportFile, lArg: string;
  lIndex: Integer;
begin
  lOptions := TImageListConverterOptions.Default;
  lReportFile := '';
  lInputs := TStringList.Create;
  try
    lIndex := 1;
    while lIndex <= ParamCount do
    begin
      lArg := ParamStr(lIndex);
      if SameText(lArg, '--help') or SameText(lArg, '-h') or SameText(lArg, '/?') then
      begin
        PrintUsage;
        Exit(cExitOk);
      end else if SameText(lArg, '--apply') then
        lOptions.Apply := True
      else if SameText(lArg, '--backup') then
        lOptions.Backup := True
      else if SameText(lArg, '--allow-unknown-refs') then
        lOptions.AllowUnknownRefs := True
      else if SameText(lArg, '--glyphs') then
        lOptions.ConvertGlyphs := True
      else if SameText(lArg, '--images') then
        lOptions.ConvertImages := True
      else if SameText(lArg, '--no-imagelists') then
        lOptions.ConvertImageLists := False
      else if SameText(lArg, '--report') or SameText(lArg, '--include') or SameText(lArg, '--exclude') or
        SameText(lArg, '--force-glyph') or SameText(lArg, '--force-image') then
      begin
        if lIndex = ParamCount then
        begin
          Writeln(ErrOutput, 'Missing value for ', lArg);
          Exit(cExitUsage);
        end;
        Inc(lIndex);
        if SameText(lArg, '--report') then
          lReportFile := ExpandFileName(ParamStr(lIndex))
        else if SameText(lArg, '--include') then
          AddMasks(lOptions.IncludeMasks, ParamStr(lIndex))
        else if SameText(lArg, '--force-glyph') then
          AddMasks(lOptions.ForceGlyphs, ParamStr(lIndex))
        else if SameText(lArg, '--force-image') then
          AddMasks(lOptions.ForceImages, ParamStr(lIndex))
        else
          AddMasks(lOptions.ExcludeMasks, ParamStr(lIndex));
      end else if StartsStr('--', lArg) then
      begin
        Writeln(ErrOutput, 'Unknown option: ', lArg);
        Exit(cExitUsage);
      end else
        lInputs.Add(lArg);
      Inc(lIndex);
    end;
    if lInputs.Count = 0 then
    begin
      PrintUsage;
      Exit(cExitUsage);
    end;
    if lOptions.Backup and not lOptions.Apply then
      Writeln('Note: --backup has no effect without --apply.');
    if not (lOptions.ConvertImageLists or lOptions.ConvertGlyphs or lOptions.ConvertImages) then
    begin
      Writeln(ErrOutput, '--no-imagelists without --glyphs or --images leaves nothing to convert.');
      Exit(cExitUsage);
    end;

    lConverter := TImageListConverter.Create(lOptions);
    try
      for var lInput in lInputs do
        lConverter.AddInput(lInput);
      lConverter.Execute;
      Write(lConverter.BuildSummaryText);
      if lReportFile <> '' then
      begin
        if SameText(ExtractFileExt(lReportFile), '.json') then
          TFile.WriteAllText(lReportFile, lConverter.BuildJsonReport, TEncoding.UTF8)
        else
          TFile.WriteAllText(lReportFile, lConverter.BuildMarkdownReport, TEncoding.UTF8);
        Writeln('Report: ', lReportFile);
      end;
      if lConverter.ErrorCount > 0 then
        Result := cExitErrors
      else
        Result := cExitOk;
    finally
      lConverter.Free;
    end;
  finally
    lInputs.Free;
  end;
end;

begin
  try
    System.ExitCode := Run;
  except
    on e: Exception do
    begin
      Writeln(ErrOutput, e.ClassName, ': ', e.Message);
      System.ExitCode := cExitUsage;
    end;
  end;
end.
