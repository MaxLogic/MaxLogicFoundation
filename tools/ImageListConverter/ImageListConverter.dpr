program ImageListConverter;

{ Converts design-time TImageList components in text DFM/PAS pairs into TImageCollection + TVirtualImageList, and
  optionally TBitBtn/TSpeedButton glyphs into a TVirtualImageList per form and TImage pictures into TVirtualImage
  controls over a TImageCollection per form.
  --export writes the images of all TImageCollections with a manifest and a contact sheet; --import replaces mapped
  collection items with sources rendered from SVG or PNG masters. Both need sk4d.dll next to the exe.
  Dry run by default; see ..\..\readme.ImageListConverter.md. }

{$APPTYPE CONSOLE}

uses
  System.Classes,
  System.IOUtils,
  System.StrUtils,
  System.SysUtils,
  MaxLogic.Vcl.ImageListConverter in '..\..\MaxLogic.Vcl.ImageListConverter.pas',
  MaxLogic.Vcl.ImageCollectionTransfer in '..\..\MaxLogic.Vcl.ImageCollectionTransfer.pas';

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
  Writeln('  --exclude <mask>       never convert DFMs matching the mask (repeatable, ";" separates masks);');
  Writeln('                         with --export, leave them out of the export');
  Writeln('  --allow-unknown-refs   convert lists referenced by unknown/third-party properties (reported)');
  Writeln('  --glyphs               also move TBitBtn/TSpeedButton glyphs into a TVirtualImageList per form');
  Writeln('  --images               also turn TImage pictures into TVirtualImage controls over a TImageCollection');
  Writeln('  --no-imagelists        do not convert TImageList components (use with --glyphs or --images)');
  Writeln('  --force-glyph <Form.Button>  convert a reviewed button despite code uses (repeatable, ";" separates)');
  Writeln('  --force-image <Form.Image>   convert a reviewed image despite code uses (repeatable, ";" separates)');
  Writeln;
  Writeln('Collection images (instead of a conversion):');
  Writeln('  --export <dir>         write every distinct TImageCollection image as PNG plus manifest.csv to <dir>');
  Writeln('  --sheet <file>         with --export: also write the HTML contact sheet');
  Writeln('  --base <dir>           with --export: DFM paths in the manifest relative to <dir> (default: current dir)');
  Writeln('  --import <mapping.csv> replace mapped collection items with sources rendered from masters');
  Writeln('  --masters <dir>        with --import: folder of the SVG/PNG masters named in the mapping');
  Writeln('  --variant <name>       with --import: use <master>.<name>.<ext> (for example dark)');
  Writeln('  --sizes <w,w,...>      with --import: render these source widths instead of 1x..3x of the design size');
  Writeln('  --collection <name>    with --import: only map items of collections with this name (repeatable, ";")');
  Writeln('  --apply, --backup      with --import: write the DFMs (all-or-nothing per DFM), keep .icimp.bak copies');
  Writeln('  --help                 show this help');
  Writeln;
  Writeln('Exit codes: 0 = no errors, 1 = conversion or verification errors, 2 = usage or fatal error.');
end;

procedure AddMasks(var aMasks: TArray<string>; const aValue: string);
begin
  for var lMask in aValue.Split([';'], TStringSplitOptions.ExcludeEmpty) do
    aMasks := aMasks + [Trim(lMask)];
end;

// "16,20,24" -> [16, 20, 24]; False for an empty list or a value that is not a positive number
function ParseSizes(const aValue: string; var aSizes: TArray<Integer>): Boolean;
var
  lSize: Integer;
begin
  aSizes := nil;
  for var lPart in aValue.Split([',', ';'], TStringSplitOptions.ExcludeEmpty) do
  begin
    if not TryStrToInt(Trim(lPart), lSize) or (lSize <= 0) then
      Exit(False);
    aSizes := aSizes + [lSize];
  end;
  Result := Length(aSizes) > 0;
end;

function RunExport(const aOutDir, aSheet, aBase: string; const aExcludeMasks: TArray<string>;
  aInputs: TStrings): Integer;
var
  lExporter: TImageCollectionExporter;
begin
  lExporter := TImageCollectionExporter.Create(aBase);
  try
    lExporter.ExcludeMasks := aExcludeMasks;
    for var lInput in aInputs do
      lExporter.AddInput(lInput);
    lExporter.Execute;
    lExporter.WriteFiles(aOutDir);
    if aSheet <> '' then
    begin
      ForceDirectories(ExtractFilePath(aSheet));
      TFile.WriteAllText(aSheet, lExporter.BuildContactSheet('Images of the TImageCollections'), TEncoding.UTF8);
    end;
    for var lMessage in lExporter.Messages do
      Writeln(lMessage);
    Writeln(Format('%d DFMs, %d image sources, %d distinct images written to %s', [lExporter.DfmCount,
      lExporter.SourceCount, lExporter.Images.Count, aOutDir]));
    if aSheet <> '' then
      Writeln('Contact sheet: ', aSheet);
    if lExporter.ErrorCount > 0 then
      Result := cExitErrors
    else
      Result := cExitOk;
  finally
    lExporter.Free;
  end;
end;

function RunImport(const aOptions: TImageImportOptions; aInputs: TStrings): Integer;
var
  lImporter: TImageCollectionImporter;
begin
  lImporter := TImageCollectionImporter.Create(aOptions);
  try
    for var lInput in aInputs do
      lImporter.AddInput(lInput);
    lImporter.Execute;
    for var lMessage in lImporter.Messages do
      Writeln(lMessage);
    if aOptions.Apply then
      Writeln(Format('%d item(s) updated in %d DFM(s)', [lImporter.UpdatedItemCount, lImporter.ChangedFiles.Count]))
    else
      Writeln(Format('Dry run: %d item(s) in %d DFM(s) would be updated', [lImporter.UpdatedItemCount,
        lImporter.ChangedFiles.Count]));
    if lImporter.ErrorCount > 0 then
      Result := cExitErrors
    else
      Result := cExitOk;
  finally
    lImporter.Free;
  end;
end;

function Run: Integer;
var
  lOptions: TImageListConverterOptions;
  lConverter: TImageListConverter;
  lInputs: TStringList;
  lReportFile, lArg, lExportDir, lSheet, lBase: string;
  lImport: TImageImportOptions;
  lIndex: Integer;
begin
  lOptions := TImageListConverterOptions.Default;
  lImport := TImageImportOptions.Default;
  lReportFile := '';
  lExportDir := '';
  lSheet := '';
  lBase := GetCurrentDir;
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
        SameText(lArg, '--force-glyph') or SameText(lArg, '--force-image') or SameText(lArg, '--export') or
        SameText(lArg, '--sheet') or SameText(lArg, '--base') or SameText(lArg, '--import') or
        SameText(lArg, '--masters') or SameText(lArg, '--variant') or SameText(lArg, '--sizes') or
        SameText(lArg, '--collection') then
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
        else if SameText(lArg, '--export') then
          lExportDir := ExpandFileName(ParamStr(lIndex))
        else if SameText(lArg, '--sheet') then
          lSheet := ExpandFileName(ParamStr(lIndex))
        else if SameText(lArg, '--base') then
          lBase := ExpandFileName(ParamStr(lIndex))
        else if SameText(lArg, '--import') then
          lImport.MappingFile := ExpandFileName(ParamStr(lIndex))
        else if SameText(lArg, '--masters') then
          lImport.MastersDir := ExpandFileName(ParamStr(lIndex))
        else if SameText(lArg, '--variant') then
          lImport.Variant := ParamStr(lIndex)
        else if SameText(lArg, '--sizes') then
        begin
          if not ParseSizes(ParamStr(lIndex), lImport.Sizes) then
          begin
            Writeln(ErrOutput, 'Invalid --sizes value (expected positive widths such as 16,24,32): ', ParamStr(lIndex));
            Exit(cExitUsage);
          end;
        end
        else if SameText(lArg, '--collection') then
          AddMasks(lImport.Collections, ParamStr(lIndex))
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
    if (lExportDir <> '') and (lImport.MappingFile <> '') then
    begin
      Writeln(ErrOutput, '--export and --import cannot be combined.');
      Exit(cExitUsage);
    end;
    if lExportDir <> '' then
      Exit(RunExport(lExportDir, lSheet, lBase, lOptions.ExcludeMasks, lInputs));
    if lImport.MappingFile <> '' then
    begin
      if lImport.MastersDir = '' then
      begin
        Writeln(ErrOutput, '--import needs --masters <dir>.');
        Exit(cExitUsage);
      end;
      lImport.Apply := lOptions.Apply;
      lImport.Backup := lOptions.Backup;
      Exit(RunImport(lImport, lInputs));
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
