unit MaxLogic.MachineFingerprint.Tests;

interface

uses
  System.SysUtils,
  DUnitX.TestFramework,
  MaxLogic.MachineFingerprint;

type
  [TestFixture]
  TMachineFingerprintTests = class
  private
    function RawTable(const aStructures: TBytes): TBytes;
    function Uuid(const aBytes: array of Byte): TBytes;
    function SampleUuid: TBytes;
  public
    [Test] procedure FindsUuidAfterAStructureWithStrings;
    [Test] procedure FindsUuidAfterAStructureWithoutStrings;
    [Test] procedure MissingSystemStructureGivesNoUuid;
    [Test] procedure TruncatedStructureGivesNoUuid;
    [Test] procedure ShortSystemStructureGivesNoUuid;
    [Test] procedure RealUuidIsNoPlaceholder;
    [Test] procedure RepeatedBytesArePlaceholders;
    [Test] procedure SequentialBytesArePlaceholders;
    [Test] procedure PrintableTextIsAPlaceholder;
    [Test] procedure KnownVendorPlaceholderIsRecognizedInBothByteOrders;
    [Test] procedure WrongLengthIsAPlaceholder;
    [Test] procedure LiveSmbiosUuidIsStableAndNoPlaceholder;
    [Test] procedure LiveWindowsMachineGuidIsReadInEveryProcess;
  end;

implementation

const
  cSampleUuid: array[0..15] of Byte =
    ($06, $EC, $A2, $E6, $1B, $7C, $3D, $11, $9A, $40, $00, $D8, $61, $5C, $F2, $93);

function TMachineFingerprintTests.Uuid(const aBytes: array of Byte): TBytes;
var
  i: Integer;
begin
  SetLength(Result, Length(aBytes));
  for i := 0 to High(aBytes) do
    Result[i] := aBytes[i];
end;

function TMachineFingerprintTests.SampleUuid: TBytes;
begin
  Result := Uuid(cSampleUuid);
end;

function TMachineFingerprintTests.RawTable(const aStructures: TBytes): TBytes;
var
  lLength: Integer;
begin
  // RawSMBIOSData header: calling method, major, minor, DMI revision, table length (little endian)
  lLength := Length(aStructures);
  Result := [0, 3, 4, 0, Byte(lLength), Byte(lLength shr 8), 0, 0] + aStructures;
end;

function SystemStructure(const aUuid: TBytes): TBytes;
begin
  // type 1, length $1B, handle, four string indexes, UUID, wake-up type, two string indexes
  Result := [1, $1B, $01, $00, 1, 2, 0, 0] + aUuid + [6, 0, 0] + TEncoding.ANSI.GetBytes('Maker') + [0]
    + TEncoding.ANSI.GetBytes('Board') + [0, 0];
end;

procedure TMachineFingerprintTests.FindsUuidAfterAStructureWithStrings;
var
  lBios: TBytes;
  lFound: TBytes;
begin
  // type 0 (BIOS) with two strings; one string contains bytes that look like a type-1 header
  lBios := [0, $12, $00, $00, 1, 2, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]
    + TEncoding.ANSI.GetBytes('Vendor') + [0, 1, $1B, 0] + TEncoding.ANSI.GetBytes('x') + [0, 0];
  Assert.IsTrue(TryFindSmbiosSystemUuid(RawTable(lBios + SystemStructure(SampleUuid)), lFound));
  Assert.AreEqual(16, Length(lFound));
  Assert.IsTrue(CompareMem(@lFound[0], @cSampleUuid[0], 16));
end;

procedure TMachineFingerprintTests.FindsUuidAfterAStructureWithoutStrings;
var
  lFound: TBytes;
begin
  // a structure without strings ends with two NUL bytes right after its formatted area
  Assert.IsTrue(TryFindSmbiosSystemUuid(RawTable([32, 4, 0, 0, 0, 0] + SystemStructure(SampleUuid)), lFound));
  Assert.IsTrue(CompareMem(@lFound[0], @cSampleUuid[0], 16));
end;

procedure TMachineFingerprintTests.MissingSystemStructureGivesNoUuid;
var
  lFound: TBytes;
begin
  Assert.IsFalse(TryFindSmbiosSystemUuid(RawTable([32, 4, 0, 0, 0, 0, 127, 4, 0, 0, 0, 0]), lFound));
  Assert.AreEqual(0, Length(lFound));
  Assert.IsFalse(TryFindSmbiosSystemUuid([1, 2, 3], lFound));
end;

procedure TMachineFingerprintTests.TruncatedStructureGivesNoUuid;
var
  lStructure: TBytes;
  lFound: TBytes;
begin
  lStructure := SystemStructure(SampleUuid);
  SetLength(lStructure, 20);
  Assert.IsFalse(TryFindSmbiosSystemUuid(RawTable(lStructure), lFound));
end;

procedure TMachineFingerprintTests.ShortSystemStructureGivesNoUuid;
var
  lFound: TBytes;
begin
  // SMBIOS 2.0 type-1 structures end before the UUID field
  Assert.IsFalse(TryFindSmbiosSystemUuid(RawTable([1, 8, 1, 0, 0, 0, 0, 0, 0, 0]), lFound));
end;

procedure TMachineFingerprintTests.RealUuidIsNoPlaceholder;
begin
  Assert.IsFalse(IsPlaceholderSmbiosUuid(SampleUuid));
end;

procedure TMachineFingerprintTests.RepeatedBytesArePlaceholders;
begin
  Assert.IsTrue(IsPlaceholderSmbiosUuid(Uuid([0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0])));
  Assert.IsTrue(IsPlaceholderSmbiosUuid(Uuid([$FF, $FF, $FF, $FF, $FF, $FF, $FF, $FF, $FF, $FF, $FF, $FF, $FF, $FF, $FF, $FF])));
  Assert.IsTrue(IsPlaceholderSmbiosUuid(Uuid([$11, $11, $11, $11, $11, $11, $11, $11, $11, $11, $11, $11, $11, $11, $11, $11])));
end;

procedure TMachineFingerprintTests.SequentialBytesArePlaceholders;
begin
  Assert.IsTrue(IsPlaceholderSmbiosUuid(Uuid([0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15])));
  Assert.IsTrue(IsPlaceholderSmbiosUuid(Uuid([16, 15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1])));
end;

procedure TMachineFingerprintTests.PrintableTextIsAPlaceholder;
begin
  Assert.IsTrue(IsPlaceholderSmbiosUuid(TEncoding.ANSI.GetBytes('To be filled by.')));
end;

procedure TMachineFingerprintTests.KnownVendorPlaceholderIsRecognizedInBothByteOrders;
begin
  // 03000200-0400-0500-0006-000700080009 as stored, and with the first three fields byte-swapped
  Assert.IsTrue(IsPlaceholderSmbiosUuid(Uuid([$03, $00, $02, $00, $04, $00, $05, $00, $00, $06, $00, $07, $00, $08, $00, $09])));
  Assert.IsTrue(IsPlaceholderSmbiosUuid(Uuid([$00, $02, $00, $03, $00, $04, $00, $05, $00, $06, $00, $07, $00, $08, $00, $09])));
end;

procedure TMachineFingerprintTests.WrongLengthIsAPlaceholder;
begin
  Assert.IsTrue(IsPlaceholderSmbiosUuid(nil));
  Assert.IsTrue(IsPlaceholderSmbiosUuid(Copy(SampleUuid, 0, 15)));
end;

procedure TMachineFingerprintTests.LiveSmbiosUuidIsStableAndNoPlaceholder;
var
  lFirst, lSecond: TBytes;
begin
  // Machines without a usable firmware UUID report False; we only check consistency there.
  if not TryGetSmbiosSystemUuid(lFirst) then
  begin
    Assert.AreEqual(0, Length(lFirst));
    Exit;
  end;
  Assert.AreEqual(16, Length(lFirst));
  Assert.IsFalse(IsPlaceholderSmbiosUuid(lFirst));
  Assert.IsTrue(TryGetSmbiosSystemUuid(lSecond));
  Assert.IsTrue(CompareMem(@lFirst[0], @lSecond[0], 16));
end;

procedure TMachineFingerprintTests.LiveWindowsMachineGuidIsReadInEveryProcess;
var
  lGuid: string;
begin
  // The test runner is a 32-bit process; it must still see the 64-bit view.
  Assert.IsTrue(TryGetWindowsMachineGuid(lGuid));
  Assert.AreEqual(36, Length(lGuid));
  Assert.AreEqual(LowerCase(lGuid), lGuid);
end;

initialization
  TDUnitX.RegisterTestFixture(TMachineFingerprintTests);

end.
