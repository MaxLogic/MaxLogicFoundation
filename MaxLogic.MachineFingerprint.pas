unit MaxLogic.MachineFingerprint;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Hash,
  System.NetEncoding;

const
  cSmbiosUuidLength = 16;

{ Returns the best available raw machine identifier for the current OS:
  - Windows : HKLM\SOFTWARE\Microsoft\Cryptography\MachineGuid
  - Linux   : /etc/machine-id or /var/lib/dbus/machine-id
  - macOS   : IOPlatformUUID (via `ioreg`)
  - Others  : fallback based on hostname, OS version and executable path

  Deprecated: a 32-bit process on 64-bit Windows reads the 32-bit registry view,
  which has no MachineGuid, and then gets the fallback. That fallback changes with
  every Windows update and differs between executables, so it is no machine ID.
  Use TryGetSmbiosSystemUuid and TryGetWindowsMachineGuid instead. }
function GetRawMachineId: string;
  deprecated 'Unstable fallback in 32-bit processes; use TryGetSmbiosSystemUuid or TryGetWindowsMachineGuid';

{ Returns a stable, app-specific machine fingerprint:
  fingerprint = Base64URL( HMAC-SHA256( raw_machine_id, aAppKey ) )

  - aAppKey must be a non-empty secret key (same on client and server).
  - Uses UTF-8 encoding for the raw machine ID string.

  Deprecated: it hashes GetRawMachineId and inherits its unstable fallback. }
function GetMachineFingerprint(const aAppKey: TBytes): string;
  deprecated 'Unstable fallback in 32-bit processes; use TryGetSmbiosSystemUuid or TryGetWindowsMachineGuid';

{ Reads the SMBIOS system UUID (structure type 1) from the firmware table.
  aUuid receives the 16 bytes exactly as the firmware stores them, so the value
  survives Windows reinstalls and updates. Returns False when there is no
  readable SMBIOS table or the UUID is a placeholder (see IsPlaceholderSmbiosUuid).
  We never invent a fallback value. Windows only; other platforms return False. }
function TryGetSmbiosSystemUuid(out aUuid: TBytes): Boolean;

{ Finds the UUID of the first SMBIOS type-1 structure in a raw table as returned
  by GetSystemFirmwareTable('RSMB'): an 8-byte header (the table length at
  offset 4) followed by the structures. Placeholders are returned as well. }
function TryFindSmbiosSystemUuid(const aRawSmbios: TBytes; out aUuid: TBytes): Boolean;

{ True for UUIDs that firmware vendors leave unset or ship identical on many
  machines: all bytes equal, ascending or descending bytes, every byte printable
  ASCII, or the known 03000200-0400-0500-0006-000700080009 in either byte order.
  Anything that is not exactly 16 bytes long counts as a placeholder too. }
function IsPlaceholderSmbiosUuid(const aUuid: TBytes): Boolean;

{ Reads the Windows installation id (MachineGuid) from the 64-bit registry view,
  also in 32-bit processes. It changes when Windows is reinstalled. aMachineGuid
  is trimmed and lowercased. Returns False when it is missing or the platform is
  not Windows. }
function TryGetWindowsMachineGuid(out aMachineGuid: string): Boolean;

implementation

uses
  System.IOUtils,
  {$IFDEF MSWINDOWS}
  Winapi.Windows,
  System.Win.Registry,
  {$ENDIF}
  {$IFDEF LINUX}
  Posix.Unistd,
  {$ENDIF}
  {$IFDEF MACOS}
  Posix.Unistd,
  Posix.Stdlib,
  Posix.Stdio,
  {$ENDIF}
  System.StrUtils;

{$IFDEF MACOS}
type
  PFILE = Pointer; // forward alias; Posix.Stdio also defines this, but this is harmless
{$ENDIF}

function NormalizeMachineId(const aValue: string): string;
var
  lValue: string;
begin
  lValue := Trim(aValue);
  Result := LowerCase(lValue);
end;

function BuildFallbackId: string;
var
  lHost: string;
begin
  lHost := GetEnvironmentVariable('COMPUTERNAME');
  if lHost = '' then
    lHost := GetEnvironmentVariable('HOSTNAME');

  if lHost = '' then
    lHost := 'unknown-host';

  Result := Format('host=%s;os=%s;exe=%s',
    [lHost, TOSVersion.ToString, ParamStr(0)]);
end;

{$IFDEF MSWINDOWS}
function GetWindowsMachineGuid: string;
var
  lReg: TRegistry;
  lValue: string;
begin
  Result := '';
  lReg := TRegistry.Create(KEY_READ);
  try
    lReg.RootKey := HKEY_LOCAL_MACHINE;
    if lReg.OpenKeyReadOnly('SOFTWARE\Microsoft\Cryptography') then
    begin
      lValue := lReg.ReadString('MachineGuid');
      Result := Trim(lValue);
    end;
  finally
    lReg.Free;
  end;
end;
{$ENDIF}

{$IFDEF LINUX}
function GetLinuxMachineIdFromFile(const aPath: string): string;
var
  lContent: string;
begin
  Result := '';
  if not TFile.Exists(aPath) then
    Exit;

  try
    lContent := TFile.ReadAllText(aPath, TEncoding.UTF8);
  except
    Exit;
  end;

  Result := Trim(lContent);
end;

function GetLinuxMachineId: string;
var
  lId: string;
begin
  lId := GetLinuxMachineIdFromFile('/etc/machine-id');
  if lId = '' then
    lId := GetLinuxMachineIdFromFile('/var/lib/dbus/machine-id');

  Result := lId;
end;
{$ENDIF}

{$IFDEF MACOS}
function GetMacHardwareUUID: string;
const
  cCommand: AnsiString = 'ioreg -rd1 -c IOPlatformExpertDevice';
var
  lPipe: PFILE;
  lBuf: array[0..1023] of AnsiChar;
  lLine: string;
  lFound: Boolean;
  lEqPos: Integer;
  lFirstQuote: Integer;
  lSecondQuote: Integer;
begin
  Result := '';
  lPipe := popen(PAnsiChar(cCommand), PAnsiChar(AnsiString('r')));
  if lPipe = nil then
    Exit;

  lFound := False;
  lLine := '';

  try
    while fgets(@lBuf[0], SizeOf(lBuf), lPipe) <> nil do
    begin
      lLine := string(UTF8String(AnsiString(lBuf)));
      if Pos('IOPlatformUUID', lLine) > 0 then
      begin
        lFound := True;
        Break;
      end;
    end;
  finally
    pclose(lPipe);
  end;

  if not lFound then
    Exit;

  lLine := Trim(lLine);

  // expected format:
  // "IOPlatformUUID" = "XXXXXXXX-XXXX-XXXX-XXXX-XXXXXXXXXXXX"
  lEqPos := Pos('=', lLine);
  if lEqPos > 0 then
  begin
    lFirstQuote := PosEx('"', lLine, lEqPos);
    if lFirstQuote > 0 then
    begin
      Inc(lFirstQuote);
      lSecondQuote := PosEx('"', lLine, lFirstQuote);
      if (lSecondQuote > lFirstQuote) then
        Result := Copy(lLine, lFirstQuote, lSecondQuote - lFirstQuote);
    end;
  end;

  Result := Trim(Result);
end;
{$ENDIF}

function GetRawMachineId: string;
var
  lId: string;
begin
  lId := '';

  {$IFDEF MSWINDOWS}
  lId := GetWindowsMachineGuid;
  {$ENDIF}

  {$IFDEF LINUX}
  lId := GetLinuxMachineId;
  {$ENDIF}

  {$IFDEF MACOS}
  lId := GetMacHardwareUUID;
  {$ENDIF}

  if lId = '' then
    lId := BuildFallbackId;

  Result := NormalizeMachineId(lId);
end;

{$IFDEF MSWINDOWS}
function GetSystemFirmwareTable(aFirmwareTableProviderSignature, aFirmwareTableId: DWORD;
  aFirmwareTableBuffer: Pointer; aBufferSize: DWORD): UINT; stdcall;
  external kernel32 name 'GetSystemFirmwareTable';
{$ENDIF}

function TryFindSmbiosSystemUuid(const aRawSmbios: TBytes; out aUuid: TBytes): Boolean;
const
  cHeaderSize = 8;
  cSystemInformationType = 1;
  cEndOfTableType = 127;
  cUuidOffset = 8;
var
  lTableLength: Cardinal;
  lEnd: Integer;
  lPos: Integer;
  lNext: Integer;
  lLength: Integer;
begin
  Result := False;
  aUuid := nil;
  if Length(aRawSmbios) < cHeaderSize then
    Exit;

  lTableLength := Cardinal(aRawSmbios[4]) or (Cardinal(aRawSmbios[5]) shl 8)
    or (Cardinal(aRawSmbios[6]) shl 16) or (Cardinal(aRawSmbios[7]) shl 24);
  if lTableLength > Cardinal(Length(aRawSmbios) - cHeaderSize) then
    lEnd := Length(aRawSmbios)
  else
    lEnd := cHeaderSize + Integer(lTableLength);

  lPos := cHeaderSize;
  while lPos + 4 <= lEnd do
  begin
    lLength := aRawSmbios[lPos + 1];
    if (lLength < 4) or (lPos + lLength > lEnd) then
      Exit; // malformed table
    if (aRawSmbios[lPos] = cSystemInformationType) and (lLength >= cUuidOffset + cSmbiosUuidLength) then
    begin
      SetLength(aUuid, cSmbiosUuidLength);
      Move(aRawSmbios[lPos + cUuidOffset], aUuid[0], cSmbiosUuidLength);
      Exit(True);
    end;
    if aRawSmbios[lPos] = cEndOfTableType then
      Exit;

    // the formatted area is followed by its strings; the string set ends with two NUL bytes
    lNext := lPos + lLength;
    while (lNext + 1 < lEnd) and ((aRawSmbios[lNext] <> 0) or (aRawSmbios[lNext + 1] <> 0)) do
      Inc(lNext);
    lPos := lNext + 2;
  end;
end;

function IsPlaceholderSmbiosUuid(const aUuid: TBytes): Boolean;
const
  cKnownPlaceholders: array[0..1, 0..cSmbiosUuidLength - 1] of Byte = (
    ($03, $00, $02, $00, $04, $00, $05, $00, $00, $06, $00, $07, $00, $08, $00, $09),
    ($00, $02, $00, $03, $00, $04, $00, $05, $00, $06, $00, $07, $00, $08, $00, $09));
var
  i, k: Integer;
  lSame, lAscending, lDescending, lPrintable, lKnown: Boolean;
begin
  if Length(aUuid) <> cSmbiosUuidLength then
    Exit(True);

  lSame := True;
  lAscending := True;
  lDescending := True;
  for i := 1 to cSmbiosUuidLength - 1 do
  begin
    lSame := lSame and (aUuid[i] = aUuid[0]);
    lAscending := lAscending and (aUuid[i] = Byte(aUuid[i - 1] + 1));
    lDescending := lDescending and (aUuid[i] = Byte(aUuid[i - 1] - 1));
  end;
  if lSame or lAscending or lDescending then
    Exit(True);

  lPrintable := True;
  for i := 0 to cSmbiosUuidLength - 1 do
    lPrintable := lPrintable and (aUuid[i] >= $20) and (aUuid[i] <= $7E);
  if lPrintable then
    Exit(True);

  for k := Low(cKnownPlaceholders) to High(cKnownPlaceholders) do
  begin
    lKnown := True;
    for i := 0 to cSmbiosUuidLength - 1 do
      lKnown := lKnown and (aUuid[i] = cKnownPlaceholders[k, i]);
    if lKnown then
      Exit(True);
  end;
  Result := False;
end;

function TryGetSmbiosSystemUuid(out aUuid: TBytes): Boolean;
{$IFDEF MSWINDOWS}
const
  cRawSmbiosProvider = $52534D42; // 'RSMB'
var
  lSize: UINT;
  lWritten: UINT;
  lRaw: TBytes;
{$ENDIF}
begin
  Result := False;
  aUuid := nil;
  {$IFDEF MSWINDOWS}
  lSize := GetSystemFirmwareTable(cRawSmbiosProvider, 0, nil, 0);
  if lSize = 0 then
    Exit;
  SetLength(lRaw, lSize);
  lWritten := GetSystemFirmwareTable(cRawSmbiosProvider, 0, @lRaw[0], lSize);
  if (lWritten = 0) or (lWritten > lSize) then
    Exit;
  SetLength(lRaw, lWritten);

  if not TryFindSmbiosSystemUuid(lRaw, aUuid) then
    Exit;
  if IsPlaceholderSmbiosUuid(aUuid) then
  begin
    aUuid := nil;
    Exit;
  end;
  Result := True;
  {$ENDIF}
end;

function TryGetWindowsMachineGuid(out aMachineGuid: string): Boolean;
{$IFDEF MSWINDOWS}
var
  lReg: TRegistry;
{$ENDIF}
begin
  aMachineGuid := '';
  {$IFDEF MSWINDOWS}
  // a 32-bit process would otherwise read the 32-bit view, which has no MachineGuid
  lReg := TRegistry.Create(KEY_READ or KEY_WOW64_64KEY);
  try
    lReg.RootKey := HKEY_LOCAL_MACHINE;
    if lReg.OpenKeyReadOnly('SOFTWARE\Microsoft\Cryptography') and lReg.ValueExists('MachineGuid') then
      aMachineGuid := LowerCase(Trim(lReg.ReadString('MachineGuid')));
  finally
    lReg.Free;
  end;
  {$ENDIF}
  Result := aMachineGuid <> '';
end;

function GetMachineFingerprint(const aAppKey: TBytes): string;
var
  lRawId: string;
  lRawBytes: TBytes;
  lHmac: TBytes;
begin
  if Length(aAppKey) = 0 then
    raise EArgumentException.Create('GetMachineFingerprint: aAppKey must not be empty.');

  {$WARN SYMBOL_DEPRECATED OFF}
  lRawId := GetRawMachineId;
  {$WARN SYMBOL_DEPRECATED DEFAULT}
  // Use UTF-8 for deterministic encoding of the raw machine ID
  lRawBytes := TEncoding.UTF8.GetBytes(lRawId);

  lHmac := THashSHA2.GetHMACAsBytes(
    lRawBytes,
    aAppKey,
    THashSHA2.TSHA2Version.SHA256
  );

  Result := TNetEncoding.Base64URL.EncodeBytesToString(lHmac);
end;

end.

