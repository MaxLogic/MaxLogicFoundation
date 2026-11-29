unit MaxLogic.FreedMemoryWriteDetector;

// Test helper (MLF-041). While armed, we track blocks allocated through the RTL memory manager.
// Freeing a tracked block fills it with a pattern and keeps it instead of releasing it, so a
// later write into freed memory changes the pattern. Detection is deterministic: it does not
// depend on another allocation reusing the block.
//
// Isolation contract:
// - Begin/End are serial and must be paired on the same thread (End in a finally block).
//   A nested or overlapping Begin raises; End without Begin raises; End on a thread other
//   than the arming one raises without changing the session.
// - The detector replaces the process-wide memory manager. While armed it also tracks and
//   quarantines blocks of every other thread. A test that uses it must not run concurrently
//   with worker pools or other allocating threads. DUnitX runs our fixtures serially; tests
//   must not start background work inside the armed window.
// - Known limit: the full test run shares its process with earlier fixtures, and pools they
//   created (maxAsync) stay alive until finalization. An allocator callback already in
//   progress when a session starts or ends can therefore be attributed to that session.
//   Results are reliable only while such threads stay idle; we accept this for our tests.
// - Allocations counts only the arming thread's GetMem/AllocMem/ReallocMem calls.
// - It wraps whatever manager is installed; it is exercised only with the default RTL manager.

interface

type
  TFreedMemoryWriteReport = record
    QuarantinedBlocks: Integer;
    ModifiedBlocks: Integer;
    FirstModifiedSize: NativeInt;
    FirstModifiedOffset: NativeInt;
    CapacityExceeded: Boolean;
    // GetMem/AllocMem/ReallocMem calls made by the arming thread while armed.
    Allocations: NativeInt;
    function Describe: string;
  end;

// Arms the detector. Pair every call with EndFreedMemoryWriteDetection in a finally block.
procedure BeginFreedMemoryWriteDetection;
// Disarms the detector, restores the previous memory manager and releases quarantined blocks.
function EndFreedMemoryWriteDetection: TFreedMemoryWriteReport;

implementation

uses
  System.SysUtils;

const
  cTrackedCapacity = 1 shl 17;
  cQuarantineCapacity = 1 shl 16;
  cFreedPattern = $A5;

var
  // Fixed-size tables: the detector itself must never allocate through the manager it wraps.
  gPrevious: TMemoryManagerEx;
  gLock: Integer;
  gSessionActive: Integer;
  gArmed: Boolean;
  gAllocations: NativeInt;
  gCapacityExceeded: Boolean;
  gTracked: array[0..cTrackedCapacity - 1] of Pointer;
  gTrackedSize: array[0..cTrackedCapacity - 1] of NativeInt;
  gQuarantine: array[0..cQuarantineCapacity - 1] of Pointer;
  gQuarantineSize: array[0..cQuarantineCapacity - 1] of NativeInt;
  gQuarantineCount: Integer;

threadvar
  gCountAllocationsOnThisThread: Boolean;

function TombstoneSlot: Pointer; inline;
begin
  Result := Pointer(1);
end;

procedure EnterLock;
begin
  while AtomicCmpExchange(gLock, 1, 0) <> 0 do
    YieldProcessor;
end;

procedure LeaveLock;
begin
  AtomicExchange(gLock, 0);
end;

function SlotOf(p: Pointer): Integer; inline;
begin
  // Shift and xor only: the test project enables overflow checking.
  Result := Integer(((NativeUInt(p) shr 4) xor (NativeUInt(p) shr 17)) and (cTrackedCapacity - 1));
end;

function FindTracked(p: Pointer): Integer;
var
  i, lSlot: Integer;
begin
  lSlot := SlotOf(p);
  for i := 0 to cTrackedCapacity - 1 do
  begin
    if gTracked[lSlot] = p then
      Exit(lSlot);
    if gTracked[lSlot] = nil then
      Exit(-1);
    lSlot := (lSlot + 1) and (cTrackedCapacity - 1);
  end;
  Result := -1;
end;

procedure AddTracked(p: Pointer; aSize: NativeInt);
var
  i, lSlot: Integer;
begin
  lSlot := SlotOf(p);
  for i := 0 to cTrackedCapacity - 1 do
  begin
    if (gTracked[lSlot] = nil) or (gTracked[lSlot] = TombstoneSlot) then
    begin
      gTracked[lSlot] := p;
      gTrackedSize[lSlot] := aSize;
      Exit;
    end;
    lSlot := (lSlot + 1) and (cTrackedCapacity - 1);
  end;
  gCapacityExceeded := True;
end;

procedure CountAllocation; inline;
begin
  if gCountAllocationsOnThisThread then
    AtomicIncrement(gAllocations);
end;

function DetectorGetMem(aSize: NativeInt): Pointer;
begin
  CountAllocation;
  Result := gPrevious.GetMem(aSize);
  if Result = nil then
    Exit;
  EnterLock;
  try
    if gArmed then
      AddTracked(Result, aSize);
  finally
    LeaveLock;
  end;
end;

function DetectorAllocMem(aSize: NativeInt): Pointer;
begin
  CountAllocation;
  Result := gPrevious.AllocMem(aSize);
  if Result = nil then
    Exit;
  EnterLock;
  try
    if gArmed then
      AddTracked(Result, aSize);
  finally
    LeaveLock;
  end;
end;

function DetectorFreeMem(p: Pointer): Integer;
var
  lSlot: Integer;
  lSize: NativeInt;
begin
  EnterLock;
  try
    lSlot := FindTracked(p);
    if lSlot >= 0 then
    begin
      lSize := gTrackedSize[lSlot];
      gTracked[lSlot] := TombstoneSlot;
      if gArmed and (gQuarantineCount < cQuarantineCapacity) then
      begin
        FillChar(p^, lSize, cFreedPattern);
        gQuarantine[gQuarantineCount] := p;
        gQuarantineSize[gQuarantineCount] := lSize;
        Inc(gQuarantineCount);
        Exit(0);
      end;
      if gArmed then
        gCapacityExceeded := True;
    end;
  finally
    LeaveLock;
  end;
  Result := gPrevious.FreeMem(p);
end;

function DetectorReallocMem(p: Pointer; aSize: NativeInt): Pointer;
var
  lSlot: Integer;
  lOldSize: NativeInt;
begin
  CountAllocation;
  EnterLock;
  try
    lSlot := FindTracked(p);
    if lSlot >= 0 then
      lOldSize := gTrackedSize[lSlot]
    else
      lOldSize := -1;
  finally
    LeaveLock;
  end;
  if lOldSize < 0 then
    Exit(gPrevious.ReallocMem(p, aSize));
  // Move a tracked block so the old copy can be quarantined like any other freed block.
  Result := gPrevious.GetMem(aSize);
  if Result = nil then
    Exit;
  EnterLock;
  try
    if gArmed then
      AddTracked(Result, aSize);
  finally
    LeaveLock;
  end;
  if lOldSize < aSize then
    Move(p^, Result^, lOldSize)
  else
    Move(p^, Result^, aSize);
  DetectorFreeMem(p);
end;

function DetectorRegisterLeak(p: Pointer): Boolean;
begin
  Result := gPrevious.RegisterExpectedMemoryLeak(p);
end;

function DetectorUnregisterLeak(p: Pointer): Boolean;
begin
  Result := gPrevious.UnregisterExpectedMemoryLeak(p);
end;

procedure BeginFreedMemoryWriteDetection;
var
  lDetector, lCurrent: TMemoryManagerEx;
begin
  if AtomicCmpExchange(gSessionActive, 1, 0) <> 0 then
    raise EInvalidOpException.Create('Freed-memory write detection is already active');
  GetMemoryManager(lCurrent);
  if @lCurrent.GetMem = @DetectorGetMem then
  begin
    AtomicExchange(gSessionActive, 0);
    raise EInvalidOpException.Create('Freed-memory write detector is already installed');
  end;
  gPrevious := lCurrent;
  FillChar(gTracked, SizeOf(gTracked), 0);
  gQuarantineCount := 0;
  gCapacityExceeded := False;
  gAllocations := 0;
  lDetector.GetMem := DetectorGetMem;
  lDetector.FreeMem := DetectorFreeMem;
  lDetector.ReallocMem := DetectorReallocMem;
  lDetector.AllocMem := DetectorAllocMem;
  lDetector.RegisterExpectedMemoryLeak := DetectorRegisterLeak;
  lDetector.UnregisterExpectedMemoryLeak := DetectorUnregisterLeak;
  gArmed := True;
  gCountAllocationsOnThisThread := True;
  SetMemoryManager(lDetector);
end;

function EndFreedMemoryWriteDetection: TFreedMemoryWriteReport;
var
  i: Integer;
  lOffset: NativeInt;
  lBytes: PByte;
begin
  if AtomicCmpExchange(gSessionActive, 0, 0) = 0 then
    raise EInvalidOpException.Create('Freed-memory write detection is not active');
  // Under the serial contract only the arming thread has this flag set. Check it before
  // touching any session state, so a wrong-thread End leaves the session intact.
  if not gCountAllocationsOnThisThread then
    raise EInvalidOpException.Create('Freed-memory write detection must end on the thread that armed it');
  Result := Default(TFreedMemoryWriteReport);
  gCountAllocationsOnThisThread := False;
  Result.Allocations := gAllocations;
  // Restore the table first, so no new call reaches the detector. Blocks allocated while armed
  // are ordinary blocks of the previous manager. Calls already inside the detector finish under
  // the lock; after gArmed is cleared they pass straight through.
  SetMemoryManager(gPrevious);
  EnterLock;
  try
    gArmed := False;
  finally
    LeaveLock;
  end;
  Result.QuarantinedBlocks := gQuarantineCount;
  Result.CapacityExceeded := gCapacityExceeded;
  for i := 0 to gQuarantineCount - 1 do
  begin
    lBytes := gQuarantine[i];
    for lOffset := 0 to gQuarantineSize[i] - 1 do
      if lBytes[lOffset] <> cFreedPattern then
      begin
        if Result.ModifiedBlocks = 0 then
        begin
          Result.FirstModifiedSize := gQuarantineSize[i];
          Result.FirstModifiedOffset := lOffset;
        end;
        Inc(Result.ModifiedBlocks);
        Break;
      end;
    gPrevious.FreeMem(gQuarantine[i]);
  end;
  gQuarantineCount := 0;
  AtomicExchange(gSessionActive, 0);
end;

{ TFreedMemoryWriteReport }

function TFreedMemoryWriteReport.Describe: string;
begin
  Result := Format('%d of %d freed blocks were written after free (first: block size %d, offset %d); ' +
    'allocations: %d; capacity exceeded: %s', [ModifiedBlocks, QuarantinedBlocks, FirstModifiedSize,
    FirstModifiedOffset, Allocations, BoolToStr(CapacityExceeded, True)]);
end;

end.
