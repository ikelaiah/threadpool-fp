unit ThreadPool.Loops;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Generics.Collections, Classes, SysUtils, SyncObjs, ThreadPool.Types;

type
  TListAccess = (laSnapshot, laReadOnly);
  TThreadListMode = (tlmLocked, tlmSnapshot);
  TStringVisit = procedure(const Item: string);
  TStringVisitMethod = procedure(const Item: string) of object;
  TPointerVisit = procedure(Item: Pointer);
  TPointerVisitMethod = procedure(Item: Pointer) of object;
  generic TItemProcedure<T> = procedure(Item: T);
  generic TItemMethod<T> = procedure(Item: T) of object;

  TSnapshotCacheInfo = record
    MaxBuffers, IdleBuffers: Integer;
    MaxIdleBytes, IdleBytes: Int64;
    MaxBufferBytes: SizeInt;
    { Only eligible lookups count. GrowthMisses is part of Misses. }
    Hits, Misses, GrowthMisses, Evictions: Int64;
    PeakIdleBytes: Int64;
  end;

  { Idle arrays form a newest-first list. The links live in the buffers,
    so increasing a limit never preallocates slots. }
  TSnapshotStorage = class
  private
    Next: TSnapshotStorage;
    CapacityBytes: SizeInt;
    procedure ClearEntries; virtual; abstract;
  end;

  { Both pools supply the scheduler. Collection traversal only adapts
    the item callback to the blocking indexed loop. }
  TThreadPoolLoopBase = class(TThreadPoolBase)
  private
    FSnapshotLock: TCriticalSection;
    FIdleSnapshots: TSnapshotStorage;
    FCache: TSnapshotCacheInfo;
    function TrimSnapshots: TSnapshotStorage;
    function TakeSnapshot(BufferType: TClass; Bytes: Int64; out Limit: SizeInt): TObject;
    procedure ReturnSnapshot(Buffer: TSnapshotStorage);
    class function CanReuseManaged(Info: Pointer): Boolean; static;
  protected
    function IsCurrentWorkerThread: Boolean; virtual; abstract;
  public
    constructor Create(AThreadCount: Integer); override;
    destructor Destroy; override;

    { Limits apply to idle element storage only. Zero disables retention.
      Reconfiguration leaves active calls alone and trims idle arrays now. }
    procedure ConfigureSnapshotCache(AMaxBuffers: Integer = 4;
      AMaxIdleBytes: Int64 = 16 * 1024 * 1024;
      AMaxBufferBytes: SizeInt = 4 * 1024 * 1024);
    { One consistent reading per pool. Reset starts a new interval
      without changing limits or discarding reusable arrays. }
    function SnapshotCacheInfo: TSnapshotCacheInfo;
    procedure ResetSnapshotCacheStats;

    procedure ParallelFor(AFirstIndex, ALastIndex: Integer;
      AProcedure: TThreadProcedureIndex; AChunkSize: Integer = 0); overload; virtual; abstract;
    procedure ParallelFor(AFirstIndex, ALastIndex: Integer;
      AMethod: TThreadMethodIndex; AChunkSize: Integer = 0); overload; virtual; abstract;

    { Arrays and laReadOnly lists must stay alive and unchanged until return.
      Direct getters must support concurrent reads. TStrings, TList and
      ordinary indexed lists default to a shallow snapshot on the caller. }
    procedure ParallelForEach(const AItems: array of Integer;
      AVisit: TThreadProcedureIndex; AChunkSize: Integer = 0); overload;
    procedure ParallelForEach(const AItems: array of Integer;
      AVisit: TThreadMethodIndex; AChunkSize: Integer = 0); overload;
    procedure ParallelForEach(const AItems: array of string;
      AVisit: TStringVisit; AChunkSize: Integer = 0); overload;
    procedure ParallelForEach(const AItems: array of string;
      AVisit: TStringVisitMethod; AChunkSize: Integer = 0); overload;
    procedure ParallelForEach(AItems: TStrings;
      AVisit: TStringVisit; AChunkSize: Integer = 0); overload;
    procedure ParallelForEach(AItems: TStrings;
      AVisit: TStringVisit; AAccess: TListAccess; AChunkSize: Integer = 0); overload;
    procedure ParallelForEach(AItems: TStrings;
      AVisit: TStringVisitMethod; AChunkSize: Integer = 0); overload;
    procedure ParallelForEach(AItems: TStrings;
      AVisit: TStringVisitMethod; AAccess: TListAccess; AChunkSize: Integer = 0); overload;
    { TThreadList stays locked by default. Snapshot mode copies only the
      pointers and unlocks before dispatch. Keep pointees valid until return. }
    procedure ParallelForEach(AItems: TThreadList;
      AVisit: TPointerVisit; AChunkSize: Integer = 0); overload;
    procedure ParallelForEach(AItems: TThreadList;
      AVisit: TPointerVisit; AMode: TThreadListMode; AChunkSize: Integer = 0); overload;
    procedure ParallelForEach(AItems: TThreadList;
      AVisit: TPointerVisitMethod; AChunkSize: Integer = 0); overload;
    procedure ParallelForEach(AItems: TThreadList;
      AVisit: TPointerVisitMethod; AMode: TThreadListMode; AChunkSize: Integer = 0); overload;
    procedure ParallelForEach(AItems: TList;
      AVisit: TPointerVisit; AChunkSize: Integer = 0); overload;
    procedure ParallelForEach(AItems: TList;
      AVisit: TPointerVisit; AAccess: TListAccess; AChunkSize: Integer = 0); overload;
    procedure ParallelForEach(AItems: TList;
      AVisit: TPointerVisitMethod; AChunkSize: Integer = 0); overload;
    procedure ParallelForEach(AItems: TList;
      AVisit: TPointerVisitMethod; AAccess: TListAccess; AChunkSize: Integer = 0); overload;
  end;

  { ParallelFor waits for all submitted callbacks, even on failure. The
    open array (or temporary list snapshot) stays valid throughout Run. }
  generic TItemLoop<T> = class
  private type
    PItem = ^T;
  private
    FItems: PItem;
    FProcedure: specialize TItemProcedure<T>;
    FMethod: specialize TItemMethod<T>;
    procedure Execute(Index: Integer);
  public
    class procedure Run(Pool: TThreadPoolLoopBase; const Items: array of T;
      AProcedure: specialize TItemProcedure<T>; AMethod: specialize TItemMethod<T>;
      ChunkSize: Integer); static;
  end;

  { The caller guarantees a stable list with thread-safe indexed reads.
    Retain only the list reference, never a pointer into its backing store. }
  generic TListLoop<T, TListType> = class
  private
    FList: TListType;
    FProcedure: specialize TItemProcedure<T>;
    FMethod: specialize TItemMethod<T>;
    procedure Execute(Index: Integer);
  public
    class procedure Run(Pool: TThreadPoolLoopBase; Items: TListType;
      AProcedure: specialize TItemProcedure<T>; AMethod: specialize TItemMethod<T>;
      Access: TListAccess; ChunkSize: Integer); static;
  end;

  { Each call owns its array until all workers have finished. }
  generic TSnapshotBuffer<T> = class(TSnapshotStorage)
  private
    Values: specialize TArray<T>;
    ActiveCount: Integer;
    procedure ClearEntries; override;
    class function Acquire(Pool: TThreadPoolLoopBase; N: Integer;
      out Buffer: TObject): specialize TArray<T>; static;
  end;

  { Specialize once at unit scope. FPC 3.2.2 cannot reliably reload a
    local pointer specialization inside a generic method from a PPU. }
  TPointerSnapshotBuffer = specialize TSnapshotBuffer<Pointer>;

  { Internal adapter for the list returned by LockList. A descendant can
    read the protected dynamic array without casting or retaining it. }
  generic TLockedListSnapshot<T> = class(specialize TList<T>)
  private type
    TSource = specialize TList<T>;
    TBuffer = specialize TSnapshotBuffer<T>;
  private
    class procedure Refresh(const Source; var Dest; Bytes: SizeInt); static;
  public
    { The returned array may have spare capacity. Only the first
      AItems.Count entries belong to this snapshot. }
    class function Capture(AItems: TSource; Pool: TThreadPoolLoopBase;
      out Buffer: TObject): specialize TArray<T>; static; overload;
    class function Capture(AItems: TList; Pool: TThreadPoolLoopBase;
      out Buffer: TObject): specialize TArray<Pointer>; static; overload;
    class procedure Release(Pool: TThreadPoolLoopBase; var Buffer: TObject); static;
  end;

generic function SnapshotList<T, TListType>(Items: TListType): specialize TArray<T>;

{ Both Classes.TThreadList and Generics.Collections.TThreadList<T> use
  the same locking protocol. TListType is the list returned by LockList. }
generic procedure VisitThreadList<T, TShared, TListType>(Pool: TThreadPoolLoopBase;
  Items: TShared; AProcedure: specialize TItemProcedure<T>;
  AMethod: specialize TItemMethod<T>; Mode: TThreadListMode; ChunkSize: Integer);

procedure CheckThreadListCaller(Pool: TThreadPoolLoopBase);
function CheckedItemCount(Count: Int64): Integer;

implementation

uses
  TypInfo, ThreadPool.Tasks;

type
  { String callbacks take a const parameter to avoid a reference count
    change for every invocation. }
  TStringLoop = class
    Items: PAnsiString;
    List: TStrings;
    Proc: TStringVisit;
    Method: TStringVisitMethod;
    procedure Execute(Index: Integer);
    procedure ExecuteList(Index: Integer);
  end;

function CheckedItemCount(Count: Int64): Integer;
begin
  if (Count < 0) or (Count > High(Integer)) then
    raise EArgumentOutOfRangeException.Create('Invalid ParallelForEach item count');
  Result := Integer(Count);
end;

generic function SnapshotList<T, TListType>(Items: TListType): specialize TArray<T>;
var
  I: Integer;
begin
  if Items = nil then
    raise EArgumentException.Create('ParallelForEach requires a list');
  Result := nil;
  SetLength(Result, CheckedItemCount(Items.Count));
  for I := 0 to High(Result) do
    Result[I] := Items[I];
end;

class function TThreadPoolLoopBase.CanReuseManaged(Info: Pointer): Boolean;
const
  StringKinds = [tkAString, tkUString, tkWString];
var
  Data: PTypeData;
  Init: PRecInitData;
  Field: PInitManagedField;
  I: Integer;
begin
  { Only strings and ordinary records whose managed fields are all
    strings can be cleared without invoking user-defined operators. }
  if Info = nil then
    Exit(False);
  if PTypeInfo(Info)^.Kind in StringKinds then
    Exit(True);
  if PTypeInfo(Info)^.Kind <> tkRecord then
    Exit(False);
  Data := GetTypeData(PTypeInfo(Info));
  if Data^.RecInitInfo = nil then
    Exit(False);
  Init := Data^.RecInitData;
  if (Init^.ManagementOp <> nil) or (Init^.ManagedFieldCount <= 0) then
    Exit(False);
  { TypInfo stores the managed field descriptors immediately after Init. }
  Field := PInitManagedField(Init + 1);
  for I := 1 to Init^.ManagedFieldCount do
  begin
    if (Field^.TypeRef = nil) or not (Field^.TypeRef^.Kind in StringKinds) then
      Exit(False);
    Inc(Field);
  end;
  Result := True;
end;

constructor TThreadPoolLoopBase.Create(AThreadCount: Integer);
begin
  inherited Create(AThreadCount);
  FSnapshotLock := TCriticalSection.Create;
  ConfigureSnapshotCache;
end;

procedure FreeSnapshots(First: TSnapshotStorage);
var
  Next: TSnapshotStorage;
begin
  while First <> nil do
  begin
    Next := First.Next;
    First.Free;
    First := Next;
  end;
end;

destructor TThreadPoolLoopBase.Destroy;
begin
  FreeSnapshots(FIdleSnapshots);
  FSnapshotLock.Free;
  inherited Destroy;
end;

function TThreadPoolLoopBase.SnapshotCacheInfo: TSnapshotCacheInfo;
begin
  FSnapshotLock.Enter;
  try
    Result := FCache;
  finally
    FSnapshotLock.Leave;
  end;
end;

procedure TThreadPoolLoopBase.ResetSnapshotCacheStats;
begin
  FSnapshotLock.Enter;
  try
    FCache.Hits := 0;
    FCache.Misses := 0;
    FCache.GrowthMisses := 0;
    FCache.Evictions := 0;
    FCache.PeakIdleBytes := FCache.IdleBytes;
  finally
    FSnapshotLock.Leave;
  end;
end;

procedure TThreadPoolLoopBase.ConfigureSnapshotCache(AMaxBuffers: Integer;
  AMaxIdleBytes: Int64; AMaxBufferBytes: SizeInt);
var
  Discarded: TSnapshotStorage;
begin
  if (AMaxBuffers < 0) or (AMaxIdleBytes < 0) or (AMaxBufferBytes < 0) then
    raise EArgumentOutOfRangeException.Create('Snapshot cache limits cannot be negative');
  FSnapshotLock.Enter;
  try
    FCache.MaxBuffers := AMaxBuffers;
    FCache.MaxIdleBytes := AMaxIdleBytes;
    FCache.MaxBufferBytes := AMaxBufferBytes;
    Discarded := TrimSnapshots;
  finally
    FSnapshotLock.Leave;
  end;
  FreeSnapshots(Discarded);
end;

{ Called under FSnapshotLock. Keep the most recent eligible returns.
  Detach excess storage here, then free it after unlocking. }
function TThreadPoolLoopBase.TrimSnapshots: TSnapshotStorage;
var
  Current, Next, Previous: TSnapshotStorage;
  Full: Boolean;
begin
  Result := nil;
  Previous := nil;
  Current := FIdleSnapshots;
  FCache.IdleBuffers := 0;
  FCache.IdleBytes := 0;
  Full := False;
  while Current <> nil do
  begin
    Next := Current.Next;
    if (Current.CapacityBytes <= FCache.MaxBufferBytes) and
       (Current.CapacityBytes <= FCache.MaxIdleBytes) then
    begin
      Full := Full or (FCache.IdleBuffers >= FCache.MaxBuffers) or
        (Current.CapacityBytes > FCache.MaxIdleBytes - FCache.IdleBytes);
      if not Full then
      begin
        Inc(FCache.IdleBuffers);
        Inc(FCache.IdleBytes, Current.CapacityBytes);
        Previous := Current;
        Current := Next;
        Continue;
      end;
    end;
    if Previous = nil then
      FIdleSnapshots := Next
    else
      Previous.Next := Next;
    Inc(FCache.Evictions);
    Current.Next := Result;
    Result := Current;
    Current := Next;
  end;
end;

procedure TThreadPoolLoopBase.ReturnSnapshot(Buffer: TSnapshotStorage);
var
  Discarded: TSnapshotStorage;
begin
  FSnapshotLock.Enter;
  try
    { A caller can lower the limits while this buffer is in use. }
    if (FCache.MaxBuffers = 0) or (Buffer.CapacityBytes > FCache.MaxBufferBytes) or
       (Buffer.CapacityBytes > FCache.MaxIdleBytes) then
      Discarded := Buffer
    else
    begin
      Buffer.Next := FIdleSnapshots;
      FIdleSnapshots := Buffer;
      if (FCache.IdleBuffers = FCache.MaxBuffers) or
         (Buffer.CapacityBytes > FCache.MaxIdleBytes - FCache.IdleBytes) then
        Discarded := TrimSnapshots
      else
      begin
        Inc(FCache.IdleBuffers);
        Inc(FCache.IdleBytes, Buffer.CapacityBytes);
        Discarded := nil;
      end;
      { A return can evict several arrays. Measure only retained capacity. }
      if FCache.IdleBytes > FCache.PeakIdleBytes then
        FCache.PeakIdleBytes := FCache.IdleBytes;
    end;
  finally
    FSnapshotLock.Leave;
  end;
  FreeSnapshots(Discarded);
end;

function TThreadPoolLoopBase.TakeSnapshot(BufferType: TClass; Bytes: Int64;
  out Limit: SizeInt): TObject;
var
  Current, Previous, Best, BeforeBest: TSnapshotStorage;
  BestSize: SizeInt;
begin
  Result := nil;
  Limit := 0;
  FSnapshotLock.Enter;
  try
    if (FCache.MaxBuffers = 0) or (Bytes > FCache.MaxIdleBytes) or
       (Bytes > FCache.MaxBufferBytes) then
      Exit;
    Limit := FCache.MaxBufferBytes;
    if FCache.MaxIdleBytes < Limit then
      Limit := FCache.MaxIdleBytes;

    { Take the smallest fit, or grow the largest array of this type. }
    Current := FIdleSnapshots;
    Previous := nil;
    Best := nil;
    BeforeBest := nil;
    BestSize := 0;
    while Current <> nil do
    begin
      if (Current.ClassType = BufferType) and
         (((BestSize < Bytes) and (Current.CapacityBytes > BestSize)) or
          ((Current.CapacityBytes >= Bytes) and (Current.CapacityBytes < BestSize))) then
      begin
        Best := Current;
        BeforeBest := Previous;
        BestSize := Current.CapacityBytes;
        if BestSize = Bytes then
          Break;
      end;
      Previous := Current;
      Current := Current.Next;
    end;
    { A hit avoids allocating element storage. Reusing just the wrapper
      of an undersized array still requires a new allocation. }
    if BestSize >= Bytes then
      Inc(FCache.Hits)
    else
    begin
      Inc(FCache.Misses);
      if Best = nil then
        Exit;
      Inc(FCache.GrowthMisses);
    end;
    if BeforeBest = nil then
      FIdleSnapshots := Best.Next
    else
      BeforeBest.Next := Best.Next;
    Best.Next := nil;
    Dec(FCache.IdleBuffers);
    Dec(FCache.IdleBytes, BestSize);
    Result := Best;
  finally
    FSnapshotLock.Leave;
  end;
end;

class procedure TLockedListSnapshot.Refresh(const Source; var Dest; Bytes: SizeInt);
const
  BlockBytes = 128 * 1024;
var
  Offset: SizeInt;
begin
  { Workers read the data immediately. Smaller moves avoid the cache bypass
    used by FPC 3.2.2 on x86-64 for transfers of 256 KiB or more. }
  Offset := 0;
  while Bytes > BlockBytes do
  begin
    System.Move(PByte(@Source)[Offset], PByte(@Dest)[Offset], BlockBytes);
    Inc(Offset, BlockBytes);
    Dec(Bytes, BlockBytes);
  end;
  System.Move(PByte(@Source)[Offset], PByte(@Dest)[Offset], Bytes);
end;

class function TSnapshotBuffer.Acquire(Pool: TThreadPoolLoopBase; N: Integer;
  out Buffer: TObject): specialize TArray<T>;
const
  MinBytes = 64 * 1024;
var
  ItemSize, Limit: SizeInt;
  Bytes, SlotCount: Int64;
  Storage: TSnapshotBuffer;
begin
  Result := nil;
  Buffer := nil;
  ItemSize := SizeOf(T);
  Bytes := Int64(N) * ItemSize;
  if (Pool = nil) or (Bytes < MinBytes) then
    Exit;
  if IsManagedType(T) and not TThreadPoolLoopBase.CanReuseManaged(TypeInfo(T)) then
    Exit;

  { Neither allocation nor copying holds the pool's cache lock. }
  Buffer := Pool.TakeSnapshot(TSnapshotBuffer, Bytes, Limit);
  if Limit = 0 then
    Exit;
  if Buffer = nil then
    Buffer := TSnapshotBuffer.Create;
  Storage := TSnapshotBuffer(Buffer);
  SlotCount := Length(Storage.Values);
  if SlotCount < N then
  begin
    { Start exact. On growth, allow room for the next few additions.
      Discard the old array instead of copying its obsolete contents. }
    SlotCount := SlotCount + SlotCount div 2;
    if SlotCount > High(Integer) then
      SlotCount := High(Integer);
    if SlotCount > Limit div ItemSize then
      SlotCount := Limit div ItemSize;
    if SlotCount < N then
      SlotCount := N;
    Storage.Values := nil;
    Storage.CapacityBytes := 0;
    SetLength(Storage.Values, SlotCount);
    Storage.CapacityBytes := SlotCount * ItemSize;
  end;
  Storage.ActiveCount := N;
  Result := Storage.Values;
end;

class function TLockedListSnapshot.Capture(AItems: TSource; Pool: TThreadPoolLoopBase;
  out Buffer: TObject): specialize TArray<T>;
var
  I, N: Integer;
begin
  N := CheckedItemCount(AItems.Count);
  Result := TBuffer.Acquire(Pool, N, Buffer);
  if Buffer = nil then
  begin
    if not IsManagedType(T) then
      Exit(System.Copy(AItems.FItems, 0, N));
    SetLength(Result, N);
  end;

  if IsManagedType(T) then
  begin
    { Assign once from the locked array. Never byte-copy managed values. }
    for I := 0 to N - 1 do
      Result[I] := AItems.FItems[I];
  end
  else
    Refresh(AItems.FItems[0], Result[0], SizeInt(N) * SizeOf(T));
end;

class function TLockedListSnapshot.Capture(AItems: TList; Pool: TThreadPoolLoopBase;
  out Buffer: TObject): specialize TArray<Pointer>;
var
  N: Integer;
begin
  N := CheckedItemCount(AItems.Count);
  Result := TPointerSnapshotBuffer.Acquire(Pool, N, Buffer);
  if Buffer = nil then
    SetLength(Result, N);
  if N > 0 then
    Refresh(AItems.List^[0], Result[0], SizeInt(N) * SizeOf(Pointer));
end;

procedure TSnapshotBuffer.ClearEntries;
begin
  { The actual buffer specialization owns cleanup, including when a
    pointer snapshot was requested from another compiled unit. }
  if IsManagedType(T) and (ActiveCount > 0) then
  begin
    { Finalize the live strings first. Only finalized storage of approved
      types can be reset to zero. Spare slots are already empty. }
    System.Finalize(Values[0], ActiveCount);
    FillChar(Values[0], SizeInt(ActiveCount) * SizeOf(T), 0);
  end;
  ActiveCount := 0;
end;

class procedure TLockedListSnapshot.Release(Pool: TThreadPoolLoopBase; var Buffer: TObject);
var
  Storage: TSnapshotStorage;
begin
  if Buffer = nil then
    Exit;
  Storage := TSnapshotStorage(Buffer);
  Buffer := nil;
  try
    Storage.ClearEntries;
    if Storage.CapacityBytes > 0 then
    begin
      Pool.ReturnSnapshot(Storage);
      Storage := nil;
    end;
  finally
    Storage.Free;
  end;
end;

procedure TListLoop.Execute(Index: Integer);
begin
  if Assigned(FProcedure) then
    FProcedure(FList[Index])
  else
    FMethod(FList[Index]);
end;

class procedure TListLoop.Run(Pool: TThreadPoolLoopBase; Items: TListType;
  AProcedure: specialize TItemProcedure<T>; AMethod: specialize TItemMethod<T>;
  Access: TListAccess; ChunkSize: Integer);
var
  Job: TListLoop;
  Count: Integer;
begin
  if not Assigned(AProcedure) and not Assigned(AMethod) then
    raise EArgumentException.Create('ParallelForEach requires a callback');
  if Access = laSnapshot then
  begin
    specialize TItemLoop<T>.Run(Pool, specialize SnapshotList<T, TListType>(Items),
      AProcedure, AMethod, ChunkSize);
    Exit;
  end;
  if Items = nil then
    raise EArgumentException.Create('ParallelForEach requires a list');
  Count := CheckedItemCount(Items.Count);
  Job := TListLoop.Create;
  try
    Job.FList := Items;
    Job.FProcedure := AProcedure;
    Job.FMethod := AMethod;
    Pool.ParallelFor(0, Count - 1, @Job.Execute, ChunkSize);
  finally
    Job.Free;
  end;
end;

procedure TItemLoop.Execute(Index: Integer);
begin
  if Assigned(FProcedure) then
    FProcedure(FItems[Index])
  else
    FMethod(FItems[Index]);
end;

class procedure TItemLoop.Run(Pool: TThreadPoolLoopBase;
  const Items: array of T; AProcedure: specialize TItemProcedure<T>;
  AMethod: specialize TItemMethod<T>; ChunkSize: Integer);
var
  Job: TItemLoop;
  Count: Integer;
begin
  if not Assigned(AProcedure) and not Assigned(AMethod) then
    raise EArgumentException.Create('ParallelForEach requires a callback');
  Count := CheckedItemCount(Length(Items));
  Job := TItemLoop.Create;
  try
    if Count > 0 then
      Job.FItems := @Items[0];
    Job.FProcedure := AProcedure;
    Job.FMethod := AMethod;
    Pool.ParallelFor(0, Count - 1, @Job.Execute, ChunkSize);
  finally
    Job.Free;
  end;
end;

procedure TStringLoop.Execute(Index: Integer);
begin
  if Assigned(Proc) then
    Proc(Items[Index])
  else
    Method(Items[Index]);
end;

procedure TStringLoop.ExecuteList(Index: Integer);
begin
  if Assigned(Proc) then
    Proc(List[Index])
  else
    Method(List[Index]);
end;

procedure VisitStrings(Pool: TThreadPoolLoopBase;
  const Items: array of string; AProcedure: TStringVisit;
  AMethod: TStringVisitMethod; ChunkSize: Integer);
var
  Job: TStringLoop;
  Count: Integer;
begin
  if not Assigned(AProcedure) and not Assigned(AMethod) then
    raise EArgumentException.Create('ParallelForEach requires a callback');
  Count := CheckedItemCount(Length(Items));
  Job := TStringLoop.Create;
  try
    if Count > 0 then
      Job.Items := @Items[0];
    Job.Proc := AProcedure;
    Job.Method := AMethod;
    Pool.ParallelFor(0, Count - 1, @Job.Execute, ChunkSize);
  finally
    Job.Free;
  end;
end;

procedure VisitStringList(Pool: TThreadPoolLoopBase; Items: TStrings;
  AProcedure: TStringVisit; AMethod: TStringVisitMethod;
  Access: TListAccess; ChunkSize: Integer);
var
  Job: TStringLoop;
  Count: Integer;
begin
  if not Assigned(AProcedure) and not Assigned(AMethod) then
    raise EArgumentException.Create('ParallelForEach requires a callback');
  if Access = laSnapshot then
  begin
    VisitStrings(Pool, specialize SnapshotList<string, TStrings>(Items),
      AProcedure, AMethod, ChunkSize);
    Exit;
  end;
  if Items = nil then
    raise EArgumentException.Create('ParallelForEach requires a list');
  Count := CheckedItemCount(Items.Count);
  Job := TStringLoop.Create;
  try
    Job.List := Items;
    Job.Proc := AProcedure;
    Job.Method := AMethod;
    Pool.ParallelFor(0, Count - 1, @Job.ExecuteList, ChunkSize);
  finally
    Job.Free;
  end;
end;

procedure TThreadPoolLoopBase.ParallelForEach(const AItems: array of Integer;
  AVisit: TThreadProcedureIndex; AChunkSize: Integer);
begin
  specialize TItemLoop<Integer>.Run(Self, AItems, AVisit, nil, AChunkSize);
end;

procedure TThreadPoolLoopBase.ParallelForEach(const AItems: array of Integer;
  AVisit: TThreadMethodIndex; AChunkSize: Integer);
begin
  specialize TItemLoop<Integer>.Run(Self, AItems, nil, AVisit, AChunkSize);
end;

procedure TThreadPoolLoopBase.ParallelForEach(const AItems: array of string;
  AVisit: TStringVisit; AChunkSize: Integer);
begin
  VisitStrings(Self, AItems, AVisit, nil, AChunkSize);
end;

procedure TThreadPoolLoopBase.ParallelForEach(const AItems: array of string;
  AVisit: TStringVisitMethod; AChunkSize: Integer);
begin
  VisitStrings(Self, AItems, nil, AVisit, AChunkSize);
end;

procedure TThreadPoolLoopBase.ParallelForEach(AItems: TStrings;
  AVisit: TStringVisit; AChunkSize: Integer);
begin
  VisitStringList(Self, AItems, AVisit, nil, laSnapshot, AChunkSize);
end;

procedure TThreadPoolLoopBase.ParallelForEach(AItems: TStrings;
  AVisit: TStringVisit; AAccess: TListAccess; AChunkSize: Integer);
begin
  VisitStringList(Self, AItems, AVisit, nil, AAccess, AChunkSize);
end;

procedure TThreadPoolLoopBase.ParallelForEach(AItems: TStrings;
  AVisit: TStringVisitMethod; AChunkSize: Integer);
begin
  VisitStringList(Self, AItems, nil, AVisit, laSnapshot, AChunkSize);
end;

procedure TThreadPoolLoopBase.ParallelForEach(AItems: TStrings;
  AVisit: TStringVisitMethod; AAccess: TListAccess; AChunkSize: Integer);
begin
  VisitStringList(Self, AItems, nil, AVisit, AAccess, AChunkSize);
end;

procedure CheckThreadListCaller(Pool: TThreadPoolLoopBase);
begin
  { An outer loop may already hold the lock while awaiting this worker.
    Reject before LockList, even when the list might be empty. }
  if Pool.IsCurrentWorkerThread then
    raise EThreadPoolDeadlock.Create('Cannot lock a thread list from a worker of this pool');
end;

generic procedure VisitThreadList<T, TShared, TListType>(Pool: TThreadPoolLoopBase;
  Items: TShared; AProcedure: specialize TItemProcedure<T>;
  AMethod: specialize TItemMethod<T>; Mode: TThreadListMode; ChunkSize: Integer);
var
  Locked: TListType;
  Snapshot: specialize TArray<T>;
  Count: Integer;
  Buffer: TObject;
begin
  if Items = nil then
    raise EArgumentException.Create('ParallelForEach requires a list');
  if not Assigned(AProcedure) and not Assigned(AMethod) then
    raise EArgumentException.Create('ParallelForEach requires a callback');
  CheckThreadListCaller(Pool);
  Buffer := nil;
  try
    Locked := Items.LockList;
    try
      if Mode = tlmLocked then
      begin
        specialize TListLoop<T, TListType>.Run(Pool, Locked, AProcedure,
          AMethod, laReadOnly, ChunkSize);
        Exit;
      end;
      Count := CheckedItemCount(Locked.Count);
      Snapshot := specialize TLockedListSnapshot<T>.Capture(Locked, Pool, Buffer);
    finally
      Items.UnlockList;
    end;
    specialize TItemLoop<T>.Run(Pool, Slice(Snapshot, Count), AProcedure, AMethod, ChunkSize);
  finally
    { ParallelFor joins even after a callback or submission failure. }
    Snapshot := nil;
    specialize TLockedListSnapshot<T>.Release(Pool, Buffer);
  end;
end;

procedure TThreadPoolLoopBase.ParallelForEach(AItems: TThreadList;
  AVisit: TPointerVisit; AChunkSize: Integer);
begin
  specialize VisitThreadList<Pointer, TThreadList, TList>(Self, AItems,
    AVisit, nil, tlmLocked, AChunkSize);
end;

procedure TThreadPoolLoopBase.ParallelForEach(AItems: TThreadList;
  AVisit: TPointerVisit; AMode: TThreadListMode; AChunkSize: Integer);
begin
  specialize VisitThreadList<Pointer, TThreadList, TList>(Self, AItems,
    AVisit, nil, AMode, AChunkSize);
end;

procedure TThreadPoolLoopBase.ParallelForEach(AItems: TThreadList;
  AVisit: TPointerVisitMethod; AChunkSize: Integer);
begin
  specialize VisitThreadList<Pointer, TThreadList, TList>(Self, AItems,
    nil, AVisit, tlmLocked, AChunkSize);
end;

procedure TThreadPoolLoopBase.ParallelForEach(AItems: TThreadList;
  AVisit: TPointerVisitMethod; AMode: TThreadListMode; AChunkSize: Integer);
begin
  specialize VisitThreadList<Pointer, TThreadList, TList>(Self, AItems,
    nil, AVisit, AMode, AChunkSize);
end;

procedure TThreadPoolLoopBase.ParallelForEach(AItems: TList;
  AVisit: TPointerVisit; AChunkSize: Integer);
begin
  specialize TListLoop<Pointer, TList>.Run(Self, AItems, AVisit, nil, laSnapshot, AChunkSize);
end;

procedure TThreadPoolLoopBase.ParallelForEach(AItems: TList;
  AVisit: TPointerVisit; AAccess: TListAccess; AChunkSize: Integer);
begin
  specialize TListLoop<Pointer, TList>.Run(Self, AItems, AVisit, nil, AAccess, AChunkSize);
end;

procedure TThreadPoolLoopBase.ParallelForEach(AItems: TList;
  AVisit: TPointerVisitMethod; AChunkSize: Integer);
begin
  specialize TListLoop<Pointer, TList>.Run(Self, AItems, nil, AVisit, laSnapshot, AChunkSize);
end;

procedure TThreadPoolLoopBase.ParallelForEach(AItems: TList;
  AVisit: TPointerVisitMethod; AAccess: TListAccess; AChunkSize: Integer);
begin
  specialize TListLoop<Pointer, TList>.Run(Self, AItems, nil, AVisit, AAccess, AChunkSize);
end;

end.
