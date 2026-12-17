unit SharedListBenchmark;

{$mode objfpc}{$H+}{$J-}

interface

type
  TConcurrentMode = (cmCallers, cmSettings, cmStatistics);

procedure RunSharedListBenchmark;
procedure RunManagedSharedListBenchmark;
procedure RunResizingSharedListBenchmark;
procedure RunConcurrentSharedListBenchmark(Mode: TConcurrentMode);
procedure RunTypedSharedListBenchmark(CompareCopies: Boolean);

implementation

uses
  Generics.Collections, Classes, SysUtils, SyncObjs, ThreadPool.Simple, ThreadPool.Tasks,
  ThreadPool.Types, ThreadPool.Loops, ChecksumWorkload, ManifestWorkload, LoopTimings;

type
  TSuite = (bsPointers, bsTyped, bsCompareCopies);
  TCaseKind = (ckDirect, ckIdle, ckReaders, ckWriters, ckMixed, ckCopy, ckIndexed, ckFresh);
  TClient = (reader1, reader2, writer1, writer2);
  TClients = set of TClient;

const
  Rounds = 60;
  ManifestCount = 131072;
  Names: array[TCaseKind] of string =
    ('Direct', 'Idle', 'Readers', 'Writers', 'Mixed', 'Copy', 'Indexed', 'Fresh');
  Clients: array[TCaseKind] of TClients = ([], [], [reader1, reader2],
    [writer1, writer2], [reader1..writer2], [reader1..writer2], [reader1..writer2], [reader1..writer2]);

type
  TSample = record
    LoopMs, BlockZeroMs: Double;
    WaitUs: array[TClient] of Double;
    Late: Integer;
  end;
  TSeries = array[1..Rounds] of TSample;
  TResults = array[TCaseKind] of TSeries;

  TBlockList = specialize TList<TBlock>;
  TSharedBlocks = specialize TThreadList<TBlock>;

  { Only the storage and callback types differ. All benchmarks use the
    same start signal, client tasks, clock boundaries and verification. }
  TBlockVisitor = class(TChecksumBatch)
  protected
    FStart: TEvent;
    FBlockZero: Int64;
    property ActiveCount: Integer read FActiveCount write FActiveCount;
    procedure AddBlock(Items: TPaths; Index: Integer); overload;
    procedure AddBlock(Items: TEntries; Index: Integer); overload;
    procedure AddBlock(Items: TList; Index: Integer); overload;
    procedure AddBlock(Items: TBlockList; Index: Integer); overload;
    function Matches(const Item: string; Index: Integer): Boolean; overload;
    function Matches(const Item: TManifestEntry; Index: Integer): Boolean; overload;
    function Matches(Item: Pointer; Index: Integer): Boolean; overload;
    function Matches(Item: TBlock; Index: Integer): Boolean; overload;
    procedure CompareCopies(EmptyPool: TSimpleThreadPool);
    procedure ProcessPath(Path: string);
    procedure ProcessEntry(Entry: TManifestEntry);
    procedure ProcessPointer(Item: Pointer);
    procedure ProcessRecord(Block: TBlock);
    procedure VisitDirect(Items: TPaths); overload;
    procedure VisitDirect(Items: TEntries); overload;
    procedure VisitDirect(Items: TList); overload;
    procedure VisitDirect(Items: TBlockList); overload;
    procedure VisitShared(Shared: TSharedPaths; Kind: TCaseKind); overload;
    procedure VisitShared(Shared: TSharedEntries; Kind: TCaseKind); overload;
    procedure VisitShared(Shared: TThreadList; Kind: TCaseKind); overload;
    procedure VisitShared(Shared: TSharedBlocks; Kind: TCaseKind); overload;
  end;

  generic TSharedBatch<TShared, TItems> = class(TBlockVisitor)
  private
    FShared: TShared;
    FPeers: TSimpleThreadPool;
    FReady: TEvent;
    FRemaining: Integer;
    FRequested, FAcquired: array[TClient] of Int64;
    procedure AccessList(Index: Integer);
    procedure CheckList(Kind: TCaseKind);
    function Measure(Kind: TCaseKind): TSample;
  public
    constructor Create(Pool, Peers: TSimpleThreadPool; Count, BlockSize: Integer);
    destructor Destroy; override;
    procedure Compare(const Cases: array of TCaseKind);
  end;

procedure TBlockVisitor.AddBlock(Items: TPaths; Index: Integer);
var
  Entry: TManifestEntry;
begin
  Entry := MakeEntry(Index);
  Items.Add(Entry.Directory + '/' + Entry.FileName);
end;

procedure TBlockVisitor.AddBlock(Items: TEntries; Index: Integer);
begin
  Items.Add(MakeEntry(Index));
end;

procedure TBlockVisitor.AddBlock(Items: TList; Index: Integer);
begin
  Items.Add(@FBlocks[Index]);
end;

procedure TBlockVisitor.AddBlock(Items: TBlockList; Index: Integer);
begin
  Items.Add(FBlocks[Index]);
end;

function TBlockVisitor.Matches(const Item: string; Index: Integer): Boolean;
begin
  Result := BlockIndex(Item) = Index;
end;

function TBlockVisitor.Matches(const Item: TManifestEntry; Index: Integer): Boolean;
begin
  Result := BlockIndex(Item) = Index;
end;

function TBlockVisitor.Matches(Item: Pointer; Index: Integer): Boolean;
begin
  Result := Item = @FBlocks[Index];
end;

function TBlockVisitor.Matches(Item: TBlock; Index: Integer): Boolean;
begin
  Result := (Item.Data = FBlocks[Index].Data) and (Item.Size = FBlocks[Index].Size) and
    (Item.Digest = FBlocks[Index].Digest);
end;

procedure TBlockVisitor.ProcessPath(Path: string);
begin
  ProcessRecord(FBlocks[BlockIndex(Path)]);
end;

procedure TBlockVisitor.ProcessEntry(Entry: TManifestEntry);
begin
  ProcessRecord(FBlocks[BlockIndex(Entry)]);
end;

procedure TBlockVisitor.ProcessPointer(Item: Pointer);
begin
  ProcessRecord(PBlock(Item)^);
end;

procedure TBlockVisitor.ProcessRecord(Block: TBlock);
begin
  { Signal once, even in the controls. Waiting here would deadlock
    clients that need the lock held by the caller. }
  if Block.Data = FBlocks[0].Data then
  begin
    FBlockZero := ClockTicks;
    FStart.SetEvent;
  end;
  Checksum(Block);
end;

procedure TBlockVisitor.VisitDirect(Items: TPaths);
begin
  specialize ParallelForEach<string, TPaths>(Items, @ProcessPath, ReadOnlyList, 0, FPool);
end;

procedure TBlockVisitor.VisitDirect(Items: TEntries);
begin
  specialize ParallelForEach<TManifestEntry, TEntries>(Items, @ProcessEntry, ReadOnlyList, 0, FPool);
end;

procedure TBlockVisitor.VisitDirect(Items: TList);
begin
  FPool.ParallelForEach(Items, @ProcessPointer, ReadOnlyList);
end;

procedure TBlockVisitor.VisitDirect(Items: TBlockList);
begin
  specialize ParallelForEach<TBlock, TBlockList>(Items, @ProcessRecord, ReadOnlyList, 0, FPool);
end;

generic procedure VisitControl<T, TShared, TItems>(Shared: TShared; Kind: TCaseKind;
  Visit: specialize TItemMethod<T>; Pool: TSimpleThreadPool);
var
  Locked: TItems;
  Snapshot: specialize TArray<T>;
  Buffer: TObject;
begin
  { A nil buffer pool forces a fresh array with the same copy routine. }
  CheckThreadListCaller(Pool);
  Locked := Shared.LockList;
  try
    if Kind = ckIndexed then
      Snapshot := specialize SnapshotList<T, TItems>(Locked)
    else
      Snapshot := specialize TLockedListSnapshot<T>.Capture(Locked, nil, Buffer);
  finally
    Shared.UnlockList;
  end;
  specialize ParallelForEach<T>(Snapshot, Visit, 0, Pool);
end;

procedure TBlockVisitor.VisitShared(Shared: TThreadList; Kind: TCaseKind);
begin
  case Kind of
    ckFresh:
      specialize VisitControl<Pointer, TThreadList, TList>(Shared, Kind, @ProcessPointer, FPool);
    ckCopy:
      FPool.ParallelForEach(Shared, @ProcessPointer, ListSnapshot);
  else
    FPool.ParallelForEach(Shared, @ProcessPointer);
  end;
end;

generic procedure VisitTyped<T, TShared, TItems>(Shared: TShared; Kind: TCaseKind;
  Visit: specialize TItemMethod<T>; Pool: TSimpleThreadPool);
begin
  case Kind of
    ckIndexed, ckFresh:
      specialize VisitControl<T, TShared, TItems>(Shared, Kind, Visit, Pool);
    ckCopy:
      specialize ParallelForEach<T>(Shared, Visit, ListSnapshot, 0, Pool);
  else
    specialize ParallelForEach<T>(Shared, Visit, 0, Pool);
  end;
end;

procedure TBlockVisitor.VisitShared(Shared: TSharedBlocks; Kind: TCaseKind);
begin
  specialize VisitTyped<TBlock, TSharedBlocks, TBlockList>(Shared, Kind, @ProcessRecord, FPool);
end;

procedure TBlockVisitor.VisitShared(Shared: TSharedPaths; Kind: TCaseKind);
begin
  specialize VisitTyped<string, TSharedPaths, TPaths>(Shared, Kind, @ProcessPath, FPool);
end;

procedure TBlockVisitor.VisitShared(Shared: TSharedEntries; Kind: TCaseKind);
begin
  specialize VisitTyped<TManifestEntry, TSharedEntries, TEntries>(Shared, Kind, @ProcessEntry, FPool);
end;

procedure TBlockVisitor.CompareCopies(EmptyPool: TSimpleThreadPool);
type
  TSnapshot = specialize TLockedListSnapshot<TBlock>;
  TCopyKind = (cpIndexed, cpFresh, cpReuse);
var
  Items: TBlockList;
  Times: array[TCopyKind, 1..Rounds] of Double;
  Kind: TCopyKind;
  I, Position: Integer;

  function MeasureCopy(Method: TCopyKind): Double;
  var
    Buffer: TObject;
    Values: specialize TArray<TBlock>;
    First, Last: Int64;
    Index: Integer;
  begin
    Buffer := nil;
    try
      First := ClockTicks;
      case Method of
        cpIndexed: Values := specialize SnapshotList<TBlock, TBlockList>(Items);
        cpFresh: Values := TSnapshot.Capture(Items, EmptyPool, Buffer);
        cpReuse: Values := TSnapshot.Capture(Items, FPool, Buffer);
      end;
      Last := ClockTicks;
      Result := Milliseconds(Last - First);
      if Length(Values) < Items.Count then
        raise Exception.Create('Wrong snapshot length');
      for Index := 0 to Items.Count - 1 do
        if not Matches(Values[Index], Index) then
          raise Exception.CreateFmt('Wrong snapshot at slot %d', [Index]);
    finally
      Values := nil;
      if Method = cpReuse then
        TSnapshot.Release(FPool, Buffer)
      else
        Buffer.Free;
    end;
  end;

begin
  { Time just the work normally done inside the lock. The idle client
    pool never gets a buffer back, so Fresh allocates on every pass. }
  Items := TBlockList.Create;
  try
    Items.AddRange(FBlocks);
    for Kind := Low(TCopyKind) to High(TCopyKind) do
      MeasureCopy(Kind);
    for I := 1 to Rounds do
      for Position := 0 to Ord(High(TCopyKind)) do
      begin
        Kind := TCopyKind((I - 1 + Position) mod Length(Times));
        Times[Kind, I] := MeasureCopy(Kind);
      end;
    WriteLn;
    WriteLn('Snapshot creation only | ', Length(FBlocks), ' entries | ms');
    WriteLn('Round':7, 'Indexed':12, 'Fresh':12, 'Reuse':12);
    for I := 1 to Rounds do
      WriteLn(I:7, Times[cpIndexed, I]:12:5, Times[cpFresh, I]:12:5, Times[cpReuse, I]:12:5);
    WriteLn('Median':7, Median(Times[cpIndexed]):12:5, Median(Times[cpFresh]):12:5,
      Median(Times[cpReuse]):12:5);
  finally
    Items.Free;
  end;
end;

constructor TSharedBatch.Create(Pool, Peers: TSimpleThreadPool; Count, BlockSize: Integer);
var
  I: Integer;
  Items: TItems;
begin
  inherited Create(Pool, Count, BlockSize);
  FPeers := Peers;
  FReady := TEvent.Create(nil, True, False, '');
  FStart := TEvent.Create(nil, True, False, '');
  FShared := TShared.Create;
  Items := FShared.LockList;
  try
    for I := 0 to High(FBlocks) do
      AddBlock(Items, I);
  finally
    FShared.UnlockList;
  end;
end;

destructor TSharedBatch.Destroy;
begin
  FShared.Free;
  FStart.Free;
  FReady.Free;
  inherited Destroy;
end;

procedure TSharedBatch.AccessList(Index: Integer);
var
  Client: TClient;
  Items: TItems;
  Slot: Integer;
begin
  Client := TClient(Index);
  if InterlockedDecrement(FRemaining) = 0 then
    FReady.SetEvent;
  if FStart.WaitFor(30000) <> wrSignaled then
    raise Exception.Create('No checksum callback started');

  FRequested[Client] := ClockTicks;
  Items := FShared.LockList;
  try
    FAcquired[Client] := ClockTicks;
    { Readers inspect one of the two blocks whose priority can change.
      Each writer swaps its own pair, leaving block zero in place. }
    Slot := 1 + 2 * (Index mod 2);
    if Client in [writer1, writer2] then
      Items.Exchange(Slot, Slot + 1)
    else if not Matches(Items[Slot], Slot) and
            not Matches(Items[Slot], Slot + 1) then
      raise Exception.Create('Reader found an unexpected block');
  finally
    FShared.UnlockList;
  end;
end;

procedure TSharedBatch.CheckList(Kind: TCaseKind);
var
  Items: TItems;
  I: Integer;
begin
  Items := FShared.LockList;
  try
    { Undo the two expected exchanges, then verify the entire order. }
    if writer1 in Clients[Kind] then
    begin
      Items.Exchange(1, 2);
      Items.Exchange(3, 4);
    end;
    if Items.Count <> FActiveCount then
      raise Exception.Create('Block count changed');
    for I := 0 to FActiveCount - 1 do
      if not Matches(Items[I], I) then
        raise Exception.CreateFmt('Unexpected order at slot %d', [I]);
  finally
    FShared.UnlockList;
  end;
end;

function TSharedBatch.Measure(Kind: TCaseKind): TSample;
var
  Tasks: array[TClient] of IThreadPoolTask;
  Client: TClient;
  Items: TItems;
  Started, Finished: Int64;
begin
  Prepare;
  FReady.ResetEvent;
  FStart.ResetEvent;
  FRemaining := 0;
  for Client in Clients[Kind] do
    Inc(FRemaining);
  try
    if Clients[Kind] <> [] then
    begin
      for Client in Clients[Kind] do
        Tasks[Client] := FPeers.Submit(@AccessList, Ord(Client));
      if FReady.WaitFor(30000) <> wrSignaled then
        raise Exception.Create('List clients did not start');
    end;

    if Kind = ckDirect then
    begin
      { The control uses the very same TList with locking outside the timer. }
      Items := FShared.LockList;
      try
        Started := ClockTicks;
        VisitDirect(Items);
        Finished := ClockTicks;
      finally
        FShared.UnlockList;
      end;
    end
    else
    begin
      Started := ClockTicks;
      VisitShared(FShared, Kind);
      Finished := ClockTicks;
    end;
    if FStart.WaitFor(0) <> wrSignaled then
      raise Exception.Create('Start signal missing');
  finally
    { Also release and join any submitted clients after an early failure. }
    FStart.SetEvent;
    for Client in Clients[Kind] do
      if Assigned(Tasks[Client]) then
        Tasks[Client].WaitFor;
  end;

  Result := Default(TSample);
  Result.LoopMs := Milliseconds(Finished - Started);
  Result.BlockZeroMs := Milliseconds(FBlockZero - Started);
  for Client in Clients[Kind] do
  begin
    if Tasks[Client].State <> ttsCompleted then
      raise Exception.Create('List client failed: ' + Tasks[Client].ErrorMessage);
    Result.WaitUs[Client] := 1000 * Milliseconds(FAcquired[Client] - FRequested[Client]);
    if FRequested[Client] >= Finished then
      Inc(Result.Late);
  end;
  Verify;
  CheckList(Kind);
end;

procedure Report(Kind: TCaseKind; const Samples: TSeries);
var
  Duration, BlockZero: array[1..Rounds] of Double;
  Readers, Writers: array[1..2 * Rounds] of Double;
  I, Late: Integer;
begin
  Late := 0;
  for I := 1 to Rounds do
  begin
    Duration[I] := Samples[I].LoopMs;
    BlockZero[I] := Samples[I].BlockZeroMs;
    Readers[2 * I - 1] := Samples[I].WaitUs[reader1];
    Readers[2 * I] := Samples[I].WaitUs[reader2];
    Writers[2 * I - 1] := Samples[I].WaitUs[writer1];
    Writers[2 * I] := Samples[I].WaitUs[writer2];
    Inc(Late, Samples[I].Late);
  end;
  Write(Names[Kind]:9, Median(Duration):12:5, Percentile95(Duration):12:5);
  if reader1 in Clients[Kind] then
    Write(Median(Readers):12:3, Percentile95(Readers):12:3)
  else
    Write('-':12, '-':12);
  if writer1 in Clients[Kind] then
    Write(Median(Writers):12:3, Percentile95(Writers):12:3)
  else
    Write('-':12, '-':12);
  WriteLn(Late:6, Median(BlockZero):12:5);
end;

procedure ReportCases(const Cases: array of TCaseKind; const Samples: TResults);
var
  Kind: TCaseKind;
  Client: TClient;
  I: Integer;
begin
  WriteLn('Round', 'Case':9, 'Loop_ms':12, 'R1_us':12, 'R2_us':12,
    'W1_us':12, 'W2_us':12, 'Late':6, 'Block0_ms':12);
  for I := 1 to Rounds do
    for Kind in Cases do
    begin
      Write(I:5, Names[Kind]:9, Samples[Kind, I].LoopMs:12:5);
      for Client := Low(TClient) to High(TClient) do
        if Client in Clients[Kind] then
          Write(Samples[Kind, I].WaitUs[Client]:12:3)
        else
          Write('-':12);
      WriteLn(Samples[Kind, I].Late:6, Samples[Kind, I].BlockZeroMs:12:5);
    end;
  WriteLn('Case':9, 'Loop_ms':12, 'p95_ms':12, 'Reader_us':12, 'p95_us':12,
    'Writer_us':12, 'p95_us':12, 'Late':6, 'Block0_ms':12);
  for Kind in Cases do
    Report(Kind, Samples[Kind]);
end;

procedure TSharedBatch.Compare(const Cases: array of TCaseKind);
var
  Samples: TResults;
  Kind: TCaseKind;
  I, Position: Integer;
begin
  Samples := Default(TResults);
  WriteLn;
  WriteLn(Length(FBlocks), ' blocks x ', FBlocks[0].Size, ' bytes');
  for Kind in Cases do
    Measure(Kind);
  for I := 1 to Rounds do
    for Position := 0 to High(Cases) do
    begin
      Kind := Cases[(I - 1 + Position) mod Length(Cases)];
      Samples[Kind, I] := Measure(Kind);
    end;

  ReportCases(Cases, Samples);
end;

generic procedure MeasureLockPairs<TShared>;
const
  Pairs = 1000000;
var
  Shared: TShared;
  Values: array[1..9] of Double;
  Started, Elapsed: Int64;
  Pass, I: Integer;
begin
  { Batch the calls because a single uncontended pair can take less than
    one timer tick. Include loop overhead and discard the first pass. }
  Shared := TShared.Create;
  try
    WriteLn;
    WriteLn('Uncontended LockList + UnlockList | ns per pair | ', Pairs, ' pairs per pass');
    for Pass := 0 to High(Values) do
    begin
      Started := ClockTicks;
      for I := 1 to Pairs do
      begin
        Shared.LockList;
        Shared.UnlockList;
      end;
      Elapsed := ClockTicks - Started;
      if Pass > 0 then
      begin
        Values[Pass] := Milliseconds(Elapsed) * 1000000 / Pairs;
        WriteLn('Pass ', Pass, ': ', Values[Pass]:0:3);
      end;
    end;
    WriteLn('Median ns per pair: ', Median(Values):0:3);
  finally
    Shared.Free;
  end;
end;

generic procedure RunCases<TShared, TItems>(const ListName: string; Suite: TSuite);
type
  TBatch = specialize TSharedBatch<TShared, TItems>;
var
  Pool, Peers: TSimpleThreadPool;

  procedure CompareSize(Count, BlockSize: Integer);
  var
    Batch: TBatch;
  begin
    Batch := TBatch.Create(Pool, Peers, Count, BlockSize);
    try
      if Suite = bsCompareCopies then
        Batch.Compare([ckMixed, ckIndexed, ckCopy])
      else
        Batch.Compare([ckDirect, ckIdle, ckReaders, ckWriters, ckMixed, ckCopy]);
      if (Suite = bsCompareCopies) and (BlockSize = 64) then
        Batch.CompareCopies(Peers);
    finally
      Batch.Free;
    end;
  end;

begin
  Pool := TSimpleThreadPool.Create(4);
  try
    Peers := TSimpleThreadPool.Create(4);
    try
      WriteLn('CRC-32 on ', ListName, ' | 4 workers + separate client pool | ', Rounds, ' rounds');
      if Suite = bsCompareCopies then
      begin
        WriteLn('Two readers and two writers in every case.');
        WriteLn('Mixed = locked, Indexed = previous snapshot, Copy = current ListSnapshot');
      end
      else
      begin
        WriteLn('Direct = prelocked TList, Idle = TThreadList without clients');
        WriteLn('Readers = 2, Writers = 2, Mixed = both, Copy = ListSnapshot with both');
      end;
      WriteLn('Loop in ms, LockList waits in us. Summaries show medians and p95.');
      WriteLn('Late counts requests that started at or after loop completion.');
      WriteLn('Block0_ms = time from loop entry to the callback that signals clients.');
      CompareSize(256, 4096);
      CompareSize(2048, 4096);
      if Suite <> bsPointers then
        CompareSize(131072, 64);
      specialize MeasureLockPairs<TShared>;
      WriteLn('All checksum, reader and writer checks passed.');
    finally
      Peers.Free;
    end;
  finally
    Pool.Free;
  end;
end;

procedure RunSharedListBenchmark;
begin
  specialize RunCases<TThreadList, TList>('TThreadList', bsPointers);
end;

procedure RunTypedSharedListBenchmark(CompareCopies: Boolean);
var
  Suite: TSuite;
begin
  WriteLn('Descriptor size: ', SizeOf(TBlock), ' bytes');
  if CompareCopies then
    Suite := bsCompareCopies
  else
    Suite := bsTyped;
  specialize RunCases<TSharedBlocks, TBlockList>('TThreadList<TBlock>', Suite);
end;

procedure RunManagedSharedListBenchmark;
type
  TPathBatch = specialize TSharedBatch<TSharedPaths, TPaths>;
  TEntryBatch = specialize TSharedBatch<TSharedEntries, TEntries>;
var
  Pool, Peers: TSimpleThreadPool;

  procedure CompareSize(Count, BlockSize: Integer);
  var
    Paths: TPathBatch;
    Entries: TEntryBatch;
  begin
    WriteLn('Paths | TThreadList<string>');
    Paths := TPathBatch.Create(Pool, Peers, Count, BlockSize);
    try
      Paths.Compare([ckMixed, ckIndexed, ckFresh, ckCopy]);
    finally
      Paths.Free;
    end;
    WriteLn('Records | TThreadList<TManifestEntry>');
    Entries := TEntryBatch.Create(Pool, Peers, Count, BlockSize);
    try
      Entries.Compare([ckMixed, ckIndexed, ckFresh, ckCopy]);
    finally
      Entries.Free;
    end;
  end;

begin
  Pool := TSimpleThreadPool.Create(4);
  try
    Peers := TSimpleThreadPool.Create(4);
    try
      WriteLn('Backup manifest | CRC-32 | 4 workers, 2 readers, 2 writers | ', Rounds, ' rounds');
      WriteLn('Mixed = locked, Indexed = original getter, Fresh = direct assignment, Copy = current ListSnapshot');
      WriteLn('Loop and block-zero signal in ms, LockList waits in us. Summaries show medians and p95.');
      WriteLn('Creation and cleanup are timed separately for the large lists.');
      CompareSize(2048, 4096);
      CompareSize(ManifestCount, 64);
      CompareManagedCopies(Pool, ManifestCount, Rounds);
      WriteLn('All snapshot, checksum, reader and writer checks passed.');
    finally
      Peers.Free;
    end;
  finally
    Pool.Free;
  end;
end;

generic procedure CompareResizing<T, TShared, TItems>(Pool, Peers: TSimpleThreadPool;
  const Title: string);
const
  Sizes: array[0..2] of Integer = (ManifestCount div 2, 3 * ManifestCount div 4, ManifestCount);
  Cases: array[0..2] of TCaseKind = (ckMixed, ckFresh, ckCopy);
  BlockSize = 64;
type
  TBatch = specialize TSharedBatch<TShared, TItems>;
var
  Batch: TBatch;
  Samples: array[0..High(Sizes)] of TResults;
  Original: specialize TArray<T>;
  Items: TItems;
  I, Step, Position, Index, OldCount: Integer;
  Kind: TCaseKind;
begin
  WriteLn(Title);
  Batch := TBatch.Create(Pool, Peers, ManifestCount, BlockSize);
  try
    Items := Batch.FShared.LockList;
    try
      SetLength(Original, Items.Count);
      for Index := 0 to Items.Count - 1 do
        Original[Index] := Items[Index];
    finally
      Batch.FShared.UnlockList;
    end;
    { Warm the largest snapshot. Only ckCopy uses the pool's cache. }
    for Kind in Cases do
      Batch.Measure(Kind);
    for I := 1 to Rounds do
      for Step := Low(Sizes) to High(Sizes) do
      begin
        { Resize the same list between samples, after all clients have joined. }
        Batch.ActiveCount := Sizes[Step];
        Items := Batch.FShared.LockList;
        try
          OldCount := Items.Count;
          Items.Count := Sizes[Step];
          for Index := OldCount to Items.Count - 1 do
            Items[Index] := Original[Index];
        finally
          Batch.FShared.UnlockList;
        end;
        for Position := Low(Cases) to High(Cases) do
        begin
          Kind := Cases[(I - 1 + Position) mod Length(Cases)];
          Samples[Step, Kind, I] := Batch.Measure(Kind);
        end;
      end;
    for Step := Low(Sizes) to High(Sizes) do
    begin
      WriteLn;
      WriteLn(Sizes[Step], ' blocks x ', BlockSize, ' bytes');
      ReportCases(Cases, Samples[Step]);
    end;
  finally
    Batch.Free;
  end;
end;

procedure RunResizingSharedListBenchmark;
var
  Pool, Peers: TSimpleThreadPool;
begin
  Pool := TSimpleThreadPool.Create(4);
  try
    Peers := TSimpleThreadPool.Create(4);
    try
      WriteLn('Resizing lists | CRC-32 | 4 workers, 2 readers, 2 writers | ', Rounds, ' cycles');
      WriteLn('Warm at full size, then repeat 50%, 75%, 100%. Resizing is outside the timer.');
      WriteLn('Mixed = locked, Fresh = new array, Copy = current ListSnapshot');
      WriteLn('Loop and block-zero signal in ms, LockList waits in us. Summaries show medians and p95.');
      specialize CompareResizing<Pointer, TThreadList, TList>(Pool, Peers, 'Pointers | Classes.TThreadList');
      specialize CompareResizing<TBlock, TSharedBlocks, TBlockList>(Pool, Peers, 'Blocks | TThreadList<TBlock>');
      specialize CompareResizing<string, TSharedPaths, TPaths>(Pool, Peers, 'Paths | TThreadList<string>');
      specialize CompareResizing<TManifestEntry, TSharedEntries, TEntries>(Pool, Peers, 'Records | TThreadList<TManifestEntry>');
      WriteLn('All active and inactive checksum, reader and writer checks passed.');
    finally
      Peers.Free;
    end;
  finally
    Pool.Free;
  end;
end;

const
  MaxCallers = 4;
  ConcurrentRounds = 21;
  StatsRounds = 12;

type
  { ParallelFor starts after capture and ends before snapshot release.
    Observe real overlap without delaying workers at a barrier. }
  TObservedPool = class(TSimpleThreadPool)
  public
    StartClients: TEvent;
    Expected, Active, Arrivals: Integer;
    Overlapped: Boolean;
    procedure ParallelFor(AFirstIndex, ALastIndex: Integer;
      AMethod: TThreadMethodIndex; AChunkSize: Integer = 0); overload; override;
  end;

  { Each caller needs its own output slots for the same input blocks. }
  TChecksumCaller = class(TChecksumBatch)
  private
    FFirstBlock: PByte;
    procedure VisitBlock(Block: TBlock);
    procedure VisitEntry(Entry: TManifestEntry);
  public
    procedure Run(Shared: TSharedBlocks; FirstBlock: PByte); overload;
    procedure Run(Shared: TSharedEntries; FirstBlock: PByte); overload;
  end;

  generic TConcurrentBatch<TShared, TItems> = class(specialize TSharedBatch<TShared, TItems>)
  private
    FJobs: array[1..MaxCallers] of TChecksumCaller;
    FGate: TEvent;
    FReadStats: Boolean;
    FReadings: array[1..MaxCallers] of TSnapshotCacheInfo;
    FFinished: array[1..MaxCallers] of Int64;
    procedure RunCaller(Index: Integer);
    function MeasureWave(CallerCount: Integer): TSample;
    procedure CompareCallers;
    procedure CompareSettings;
    procedure CompareStats;
  public
    procedure CompareWaves(Mode: TConcurrentMode);
  end;

procedure TObservedPool.ParallelFor(AFirstIndex, ALastIndex: Integer;
  AMethod: TThreadMethodIndex; AChunkSize: Integer);
begin
  if InterlockedIncrement(Active) = Expected then
    Overlapped := True;
  try
    if InterlockedIncrement(Arrivals) = 1 then
      StartClients.SetEvent;
    inherited ParallelFor(AFirstIndex, ALastIndex, AMethod, AChunkSize);
  finally
    InterlockedDecrement(Active);
  end;
end;

procedure TChecksumCaller.VisitBlock(Block: TBlock);
var
  Index: SizeInt;
begin
  { Descriptors may be reordered by writers. Map the stable input address
    to this caller's digest instead of writing through the shared pointer. }
  Index := (Block.Data - FFirstBlock) div Block.Size;
  Block.Digest := FBlocks[Index].Digest;
  Checksum(Block);
end;

procedure TChecksumCaller.VisitEntry(Entry: TManifestEntry);
begin
  Checksum(FBlocks[BlockIndex(Entry)]);
end;

procedure TChecksumCaller.Run(Shared: TSharedBlocks; FirstBlock: PByte);
begin
  FFirstBlock := FirstBlock;
  specialize ParallelForEach<TBlock>(Shared, @VisitBlock, ListSnapshot, 0, FPool);
end;

procedure TChecksumCaller.Run(Shared: TSharedEntries; FirstBlock: PByte);
begin
  specialize ParallelForEach<TManifestEntry>(Shared, @VisitEntry, ListSnapshot, 0, FPool);
end;

procedure TConcurrentBatch.RunCaller(Index: Integer);
begin
  if InterlockedDecrement(FRemaining) = 0 then
    FReady.SetEvent;
  if FGate.WaitFor(30000) <> wrSignaled then
    raise Exception.Create('Caller start timed out');
  FJobs[Index].Run(FShared, FBlocks[0].Data);
  if FReadStats then
    FReadings[Index] := FPool.SnapshotCacheInfo;
  FFinished[Index] := ClockTicks;
end;

function TConcurrentBatch.MeasureWave(CallerCount: Integer): TSample;
var
  Tasks: array[1..MaxCallers + 4] of IThreadPoolTask;
  Pool: TObservedPool;
  I: Integer;
  Client: TClient;
  Started, Finished: Int64;
begin
  Pool := TObservedPool(FPool);
  Pool.Expected := CallerCount;
  Pool.Arrivals := 0;
  Pool.Overlapped := False;
  Pool.StartClients := FStart;
  FStart.ResetEvent;
  FGate.ResetEvent;
  FReady.ResetEvent;
  FRemaining := CallerCount + 4;
  for I := 1 to CallerCount do
    FJobs[I].Prepare;
  try
    for I := 1 to CallerCount do
      Tasks[I] := FPeers.Submit(@RunCaller, I);
    for Client := Low(TClient) to High(TClient) do
      Tasks[CallerCount + 1 + Ord(Client)] := FPeers.Submit(@AccessList, Ord(Client));
    if FReady.WaitFor(30000) <> wrSignaled then
      raise Exception.Create('Callers and clients did not become ready');
    Started := ClockTicks;
    FGate.SetEvent;
    for I := 1 to CallerCount do
      Tasks[I].WaitFor;
  finally
    FGate.SetEvent;
    FStart.SetEvent;
    for I := 1 to CallerCount + 4 do
      if Assigned(Tasks[I]) then
        Tasks[I].WaitFor;
    Pool.StartClients := nil;
  end;
  for I := 1 to CallerCount + 4 do
    if Tasks[I].State <> ttsCompleted then
      raise Exception.Create('Concurrent task failed: ' + Tasks[I].ErrorMessage);
  if (Pool.Arrivals <> CallerCount) or (Pool.Active <> 0) then
    raise Exception.Create('Unexpected number of dispatches');
  Finished := Started;
  for I := 1 to CallerCount do
  begin
    if FFinished[I] > Finished then
      Finished := FFinished[I];
    FJobs[I].Verify;
  end;
  CheckList(ckCopy);
  Result := Default(TSample);
  Result.LoopMs := Milliseconds(Finished - Started);
  for Client := Low(TClient) to High(TClient) do
  begin
    Result.WaitUs[Client] := 1000 * Milliseconds(FAcquired[Client] - FRequested[Client]);
    if FRequested[Client] >= Finished then
      Inc(Result.Late);
  end;
end;

type
  TCacheSetting = record
    Name: string[12];
    Buffers, TotalMiB, EachMiB: Integer;
  end;

const
  CacheSettings: array[0..7] of TCacheSetting = (
    (Name: 'Off';     Buffers: 0; TotalMiB:  0; EachMiB: 0),
    (Name: 'One';     Buffers: 1; TotalMiB: 16; EachMiB: 4),
    (Name: 'Two';     Buffers: 2; TotalMiB: 16; EachMiB: 4),
    (Name: 'Total1';  Buffers: 4; TotalMiB:  1; EachMiB: 4),
    (Name: 'Total6';  Buffers: 4; TotalMiB:  6; EachMiB: 4),
    (Name: 'Each2';   Buffers: 4; TotalMiB: 16; EachMiB: 2),
    (Name: 'Default'; Buffers: 4; TotalMiB: 16; EachMiB: 4),
    (Name: 'Eight';   Buffers: 8; TotalMiB: 32; EachMiB: 8));
  SamplesPerTurn = 5;
  CacheRounds = Length(CacheSettings) * SamplesPerTurn;

procedure TConcurrentBatch.CompareSettings;
const
  MiB = 1024 * 1024;
var
  Turn, Position, Index, I, Round: Integer;
  Setting: TCacheSetting;
  Info: TSnapshotCacheInfo;
  Sample: TSample;
  Client: TClient;
  Times: array[Low(CacheSettings)..High(CacheSettings), 1..CacheRounds] of Double;
begin
  WriteLn('Case       Buffers Total_MiB Each_MiB');
  for Setting in CacheSettings do
    WriteLn(Setting.Name:9, Setting.Buffers:9, Setting.TotalMiB:10, Setting.EachMiB:9);
  WriteLn('Round     Case    Total_ms       R1_us       R2_us       W1_us       W2_us  Late  Overlap  Idle  Idle_bytes');
  { Each setting takes every position once. Clear the previous cache
    and warm the new setting before each group of timed samples. }
  for Turn := 0 to High(CacheSettings) do
    for Position := 0 to High(CacheSettings) do
    begin
      Index := (Turn + Position) mod Length(CacheSettings);
      Setting := CacheSettings[Index];
      FPool.ConfigureSnapshotCache(0);
      FPool.ConfigureSnapshotCache(Setting.Buffers, Setting.TotalMiB * MiB, Setting.EachMiB * MiB);
      MeasureWave(MaxCallers);
      for I := 1 to SamplesPerTurn do
      begin
        Round := Turn * SamplesPerTurn + I;
        Sample := MeasureWave(MaxCallers);
        Info := FPool.SnapshotCacheInfo;
        if (Info.IdleBuffers > Setting.Buffers) or
           (Info.IdleBytes > Setting.TotalMiB * MiB) or
           (Info.IdleBytes > Info.IdleBuffers * Setting.EachMiB * MiB) then
          raise Exception.Create('Snapshot cache exceeded a configured limit');
        Times[Index, Round] := Sample.LoopMs;
        Write(Round:5, Setting.Name:9, Sample.LoopMs:12:5);
        for Client := Low(TClient) to High(TClient) do
          Write(Sample.WaitUs[Client]:12:3);
        WriteLn(Sample.Late:6, Ord(TObservedPool(FPool).Overlapped):9,
          Info.IdleBuffers:6, Info.IdleBytes:12);
      end;
    end;
  WriteLn('Case        Median_ms      p95_ms');
  for Index := 0 to High(CacheSettings) do
    WriteLn(CacheSettings[Index].Name:9, Median(Times[Index]):12:5,
      Percentile95(Times[Index]):12:5);
end;

procedure TConcurrentBatch.CompareCallers;
const
  Counts: array[0..2] of Integer = (1, 2, 4);
var
  N, Position, Round: Integer;
  Client: TClient;
  Sample: TSample;
  Times: array[1..MaxCallers, 1..ConcurrentRounds] of Double;
  Overlaps: array[1..MaxCallers] of Integer;
begin
  for N in Counts do
  begin
    MeasureWave(N);
    Overlaps[N] := 0;
  end;
  WriteLn('Round Callers   Total_ms       R1_us       R2_us       W1_us       W2_us  Late  Overlap');
  for Round := 1 to ConcurrentRounds do
    for Position := 0 to High(Counts) do
    begin
      N := Counts[(Round - 1 + Position) mod Length(Counts)];
      Sample := MeasureWave(N);
      Times[N, Round] := Sample.LoopMs;
      Write(Round:5, N:8, Sample.LoopMs:11:5);
      for Client := Low(TClient) to High(TClient) do
        Write(Sample.WaitUs[Client]:12:3);
      if TObservedPool(FPool).Overlapped then
        Inc(Overlaps[N]);
      WriteLn(Sample.Late:6, Ord(TObservedPool(FPool).Overlapped):9);
    end;
  WriteLn('Callers   Median_ms      p95_ms  Overlap');
  for N in Counts do
    WriteLn(N:7, Median(Times[N]):12:5, Percentile95(Times[N]):12:5, Overlaps[N]:9);
end;

procedure TConcurrentBatch.CompareStats;
const
  Limits: array[0..1] of Integer = (2, 4);
var
  Slots, Round, Position, I: Integer;
  Client: TClient;
  Sample: TSample;
  Before, After: TSnapshotCacheInfo;
  Times: array[Boolean, 1..StatsRounds] of Double;
  ReadInfo: Boolean;
begin
  for Slots in Limits do
  begin
    { Two slots force replacements. Four can keep every caller's array. }
    FPool.ConfigureSnapshotCache(0);
    FPool.ConfigureSnapshotCache(Slots);
    FReadStats := False;
    MeasureWave(MaxCallers);
    FPool.ResetSnapshotCacheStats;
    WriteLn('Slots ', Slots);
    WriteLn('Round Read    Total_ms       R1_us       R2_us       W1_us       W2_us  Late  Overlap  Idle_bytes',
      '   Hits Misses Evicts  Peak_bytes');
    for Round := 1 to StatsRounds do
      for Position := 0 to 1 do
      begin
        { Alternate the first case. Each timed read runs on its own caller,
          after processing and before that caller records its finish time. }
        FReadStats := Odd(Round - 1 + Position);
        Before := FPool.SnapshotCacheInfo;
        Sample := MeasureWave(MaxCallers);
        After := FPool.SnapshotCacheInfo;
        if FReadStats then
          for I := 1 to MaxCallers do
            if (FReadings[I].MaxBuffers <> Slots) or
               (FReadings[I].IdleBuffers > Slots) or
               (FReadings[I].IdleBytes > FReadings[I].PeakIdleBytes) or
               (FReadings[I].PeakIdleBytes > After.PeakIdleBytes) or
               (FReadings[I].Hits < Before.Hits) or (FReadings[I].Hits > After.Hits) or
               (FReadings[I].Misses < Before.Misses) or (FReadings[I].Misses > After.Misses) then
              raise Exception.Create('Invalid concurrent cache reading');
        if (Before.MaxBuffers <> Slots) or (After.IdleBuffers > Slots) then
          raise Exception.Create('Unexpected snapshot cache configuration');
        { The workload has fixed-size entries. Every miss adds an array
          and each eviction removes one. Check the balance outside timing. }
        if (After.Hits - Before.Hits + After.Misses - Before.Misses <> MaxCallers) or
           (After.GrowthMisses <> 0) or (After.PeakIdleBytes > After.MaxIdleBytes) or
           (After.IdleBuffers - Before.IdleBuffers <>
            After.Misses - Before.Misses - (After.Evictions - Before.Evictions)) then
          raise Exception.Create('Snapshot counters disagree with the four calls');
        Times[FReadStats, Round] := Sample.LoopMs;
        Write(Round:5, Ord(FReadStats):5, Sample.LoopMs:12:5);
        for Client := Low(TClient) to High(TClient) do
          Write(Sample.WaitUs[Client]:12:3);
        WriteLn(Sample.Late:6, Ord(TObservedPool(FPool).Overlapped):9, After.IdleBytes:12,
          After.Hits - Before.Hits:7, After.Misses - Before.Misses:7,
          After.Evictions - Before.Evictions:7, After.PeakIdleBytes:12);
      end;
    WriteLn('Read   Median_ms      p95_ms');
    for ReadInfo := False to True do
      WriteLn(Ord(ReadInfo):4, Median(Times[ReadInfo]):12:5, Percentile95(Times[ReadInfo]):12:5);
  end;
end;

procedure TConcurrentBatch.CompareWaves(Mode: TConcurrentMode);
var
  I: Integer;
begin
  FGate := TEvent.Create(nil, True, False, '');
  try
    for I := 1 to MaxCallers do
      FJobs[I] := TChecksumCaller.Create(FPool, Length(FBlocks), FBlocks[0].Size);
    case Mode of
      cmCallers: CompareCallers;
      cmSettings: CompareSettings;
      cmStatistics: CompareStats;
    end;
  finally
    for I := 1 to MaxCallers do
      FJobs[I].Free;
    FGate.Free;
  end;
end;

procedure RunConcurrentSharedListBenchmark(Mode: TConcurrentMode);
type
  TBlocksBatch = specialize TConcurrentBatch<TSharedBlocks, TBlockList>;
  TEntriesBatch = specialize TConcurrentBatch<TSharedEntries, TEntries>;
var
  Pool: TObservedPool;
  Peers: TSimpleThreadPool;
  Blocks: TBlocksBatch;
  Entries: TEntriesBatch;
begin
  Pool := TObservedPool.Create(4);
  try
    Peers := TSimpleThreadPool.Create(MaxCallers + 4);
    try
      if Peers.ThreadCount < MaxCallers + 4 then
        raise Exception.Create('This benchmark needs eight client threads');
      case Mode of
        cmCallers: WriteLn('Concurrent snapshots | ', ConcurrentRounds, ' rounds');
        cmSettings: WriteLn('Snapshot settings | 4 callers | ', CacheRounds, ' rounds');
        cmStatistics: WriteLn('Snapshot statistics | 4 callers | ', StatsRounds, ' paired rounds');
      end;
      if Mode = cmStatistics then
        WriteLn('Read = 1 adds a SnapshotCacheInfo read per caller. Counters are deltas per group.');
      WriteLn('4 workers, 2 readers, 2 writers.');
      WriteLn('One shared list. Overlap = all calls in dispatch together.');
      WriteLn('Total_ms includes capture, workers and cleanup. LockList waits in us.');
      WriteLn('Blocks | TThreadList<TBlock> | 131072 x 64 bytes per caller');
      Blocks := TBlocksBatch.Create(Pool, Peers, ManifestCount, 64);
      try
        Blocks.CompareWaves(Mode);
      finally
        Blocks.Free;
      end;
      { More work per managed entry gives the other callers time to
        copy their strings while the first checksum loop is running. }
      WriteLn('Records | TThreadList<TManifestEntry> | 32768 x 512 bytes per caller');
      Entries := TEntriesBatch.Create(Pool, Peers, 32768, 512);
      try
        Entries.CompareWaves(Mode);
      finally
        Entries.Free;
      end;
      WriteLn('All concurrent checksum, reader and writer checks passed.');
    finally
      Peers.Free;
    end;
  finally
    Pool.Free;
  end;
end;

end.
