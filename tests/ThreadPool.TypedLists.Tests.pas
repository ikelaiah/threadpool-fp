unit ThreadPool.TypedLists.Tests;

{$mode objfpc}{$H+}{$J-}
{$modeswitch advancedrecords}

interface

uses
  Classes, SysUtils, SyncObjs, Generics.Collections, fpcunit, testregistry,
  ThreadPool.Types, ThreadPool.Tasks, ThreadPool.Loops, ThreadPool.Simple,
  ThreadPool.ProducerConsumer;

type
  TNumbers = specialize TThreadList<Integer>;

  TOrder = record
    Name: string;
    Quantity: Integer;
  end;
  TOrders = specialize TThreadList<TOrder>;

  TTypedThreadListTests = class(TTestCase)
  private
    FNumbers: TNumbers;
    FOrders: TOrders;
    FPool: TProducerConsumerThreadPool;
    FWriterStarted: TEvent;
    FWriter: IThreadPoolTask;
    FTotal: Integer;
    FWaiting: Integer;
    FAllReading, FContinue: TEvent;
    FProbe: string;
    procedure ReadSharedOrder(Order: TOrder);
    procedure CaptureOrders;
    procedure AddNumber(Value: Integer);
    procedure ClearNumbers;
    procedure ReadLocked(Value: Integer);
    procedure ReadAfterClear(Value: Integer);
    procedure ReplaceOrders;
    procedure ReadOrder(Order: TOrder);
    procedure TryNested;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure BothModesPassValuesAndDuplicates;
    procedure StringsUseByValueCallbacks;
    procedure SnapshotReleasesStringsAfterFailure;
    procedure LockedModeExcludesWritersUntilFailure;
    procedure SnapshotCopiesOnlyLiveEntries;
    procedure LargeSnapshotSurvivesClear;
    procedure ReuseOnlyIdleBuffers;
    procedure ReuseFourExclusiveBuffers;
    procedure SelectSmallestFittingBuffer;
    procedure SameWidthTypesKeepSeparateBuffers;
    procedure ConcurrentSnapshotsSurviveClear;
    procedure CacheLimitsAreLocalAndValidated;
    procedure CacheCountsCapacityAndTrimsOldest;
    procedure CacheHonorsCustomBufferLimit;
    procedure SnapshotStatsTrackReuseAndGrowth;
    procedure SnapshotStatsResetKeepsWarmBuffers;
    procedure SnapshotVisitsOnlyCurrentCount;
    procedure BufferFollowsChangingCounts;
    procedure RecordBufferDropsReferencesBeforeReuse;
    procedure StringBuffersAreExclusive;
    procedure CustomCopyRecordsUseFreshStorage;
    procedure OtherManagedFieldsUseFreshStorage;
    procedure ManagedRecordsCopiedOncePerEntry;
    procedure SnapshotRetainsManagedRecordsDuringReplacement;
    procedure RejectsSamePoolBeforeLock;
    procedure ValidatesArgumentsAndShutdown;
  end;

implementation

type
  TCountedOrder = record
    Name: string;
    class operator Copy(constref Source: TCountedOrder; var Dest: TCountedOrder);
  end;

var
  ProcedureTotal, OrderCopies: Integer;

class operator TCountedOrder.Copy(constref Source: TCountedOrder; var Dest: TCountedOrder);
begin
  Inc(OrderCopies);
  Dest.Name := Source.Name;
end;

procedure SumNumber(Value: Integer);
begin
  InterlockedExchangeAdd(ProcedureTotal, Value);
end;

procedure TTypedThreadListTests.SetUp;
begin
  inherited SetUp;
  FNumbers := TNumbers.Create;
  FNumbers.Duplicates := dupAccept;
  FPool := TProducerConsumerThreadPool.Create(2, 1);
end;

procedure TTypedThreadListTests.TearDown;
begin
  FPool.Free;
  FWriterStarted.Free;
  FOrders.Free;
  FNumbers.Free;
  inherited TearDown;
end;

procedure TTypedThreadListTests.AddNumber(Value: Integer);
begin
  InterlockedExchangeAdd(FTotal, Value);
end;

procedure TTypedThreadListTests.BothModesPassValuesAndDuplicates;
begin
  ProcedureTotal := 0;
  specialize ParallelForEach<Integer>(FNumbers, @SumNumber);
  specialize ParallelForEach<Integer>(FNumbers, @SumNumber, ListSnapshot);
  AssertEquals(0, ProcedureTotal);
  FNumbers.Add(4);
  FNumbers.Add(-3);
  FNumbers.Add(4);
  specialize ParallelForEach<Integer>(FNumbers, @SumNumber, 1, FPool);
  AssertEquals(5, ProcedureTotal);
  specialize ParallelForEach<Integer>(FNumbers, @AddNumber, ListSnapshot, 1, FPool);
  AssertEquals(5, FTotal);
end;

procedure AddLength(Name: string);
begin
  SumNumber(Length(Name));
end;

procedure TTypedThreadListTests.StringsUseByValueCallbacks;
type
  TNames = specialize TThreadList<string>;
var
  Names: TNames;
begin
  Names := TNames.Create;
  try
    Names.Add('Ada');
    Names.Add('Grace');
    ProcedureTotal := 0;
    specialize ParallelForEach<string>(Names, @AddLength);
    AssertEquals(8, ProcedureTotal);
    ProcedureTotal := 0;
    specialize ParallelForEach<string>(Names, @AddLength, ListSnapshot, 1, FPool);
    AssertEquals(8, ProcedureTotal);
  finally
    Names.Free;
  end;
end;

procedure RejectName(Name: string);
begin
  if Name <> '' then
    raise Exception.Create('invalid name');
end;

procedure TTypedThreadListTests.SnapshotReleasesStringsAfterFailure;
type
  TNames = specialize TThreadList<string>;
var
  Names: TNames;
  Locked: specialize TList<string>;
  Probe: string;
  Before: SizeInt;
begin
  Names := TNames.Create;
  try
    Probe := 'name-' + IntToStr(FPool.ThreadCount);
    { Warm a larger array. The failing pass below must release both
      references, even though the first callback stops the only chunk. }
    Locked := Names.LockList;
    try
      Locked.Count := 32768;
      Locked[32767] := Probe;
    finally
      Names.UnlockList;
    end;
    ProcedureTotal := 0;
    specialize ParallelForEach<string>(Names, @AddLength, ListSnapshot, 0, FPool);
    AssertEquals(Length(Probe), ProcedureTotal);

    Locked := Names.LockList;
    try
      Locked.Count := 16384;
      Locked[0] := Probe;
      Locked[16383] := Probe;
    finally
      Names.UnlockList;
    end;
    Before := StringRefCount(Probe);
    try
      specialize ParallelForEach<string>(Names, @RejectName, ListSnapshot, 16384, FPool);
      Fail('Expected a callback failure');
    except
      on E: EParallelForError do AssertTrue(Pos('invalid name', E.Message) > 0);
    end;
    AssertEquals(Before, StringRefCount(Probe));
    Names.Clear;
    AssertEquals(1, StringRefCount(Probe));

    Locked := Names.LockList;
    try
      Locked.Count := 24576;
      Locked[24575] := Probe;
    finally
      Names.UnlockList;
    end;
    ProcedureTotal := 0;
    specialize ParallelForEach<string>(Names, @AddLength, ListSnapshot, 0, FPool);
    AssertEquals(Length(Probe), ProcedureTotal);
    Names.Clear;
    AssertEquals(1, StringRefCount(Probe));
  finally
    Names.Free;
  end;
end;

procedure TTypedThreadListTests.ClearNumbers;
begin
  if Assigned(FWriterStarted) then
    FWriterStarted.SetEvent;
  FNumbers.Clear;
end;

procedure TTypedThreadListTests.ReadLocked(Value: Integer);
begin
  FWriter := FPool.Submit(@ClearNumbers);
  if FWriterStarted.WaitFor(5000) <> wrSignaled then
    raise Exception.Create('Writer did not start');
  if FWriter.WaitFor(50) then
    raise Exception.Create('Writer acquired the list during traversal');
  AddNumber(Value);
  raise Exception.Create('expected reader error');
end;

procedure TTypedThreadListTests.LockedModeExcludesWritersUntilFailure;
begin
  FNumbers.Add(17);
  FWriterStarted := TEvent.Create(nil, True, False, '');
  try
    specialize ParallelForEach<Integer>(FNumbers, @ReadLocked);
    Fail('Reader failure lost');
  except
    on E: EParallelForError do AssertTrue(E.Message, Pos('expected reader error', E.Message) > 0);
  end;
  AssertEquals(17, FTotal);
  AssertTrue('Writer still blocked', FWriter.WaitFor(5000));
  AssertTrue(FWriter.State = ttsCompleted);
end;

procedure TTypedThreadListTests.SnapshotCopiesOnlyLiveEntries;
type
  TSnapshot = specialize TLockedListSnapshot<Integer>;
var
  Locked: specialize TList<Integer>;
  Values: specialize TArray<Integer>;
  Buffer: TObject;
begin
  Locked := FNumbers.LockList;
  try
    Locked.Capacity := 4096;
    Values := TSnapshot.Capture(Locked, FPool, Buffer);
    AssertTrue(Buffer = nil);
    AssertEquals(0, Length(Values));
    Locked.Add(17);
    Locked.Add(42);
    Locked.Add(17);
    Values := TSnapshot.Capture(Locked, FPool, Buffer);
    AssertTrue(Buffer = nil);
    Locked[0] := 9;
    Locked.Clear;
  finally
    FNumbers.UnlockList;
  end;
  AssertEquals(3, Length(Values));
  AssertEquals(17, Values[0]);
  AssertEquals(42, Values[1]);
  AssertEquals(17, Values[2]);
end;

procedure TTypedThreadListTests.ReuseOnlyIdleBuffers;
type
  TSnapshot = specialize TLockedListSnapshot<Integer>;
var
  Locked: specialize TList<Integer>;
  A, B: specialize TArray<Integer>;
  First, Second: TObject;
  Previous: Pointer;
begin
  First := nil;
  Second := nil;
  Locked := FNumbers.LockList;
  try
    Locked.Count := 65536;
    Locked[0] := 7;
    A := TSnapshot.Capture(Locked, FPool, First);
    AssertTrue(Assigned(First));
    Previous := @A[0];
    Locked[0] := 12;
    B := TSnapshot.Capture(Locked, FPool, Second);
    AssertTrue(Previous <> @B[0]);
    AssertEquals(7, A[0]);
    AssertEquals(12, B[0]);

    A := nil;
    TSnapshot.Release(FPool, First);
    Locked[0] := 23;
    A := TSnapshot.Capture(Locked, FPool, First);
    AssertTrue('Reused the returned buffer', Previous = @A[0]);
    AssertEquals(23, A[0]);
    AssertEquals(12, B[0]);
  finally
    FNumbers.UnlockList;
    First.Free;
    Second.Free;
  end;
end;

procedure TTypedThreadListTests.ReuseFourExclusiveBuffers;
type
  TSnapshot = specialize TLockedListSnapshot<string>;
  TNames = specialize TList<string>;
var
  Names: TNames;
  Buffers: array[0..4] of TObject;
  Values: array[0..4] of specialize TArray<string>;
  I, J, Pass, Reused: Integer;
  Probe: string;
begin
  Names := TNames.Create;
  FillChar(Buffers, SizeOf(Buffers), 0);
  try
    Probe := 'snapshot-' + IntToStr(FPool.ThreadCount);
    for Pass := 1 to 2 do
    begin
      Reused := 0;
      for I := 0 to High(Buffers) do
      begin
        Names.Count := 32768 - Pass * 1024;
        Names[0] := Probe;
        Names[Names.Count - 1] := IntToStr(I);
        Values[I] := TSnapshot.Capture(Names, FPool, Buffers[I]);
        for J := 0 to I - 1 do
          AssertTrue('Active arrays must be distinct', @Values[J][0] <> @Values[I][0]);
        { A new array on pass two would fit its shorter count exactly.
          Spare capacity proves reuse even if the allocator recycles addresses. }
        if Length(Values[I]) > Names.Count then
          Inc(Reused);
      end;
      Names.Clear;
      AssertEquals(6, StringRefCount(Probe));
      for I := 0 to High(Buffers) do
      begin
        AssertEquals(IntToStr(I), Values[I][32768 - Pass * 1024 - 1]);
        Values[I] := nil;
        TSnapshot.Release(FPool, Buffers[I]);
      end;
      AssertEquals(1, StringRefCount(Probe));
    end;
    AssertEquals('Four buffers should survive five simultaneous calls', 4, Reused);
  finally
    for I := 0 to High(Buffers) do
      Buffers[I].Free;
    Names.Free;
  end;
end;

procedure TTypedThreadListTests.SelectSmallestFittingBuffer;
type
  TSnapshot = specialize TLockedListSnapshot<Integer>;
var
  Locked: specialize TList<Integer>;
  Small, Large: TObject;
  A, B: specialize TArray<Integer>;
begin
  Small := nil;
  Large := nil;
  Locked := FNumbers.LockList;
  try
    Locked.Count := 16384;
    A := TSnapshot.Capture(Locked, FPool, Small);
    Locked.Count := 65536;
    B := TSnapshot.Capture(Locked, FPool, Large);
    A := nil;
    B := nil;
    TSnapshot.Release(FPool, Small);
    TSnapshot.Release(FPool, Large);
    Locked.Count := 16384;
    A := TSnapshot.Capture(Locked, FPool, Small);
    AssertEquals(16384, Length(A));
    Locked.Count := 49152;
    B := TSnapshot.Capture(Locked, FPool, Large);
    AssertEquals(65536, Length(B));
  finally
    FNumbers.UnlockList;
    Small.Free;
    Large.Free;
  end;
end;

procedure TTypedThreadListTests.SameWidthTypesKeepSeparateBuffers;
type
  TIds = specialize TList<PtrInt>;
  TNames = specialize TList<string>;
  TIdSnapshot = specialize TLockedListSnapshot<PtrInt>;
  TNameSnapshot = specialize TLockedListSnapshot<string>;
var
  Ids: TIds;
  Names: TNames;
  IdValues: specialize TArray<PtrInt>;
  NameValues: specialize TArray<string>;
  Buffer: TObject;
  Pass: Integer;
begin
  { These types have the same element size but different cleanup rules.
    A shorter second pass makes each original capacity observable. }
  Ids := TIds.Create;
  Names := TNames.Create;
  try
    for Pass := 0 to 1 do
    begin
      Ids.Count := 32768 - Pass * 16384;
      Names.Count := 24576 - Pass * 8192;
      Ids[0] := 40 + Pass;
      Names[0] := 'order-' + IntToStr(Pass);
      IdValues := TIdSnapshot.Capture(Ids, FPool, Buffer);
      try
        AssertEquals(32768, Length(IdValues));
        AssertEquals(Ids[0], IdValues[0]);
      finally
        IdValues := nil;
        TIdSnapshot.Release(FPool, Buffer);
      end;
      NameValues := TNameSnapshot.Capture(Names, FPool, Buffer);
      try
        AssertEquals(24576, Length(NameValues));
        AssertEquals(Names[0], NameValues[0]);
      finally
        NameValues := nil;
        TNameSnapshot.Release(FPool, Buffer);
      end;
    end;
  finally
    Names.Free;
    Ids.Free;
  end;
end;

procedure TTypedThreadListTests.ReadSharedOrder(Order: TOrder);
begin
  if Order.Quantity = 1 then
  begin
    if InterlockedDecrement(FWaiting) = 0 then
      FAllReading.SetEvent;
    if FContinue.WaitFor(10000) <> wrSignaled then
      raise Exception.Create('Timed out waiting for the source to be cleared');
  end;
  if Order.Name <> FProbe then
    raise Exception.Create('A different snapshot replaced the order');
  InterlockedIncrement(FTotal);
end;

procedure TTypedThreadListTests.CaptureOrders;
begin
  { One chunk per caller lets four workers hold four snapshots at once. }
  specialize ParallelForEach<TOrder>(FOrders, @ReadSharedOrder, ListSnapshot, 16384, FPool);
end;

procedure TTypedThreadListTests.ConcurrentSnapshotsSurviveClear;
const
  Sizes: array[0..3] of Integer = (16384, 8192, 12288, 16383);
var
  Callers: TSimpleThreadPool;
  Jobs: array[1..4] of IThreadPoolTask;
  Locked: specialize TList<TOrder>;
  Order: TOrder;
  I, N: Integer;
begin
  FOrders := TOrders.Create;
  Callers := TSimpleThreadPool.Create(4);
  FAllReading := TEvent.Create(nil, True, False, '');
  FContinue := TEvent.Create(nil, True, False, '');
  try
    for N in Sizes do
    begin
      FProbe := 'round-' + IntToStr(N);
      Order.Name := FProbe;
      Locked := FOrders.LockList;
      try
        Locked.Count := N;
        for I := 1 to N do
        begin
          Order.Quantity := I;
          Locked[I - 1] := Order;
        end;
      finally
        FOrders.UnlockList;
      end;
      Order.Name := '';
      FWaiting := Length(Jobs);
      FTotal := 0;
      FAllReading.ResetEvent;
      FContinue.ResetEvent;
      try
        for I := Low(Jobs) to High(Jobs) do
          Jobs[I] := Callers.Submit(@CaptureOrders);
        AssertTrue('Four calls did not overlap', FAllReading.WaitFor(5000) = wrSignaled);
        { All four snapshots are checked out, so none is idle. }
        AssertEquals(0, FPool.SnapshotCacheInfo.IdleBuffers);
        if N = 8192 then
        begin
          AssertEquals(4, FPool.SnapshotCacheInfo.Hits);
          AssertEquals(4, FPool.SnapshotCacheInfo.Misses);
        end;
        { Resize the cache while all four snapshots are still live. }
        if N = 8192 then
          FPool.ConfigureSnapshotCache(0)
        else if N = 12288 then
          FPool.ConfigureSnapshotCache(2);
        FOrders.Clear;
      finally
        FContinue.SetEvent;
        for I := Low(Jobs) to High(Jobs) do
          if Assigned(Jobs[I]) then
            Jobs[I].WaitFor;
      end;
      for I := Low(Jobs) to High(Jobs) do
        AssertTrue(Jobs[I].ErrorMessage, Jobs[I].State = ttsCompleted);
      AssertEquals(N * Length(Jobs), FTotal);
      AssertEquals('Idle buffers retained strings', 1, StringRefCount(FProbe));
      { A return rejected after disabling reuse never became idle. Only
        the last pass displaces arrays from the two-slot cache. }
      if N = 16383 then
        AssertEquals(2, FPool.SnapshotCacheInfo.Evictions)
      else
        AssertEquals(0, FPool.SnapshotCacheInfo.Evictions);
      { Calls that started with reuse off received ordinary temporary
        arrays. The next pass can warm the newly enabled cache. }
      if N = 12288 then
        AssertEquals(0, FPool.SnapshotCacheInfo.IdleBuffers)
      else
        AssertEquals(FPool.SnapshotCacheInfo.MaxBuffers, FPool.SnapshotCacheInfo.IdleBuffers);
    end;
  finally
    Callers.Free;
    FContinue.Free;
    FAllReading.Free;
  end;
end;

procedure TTypedThreadListTests.CacheLimitsAreLocalAndValidated;
const
  MiB = 1024 * 1024;
var
  Other: TSimpleThreadPool;
  Info: TSnapshotCacheInfo;

  procedure Reject(Count: Integer; Total, PerBuffer: SizeInt);
  begin
    try
      FPool.ConfigureSnapshotCache(Count, Total, PerBuffer);
      Fail('Negative snapshot limit accepted');
    except
      on E: EArgumentOutOfRangeException do ;
    end;
    Info := FPool.SnapshotCacheInfo;
    AssertEquals(7, Info.MaxBuffers);
    AssertEquals(9 * MiB, Info.MaxIdleBytes);
    AssertEquals(5 * MiB, Info.MaxBufferBytes);
  end;

begin
  Other := TSimpleThreadPool.Create(4);
  try
    FPool.ConfigureSnapshotCache(7, 9 * MiB, 5 * MiB);
    Reject(-1, 0, 0);
    Reject(0, -1, 0);
    Reject(0, 0, -1);
    Info := Other.SnapshotCacheInfo;
    AssertEquals(4, Info.MaxBuffers);
    AssertEquals(16 * MiB, Info.MaxIdleBytes);
    AssertEquals(4 * MiB, Info.MaxBufferBytes);
    Other.ConfigureSnapshotCache(0);
    AssertEquals(7, FPool.SnapshotCacheInfo.MaxBuffers);
    FPool.ConfigureSnapshotCache;
    AssertEquals(4, FPool.SnapshotCacheInfo.MaxBuffers);
  finally
    Other.Free;
  end;
end;

procedure TTypedThreadListTests.CacheCountsCapacityAndTrimsOldest;
const
  UnitBytes = 64 * 1024;
  Slots = UnitBytes div SizeOf(Integer);
type
  TSnapshot = specialize TLockedListSnapshot<Integer>;
var
  Items: specialize TList<Integer>;
  Buffers: array[1..6] of TObject;
  Values: specialize TArray<Integer>;
  I: Integer;

  procedure Check(Count, Units: Integer);
  var
    Info: TSnapshotCacheInfo;
  begin
    Info := FPool.SnapshotCacheInfo;
    AssertEquals(Count, Info.IdleBuffers);
    AssertEquals(Units * UnitBytes, Info.IdleBytes);
  end;

begin
  Items := specialize TList<Integer>.Create;
  FillChar(Buffers, SizeOf(Buffers), 0);
  try
    FPool.ConfigureSnapshotCache(6, 21 * UnitBytes);
    for I := 1 to 6 do
    begin
      Items.Count := Slots * I;
      Values := TSnapshot.Capture(Items, FPool, Buffers[I]);
      AssertTrue(Assigned(Buffers[I]));
      Values := nil;
    end;
    Check(0, 0);
    for I := 1 to 6 do
      TSnapshot.Release(FPool, Buffers[I]);
    Check(6, 21);
    FPool.ConfigureSnapshotCache(5, 21 * UnitBytes);
    Check(5, 20);
    FPool.ConfigureSnapshotCache(5, 15 * UnitBytes);
    Check(3, 15);
    FPool.ConfigureSnapshotCache(5, 15 * UnitBytes, 5 * UnitBytes);
    Check(2, 9);
    Items.Count := Slots;
    Values := TSnapshot.Capture(Items, FPool, Buffers[1]);
    AssertEquals(4 * Slots, Length(Values));
    Check(1, 5);
    Values := nil;
    TSnapshot.Release(FPool, Buffers[1]);
    Check(2, 9);
    FPool.ConfigureSnapshotCache(5, 0);
    Check(0, 0);
    AssertEquals(6, FPool.SnapshotCacheInfo.Evictions);
    Values := TSnapshot.Capture(Items, FPool, Buffers[1]);
    AssertTrue(Buffers[1] = nil);
  finally
    for I := 1 to 6 do
      Buffers[I].Free;
    Items.Free;
  end;
end;

procedure TTypedThreadListTests.CacheHonorsCustomBufferLimit;
const
  MiB = 1024 * 1024;
type
  TSnapshot = specialize TLockedListSnapshot<Integer>;
var
  Items: specialize TList<Integer>;
  Values: specialize TArray<Integer>;
  Buffer: TObject;

  procedure Capture(Bytes: Integer; ExpectedCapacity: Integer);
  begin
    Items.Count := Bytes div SizeOf(Integer);
    Values := TSnapshot.Capture(Items, FPool, Buffer);
    try
      AssertEquals(ExpectedCapacity > 0, Assigned(Buffer));
      if Assigned(Buffer) then
        AssertEquals(ExpectedCapacity, Length(Values) * SizeOf(Integer));
    finally
      Values := nil;
      TSnapshot.Release(FPool, Buffer);
    end;
  end;

begin
  Items := specialize TList<Integer>.Create;
  try
    FPool.ConfigureSnapshotCache(8, 5 * MiB, 6 * MiB);
    Capture(4 * MiB, 4 * MiB);
    Capture(4 * MiB + 4, 5 * MiB);
    Capture(5 * MiB + 4, 0);
    AssertEquals(5 * MiB, FPool.SnapshotCacheInfo.IdleBytes);
    AssertEquals(1, FPool.SnapshotCacheInfo.GrowthMisses);
    AssertEquals(2, FPool.SnapshotCacheInfo.Misses);
    FPool.ConfigureSnapshotCache(8, 5 * MiB, 0);
    Capture(MiB, 0);
    AssertEquals(0, FPool.SnapshotCacheInfo.IdleBytes);
  finally
    Items.Free;
  end;
end;

procedure TTypedThreadListTests.SnapshotStatsTrackReuseAndGrowth;
const
  Slots = 16384;
  Bytes = Slots * SizeOf(Integer);
var
  Info: TSnapshotCacheInfo;

  procedure Visit(N: Integer);
  var
    Locked: specialize TList<Integer>;
  begin
    Locked := FNumbers.LockList;
    try
      Locked.Count := N;
    finally
      FNumbers.UnlockList;
    end;
    specialize ParallelForEach<Integer>(FNumbers, @AddNumber, ListSnapshot, 0, FPool);
  end;

begin
  FPool.ConfigureSnapshotCache(2, 4 * Bytes, 2 * Bytes);
  Visit(0);
  Visit(Slots - 1);
  Visit(2 * Slots + 1);
  Info := FPool.SnapshotCacheInfo;
  AssertEquals(0, Info.Hits);
  AssertEquals(0, Info.Misses);
  AssertEquals(0, Info.PeakIdleBytes);

  Visit(Slots);
  Visit(Slots);
  Visit(Slots + 1);
  Visit(Slots);
  Info := FPool.SnapshotCacheInfo;
  AssertEquals(2, Info.Hits);
  AssertEquals(2, Info.Misses);
  AssertEquals(1, Info.GrowthMisses);
  AssertEquals(0, Info.Evictions);
  AssertEquals(Bytes + Bytes div 2, Info.IdleBytes);
  AssertEquals(Info.IdleBytes, Info.PeakIdleBytes);

  FPool.ConfigureSnapshotCache(0);
  Visit(Slots);
  Info := FPool.SnapshotCacheInfo;
  AssertEquals(2, Info.Hits);
  AssertEquals(2, Info.Misses);
  AssertEquals(1, Info.Evictions);
  AssertEquals(0, Info.IdleBytes);
  AssertEquals(Bytes + Bytes div 2, Info.PeakIdleBytes);
end;

procedure TTypedThreadListTests.SnapshotStatsResetKeepsWarmBuffers;
type
  TSnapshot = specialize TLockedListSnapshot<Integer>;
var
  Other: TSimpleThreadPool;
  Locked: specialize TList<Integer>;
  First, Second: TObject;
  Values: specialize TArray<Integer>;
  Info: TSnapshotCacheInfo;
begin
  First := nil;
  Second := nil;
  Other := TSimpleThreadPool.Create(4);
  Locked := FNumbers.LockList;
  try
    Locked.Count := 16384;
    FPool.ConfigureSnapshotCache(1);
    Values := TSnapshot.Capture(Locked, FPool, First);
    Values := nil;
    Values := TSnapshot.Capture(Locked, FPool, Second);
    Values := nil;
    AssertEquals(2, FPool.SnapshotCacheInfo.Misses);
    AssertEquals(0, Other.SnapshotCacheInfo.Misses);
    AssertEquals(0, FPool.SnapshotCacheInfo.IdleBytes);
    TSnapshot.Release(FPool, First);
    TSnapshot.Release(FPool, Second);
    AssertEquals(1, FPool.SnapshotCacheInfo.Evictions);
    AssertEquals(65536, FPool.SnapshotCacheInfo.PeakIdleBytes);
    FPool.ResetSnapshotCacheStats;
    Info := FPool.SnapshotCacheInfo;
    AssertEquals(1, Info.MaxBuffers);
    AssertEquals(1, Info.IdleBuffers);
    AssertEquals(65536, Info.PeakIdleBytes);
    AssertEquals(0, Info.Hits + Info.Misses + Info.Evictions + Info.GrowthMisses);
    Values := TSnapshot.Capture(Locked, FPool, First);
    AssertEquals(1, FPool.SnapshotCacheInfo.Hits);
    AssertEquals(0, FPool.SnapshotCacheInfo.IdleBytes);
    FPool.ResetSnapshotCacheStats;
    AssertEquals(0, FPool.SnapshotCacheInfo.PeakIdleBytes);
    Values := nil;
    TSnapshot.Release(FPool, First);
    AssertEquals(65536, FPool.SnapshotCacheInfo.PeakIdleBytes);
    AssertEquals(0, FPool.SnapshotCacheInfo.Hits);
  finally
    FNumbers.UnlockList;
    Other.Free;
    First.Free;
    Second.Free;
  end;
end;

procedure TTypedThreadListTests.SnapshotVisitsOnlyCurrentCount;
const
  Sizes: array[0..6] of Integer = (65536, 16385, 49152, 0, 1, 65537, 65538);
var
  N, I: Integer;
  Locked: specialize TList<Integer>;
begin
  for N in Sizes do
  begin
    Locked := FNumbers.LockList;
    try
      Locked.Count := N;
      for I := 0 to N - 1 do
        Locked[I] := 1;
    finally
      FNumbers.UnlockList;
    end;
    FTotal := 0;
    specialize ParallelForEach<Integer>(FNumbers, @AddNumber, ListSnapshot, 0, FPool);
    AssertEquals('Visited spare slots or skipped live entries', N, FTotal);
  end;
end;

procedure TTypedThreadListTests.BufferFollowsChangingCounts;
type
  TSnapshot = specialize TLockedListSnapshot<Integer>;
var
  Locked: specialize TList<Integer>;
  Values: specialize TArray<Integer>;
  Buffer: TObject;
  Previous: Pointer;

  procedure Check(N: Integer; ExpectReuse: Boolean);
  begin
    Locked.Count := N;
    Locked[N - 1] := N;
    Values := TSnapshot.Capture(Locked, FPool, Buffer);
    try
      AssertTrue(Assigned(Buffer));
      AssertTrue(Length(Values) >= N);
      AssertTrue(Length(Values) * SizeOf(Integer) <= 4 * 1024 * 1024);
      if ExpectReuse then
        AssertTrue('Expected the same backing array at ' + IntToStr(N), Previous = @Values[0]);
      AssertEquals(N, Values[N - 1]);
      Previous := @Values[0];
    finally
      Values := nil;
      TSnapshot.Release(FPool, Buffer);
    end;
  end;

begin
  Previous := nil;
  Locked := FNumbers.LockList;
  try
    Check(65536, False);
    Check(16384, True);
    Check(49152, True);
    Check(65537, False);
    Check(65538, True);
    Check(900000, False);
    Check(900001, False);
    Check(1048576, True);
    Locked.Count := 1048577;
    Values := TSnapshot.Capture(Locked, FPool, Buffer);
    AssertTrue('Oversized array cached', Buffer = nil);
    Values := nil;
    Check(65536, True);
  finally
    FNumbers.UnlockList;
  end;
end;

procedure TTypedThreadListTests.ManagedRecordsCopiedOncePerEntry;
type
  TSnapshot = specialize TLockedListSnapshot<TCountedOrder>;
  TListOfOrders = specialize TList<TCountedOrder>;
var
  Source: TListOfOrders;
  Order: TCountedOrder;
  Values: specialize TArray<TCountedOrder>;
  Buffer: TObject;
  I: Integer;
begin
  Source := TListOfOrders.Create;
  try
    Source.Capacity := 64;
    for I := 1 to 3 do
    begin
      Order.Name := 'order-' + IntToStr(I);
      Source.Add(Order);
    end;
    Order.Name := '';
    OrderCopies := 0;
    Values := TSnapshot.Capture(Source, FPool, Buffer);
    AssertEquals('One managed assignment per entry', Source.Count, OrderCopies);
  finally
    Source.Free;
  end;
  AssertEquals(3, Length(Values));
  for I := 0 to High(Values) do
    AssertEquals('order-' + IntToStr(I + 1), Values[I].Name);
end;

procedure TTypedThreadListTests.RecordBufferDropsReferencesBeforeReuse;
type
  TSnapshot = specialize TLockedListSnapshot<TOrder>;
var
  Locked: specialize TList<TOrder>;
  Buffer: TObject;
  Values: specialize TArray<TOrder>;
  Previous: Pointer;
  Order: TOrder;
begin
  Buffer := nil;
  FOrders := TOrders.Create;
  Locked := FOrders.LockList;
  try
    Locked.Count := 16384;
    Order.Name := 'last-' + IntToStr(Locked.Count);
    Order.Quantity := 5;
    Locked[Locked.Count - 1] := Order;
    Values := TSnapshot.Capture(Locked, FPool, Buffer);
    AssertTrue('Expected reusable record storage', Assigned(Buffer));
    Previous := @Values[0];
    Locked.Clear;
    AssertEquals('last-16384', Values[High(Values)].Name);
    AssertEquals(2, StringRefCount(Order.Name));
    Values := nil;
    TSnapshot.Release(FPool, Buffer);
    AssertEquals('Idle array retained a record field', 1, StringRefCount(Order.Name));

    Locked.Count := 8192;
    Locked[0] := Order;
    Values := TSnapshot.Capture(Locked, FPool, Buffer);
    AssertTrue(Previous = @Values[0]);
    AssertEquals(Order.Name, Values[0].Name);
    AssertEquals('', Values[High(Values)].Name);
    AssertEquals(0, Values[High(Values)].Quantity);
  finally
    FOrders.UnlockList;
    Values := nil;
    TSnapshot.Release(FPool, Buffer);
  end;
end;

procedure TTypedThreadListTests.StringBuffersAreExclusive;
type
  TSnapshot = specialize TLockedListSnapshot<string>;
  TNames = specialize TList<string>;
var
  Source: TNames;
  A, B: specialize TArray<string>;
  First, Second: TObject;
  Previous: Pointer;
  Probe: string;
begin
  First := nil;
  Second := nil;
  Source := TNames.Create;
  try
    Source.Count := 16384;
    Probe := 'name-' + IntToStr(Source.Count);
    Source[0] := Probe;
    Source[1] := Probe;
    A := TSnapshot.Capture(Source, FPool, First);
    AssertTrue(Assigned(First));
    Previous := @A[0];
    Source[0] := 'changed';
    Source[1] := '';
    B := TSnapshot.Capture(Source, FPool, Second);
    AssertTrue(Previous <> @B[0]);
    AssertEquals(Probe, A[0]);
    AssertEquals('changed', B[0]);
    A := nil;
    TSnapshot.Release(FPool, First);
    AssertEquals('Idle array retained duplicate strings', 1, StringRefCount(Probe));

    Source.Count := 12288;
    Source[0] := '';
    A := TSnapshot.Capture(Source, FPool, First);
    AssertTrue(Previous = @A[0]);
    AssertEquals('', A[0]);
    AssertEquals('changed', B[0]);
  finally
    Source.Free;
    A := nil;
    B := nil;
    TSnapshot.Release(FPool, First);
    TSnapshot.Release(FPool, Second);
  end;
end;

procedure TTypedThreadListTests.CustomCopyRecordsUseFreshStorage;
type
  TSnapshot = specialize TLockedListSnapshot<TCountedOrder>;
  TSource = specialize TList<TCountedOrder>;
var
  Source: TSource;
  Buffer: TObject;
  Values: specialize TArray<TCountedOrder>;
begin
  Buffer := nil;
  Source := TSource.Create;
  try
    Source.Count := 16384;
    OrderCopies := 0;
    Values := TSnapshot.Capture(Source, FPool, Buffer);
    AssertTrue('Custom copy requires fresh storage', Buffer = nil);
    AssertEquals(0, FPool.SnapshotCacheInfo.Misses);
    AssertEquals(Length(Values), OrderCopies);
  finally
    Buffer.Free;
    Source.Free;
  end;
end;

procedure TTypedThreadListTests.OtherManagedFieldsUseFreshStorage;
type
  TAttachment = record
    Name: string;
    Data: TBytes;
  end;
  TSnapshot = specialize TLockedListSnapshot<TAttachment>;
  TSource = specialize TList<TAttachment>;
var
  Source: TSource;
  Buffer: TObject;
  Values: specialize TArray<TAttachment>;
  Item: TAttachment;
begin
  Buffer := nil;
  Source := TSource.Create;
  try
    Source.Count := 16384;
    Item.Name := 'file-' + IntToStr(Source.Count);
    SetLength(Item.Data, 1);
    Item.Data[0] := 42;
    Source[0] := Item;
    Values := TSnapshot.Capture(Source, FPool, Buffer);
    AssertTrue('Mixed managed fields require fresh storage', Buffer = nil);
    Source.Clear;
    AssertEquals(Item.Name, Values[0].Name);
    AssertEquals(42, Values[0].Data[0]);
  finally
    Buffer.Free;
    Source.Free;
  end;
end;

procedure TTypedThreadListTests.ReadAfterClear(Value: Integer);
var
  Writer: IThreadPoolTask;
begin
  { One chunk makes the order deterministic. Release the source buffer
    before reading the remaining values from the snapshot. }
  if Value = 1 then
  begin
    Writer := FPool.Submit(@ClearNumbers);
    if not Writer.WaitFor(5000) then
      raise Exception.Create('Writer could not clear the live list');
    if Writer.State <> ttsCompleted then
      raise Exception.Create(Writer.ErrorMessage);
  end;
  Inc(FTotal);
  if Value <> FTotal then
    raise Exception.CreateFmt('Unexpected value at position %d', [FTotal]);
end;

procedure TTypedThreadListTests.LargeSnapshotSurvivesClear;
const
  Count = 65537;
var
  I: Integer;
  Locked: specialize TList<Integer>;
begin
  Locked := FNumbers.LockList;
  try
    Locked.Capacity := Count + 1024;
    Locked.Count := Count;
  finally
    FNumbers.UnlockList;
  end;
  { Fill the idle buffer with zeros. The next pass must refresh every
    block, including the four bytes beyond the last 128 KiB boundary. }
  specialize ParallelForEach<Integer>(FNumbers, @AddNumber, ListSnapshot, Count);
  Locked := FNumbers.LockList;
  try
    for I := 1 to Count do
      Locked[I - 1] := I;
  finally
    FNumbers.UnlockList;
  end;
  specialize ParallelForEach<Integer>(FNumbers, @ReadAfterClear, ListSnapshot, Count);
  AssertEquals(Count, FTotal);
end;

procedure TTypedThreadListTests.ReplaceOrders;
var
  Order: TOrder;
begin
  FOrders.Clear;
  Order.Name := 'later';
  Order.Quantity := 99;
  FOrders.Add(Order);
end;

procedure TTypedThreadListTests.ReadOrder(Order: TOrder);
var
  Writer: IThreadPoolTask;
begin
  { A single chunk visits the second record after the live list is cleared. }
  if Order.Quantity = 1 then
  begin
    Writer := FPool.Submit(@ReplaceOrders);
    if not Writer.WaitFor(5000) then
      raise Exception.Create('Snapshot still holds the lock');
    if Writer.State <> ttsCompleted then
      raise Exception.Create(Writer.ErrorMessage);
  end;
  if Order.Name <> 'order-' + IntToStr(Order.Quantity) then
    raise Exception.Create('Unexpected record in snapshot');
  AddNumber(Order.Quantity);
end;

procedure TTypedThreadListTests.SnapshotRetainsManagedRecordsDuringReplacement;
const
  Counts: array[0..2] of Integer = (16384, 8192, 12288);
var
  Order: TOrder;
  I, Count: Integer;
begin
  FOrders := TOrders.Create;
  FOrders.Duplicates := dupAccept;
  { A writer replaces the source during each pass, including after
    shrinking and regrowing the list inside the first array's capacity. }
  for Count in Counts do
  begin
    FOrders.Clear;
    for I := 1 to Count do
    begin
      Order.Name := 'order-' + IntToStr(I);
      Order.Quantity := I;
      FOrders.Add(Order);
    end;
    Order.Name := '';
    FTotal := 0;
    specialize ParallelForEach<TOrder>(FOrders, @ReadOrder, ListSnapshot, Count);
    AssertEquals(Count * (Count + 1) div 2, FTotal);
  end;
end;

procedure TTypedThreadListTests.TryNested;
begin
  try
    specialize ParallelForEach<Integer>(FNumbers, @SumNumber, 0, FPool);
  except
    on E: EThreadPoolDeadlock do AddNumber(1);
  end;
  try
    specialize ParallelForEach<Integer>(FNumbers, @SumNumber, ListSnapshot, 0, FPool);
  except
    on E: EThreadPoolDeadlock do AddNumber(1);
  end;
end;

procedure TTypedThreadListTests.RejectsSamePoolBeforeLock;
var
  Task: IThreadPoolTask;
begin
  FNumbers.LockList;
  try
    Task := FPool.Submit(@TryNested);
    AssertTrue('Worker waited for the lock', Task.WaitFor(5000));
    AssertEquals(2, FTotal);
  finally
    FNumbers.UnlockList;
  end;
end;

procedure TTypedThreadListTests.ValidatesArgumentsAndShutdown;
begin
  try
    specialize ParallelForEach<Integer>(TNumbers(nil), @SumNumber);
    Fail('Nil list accepted');
  except
    on E: EArgumentException do ;
  end;
  try
    specialize ParallelForEach<Integer>(FNumbers, TThreadProcedureIndex(nil), ListSnapshot);
    Fail('Nil procedure accepted');
  except
    on E: EArgumentException do ;
  end;
  try
    specialize ParallelForEach<Integer>(FNumbers, @SumNumber, -1);
    Fail('Negative chunk size accepted');
  except
    on E: EArgumentOutOfRangeException do ;
  end;
  FNumbers.Add(2);
  FPool.Shutdown;
  try
    specialize ParallelForEach<Integer>(FNumbers, @SumNumber, ListSnapshot, 1, FPool);
    Fail('Stopped pool accepted work');
  except
    on E: EThreadPoolShutdown do ;
  end;
end;

initialization
  RegisterTest(TTypedThreadListTests);

end.
