unit ThreadPool.ForEach.Tests;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, SysUtils, SyncObjs, FGL, Generics.Collections, fpcunit, testregistry,
  ThreadPool.Types, ThreadPool.Tasks, ThreadPool.Simple,
  ThreadPool.ProducerConsumer, ThreadPool.Loops;

type
  TOrder = record
    Customer: string;
    Quantity: Integer;
  end;

  TForEachTests = class(TTestCase)
  private
    FTotal, FCount: Integer;
    FPool: TProducerConsumerThreadPool;
    FProbe: string;
    FObservedRefs: SizeInt;
    FShared: Classes.TThreadList;
    FWriteStarted: TEvent;
    FWriter: IThreadPoolTask;
    procedure ClearShared;
    procedure ReadWhileWriterWaits(Item: Pointer);
    procedure ReplaceShared;
    procedure ReadSnapshot(Item: Pointer);
    procedure TryNestedSharedLoop;
    procedure ObserveName(const Name: string);
    procedure ObserveOrder(Order: TOrder);
    procedure AddNumber(Value: Integer);
    procedure AddName(const Name: string);
    procedure AddOrder(Order: TOrder);
    procedure FailOnTwo(Value: Integer);
    procedure NestedLoop;
  published
    procedure ArrayVisitsValuesIncludingDuplicates;
    procedure DynamicArrayAcceptsAPlainProcedure;
    procedure EmptyInputsDoNothing;
    procedure StringsAndStringListsUseTheSameCallback;
    procedure GenericArraysAcceptManagedRecords;
    procedure GenericListsPassTypedItems;
    procedure TypedListCanUseAPrivatePool;
    procedure StringArrayBorrowsStorage;
    procedure RecordArrayBorrowsStorage;
    procedure ListStillSnapshotsEntries;
    procedure DirectStringListBorrowsEntries;
    procedure DirectTypedListBorrowsEntries;
    procedure DirectPointerListPreservesNil;
    procedure DirectListRejectsInvalidArguments;
    procedure DirectListWaitsAfterFailure;
    procedure ThreadListBlocksWritersAndUnlocksOnFailure;
    procedure ThreadListSnapshotReleasesBeforeFirstCallback;
    procedure ThreadListSnapshotChecksArgumentsAndFailures;
    procedure PointerSnapshotReusesLargerArray;
    procedure ThreadListRejectsSamePoolBeforeLock;
    procedure EmptyManagedArraysDoNothing;
    procedure PointerListPreservesNilEntries;
    procedure BoundedLoopWaitsForOtherChunksOnFailure;
    procedure SamePoolNestingIsRejected;
    procedure ShutdownRejectsWork;
    procedure InvalidArgumentsAreRejected;
  end;

implementation

var
  ProcedureTotal: Integer;

procedure SumValue(Value: Integer);
begin
  InterlockedExchangeAdd(ProcedureTotal, Value);
end;

procedure SumPointer(Item: Pointer);
begin
  if Item = nil then
    SumValue(1)
  else
    SumValue(PInteger(Item)^);
end;

procedure TForEachTests.AddNumber(Value: Integer);
begin
  InterlockedIncrement(FCount);
  InterlockedExchangeAdd(FTotal, Value);
end;

procedure TForEachTests.AddName(const Name: string);
begin
  AddNumber(Length(Name));
end;

procedure TForEachTests.AddOrder(Order: TOrder);
begin
  if Order.Customer = 'Pat' then
    AddNumber(Order.Quantity);
end;

procedure TForEachTests.FailOnTwo(Value: Integer);
begin
  if Value = 2 then
    raise Exception.Create('bad item');
  AddNumber(Value);
end;

procedure TForEachTests.NestedLoop;
begin
  try
    FPool.ParallelForEach([4, 5], @AddNumber);
  except
    on E: EThreadPoolDeadlock do
      InterlockedIncrement(FCount);
  end;
end;

procedure TForEachTests.ArrayVisitsValuesIncludingDuplicates;
const
  Values: array[-1..2] of Integer = (7, -3, 7, 40);
begin
  ParallelForEach(Values, @AddNumber, 2);
  AssertEquals(4, FCount);
  AssertEquals(51, FTotal);
end;

procedure TForEachTests.DynamicArrayAcceptsAPlainProcedure;
var
  Values: array of Integer;
begin
  Values := [50, 20, 30];
  ProcedureTotal := 0;
  GlobalThreadPool.ParallelForEach(Values, @SumValue);
  AssertEquals(100, ProcedureTotal);
end;

procedure TForEachTests.EmptyInputsDoNothing;
var
  Values: array of Integer;
  Names: TStringList;
begin
  Values := nil;
  ParallelForEach(Values, @AddNumber);
  Names := TStringList.Create;
  try
    ParallelForEach(Names, @AddName);
    AssertEquals(0, FCount);
  finally
    Names.Free;
  end;
end;

procedure TForEachTests.StringsAndStringListsUseTheSameCallback;
var
  Names: TStringList;
begin
  ParallelForEach(['Ada', 'Lin'], @AddName);
  Names := TStringList.Create;
  try
    Names.Add('Grace');
    Names.Add('');
    Names.Add('Grace');
    ParallelForEach(Names, @AddName, 1);
  finally
    Names.Free;
  end;
  AssertEquals(5, FCount);
  AssertEquals(16, FTotal);
end;

procedure TForEachTests.GenericArraysAcceptManagedRecords;
var
  Orders: array[1..2] of TOrder;
begin
  Orders[1].Customer := 'Pat';
  Orders[1].Quantity := 23;
  Orders[2].Customer := 'Alex';
  Orders[2].Quantity := 7;
  specialize ParallelForEach<TOrder>(Orders, @AddOrder);
  AssertEquals(23, FTotal);
end;

procedure TForEachTests.GenericListsPassTypedItems;
type
  TIntList = specialize TFPGList<Integer>;
var
  Numbers: TIntList;
begin
  Numbers := TIntList.Create;
  try
    Numbers.Add(10);
    Numbers.Add(80);
    specialize ParallelForEach<Integer, TIntList>(Numbers, @AddNumber);
    AssertEquals(90, FTotal);
  finally
    Numbers.Free;
  end;
end;

procedure TForEachTests.TypedListCanUseAPrivatePool;
type
  TIntList = specialize TList<Integer>;
var
  Numbers: TIntList;
begin
  Numbers := TIntList.Create;
  try
    Numbers.Add(13);
    Numbers.Add(21);
    FPool := TProducerConsumerThreadPool.Create(4, 1);
    try
      ProcedureTotal := 0;
      specialize ParallelForEach<Integer, TIntList>(Numbers, @SumValue, 1, FPool);
      AssertEquals(34, ProcedureTotal);
      FPool.Shutdown;
      try
        specialize ParallelForEach<Integer, TIntList>(Numbers, @SumValue, 1, FPool);
        Fail('The requested pool was ignored');
      except
        on E: EThreadPoolShutdown do ;
      end;
    finally
      FPool.Free;
    end;
  finally
    Numbers.Free;
  end;
end;

{ A single chunk visits the first entry before the probe. A collection
  snapshot would hold an extra reference to the unvisited string. }
procedure TForEachTests.ObserveName(const Name: string);
begin
  if Name = 'first' then
    FObservedRefs := StringRefCount(FProbe);
end;

procedure TForEachTests.ObserveOrder(Order: TOrder);
begin
  ObserveName(Order.Customer);
end;

procedure TForEachTests.StringArrayBorrowsStorage;
var
  Names: array of string;
  Before: SizeInt;
begin
  FProbe := IntToStr(1234);
  Names := ['first', FProbe];
  Before := StringRefCount(FProbe);
  ParallelForEach(Names, @ObserveName, 2);
  AssertEquals(Before, FObservedRefs);
end;

procedure TForEachTests.RecordArrayBorrowsStorage;
var
  Orders: array[-2..-1] of TOrder;
  Before: SizeInt;
begin
  FProbe := IntToStr(1234);
  Orders[-2].Customer := 'first';
  Orders[-1].Customer := FProbe;
  Before := StringRefCount(FProbe);
  specialize ParallelForEach<TOrder>(Orders, @ObserveOrder, 2);
  AssertEquals(Before, FObservedRefs);
end;

procedure TForEachTests.ListStillSnapshotsEntries;
var
  Names: TStringList;
  Before: SizeInt;
begin
  Names := TStringList.Create;
  try
    FProbe := IntToStr(1234);
    Names.Add('first');
    Names.Add(FProbe);
    Before := StringRefCount(FProbe);
    ParallelForEach(Names, @ObserveName, 2);
    AssertEquals(Before + 1, FObservedRefs);
    AssertEquals(Before, StringRefCount(FProbe));
  finally
    Names.Free;
  end;
end;

procedure TForEachTests.DirectStringListBorrowsEntries;
var
  Names: TStringList;
  Before: SizeInt;
begin
  Names := TStringList.Create;
  try
    ParallelForEach(Names, @AddName, ReadOnlyList);
    AssertEquals(0, FCount);
    FProbe := IntToStr(1234);
    Names.Add('first');
    Names.Add(FProbe);
    Before := StringRefCount(FProbe);
    ParallelForEach(Names, @ObserveName, ReadOnlyList, 2);
    AssertEquals(Before, FObservedRefs);
    Names.Add('first');
    GlobalThreadPool.ParallelForEach(Names, @AddName, ReadOnlyList, 1);
    AssertEquals(3, FCount);
    AssertEquals(14, FTotal);
  finally
    Names.Free;
  end;
end;

procedure TForEachTests.DirectTypedListBorrowsEntries;
type
  TOrders = specialize TList<TOrder>;
var
  Orders: TOrders;
  Order: TOrder;
  Before: SizeInt;
begin
  Orders := TOrders.Create;
  try
    FProbe := IntToStr(1234);
    Order.Customer := 'first';
    Order.Quantity := 1;
    Orders.Add(Order);
    Order.Customer := FProbe;
    Orders.Add(Order);
    Before := StringRefCount(FProbe);
    specialize ParallelForEach<TOrder, TOrders>(Orders, @ObserveOrder, ReadOnlyList, 2);
    AssertEquals(Before, FObservedRefs);
  finally
    Orders.Free;
  end;
end;

procedure TForEachTests.DirectPointerListPreservesNil;
var
  Items: Classes.TList;
  Value: Integer;
begin
  Items := Classes.TList.Create;
  try
    Value := 12;
    Items.Add(@Value);
    Items.Add(nil);
    Items.Add(@Value);
    ProcedureTotal := 0;
    ParallelForEach(Items, @SumPointer, ReadOnlyList);
    AssertEquals(25, ProcedureTotal);
  finally
    Items.Free;
  end;
end;

procedure TForEachTests.DirectListRejectsInvalidArguments;
type
  TIntList = specialize TFPGList<Integer>;
var
  Numbers: TIntList;
begin
  try
    ParallelForEach(TStrings(nil), @AddName, ReadOnlyList);
    Fail('Nil string list accepted');
  except
    on E: EArgumentException do ;
  end;
  try
    specialize ParallelForEach<Integer, TIntList>(nil, @SumValue, ReadOnlyList);
    Fail('Nil typed list accepted');
  except
    on E: EArgumentException do ;
  end;
  Numbers := TIntList.Create;
  try
    try
      specialize ParallelForEach<Integer, TIntList>(Numbers, TThreadProcedureIndex(nil), ReadOnlyList);
      Fail('Nil callback accepted');
    except
      on E: EArgumentException do ;
    end;
    try
      specialize ParallelForEach<Integer, TIntList>(Numbers, @AddNumber, ReadOnlyList, -1);
      Fail('Negative chunk size accepted');
    except
      on E: EArgumentOutOfRangeException do ;
    end;
  finally
    Numbers.Free;
  end;
end;

procedure TForEachTests.DirectListWaitsAfterFailure;
type
  TIntList = specialize TFPGList<Integer>;
var
  Numbers: TIntList;
begin
  Numbers := TIntList.Create;
  try
    Numbers.Add(1);
    Numbers.Add(2);
    Numbers.Add(3);
    FPool := TProducerConsumerThreadPool.Create(4, 1);
    try
      try
        specialize ParallelForEach<Integer, TIntList>(Numbers, @FailOnTwo, ReadOnlyList, 1, FPool);
        Fail('Failed callback ignored');
      except
        on E: EParallelForError do AssertTrue(Pos('bad item', E.Message) > 0);
      end;
      AssertEquals(4, FTotal);
      AssertEquals(1, FPool.ErrorCount);
      ProcedureTotal := 0;
      specialize ParallelForEach<Integer, TIntList>(Numbers, @SumValue, ReadOnlyList, 1, FPool);
      AssertEquals(6, ProcedureTotal);
    finally
      FPool.Free;
    end;
  finally
    Numbers.Free;
  end;
end;

procedure TForEachTests.ClearShared;
begin
  FWriteStarted.SetEvent;
  FShared.Clear;
end;

procedure TForEachTests.ReadWhileWriterWaits(Item: Pointer);
begin
  { Use an independent pool so the writer can start while this reader runs. }
  FWriter := FPool.Submit(@ClearShared);
  if FWriteStarted.WaitFor(5000) <> wrSignaled then
    raise Exception.Create('Writer never started');
  if FWriter.WaitFor(50) then
    raise Exception.Create('Writer modified the list during a callback');
  AddNumber(PInteger(Item)^);
  raise Exception.Create('reader failed');
end;

procedure TForEachTests.ThreadListBlocksWritersAndUnlocksOnFailure;
var
  Value: Integer;
begin
  FShared := Classes.TThreadList.Create;
  FWriteStarted := TEvent.Create(nil, True, False, '');
  FPool := TProducerConsumerThreadPool.Create(2, 1);
  try
    Value := 17;
    FShared.Add(@Value);
    try
      ParallelForEach(FShared, @ReadWhileWriterWaits);
      Fail('Reader error was ignored');
    except
      on E: EParallelForError do AssertTrue(E.Message, Pos('reader failed', E.Message) > 0);
    end;
    AssertEquals(17, FTotal);
    AssertTrue('Writer remained blocked after failure', FWriter.WaitFor(5000));
    ProcedureTotal := 0;
    FPool.ParallelForEach(FShared, @SumPointer);
    AssertEquals(0, ProcedureTotal);
    FShared.Add(@Value);
    FPool.ParallelForEach(FShared, @SumPointer);
    AssertEquals(17, ProcedureTotal);
  finally
    FPool.Free;
    FWriteStarted.Free;
    FShared.Free;
  end;
end;

procedure TForEachTests.ReplaceShared;
begin
  FShared.Clear;
  FShared.Add(nil);
end;

procedure TForEachTests.ReadSnapshot(Item: Pointer);
var
  Task: IThreadPoolTask;
begin
  { The first callback must be able to wait for an independent writer.
    A single chunk leaves the remaining entries unvisited at this point. }
  if FCount = 0 then
  begin
    Task := FPool.Submit(@ReplaceShared);
    if not Task.WaitFor(5000) then
      raise Exception.Create('Snapshot still holds the list lock');
    if Task.State <> ttsCompleted then
      raise Exception.Create(Task.ErrorMessage);
  end;
  if Item = nil then
    AddNumber(1)
  else
    AddNumber(PInteger(Item)^);
end;

procedure TForEachTests.ThreadListSnapshotReleasesBeforeFirstCallback;
var
  A, B: Integer;
begin
  FShared := Classes.TThreadList.Create;
  FPool := TProducerConsumerThreadPool.Create(2, 1);
  try
    A := 7;
    B := 19;
    FShared.Duplicates := dupAccept;
    FShared.Add(@A);
    FShared.Add(nil);
    FShared.Add(@B);
    FShared.Add(@A);
    ParallelForEach(FShared, @ReadSnapshot, ListSnapshot, 4);
    AssertEquals(4, FCount);
    AssertEquals(34, FTotal);
    { The next call sees only the new nil entry. }
    ProcedureTotal := 0;
    FPool.ParallelForEach(FShared, @SumPointer, ListSnapshot);
    AssertEquals(1, ProcedureTotal);
  finally
    FPool.Free;
    FShared.Free;
  end;
end;

procedure TForEachTests.PointerSnapshotReusesLargerArray;
type
  TSnapshot = specialize TLockedListSnapshot<Pointer>;
var
  Locked: Classes.TList;
  Values: specialize TArray<Pointer>;
  Buffer: TObject;
  Previous: Pointer;
  Value: Integer;
begin
  FShared := Classes.TThreadList.Create;
  FPool := TProducerConsumerThreadPool.Create(2, 1);
  try
    Locked := FShared.LockList;
    try
      Locked.Count := 32768;
      Values := TSnapshot.Capture(Locked, FPool, Buffer);
      Previous := @Values[0];
      Values := nil;
      TSnapshot.Release(FPool, Buffer);
      Locked.Count := 16384;
      Value := 9;
      Locked[16383] := @Value;
      Values := TSnapshot.Capture(Locked, FPool, Buffer);
      try
        AssertTrue('Expected a reusable pointer array', Assigned(Buffer));
        AssertTrue(Previous = @Values[0]);
        AssertTrue(Values[16383] = @Value);
      finally
        Values := nil;
        TSnapshot.Release(FPool, Buffer);
      end;
    finally
      FShared.UnlockList;
    end;
    ProcedureTotal := 0;
    FPool.ParallelForEach(FShared, @SumPointer, ListSnapshot);
    AssertEquals(16383 + Value, ProcedureTotal);
    AssertEquals(1, FPool.SnapshotCacheInfo.Misses);
    AssertEquals(2, FPool.SnapshotCacheInfo.Hits);
  finally
    FPool.Free;
    FShared.Free;
  end;
end;

procedure FailOnPointer(Item: Pointer);
begin
  if Item = nil then
    raise Exception.Create('bad pointer');
  SumPointer(Item);
end;

procedure TForEachTests.ThreadListSnapshotChecksArgumentsAndFailures;
var
  Value: Integer;
begin
  try
    ParallelForEach(Classes.TThreadList(nil), @SumPointer, ListSnapshot);
    Fail('Nil list accepted');
  except
    on E: EArgumentException do ;
  end;
  FShared := Classes.TThreadList.Create;
  try
    ProcedureTotal := 0;
    ParallelForEach(FShared, @SumPointer, ListSnapshot);
    AssertEquals(0, ProcedureTotal);
    try
      ParallelForEach(FShared, @SumPointer, ListSnapshot, -1);
      Fail('Negative chunk size accepted');
    except
      on E: EArgumentOutOfRangeException do ;
    end;
    Value := 17;
    FShared.Add(nil);
    FShared.Add(@Value);
    try
      ParallelForEach(FShared, @FailOnPointer, ListSnapshot, 1);
      Fail('Missing callback error');
    except
      on E: EParallelForError do AssertTrue(Pos('bad pointer', E.Message) > 0);
    end;
    AssertEquals(17, ProcedureTotal);
  finally
    FShared.Free;
  end;
end;

procedure TForEachTests.TryNestedSharedLoop;
begin
  try
    FPool.ParallelForEach(FShared, @SumPointer);
  except
    on E: EThreadPoolDeadlock do InterlockedIncrement(FCount);
  end;
  try
    FPool.ParallelForEach(FShared, @SumPointer, ListSnapshot);
  except
    on E: EThreadPoolDeadlock do InterlockedIncrement(FCount);
  end;
end;

procedure TForEachTests.ThreadListRejectsSamePoolBeforeLock;
var
  Task: IThreadPoolTask;
begin
  FShared := Classes.TThreadList.Create;
  FPool := TProducerConsumerThreadPool.Create(2, 1);
  try
    FShared.Add(nil);
    FShared.LockList;
    try
      Task := FPool.Submit(@TryNestedSharedLoop);
      AssertTrue('Worker tried to take the list lock', Task.WaitFor(5000));
      AssertEquals(2, FCount);
    finally
      FShared.UnlockList;
    end;
  finally
    FPool.Free;
    FShared.Free;
  end;
end;

procedure TForEachTests.EmptyManagedArraysDoNothing;
var
  Names: array of string;
  Orders: array of TOrder;
begin
  Names := nil;
  Orders := nil;
  ParallelForEach(Names, @AddName);
  specialize ParallelForEach<TOrder>(Orders, @AddOrder);
  AssertEquals(0, FCount);
end;

procedure TForEachTests.PointerListPreservesNilEntries;
var
  Items: Classes.TList;
  N: Integer;
begin
  Items := Classes.TList.Create;
  try
    N := 45;
    Items.Add(@N);
    Items.Add(nil);
    ProcedureTotal := 0;
    ParallelForEach(Items, @SumPointer);
    AssertEquals(46, ProcedureTotal);
  finally
    Items.Free;
  end;
end;

procedure TForEachTests.BoundedLoopWaitsForOtherChunksOnFailure;
begin
  FPool := TProducerConsumerThreadPool.Create(4, 1);
  try
    try
      FPool.ParallelForEach([1, 2, 3, 4, 5], @FailOnTwo, 1);
      Fail('Failed item was ignored');
    except
      on E: EParallelForError do
        AssertTrue(Pos('bad item', E.Message) > 0);
    end;
    AssertEquals(13, FTotal);
    AssertEquals(1, FPool.ErrorCount);
  finally
    FPool.Free;
  end;
end;

procedure TForEachTests.SamePoolNestingIsRejected;
begin
  FPool := TProducerConsumerThreadPool.Create(4, 1);
  try
    FPool.Submit(@NestedLoop).WaitFor;
    AssertEquals(1, FCount);
    AssertEquals(0, FTotal);
  finally
    FPool.Free;
  end;
end;

procedure TForEachTests.ShutdownRejectsWork;
var
  Pool: TSimpleThreadPool;
begin
  Pool := TSimpleThreadPool.Create(4);
  try
    Pool.Shutdown;
    try
      Pool.ParallelForEach([12], @AddNumber);
      Fail('Stopped pool accepted work');
    except
      on E: EThreadPoolShutdown do ;
    end;
  finally
    Pool.Free;
  end;
end;

procedure TForEachTests.InvalidArgumentsAreRejected;
begin
  try
    ParallelForEach(TStrings(nil), @AddName);
    Fail('Nil list accepted');
  except
    on E: EArgumentException do ;
  end;
  try
    ParallelForEach([3], TThreadProcedureIndex(nil));
    Fail('Nil procedure accepted');
  except
    on E: EArgumentException do ;
  end;
  try
    ParallelForEach([3], @AddNumber, -1);
    Fail('Negative chunk size accepted');
  except
    on E: EArgumentOutOfRangeException do ;
  end;
  AssertEquals(0, FCount);
end;

initialization
  RegisterTest(TForEachTests);

end.
