unit ForEachBenchmark;

{$mode objfpc}{$H+}{$J-}

interface

procedure RunForEachBenchmark(CompareSnapshot: Boolean);

procedure RunListBenchmark;

implementation

uses
  Generics.Collections, ThreadPool.Simple, LoopTimings, ChecksumWorkload;

type
  TBlockList = specialize TList<TBlock>;

  TCollectionBatch = class(TChecksumBatch)
  private
    FList: TBlockList;
    procedure ChecksumAt(Index: Integer);
    procedure Serial;
    procedure Indexed;
    procedure ForEach;
    procedure WithSnapshot;
    procedure SerialList;
    procedure ChecksumListAt(Index: Integer);
    procedure IndexedList;
    procedure DirectList;
    procedure SnapshotList;
  public
    procedure CompareList(Passes: Integer);
    procedure Compare(Passes: Integer; CompareSnapshot: Boolean);
  end;

procedure TCollectionBatch.ChecksumAt(Index: Integer);
begin
  Checksum(FBlocks[Index]);
end;

procedure TCollectionBatch.Serial;
var
  Block: TBlock;
begin
  for Block in FBlocks do
    Checksum(Block);
end;

procedure TCollectionBatch.Indexed;
begin
  FPool.ParallelFor(0, High(FBlocks), @ChecksumAt);
end;

procedure TCollectionBatch.ForEach;
begin
  { Workers read the stable descriptor array directly until the call returns. }
  specialize ParallelForEach<TBlock>(FBlocks, @Checksum, 0, FPool);
end;

procedure TCollectionBatch.WithSnapshot;
var
  Snapshot: array of TBlock;
  I: Integer;
begin
  { Reproduce the original element-by-element copy inside the timed call.
    Use the same current callback and scheduler for both array paths. }
  SetLength(Snapshot, Length(FBlocks));
  for I := 0 to High(FBlocks) do
    Snapshot[I] := FBlocks[I];
  specialize ParallelForEach<TBlock>(Snapshot, @Checksum, 0, FPool);
end;

procedure TCollectionBatch.SerialList;
var
  Block: TBlock;
begin
  for Block in FList do
    Checksum(Block);
end;

procedure TCollectionBatch.ChecksumListAt(Index: Integer);
begin
  Checksum(FList[Index]);
end;

procedure TCollectionBatch.IndexedList;
begin
  FPool.ParallelFor(0, FList.Count - 1, @ChecksumListAt);
end;

procedure TCollectionBatch.DirectList;
begin
  specialize ParallelForEach<TBlock, TBlockList>(FList, @Checksum, ReadOnlyList, 0, FPool);
end;

procedure TCollectionBatch.SnapshotList;
begin
  specialize ParallelForEach<TBlock, TBlockList>(FList, @Checksum, 0, FPool);
end;

procedure TCollectionBatch.CompareList(Passes: Integer);
var
  Block: TBlock;
begin
  { Build once. All four methods traverse exactly the same stable list. }
  FList := TBlockList.Create;
  try
    FList.Capacity := Length(FBlocks);
    for Block in FBlocks do
      FList.Add(Block);
    WriteLn;
    WriteLn(FList.Count, ' blocks x ', FList[0].Size, ' bytes  |  ',
      Passes, ' batches per sample');
    CompareLoops(Passes, @Prepare, @Verify, [Trial('for..in', @SerialList),
      Trial('ParallelFor', @IndexedList), Trial('ReadOnlyList', @DirectList),
      Trial('Snapshot', @SnapshotList)]);
  finally
    FList.Free;
  end;
end;

procedure TCollectionBatch.Compare(Passes: Integer; CompareSnapshot: Boolean);
begin
  WriteLn;
  WriteLn(Length(FBlocks), ' blocks x ', FBlocks[0].Size, ' bytes  |  ',
    Passes, ' batches per sample');
  if CompareSnapshot then
    CompareLoops(Passes, @Prepare, @Verify, [Trial('Snapshot', @WithSnapshot),
      Trial('ParallelFor', @Indexed), Trial('ParallelForEach', @ForEach)])
  else
    CompareLoops(Passes, @Prepare, @Verify, [Trial('for..in', @Serial),
      Trial('ParallelFor', @Indexed), Trial('ParallelForEach', @ForEach)]);
end;

procedure RunListBenchmark;
var
  Pool: TSimpleThreadPool;

  procedure CompareSize(Count, BlockSize, Passes: Integer);
  var
    Batch: TCollectionBatch;
  begin
    Batch := TCollectionBatch.Create(Pool, Count, BlockSize);
    try
      Batch.CompareList(Passes);
    finally
      Batch.Free;
    end;
  end;

begin
  Pool := TSimpleThreadPool.Create(4);
  try
    WriteLn('CRC-32 on TList<TBlock>  |  ms per batch  |  ', Pool.ThreadCount, ' workers');
    WriteLn('ParallelForEach modes: ReadOnlyList (direct) and Snapshot (default)');
    WriteLn('Automatic chunks, including waits  |  descriptor size: ', SizeOf(TBlock), ' bytes');
    CompareSize(16, 64, 1024);
    CompareSize(131072, 64, 8);
    CompareSize(2048, 4096, 8);
    CompareSize(64, 131072, 8);
    WriteLn;
    WriteLn('All checksum checks passed.');
  finally
    Pool.Free;
  end;
end;

procedure CompareBlocks(Pool: TSimpleThreadPool; Count, Size, Passes: Integer;
  CompareSnapshot: Boolean);
var
  Batch: TCollectionBatch;
begin
  Batch := TCollectionBatch.Create(Pool, Count, Size);
  try
    Batch.Compare(Passes, CompareSnapshot);
  finally
    Batch.Free;
  end;
end;

procedure RunForEachBenchmark(CompareSnapshot: Boolean);
var
  Pool: TSimpleThreadPool;
begin
  Pool := TSimpleThreadPool.Create(4);
  try
    WriteLn('CRC-32  |  ms per batch  |  ', Pool.ThreadCount, ' workers');
    WriteLn('Automatic chunks, including waits, direct array access');
    if CompareSnapshot then
      WriteLn('Snapshot = explicit record copy + ParallelForEach');
    WriteLn('Descriptor size: ', SizeOf(TBlock), ' bytes');
    if not CompareSnapshot then
      CompareBlocks(Pool, 16, 64, 8192, False);
    { Same 8 MiB payload, different amounts of work per callback. }
    CompareBlocks(Pool, 131072, 64, 8, CompareSnapshot);
    CompareBlocks(Pool, 2048, 4096, 8, CompareSnapshot);
    CompareBlocks(Pool, 64, 131072, 8, CompareSnapshot);
    WriteLn;
    WriteLn('All checksum checks passed.');
  finally
    Pool.Free;
  end;
end;

end.
