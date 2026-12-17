program LimitSnapshotStorage;

{$mode objfpc}{$H+}{$J-}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Generics.Collections, ThreadPool.Loops, ThreadPool.Simple;

const
  KiB = 1024;

var
  Pool: TSimpleThreadPool;
  Orders: specialize TThreadList<Integer>;
  Items: specialize TList<Integer>;
  Info: TSnapshotCacheInfo;
  I, Pass, Total: Integer;

procedure AddAmount(Amount: Integer);
begin
  InterlockedExchangeAdd(Total, Amount);
end;

begin
  Pool := TSimpleThreadPool.Create(4);
  Orders := specialize TThreadList<Integer>.Create;
  try
    // Up to two idle arrays, 256 KiB combined, 128 KiB each.
    Pool.ConfigureSnapshotCache(2, 256 * KiB, 128 * KiB);
    Items := Orders.LockList;
    try
      for I := 1 to 16384 do
        Items.Add(2);
    finally
      Orders.UnlockList;
    end;

    // The first pass allocates storage. The second reuses it.
    Pool.ResetSnapshotCacheStats;
    for Pass := 1 to 2 do
    begin
      Total := 0;
      specialize ParallelForEach<Integer>(Orders, @AddAmount, ListSnapshot, 0, Pool);
      WriteLn('Pass ', Pass, ' total = ', Total);
    end;
    Info := Pool.SnapshotCacheInfo;
    WriteLn('Hits = ', Info.Hits, ', misses = ', Info.Misses);
    WriteLn('Idle storage = ', Info.IdleBytes div KiB, ' KiB');

    Pool.ConfigureSnapshotCache(0);
    Info := Pool.SnapshotCacheInfo;
    WriteLn('Evictions = ', Info.Evictions, ', idle buffers = ', Info.IdleBuffers);
    WriteLn('Peak idle storage = ', Info.PeakIdleBytes div KiB, ' KiB');
  finally
    Orders.Free;
    Pool.Free;
  end;
end.
