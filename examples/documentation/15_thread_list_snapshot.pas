program ProcessPendingItems;

{$mode objfpc}{$H+}{$J-}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, ThreadPool.Simple;

var
  Pending: TThreadList;
  Values: array[1..3] of Integer = (7, 12, 23);
  Total, I, Remaining: Integer;
  Items: TList;

procedure ProcessItem(Item: Pointer);
begin
  InterlockedExchangeAdd(Total, PInteger(Item)^);
  Pending.Remove(Item);  // Remove takes the list lock.
end;

begin
  Pending := TThreadList.Create;
  try
    Total := 0;
    for I := Low(Values) to High(Values) do
      Pending.Add(@Values[I]);

    ParallelForEach(Pending, @ProcessItem, ListSnapshot);
    WriteLn('Total = ', Total);
    Items := Pending.LockList;
    try
      Remaining := Items.Count;
    finally
      Pending.UnlockList;
    end;
    WriteLn('Remaining = ', Remaining);
  finally
    Pending.Free;
  end;
end.
