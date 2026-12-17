program FilterPendingOrders;

{$mode objfpc}{$H+}{$J-}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Generics.Collections, ThreadPool.Simple;

type
  TPendingOrders = specialize TThreadList<Integer>;

var
  Pending: TPendingOrders;
  Total: Integer;

procedure AddAmount(Amount: Integer);
begin
  InterlockedExchangeAdd(Total, Amount);
end;

procedure RemoveSmallOrder(Amount: Integer);
begin
  if Amount < 15 then
    Pending.Remove(Amount);
end;

begin
  Pending := TPendingOrders.Create;
  try
    Pending.Add(7);
    Pending.Add(12);
    Pending.Add(23);

    Total := 0;
    specialize ParallelForEach<Integer>(Pending, @AddAmount);
    WriteLn('Original total = ', Total);

    // Remove takes the lock, so release it before the callbacks run.
    specialize ParallelForEach<Integer>(Pending, @RemoveSmallOrder, ListSnapshot);

    Total := 0;
    specialize ParallelForEach<Integer>(Pending, @AddAmount);
    WriteLn('Remaining total = ', Total);
  finally
    Pending.Free;
  end;
end.
