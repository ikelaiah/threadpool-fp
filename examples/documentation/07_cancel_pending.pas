program CancelPendingTask;

{$mode objfpc}{$H+}{$J-}

uses
  {$IFDEF UNIX}
  cthreads, // must be first on Linux and macOS
  {$ENDIF}
  SyncObjs, ThreadPool.Tasks, ThreadPool.ProducerConsumer;

var
  Gate: TEvent;

procedure HoldCallbacks;
begin
  Gate.WaitFor(INFINITE);
end;

procedure Unused;
begin
end;

var
  Pool: TProducerConsumerThreadPool;
  Task: IThreadPoolTask;
  I: Integer;
begin
  Gate := TEvent.Create(nil, True, False, '');
  try
    Pool := TProducerConsumerThreadPool.Create(4, 16);
    try
      { Occupy every worker so the task below stays pending. }
      for I := 1 to 4 do
        Pool.Queue(@HoldCallbacks);

      Task := Pool.Submit(@Unused);

      if Task.Cancel then
        WriteLn('Cancelled while pending')
      else
        WriteLn('Could not cancel');
    finally
      Gate.SetEvent;  // release workers before Free waits for them
      Pool.Free;
    end;
  finally
    Gate.Free;
  end;
end.
