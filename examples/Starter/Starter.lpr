program Starter;

{$mode objfpc}{$H+}{$J-}

uses
  {$IFDEF UNIX}
  cthreads, // must be first on Linux and macOS
  {$ENDIF}
  ThreadPool.Simple;

var
  Doubles: array[1..5] of Integer;
  I: Integer;

procedure ProcessItem(Index: Integer);
begin
  Doubles[Index] := 2 * Index;
end;

begin
  for I := Low(Doubles) to High(Doubles) do
    GlobalThreadPool.Queue(@ProcessItem, I);

  { Workers can finish in any order. Only the caller writes to the console. }
  GlobalThreadPool.WaitForAll;
  for I := Low(Doubles) to High(Doubles) do
    WriteLn(I, ' x 2 = ', Doubles[I]);
end.
