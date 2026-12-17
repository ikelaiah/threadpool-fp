program ParallelSquares;

{$mode objfpc}{$H+}{$J-}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  ThreadPool.Simple;

var
  Squares: array[1..6] of Integer;
  I: Integer;

procedure Square(Index: Integer);
begin
  Squares[Index] := Index * Index;
end;

begin
  ParallelFor(Low(Squares), High(Squares), @Square);

  Write('Squares =');
  for I := Low(Squares) to High(Squares) do
    Write(' ', Squares[I]);
  WriteLn;
end.
