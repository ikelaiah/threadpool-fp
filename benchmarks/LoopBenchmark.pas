unit LoopBenchmark;

{$mode objfpc}{$H+}{$J-}

interface

procedure RunLoopBenchmark;

implementation

uses
  SysUtils, ThreadPool.Simple, ThreadPool.Tasks, LoopTimings;

type
  TSobelFilter = class
  private
    FPool: TSimpleThreadPool;
    FWidth, FHeight: Integer;
    FInput: array of Byte;
    FEdges, FReference: array of Word;
    procedure FilterRow(Row: Integer);
    procedure Prepare;
    procedure Verify;
    procedure Serial;
    procedure Indexed;
    procedure Submit;
  public
    constructor Create(Pool: TSimpleThreadPool; Width, Height: Integer);
    procedure Compare(Frames: Integer);
  end;

constructor TSobelFilter.Create(Pool: TSimpleThreadPool; Width, Height: Integer);
var
  X, Y: Integer;
begin
  inherited Create;
  FPool := Pool;
  FWidth := Width;
  FHeight := Height;
  SetLength(FInput, Width * Height);
  SetLength(FEdges, (Width - 2) * (Height - 2));
  { Fixed grayscale texture with sharp edges. No decoding or disk access. }
  for Y := 0 to Height - 1 do
    for X := 0 to Width - 1 do
      FInput[Y * Width + X] := (X * 3 + Y * 5 + (X xor Y)) and 255;

  for Y := 1 to Height - 2 do
    FilterRow(Y);
  FReference := Copy(FEdges);
end;

procedure TSobelFilter.FilterRow(Row: Integer);
var
  X, Above, Middle, Below, Dest, GX, GY: Integer;
begin
  Middle := Row * FWidth;
  Above := Middle - FWidth;
  Below := Middle + FWidth;
  Dest := (Row - 1) * (FWidth - 2);
  for X := 1 to FWidth - 2 do
  begin
    GX := FInput[Above + X + 1] - FInput[Above + X - 1]
      + 2 * (FInput[Middle + X + 1] - FInput[Middle + X - 1])
      + FInput[Below + X + 1] - FInput[Below + X - 1];
    GY := FInput[Below + X - 1] - FInput[Above + X - 1]
      + 2 * (FInput[Below + X] - FInput[Above + X])
      + FInput[Below + X + 1] - FInput[Above + X + 1];
    FEdges[Dest] := Abs(GX) + Abs(GY);
    Inc(Dest);
  end;
end;

procedure TSobelFilter.Serial;
var
  Row: Integer;
begin
  for Row := 1 to FHeight - 2 do
    FilterRow(Row);
end;

procedure TSobelFilter.Indexed;
begin
  FPool.ParallelFor(1, FHeight - 2, @FilterRow);
end;

procedure TSobelFilter.Submit;
var
  Batch: IThreadPoolTaskBatch;
begin
  Batch := FPool.SubmitRange(@FilterRow, 1, FHeight - 2);
  Batch.WaitFor;
  if Batch.FailedCount <> 0 then
    raise Exception.Create('SubmitRange failed: ' + FPool.LastError);
end;

procedure TSobelFilter.Prepare;
begin
  { No gradient can equal $FFFF. }
  FillChar(FEdges[0], Length(FEdges) * SizeOf(Word), $FF);
end;

procedure TSobelFilter.Verify;
begin
  if not CompareMem(@FEdges[0], @FReference[0], Length(FEdges) * SizeOf(Word)) then
    raise Exception.Create('Filtered pixels differ from the serial reference');
end;

procedure TSobelFilter.Compare(Frames: Integer);
begin
  WriteLn;
  WriteLn(FWidth, 'x', FHeight, '  |  ', Frames, ' frames per sample');
  CompareLoops(Frames, @Prepare, @Verify, [Trial('for', @Serial),
    Trial('ParallelFor', @Indexed), Trial('SubmitRange', @Submit)]);
end;

procedure CompareFrames(Pool: TSimpleThreadPool; Width, Height, Frames: Integer);
var
  Filter: TSobelFilter;
begin
  Filter := TSobelFilter.Create(Pool, Width, Height);
  try
    Filter.Compare(Frames);
  finally
    Filter.Free;
  end;
end;

procedure RunLoopBenchmark;
var
  Pool: TSimpleThreadPool;
begin
  Pool := TSimpleThreadPool.Create(4);
  try
    WriteLn('Sobel filter  |  ms per frame  |  ', Pool.ThreadCount, ' workers');
    WriteLn('Automatic chunks, including completion waits');
    CompareFrames(Pool, 64, 64, 4096);
    CompareFrames(Pool, 1920, 1080, 16);
    CompareFrames(Pool, 3840, 2160, 4);
    WriteLn;
    WriteLn('All output checks passed.');
  finally
    Pool.Free;
  end;
end;

end.
