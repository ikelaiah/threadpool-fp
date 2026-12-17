unit LoopTimings;

{$mode objfpc}{$H+}{$J-}

interface

type
  TBenchmarkStep = procedure of object;
  TTrial = record
    Name: string;
    Run: TBenchmarkStep;
  end;

function ClockTicks: Int64;
function Milliseconds(Ticks: Int64): Double;
function Median(Values: array of Double): Double;
function Percentile95(Values: array of Double): Double;

function Trial(const Name: string; Run: TBenchmarkStep): TTrial;
procedure CompareLoops(Iterations: Integer; Prepare, Verify: TBenchmarkStep;
  const Trials: array of TTrial);

implementation

uses
  {$IFDEF WINDOWS}Windows,{$ENDIF}
  {$IFDEF LINUX}Linux, BaseUnix,{$ENDIF}
  SysUtils;

const
  ColumnWidth = 17;

var
  TicksPerSecond: Int64 = 0;

function ClockTicks: Int64;
{$IFDEF LINUX}
var
  Stamp: TTimeSpec;
{$ENDIF}
begin
  {$IF DEFINED(WINDOWS)}
  Result := 0;
  if not QueryPerformanceCounter(Result) then
    RaiseLastOSError;
  {$ELSEIF DEFINED(LINUX)}
  if clock_gettime(CLOCK_MONOTONIC, @Stamp) <> 0 then
    RaiseLastOSError;
  Result := Int64(Stamp.tv_sec) * 1000000000 + Stamp.tv_nsec;
  {$ELSE}
  Result := GetTickCount64;
  {$ENDIF}
end;

function Trial(const Name: string; Run: TBenchmarkStep): TTrial;
begin
  Result.Name := Name;
  Result.Run := Run;
end;

function Milliseconds(Ticks: Int64): Double;
begin
  Result := (Ticks * 1000) / TicksPerSecond;
end;

function Measure(Iterations: Integer; Prepare, Run, Verify: TBenchmarkStep): Double;
var
  I: Integer;
  Started, Elapsed: Int64;
begin
  Prepare;
  Started := ClockTicks;
  for I := 1 to Iterations do
    Run;
  Elapsed := ClockTicks - Started;
  Verify;
  if (Iterations > 1) and (Elapsed <= 0) then
    raise Exception.Create('Sample too short for the system clock');
  Result := Milliseconds(Elapsed) / Iterations;
end;

procedure SortTimes(var Values: array of Double);
var
  I, J: Integer;
  Value: Double;
begin
  for I := 1 to High(Values) do
  begin
    Value := Values[I];
    J := I;
    while (J > 0) and (Values[J - 1] > Value) do
    begin
      Values[J] := Values[J - 1];
      Dec(J);
    end;
    Values[J] := Value;
  end;
end;

function Percentile95(Values: array of Double): Double;
begin
  SortTimes(Values);
  { Nearest rank, converted to a zero-based index. }
  Result := Values[(95 * Length(Values) + 99) div 100 - 1];
end;

function Median(Values: array of Double): Double;
begin
  SortTimes(Values);
  Result := (Values[High(Values) div 2] + Values[Length(Values) div 2]) / 2;
end;

procedure PrintTimes(const LabelText: string; const Times: array of Double);
var
  I: Integer;
begin
  Write(LabelText:6);
  for I := 0 to High(Times) do
    Write(Times[I]:ColumnWidth:5);
  WriteLn;
end;

procedure CompareLoops(Iterations: Integer; Prepare, Verify: TBenchmarkStep;
  const Trials: array of TTrial);
var
  Samples: array of array of Double;
  Times: array of Double;
  Rounds, RoundIndex, Position, I: Integer;
begin
  Rounds := Length(Trials) * 3;
  SetLength(Samples, Length(Trials), Rounds);
  SetLength(Times, Length(Trials));
  Write(' Round');
  for I := 0 to High(Trials) do
    Write(Trials[I].Name:ColumnWidth);
  WriteLn;
  for I := 0 to High(Trials) do
    Measure(1, Prepare, Trials[I].Run, Verify);

  for RoundIndex := 1 to Rounds do
  begin
    { Each method runs in every position three times. }
    for Position := 0 to High(Trials) do
    begin
      I := (RoundIndex - 1 + Position) mod Length(Trials);
      Times[I] := Measure(Iterations, Prepare, Trials[I].Run, Verify);
      Samples[I, RoundIndex - 1] := Times[I];
    end;
    PrintTimes(IntToStr(RoundIndex), Times);
  end;
  for I := 0 to High(Trials) do
    Times[I] := Median(Samples[I]);
  WriteLn(StringOfChar('-', 6 + ColumnWidth * Length(Trials)));
  PrintTimes('Median', Times);
end;

initialization
  {$IF DEFINED(WINDOWS)}
  if not QueryPerformanceFrequency(TicksPerSecond) then
    RaiseLastOSError;
  {$ELSEIF DEFINED(LINUX)}
  TicksPerSecond := 1000000000;
  {$ELSE}
  TicksPerSecond := 1000;
  {$ENDIF}
end.
