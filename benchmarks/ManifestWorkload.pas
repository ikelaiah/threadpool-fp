unit ManifestWorkload;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Generics.Collections, ThreadPool.Simple;

type
  TManifestEntry = record
    Directory, FileName: string;
  end;
  TPaths = specialize TList<string>;
  TEntries = specialize TList<TManifestEntry>;
  TSharedPaths = specialize TThreadList<string>;
  TSharedEntries = specialize TThreadList<TManifestEntry>;

function MakeEntry(Index: Integer): TManifestEntry;
function BlockIndex(const Path: string): Integer; overload;
function BlockIndex(const Entry: TManifestEntry): Integer; overload;

procedure CompareManagedCopies(Pool: TSimpleThreadPool; Count, Rounds: Integer);

implementation

uses
  SysUtils, ThreadPool.Loops, LoopTimings;

function MakeEntry(Index: Integer): TManifestEntry;
begin
  { Each directory has 1,000 chunks, e.g. backup/007/part-042. }
  Result.Directory := 'backup/' + Format('%.3d', [Index div 1000]);
  Result.FileName := 'part-' + Format('%.3d', [Index mod 1000]);
end;

function ThreeDigits(const Text: string; Start: Integer): Integer; inline;
begin
  Result := (Ord(Text[Start]) - Ord('0')) * 100 +
    (Ord(Text[Start + 1]) - Ord('0')) * 10 + Ord(Text[Start + 2]) - Ord('0');
end;

function BlockIndex(const Path: string): Integer;
begin
  if Length(Path) <> 19 then
    raise Exception.Create('Invalid backup path');
  Result := ThreeDigits(Path, 8) * 1000 + ThreeDigits(Path, 17);
end;

function BlockIndex(const Entry: TManifestEntry): Integer;
begin
  if (Length(Entry.Directory) <> 10) or (Length(Entry.FileName) <> 8) then
    raise Exception.Create('Invalid manifest entry');
  Result := ThreeDigits(Entry.Directory, 8) * 1000 + ThreeDigits(Entry.FileName, 6);
end;

generic procedure CompareCapture<T>(Pool: TSimpleThreadPool; Items: specialize TList<T>;
  const LabelText: string; Rounds: Integer);
type
  TSnapshot = specialize TLockedListSnapshot<T>;
  TMethod = (fresh, reuse);
  TPhase = (capture, cleanup);
var
  Samples: array[TMethod, TPhase] of array of Double;
  I: Integer;
  Method: TMethod;
  Previous: Pointer;
  Phase: TPhase;

  procedure Measure(Which: TMethod; RoundIndex: Integer);
  var
    Buffer: TObject;
    Values: specialize TArray<T>;
    Started, Captured, Releasing, Finished: Int64;
    Index: Integer;
    Storage: TSimpleThreadPool;
  begin
    if Which = fresh then
      Storage := nil
    else
      Storage := Pool;
    Buffer := nil;
    try
      Started := ClockTicks;
      Values := TSnapshot.Capture(Items, Storage, Buffer);
      Captured := ClockTicks;
      if Assigned(Buffer) <> (Which = reuse) then
        raise Exception.Create('Unexpected snapshot storage');
      if Which = reuse then
      begin
        if (Previous <> nil) and (Previous <> @Values[0]) then
          raise Exception.Create('Snapshot did not reuse the warmed array');
        Previous := @Values[0];
      end;
      if Length(Values) < Items.Count then
        raise Exception.Create('Wrong manifest length');
      for Index := 0 to Items.Count - 1 do
        if BlockIndex(Values[Index]) <> Index then
          raise Exception.CreateFmt('Wrong manifest entry at %d', [Index]);
    finally
      Releasing := ClockTicks;
      Values := nil;
      TSnapshot.Release(Pool, Buffer);
      Finished := ClockTicks;
    end;
    if RoundIndex >= 0 then
    begin
      Samples[Which, capture, RoundIndex] := Milliseconds(Captured - Started);
      Samples[Which, cleanup, RoundIndex] := Milliseconds(Finished - Releasing);
    end;
  end;

  procedure Report(const Title: string; Part: TPhase);
  var
    J: Integer;
  begin
    WriteLn;
    WriteLn(Title, ' | ', LabelText, ' | ', Items.Count, ' entries | ms');
    WriteLn('Round':7, 'Fresh':12, 'Reuse':12);
    for J := 0 to Rounds - 1 do
      WriteLn(J + 1:7, Samples[fresh, Part, J]:12:5, Samples[reuse, Part, J]:12:5);
    WriteLn('Median':7, Median(Samples[fresh, Part]):12:5, Median(Samples[reuse, Part]):12:5);
    WriteLn('p95':7, Percentile95(Samples[fresh, Part]):12:5, Percentile95(Samples[reuse, Part]):12:5);
  end;

begin
  Previous := nil;
  for Method := Low(TMethod) to High(TMethod) do
  begin
    for Phase := Low(TPhase) to High(TPhase) do
      SetLength(Samples[Method, Phase], Rounds);
    Measure(Method, -1);
  end;
  for I := 0 to Rounds - 1 do
  begin
    { Balance the cost of touching the source first. }
    if Odd(I) then
    begin
      Measure(reuse, I);
      Measure(fresh, I);
    end
    else
    begin
      Measure(fresh, I);
      Measure(reuse, I);
    end;
  end;
  Report('Snapshot creation', capture);
  Report('Snapshot cleanup', cleanup);
end;

procedure CompareManagedCopies(Pool: TSimpleThreadPool; Count, Rounds: Integer);
var
  Paths: TPaths;
  Entries: TEntries;
  Entry: TManifestEntry;
  I: Integer;
begin
  Paths := TPaths.Create;
  try
    Entries := TEntries.Create;
    try
      for I := 0 to Count - 1 do
      begin
        Entry := MakeEntry(I);
        Paths.Add(Entry.Directory + '/' + Entry.FileName);
        Entries.Add(Entry);
      end;
      specialize CompareCapture<string>(Pool, Paths, 'Paths', Rounds);
      specialize CompareCapture<TManifestEntry>(Pool, Entries, 'Records', Rounds);
    finally
      Entries.Free;
    end;
  finally
    Paths.Free;
  end;
end;

end.
