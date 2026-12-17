program CountCsvFiles;

{$mode objfpc}{$H+}{$J-}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils, ThreadPool.Simple;

var
  CsvCount: Integer;
  Files: TStringList;

procedure CountCsv(const FileName: string);
begin
  if SameText(ExtractFileExt(FileName), '.csv') then
    InterlockedIncrement(CsvCount);
end;

begin
  CsvCount := 0;
  ParallelForEach(['orders.csv', 'notes.txt', 'sales.CSV'], @CountCsv);
  WriteLn('CSV files in array = ', CsvCount);

  Files := TStringList.Create;
  try
    Files.Add('prices.csv');
    Files.Add('report.pdf');
    CsvCount := 0;
    ParallelForEach(Files, @CountCsv);
    WriteLn('CSV files in list = ', CsvCount);

    { This program owns Files and leaves it unchanged during the call. }
    CsvCount := 0;
    ParallelForEach(Files, @CountCsv, ReadOnlyList);
    WriteLn('CSV files read directly = ', CsvCount);
  finally
    Files.Free;
  end;
end.
