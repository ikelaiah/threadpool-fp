unit ChecksumWorkload;

{$mode objfpc}{$H+}{$J-}

interface

uses
  ThreadPool.Simple;

type
  { Each descriptor borrows two stable addresses for the lifetime of a batch. }
  TBlock = record
    Data: PByte;
    Size: Cardinal;
    Digest: PCardinal;
  end;

  PBlock = ^TBlock;

  TChecksumBatch = class
  private
    FInput: array of Byte;
    FDigests, FReference: array of Cardinal;
  protected
    FPool: TSimpleThreadPool;
    FBlocks: array of TBlock;
    FActiveCount: Integer;
    procedure Checksum(Block: TBlock);
  public
    procedure Prepare;
    procedure Verify;
    constructor Create(Pool: TSimpleThreadPool; Count, BlockSize: Integer);
  end;

implementation

uses
  SysUtils, CRC;

constructor TChecksumBatch.Create(Pool: TSimpleThreadPool; Count, BlockSize: Integer);
var
  I: Integer;
  State: Cardinal;
begin
  inherited Create;
  FPool := Pool;
  FActiveCount := Count;
  SetLength(FInput, Count * BlockSize);
  SetLength(FBlocks, Count);
  SetLength(FDigests, Count);
  SetLength(FReference, Count);

  { Restart the same byte stream for every partition of the buffer. }
  State := 42;
  for I := 0 to High(FInput) do
  begin
    State := State xor (State shl 13);
    State := State xor (State shr 17);
    State := State xor (State shl 5);
    FInput[I] := Byte(State);
  end;

  for I := 0 to Count - 1 do
  begin
    FBlocks[I].Data := @FInput[I * BlockSize];
    FBlocks[I].Size := BlockSize;
    FBlocks[I].Digest := @FDigests[I];
    FReference[I] := CRC32(0, @FInput[I * BlockSize], BlockSize);
  end;
end;

procedure TChecksumBatch.Checksum(Block: TBlock);
begin
  Block.Digest^ := CRC32(0, Block.Data, Block.Size);
end;

procedure TChecksumBatch.Prepare;
var
  I: Integer;
begin
  { A missed block cannot inherit a valid checksum from an earlier sample. }
  for I := 0 to High(FDigests) do
    FDigests[I] := not FReference[I];
end;

procedure TChecksumBatch.Verify;
var
  I: Integer;
begin
  for I := 0 to FActiveCount - 1 do
    if FDigests[I] <> FReference[I] then
      raise Exception.CreateFmt('CRC-32 mismatch at block %d', [I]);
  for I := FActiveCount to High(FDigests) do
    if FDigests[I] <> not FReference[I] then
      raise Exception.CreateFmt('Visited inactive block %d', [I]);
end;

end.
