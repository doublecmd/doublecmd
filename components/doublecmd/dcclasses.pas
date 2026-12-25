unit DCClasses;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Contnrs, NullStream;

type

  { TNullStreamEx }

  TNullStreamEx = class(TNullStream)
  public
    function Write(const Buffer; Count: LongInt): LongInt; override;
  end;

  { THashedBucketList }

  {en
     A bucket list whose bucket comes from a hash of the whole address, with
     about 4 items per bucket (256 to 65536 buckets). TBucketList takes bits
     2-9 of the address, which objects of one size mostly share, so many of
     them fall into a few buckets.
  }
  THashedBucketList = class(TCustomBucketList)
  private
    FShift: Integer;
  protected
    function BucketFor(AItem: Pointer): Integer; override;
  public
    constructor Create(ACount: Integer);
  end;

implementation

{ TNullStreamEx }

function TNullStreamEx.Write(const Buffer; Count: LongInt): LongInt;
begin
  Result:= Count;
  inherited Write(Buffer, Count);
end;

{ THashedBucketList }

constructor THashedBucketList.Create(ACount: Integer);
var
  Bits: Integer = 8;
begin
  inherited Create;
  // About 4 items per bucket, 256 to 65536 buckets
  while (Bits < 16) and ((1 shl Bits) * 4 < ACount) do
    Inc(Bits);
  FShift := 64 - Bits;
  BucketCount := 1 shl Bits;
end;

{$PUSH}{$Q-}{$R-}
function THashedBucketList.BucketFor(AItem: Pointer): Integer;
begin
  // Fibonacci hashing: the top bits of the address times 2^64 / golden ratio
  Result := Integer((QWord(PtrUInt(AItem)) * QWord($9E3779B97F4A7C15)) shr FShift);
end;
{$POP}

end.

