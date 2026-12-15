{$i ../common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(SHA-256, HMAC-SHA256 e nonces para a autenticacao da redundancia.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Implementacao propria (FIPS 180-4, RFC 2104): o FPC 3.2.2 nao traz
  fpsha256 e a redundancia nao deve depender do OpenSSL.
}
{$ELSE}
{:
  @abstract(SHA-256, HMAC-SHA256 and nonces for the redundancy authentication.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  An implementation of its own (FIPS 180-4, RFC 2104): FPC 3.2.2 has no
  fpsha256 and the redundancy must not depend on OpenSSL.
}
{$ENDIF}
unit redundancyauth;

{$mode objfpc}{$H+}
{$Q-}{$R-}

interface

uses
  SysUtils;

//: SHA-256 of Data (32 bytes).
function RedundancySHA256(const Data:TBytes):TBytes;
//: HMAC-SHA256(Key, Data) (32 bytes).
function RedundancyHMAC(const Key, Data:TBytes):TBytes;
//: Count unpredictable bytes (from random GUIDs, which the OS makes from its secure generator).
function RedundancyNonce(Count:LongInt = 32):TBytes;
//: Constant time comparison (does not tell where the first difference is).
function RedundancySameBytes(const A, B:TBytes):Boolean;
//: Lowercase hexadecimal of Data.
function RedundancyHex(const Data:TBytes):String;
//: Bytes of a string (its raw bytes).
function RedundancyBytes(const S:AnsiString):TBytes;

implementation

const
  K:array[0..63] of LongWord = (
    $428a2f98,$71374491,$b5c0fbcf,$e9b5dba5,$3956c25b,$59f111f1,$923f82a4,$ab1c5ed5,
    $d807aa98,$12835b01,$243185be,$550c7dc3,$72be5d74,$80deb1fe,$9bdc06a7,$c19bf174,
    $e49b69c1,$efbe4786,$0fc19dc6,$240ca1cc,$2de92c6f,$4a7484aa,$5cb0a9dc,$76f988da,
    $983e5152,$a831c66d,$b00327c8,$bf597fc7,$c6e00bf3,$d5a79147,$06ca6351,$14292967,
    $27b70a85,$2e1b2138,$4d2c6dfc,$53380d13,$650a7354,$766a0abb,$81c2c92e,$92722c85,
    $a2bfe8a1,$a81a664b,$c24b8b70,$c76c51a3,$d192e819,$d6990624,$f40e3585,$106aa070,
    $19a4c116,$1e376c08,$2748774c,$34b0bcb5,$391c0cb3,$4ed8aa4a,$5b9cca4f,$682e6ff3,
    $748f82ee,$78a5636f,$84c87814,$8cc70208,$90befffa,$a4506ceb,$bef9a3f7,$c67178f2);

function RotR(x:LongWord; n:Byte):LongWord; inline;
begin
  Result:=(x shr n) or (x shl (32-n));
end;

function RedundancySHA256(const Data:TBytes):TBytes;
var
  h:array[0..7] of LongWord;
  w:array[0..63] of LongWord;
  msg:TBytes;
  len, total, blk, i:LongInt;
  bits:QWord;
  a, b, c, d, e, f, g, hh, s0, s1, t1, t2:LongWord;
begin
  h[0]:=$6a09e667; h[1]:=$bb67ae85; h[2]:=$3c6ef372; h[3]:=$a54ff53a;
  h[4]:=$510e527f; h[5]:=$9b05688c; h[6]:=$1f83d9ab; h[7]:=$5be0cd19;

  len:=Length(Data);
  total:=((len+8) div 64 + 1)*64;
  SetLength(msg, total);
  FillChar(msg[0], total, 0);
  if len>0 then Move(Data[0], msg[0], len);
  msg[len]:=$80;
  bits:=QWord(len)*8;
  for i:=0 to 7 do
    msg[total-1-i]:=Byte(bits shr (8*i));

  blk:=0;
  while blk<total do begin
    for i:=0 to 15 do
      w[i]:=(LongWord(msg[blk+4*i]) shl 24) or (LongWord(msg[blk+4*i+1]) shl 16) or
            (LongWord(msg[blk+4*i+2]) shl 8) or LongWord(msg[blk+4*i+3]);
    for i:=16 to 63 do begin
      s0:=RotR(w[i-15],7) xor RotR(w[i-15],18) xor (w[i-15] shr 3);
      s1:=RotR(w[i-2],17) xor RotR(w[i-2],19) xor (w[i-2] shr 10);
      w[i]:=w[i-16]+s0+w[i-7]+s1;
    end;
    a:=h[0]; b:=h[1]; c:=h[2]; d:=h[3]; e:=h[4]; f:=h[5]; g:=h[6]; hh:=h[7];
    for i:=0 to 63 do begin
      s1:=RotR(e,6) xor RotR(e,11) xor RotR(e,25);
      t1:=hh+s1+((e and f) xor ((not e) and g))+K[i]+w[i];
      s0:=RotR(a,2) xor RotR(a,13) xor RotR(a,22);
      t2:=s0+((a and b) xor (a and c) xor (b and c));
      hh:=g; g:=f; f:=e; e:=d+t1; d:=c; c:=b; b:=a; a:=t1+t2;
    end;
    h[0]:=h[0]+a; h[1]:=h[1]+b; h[2]:=h[2]+c; h[3]:=h[3]+d;
    h[4]:=h[4]+e; h[5]:=h[5]+f; h[6]:=h[6]+g; h[7]:=h[7]+hh;
    inc(blk, 64);
  end;

  SetLength(Result, 32);
  for i:=0 to 7 do begin
    Result[4*i]  :=Byte(h[i] shr 24);
    Result[4*i+1]:=Byte(h[i] shr 16);
    Result[4*i+2]:=Byte(h[i] shr 8);
    Result[4*i+3]:=Byte(h[i]);
  end;
end;

function RedundancyHMAC(const Key, Data:TBytes):TBytes;
var
  k0, inner, outer:TBytes;
  i:LongInt;
begin
  if Length(Key)>64 then k0:=RedundancySHA256(Key) else k0:=Copy(Key, 0, Length(Key));
  SetLength(k0, 64);  //zero padded
  SetLength(inner, 64+Length(Data));
  for i:=0 to 63 do inner[i]:=k0[i] xor $36;
  if Length(Data)>0 then Move(Data[0], inner[64], Length(Data));
  inner:=RedundancySHA256(inner);
  SetLength(outer, 64+32);
  for i:=0 to 63 do outer[i]:=k0[i] xor $5c;
  Move(inner[0], outer[64], 32);
  Result:=RedundancySHA256(outer);
end;

function RedundancyNonce(Count:LongInt):TBytes;
var
  g:TGUID;
  n:LongInt;
begin
  SetLength(Result, Count);
  n:=0;
  while n<Count do begin
    CreateGUID(g);
    if Count-n>=SizeOf(g) then begin
      Move(g, Result[n], SizeOf(g));
      inc(n, SizeOf(g));
    end else begin
      Move(g, Result[n], Count-n);
      n:=Count;
    end;
  end;
  //mixed through the hash: the fixed version bits of the GUIDs do not show
  if Count<=32 then
    Result:=Copy(RedundancySHA256(Result), 0, Count);
end;

function RedundancySameBytes(const A, B:TBytes):Boolean;
var
  i:LongInt;
  diff:Byte;
begin
  if Length(A)<>Length(B) then exit(false);
  diff:=0;
  for i:=0 to High(A) do
    diff:=diff or (A[i] xor B[i]);
  Result:=diff=0;
end;

function RedundancyHex(const Data:TBytes):String;
const
  Digits:array[0..15] of Char = '0123456789abcdef';
var
  i:LongInt;
begin
  SetLength(Result, 2*Length(Data));
  for i:=0 to High(Data) do begin
    Result[2*i+1]:=Digits[Data[i] shr 4];
    Result[2*i+2]:=Digits[Data[i] and 15];
  end;
end;

function RedundancyBytes(const S:AnsiString):TBytes;
begin
  SetLength(Result, Length(S));
  if Length(S)>0 then Move(S[1], Result[0], Length(S));
end;

end.
