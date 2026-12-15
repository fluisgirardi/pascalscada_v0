unit S7PlusHarpoPlcSim;

{$mode objfpc}{$H+}

//: The PLCSIM (key family 03) half of the S7CommPlus V1 SessionKey handshake. Ported from
//: HarpoS7 (bonk-dev/HarpoS7, MIT) via gijzelaerr/s7commplus (v1_session_key/plcsim and
//: legitimation.solve_legitimate_challenge_plcsim):
//:  - the encrypted seed is ECIES over NIST P-256 (HarpoSeedUtilities.GenerateEncryptedSeed);
//:  - the 216-byte SecurityKeyEncryptedKey blob of SetupSession
//:    (LegacyAuthenticationScheme.AuthenticatePlcSim);
//:  - the 284-byte legitimation (password) blob written to address 1846
//:    (LegitimateScheme.SolveLegitimateChallengePlcSim).
//: AES-GCM with a 24-bit counter is TS7PlusHarpoAesCtr (HarpoS7's HarpoAesCtr).

interface

uses SysUtils, S7PlusSSL, S7PlusHarpoRandom, S7PlusHarpoAesCtr, S7PlusHarpoBlobMeta,
     S7PlusHarpoKeys, S7PlusHarpoAuth, S7PlusHarpoKeyDeriv;

const
  PLCSIM_SEED_LENGTH = 96;            //: ephemeral point x||y (64) + encrypted challenge key (16) + tag (16).
  PLCSIM_CHALLENGE_KEY_LENGTH = 16;
  OUTPUT_BLOB_LENGTH_PLCSIM = ENCRYPTED_BLOB_LENGTH_PLCSIM+68; //: 284 bytes, the legitimation blob.

//: The 96-byte seed carrying ChallengeKey (16 bytes) under the PLC's 64-byte family-03
//: PublicKey (P-256 point, big-endian x||y). Scalar is the ephemeral private key (32 bytes
//: big-endian, 1..order-1); empty draws a random one (tests pass a fixed one).
function EncryptPlcSimSeed(const PublicKey, ChallengeKey:TBytes; const Scalar:TBytes=nil):TBytes;

//: Builds the 216-byte blob of SetupSession (attribute 1830) and the 24-byte session key,
//: from the PLC's challenge (CreateObject, at least 18 bytes) and its 64-byte public key.
//: Key1/Key2 (24 bytes), IV (16) and Scalar (32) replace the random values, in the order
//: HarpoS7 draws them - for tests only; leave them empty.
procedure AuthenticatePlcSim(const Challenge, PublicKey:TBytes; out Blob, SessionKey:TBytes;
                             const Key1:TBytes=nil; const Key2:TBytes=nil; const IV:TBytes=nil;
                             const Scalar:TBytes=nil);

//: The 284-byte legitimation blob for a PLCSIM: Challenge is the 20 bytes read from address
//: 303, SessionKey the key AuthenticatePlcSim returned. Seed (96 bytes) and IV (16) replace
//: the random ones - for tests only.
function SolveLegitimateChallengePlcSim(const Challenge, PublicKey, SessionKey:TBytes;
                                        const Password:AnsiString;
                                        const Seed:TBytes=nil; const IV:TBytes=nil):TBytes;

implementation

const
  //: Order of P-256's base point, big-endian: a valid ephemeral scalar is in 1..ORDER-1.
  P256_ORDER:array[0..31] of Byte = (
    $FF,$FF,$FF,$FF,$00,$00,$00,$00,$FF,$FF,$FF,$FF,$FF,$FF,$FF,$FF,
    $BC,$E6,$FA,$AD,$A7,$17,$9E,$84,$F3,$B9,$CA,$C2,$FC,$63,$25,$51);
  DEADBEEF = $DEADBEEF;
  BEEF_FRAGMENT_METADATA_LENGTH = 12;
  BEEF_SEED_METADATA_LENGTH = $40;

function BytesOfLength(const B:TBytes; Len:Integer; const What:String):TBytes;
begin
  if Length(B)<>Len then
    raise Exception.CreateFmt('%s deve ter %d bytes, tem %d', [What, Len, Length(B)]);
  Result := B;
end;

function ValidScalar(const S:TBytes):Boolean;
var
  i:Integer;
  NonZero:Boolean;
begin
  Result := false;
  if Length(S)<>32 then exit;
  NonZero := false;
  for i:=0 to 31 do
    if S[i]<>0 then NonZero := true;
  if not NonZero then exit;
  for i:=0 to 31 do begin
    if S[i]<P256_ORDER[i] then exit(true);
    if S[i]>P256_ORDER[i] then exit(false);
  end;
  //equal to the order
end;

function RandomScalar:TBytes;
var
  Tries:Integer;
begin
  for Tries:=1 to 64 do begin
    Result := HarpoRandomBytes(32);
    if ValidScalar(Result) then exit;
  end;
  raise Exception.Create('PLCSIM: nao foi possivel sortear o escalar efemero (OpenSSL carregado?)');
end;

function GcmEncrypt(Gcm:TS7PlusHarpoAesCtr; const Plain:TBytes):TBytes;
begin
  Result := Gcm.EncryptCtr(Plain);
end;

function BytesConcatPair(const A, B:TBytes):TBytes;
begin
  SetLength(Result, Length(A)+Length(B));
  if Length(A)>0 then Move(A[0], Result[0], Length(A));
  if Length(B)>0 then Move(B[0], Result[Length(A)], Length(B));
end;

procedure PutBytes(var Dst:TBytes; Offset:Integer; const Src:TBytes);
begin
  if Length(Src)>0 then
    Move(Src[0], Dst[Offset], Length(Src));
end;

procedure PutU32LE(var Buf:TBytes; Off:Integer; V:Cardinal);
begin
  Buf[Off]   := Byte(V and $FF);
  Buf[Off+1] := Byte((V shr 8) and $FF);
  Buf[Off+2] := Byte((V shr 16) and $FF);
  Buf[Off+3] := Byte((V shr 24) and $FF);
end;

function EncryptPlcSimSeed(const PublicKey, ChallengeKey:TBytes; const Scalar:TBytes):TBytes;
var
  K, EphemeralXY, SharedXY, SharedXLE, KeyIV, AesKey, GcmIV:TBytes;
  Gcm:TS7PlusHarpoAesCtr;
  i:Integer;
begin
  BytesOfLength(PublicKey, PUBLIC_KEY_LENGTH_PLCSIM, 'public_key');
  BytesOfLength(ChallengeKey, PLCSIM_CHALLENGE_KEY_LENGTH, 'challenge_key');
  if Length(Scalar)=0 then
    K := RandomScalar
  else begin
    if not ValidScalar(Scalar) then
      raise Exception.Create('PLCSIM: o escalar deve estar em 1..ORDER-1 (32 bytes)');
    K := Scalar;
  end;

  EphemeralXY := S7PlusP256Multiply(K, nil);          //k*G
  SharedXY := S7PlusP256Multiply(K, PublicKey);       //k*PK - raises if PK is not on the curve

  //HarpoS7 hands the shared x to the KDF little-endian; the KDF reverses it back.
  SetLength(SharedXLE, 32);
  for i:=0 to 31 do SharedXLE[i] := SharedXY[31-i];
  KeyIV := DeriveSeedEncryptionKeyAndIV(SharedXLE, EphemeralXY);
  AesKey := Copy(KeyIV, 0, 16);
  GcmIV := Copy(KeyIV, 32, 16);

  Gcm := TS7PlusHarpoAesCtr.Create(AesKey);
  try
    Gcm.Init(GcmIV);
    SetLength(Result, PLCSIM_SEED_LENGTH);
    PutBytes(Result, 0, EphemeralXY);
    PutBytes(Result, 64, GcmEncrypt(Gcm, ChallengeKey));
    PutBytes(Result, 80, Gcm.CalculateChecksum(16));
  finally
    Gcm.Free;
  end;
end;

procedure AuthenticatePlcSim(const Challenge, PublicKey:TBytes; out Blob, SessionKey:TBytes;
                             const Key1, Key2, IV, Scalar:TBytes);
var
  K1, K2, Iv_, ChallengeKey, Encrypted:TBytes;
  Gcm:TS7PlusHarpoAesCtr;
  Offset_:Integer;
begin
  if Length(Challenge)<18 then
    raise Exception.CreateFmt('challenge deve ter ao menos 18 bytes, tem %d', [Length(Challenge)]);
  if Length(Key1)=0 then K1 := HarpoRandomBytes(24) else K1 := Key1;
  if Length(Key2)=0 then K2 := HarpoRandomBytes(24) else K2 := Key2;
  if Length(IV)=0 then Iv_ := HarpoRandomBytes(16) else Iv_ := IV;
  BytesOfLength(K1, 24, 'key1');
  BytesOfLength(K2, 24, 'key2');
  BytesOfLength(Iv_, 16, 'iv');

  ChallengeKey := DeriveChallengeEncryptionKey(K2);

  SetLength(Blob, ENCRYPTED_BLOB_LENGTH_PLCSIM);
  FillChar(Blob[0], Length(Blob), 0);
  Offset_ := WriteMetadata(Blob, PublicKey, K1, hkfPLCSIM);
  PutBytes(Blob, Offset_, EncryptPlcSimSeed(PublicKey, ChallengeKey, Scalar));
  Inc(Offset_, PLCSIM_SEED_LENGTH);

  PutBytes(Blob, Offset_, Iv_);
  Inc(Offset_, 16);
  Gcm := TS7PlusHarpoAesCtr.Create(ChallengeKey);
  try
    Gcm.Init(Iv_);
    Encrypted := GcmEncrypt(Gcm, Copy(Challenge, 2, 16));
    PutBytes(Blob, Offset_, Encrypted);
    Inc(Offset_, Length(Encrypted));
    Encrypted := GcmEncrypt(Gcm, K1);
    PutBytes(Blob, Offset_, Encrypted);
    Inc(Offset_, Length(Encrypted));
    PutBytes(Blob, Offset_, Gcm.CalculateChecksum(16));
  finally
    Gcm.Free;
  end;

  SessionKey := DeriveSessionKey(K1, Challenge);
end;

procedure WriteFragmentMetadata(var Buf:TBytes; Offset, Index, Length_:Integer);
begin
  PutU32LE(Buf, Offset,   DEADBEEF);
  PutU32LE(Buf, Offset+4, Cardinal(Index));
  PutU32LE(Buf, Offset+8, Cardinal(Length_));
end;

procedure WriteSeedBeefMetadata(var Buf:TBytes; const PublicKey, SymmetricKey:TBytes);
var
  KeyId:TBytes;
begin
  PutU32LE(Buf, 0, DEADBEEF);
  PutU32LE(Buf, 4, BEEF_SEED_METADATA_LENGTH+PLCSIM_SEED_LENGTH);
  PutU32LE(Buf, 8, 1);
  PutU32LE(Buf, 12, 2);
  Buf[$15] := $04;
  KeyId := DeriveKeyId(PublicKey);
  PutBytes(Buf, $1C, KeyId);
  PutU32LE(Buf, $24, GetPublicKeyFlags(hkfPLCSIM));
  PutU32LE(Buf, $28, 0);
  KeyId := DeriveKeyId(SymmetricKey);
  PutBytes(Buf, $2C, KeyId);
  PutU32LE(Buf, $34, GetSymmetricKeyFlags(hkfPLCSIM)); //PLCSIM: the CSI session-key flags (real PLCs: 1)
  PutU32LE(Buf, $38, 0);
  PutU32LE(Buf, $3C, PLCSIM_SEED_LENGTH);
end;

function SolveLegitimateChallengePlcSim(const Challenge, PublicKey, SessionKey:TBytes;
                                        const Password:AnsiString;
                                        const Seed, IV:TBytes):TBytes;
var
  PasswordHash, SymmetricKey, ChallengeKey, Seed_, Iv_, Plain, Zero16:TBytes;
  Gcm:TS7PlusHarpoAesCtr;
  Offset_:Integer;
begin
  if Length(Challenge)<20 then
    raise Exception.CreateFmt('challenge deve ter ao menos 20 bytes, tem %d', [Length(Challenge)]);
  SetLength(Plain, Length(Password));
  if Length(Password)>0 then Move(Password[1], Plain[0], Length(Password));
  PasswordHash := S7PlusSHA1(Plain);
  if Length(PasswordHash)<20 then
    raise Exception.Create('PLCSIM: SHA-1 indisponivel (OpenSSL carregado?)');

  SymmetricKey := DeriveLegitimationChallengeKey(SessionKey);
  ChallengeKey := DeriveChallengeEncryptionKey(SymmetricKey);

  if Length(Seed)=0 then Seed_ := EncryptPlcSimSeed(PublicKey, ChallengeKey) else Seed_ := Seed;
  BytesOfLength(Seed_, PLCSIM_SEED_LENGTH, 'seed');
  if Length(IV)=0 then Iv_ := HarpoRandomBytes(16) else Iv_ := IV;
  BytesOfLength(Iv_, 16, 'iv');

  SetLength(Result, OUTPUT_BLOB_LENGTH_PLCSIM);
  FillChar(Result[0], Length(Result), 0);
  WriteSeedBeefMetadata(Result, PublicKey, SymmetricKey);
  Offset_ := BEEF_SEED_METADATA_LENGTH;
  PutBytes(Result, Offset_, Seed_);
  Inc(Offset_, PLCSIM_SEED_LENGTH);

  //IV + zero block + password-hash/challenge block
  WriteFragmentMetadata(Result, Offset_, 0, $40);
  Inc(Offset_, BEEF_FRAGMENT_METADATA_LENGTH);
  PutBytes(Result, Offset_, Iv_);
  Inc(Offset_, 16);

  Gcm := TS7PlusHarpoAesCtr.Create(ChallengeKey);
  try
    Gcm.Init(Iv_);
    SetLength(Zero16, 16);
    FillChar(Zero16[0], 16, 0);
    PutBytes(Result, Offset_, GcmEncrypt(Gcm, Zero16));
    Inc(Offset_, 16);
    Plain := BytesConcatPair(Copy(PasswordHash, 0, 20), Copy(Challenge, 0, 12));
    PutBytes(Result, Offset_, GcmEncrypt(Gcm, Plain));
    Inc(Offset_, 32);

    //last part of the challenge + checksum
    WriteFragmentMetadata(Result, Offset_, 1, $18);
    Inc(Offset_, BEEF_FRAGMENT_METADATA_LENGTH);
    PutBytes(Result, Offset_, GcmEncrypt(Gcm, Copy(Challenge, 12, 8)));
    Inc(Offset_, 8);
    PutBytes(Result, Offset_, Gcm.CalculateChecksum(16));
    Inc(Offset_, 16);
  finally
    Gcm.Free;
  end;
  WriteFragmentMetadata(Result, Offset_, 2, 0);
end;

end.
