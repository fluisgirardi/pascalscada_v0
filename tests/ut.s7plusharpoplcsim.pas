{$i ../src/common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Testes da familia de chave PLCSIM (03) da SessionKey V1 do S7CommPlus.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Os vetores vem da referencia em Python (gijzelaerr/s7commplus, v1_session_key/plcsim e
  legitimation), rodada com as mesmas entradas fixas (chaves, IV e escalar efemero); a chave
  publica e a 03:B07654AC9CAA4ACA, a de um PLCSIM Advanced. Precisam do OpenSSL.
}
{$ELSE}
{:
  @abstract(Tests of the PLCSIM key family (03) of the S7CommPlus V1 SessionKey.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  The vectors come from the Python reference (gijzelaerr/s7commplus, v1_session_key/plcsim and
  legitimation), run with the same fixed inputs (keys, IV and ephemeral scalar); the public key
  is 03:B07654AC9CAA4ACA, a PLCSIM Advanced one. They need OpenSSL.
}
{$ENDIF}
unit ut.s7plusharpoplcsim;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, S7PlusSSL, S7PlusHarpoKeys, S7PlusHarpoKeyDeriv,
  S7PlusHarpoAesCtr, S7PlusHarpoPlcSim, S7PlusConnection;

type

  { TTestS7PlusHarpoPlcSim }

  TTestS7PlusHarpoPlcSim = class(TTestCase)
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TheGcmMatchesTheReference;
    procedure TheSeedMatchesTheReference;
    procedure TheSessionBlobMatchesTheReference;
    procedure TheLegitimationBlobMatchesTheReference;
    procedure RandomRunsGiveTheRightSizes;
    procedure APublicKeyOffTheCurveIsRefused;
    //the ServerSessionVersion a PLCSIM SetupSession echoes (no OpenSSL needed)
    procedure TheSessionVersionEchoMatchesTheReference;
    procedure ASessionVersionThatIsNoStructIsKept;
  end;

implementation

const
  GcmCiphertext =
    'B2BF6BBA2FA5F34BBA8D4D2C092555DDD63AA650A2424D6260F16193EA8BFAE7D02303F2DC';
  GcmTag =
    '7FA05E7DE22353BD9C686EA684D505E1';
  SeedVector =
    '515C3D6EB9E396B904D3FECA7F54FDCD0CC1E997BF375DCA515AD0A6C3B4035F4536BE3A50F318FBF9A5475902A22150' +
    '2BEF0D57E08C53B2CC0A56F17D9F93547387B0316C532334328F7125ABF7220C844C2C9468AEEEAB6E961C2F146F05A8';
  AuthBlobVector =
    'ADDEE1FED80000000100000001000000ABDBCE6E093D16360103000000000000CA4AAA9CAC5476B01003000000000000' +
    '515C3D6EB9E396B904D3FECA7F54FDCD0CC1E997BF375DCA515AD0A6C3B4035F4536BE3A50F318FBF9A5475902A22150' +
    '2BEF0D57E08C53B2CC0A56F17D9F935457E3C5A4781A682F10E6803CB589FBECFECA4FE87E505777E33BAAAF65CF7565' +
    'C0C1C2C3C4C5C6C7C8C9CACBCCCDCECF75A9FF2C63C89281FC21DFD9D280D8526AD016CA510DAC3237A8BA484C6FE163' +
    '6926B4C110400E0BBC65DA462C49CC6EB9797C92FC3FC4AF';
  AuthSessionKeyVector =
    'AC84C4AC8CDD464E7131CD9FB75FC31524AFB739B960A44F';
  LegitBlobVector =
    'EFBEADDEA00000000100000002000000000000000004000000000000CA4AAA9CAC5476B01003000000000000B8DCEF16' +
    '322636CA010300000000000060000000515C3D6EB9E396B904D3FECA7F54FDCD0CC1E997BF375DCA515AD0A6C3B4035F' +
    '4536BE3A50F318FBF9A5475902A221502BEF0D57E08C53B2CC0A56F17D9F9354CD28085C4314058803FD8192AC270255' +
    '391A621216C00DF4156C79453CCBE521EFBEADDE0000000040000000E0E1E2E3E4E5E6E7E8E9EAEBECEDEEEF0EA8651C' +
    '85A875586CA9AD30F386389DB34CDECEC51651CAEE158358E8C3A9A48E2B3BB0D762B6882B3C73F69D1E784CEFBEADDE' +
    '01000000180000007E71A9F1B50226056C1EFF9A9127CA251749C16C1C55F9B0EFBEADDE0200000000000000';

function Hex(const B:TBytes):String;
var
  i:Integer;
begin
  Result := '';
  for i:=0 to High(B) do Result := Result+IntToHex(B[i], 2);
end;

function FromHex(const H:String):TBytes;
var
  i:Integer;
begin
  SetLength(Result, Length(H) div 2);
  for i:=0 to High(Result) do Result[i] := StrToInt('$'+Copy(H, i*2+1, 2));
end;

function Range(First, Count:Integer):TBytes;
var
  i:Integer;
begin
  SetLength(Result, Count);
  for i:=0 to Count-1 do Result[i] := Byte(First+i);
end;

function PlcSimKey:TBytes;
begin
  Result := GetPublicKey('03:B07654AC9CAA4ACA');
end;

function FixedScalar:TBytes;
begin
  Result := Range(1, 32);
end;

procedure TTestS7PlusHarpoPlcSim.SetUp;
begin
  inherited SetUp;
  if not S7PlusSSLLoad then
    Ignore('OpenSSL is not available here: '+S7PlusSSLLoadError);
end;

procedure TTestS7PlusHarpoPlcSim.TearDown;
begin
  if S7PlusSSLLoaded then S7PlusSSLUnload;
  inherited TearDown;
end;

procedure TTestS7PlusHarpoPlcSim.TheGcmMatchesTheReference;
var
  Gcm:TS7PlusHarpoAesCtr;
  Plain, Ct, Tail:TBytes;
begin
  Plain := Range($40, 37);
  Gcm := TS7PlusHarpoAesCtr.Create(Range(0, 16));
  try
    Gcm.Init(Range($20, 16));
    //split mid-block on purpose: the keystream and the hash carry over between calls
    //(two statements: the order of the arguments of one call is not defined)
    Ct := Gcm.EncryptCtr(Copy(Plain, 0, 5));
    Tail := Gcm.EncryptCtr(Copy(Plain, 5, 32));
    Ct := Concat(Ct, Tail);
    AssertEquals('ciphertext', GcmCiphertext, Hex(Ct));
    AssertEquals('tag', GcmTag, Hex(Gcm.CalculateChecksum(16)));
  finally
    Gcm.Free;
  end;
end;

procedure TTestS7PlusHarpoPlcSim.TheSeedMatchesTheReference;
begin
  AssertEquals(SeedVector, Hex(EncryptPlcSimSeed(PlcSimKey, Range($50, 16), FixedScalar)));
end;

procedure TTestS7PlusHarpoPlcSim.TheSessionBlobMatchesTheReference;
var
  Blob, SessionKey:TBytes;
begin
  AuthenticatePlcSim(Range($A0, 20), PlcSimKey, Blob, SessionKey,
                     Range($60, 24), Range($80, 24), Range($C0, 16), FixedScalar);
  AssertEquals('blob', AuthBlobVector, Hex(Blob));
  AssertEquals('session key', AuthSessionKeyVector, Hex(SessionKey));
end;

procedure TTestS7PlusHarpoPlcSim.TheLegitimationBlobMatchesTheReference;
var
  SessionKey, ChallengeKey, Seed:TBytes;
begin
  //the session key the reference derived in TheSessionBlobMatchesTheReference
  SessionKey := FromHex(AuthSessionKeyVector);
  ChallengeKey := DeriveChallengeEncryptionKey(DeriveLegitimationChallengeKey(SessionKey));
  Seed := EncryptPlcSimSeed(PlcSimKey, ChallengeKey, FixedScalar);
  AssertEquals(LegitBlobVector,
               Hex(SolveLegitimateChallengePlcSim(Range($10, 20), PlcSimKey, SessionKey, 'Abc',
                                                  Seed, Range($E0, 16))));
end;

procedure TTestS7PlusHarpoPlcSim.RandomRunsGiveTheRightSizes;
var
  Blob, SessionKey, Legit, Blob2, SessionKey2:TBytes;
begin
  AuthenticatePlcSim(Range($A0, 20), PlcSimKey, Blob, SessionKey);
  AssertEquals('blob', 216, Length(Blob));
  AssertEquals('session key', 24, Length(SessionKey));
  AuthenticatePlcSim(Range($A0, 20), PlcSimKey, Blob2, SessionKey2);
  AssertFalse('a fresh key each time', Hex(SessionKey)=Hex(SessionKey2));
  Legit := SolveLegitimateChallengePlcSim(Range($10, 20), PlcSimKey, SessionKey, '');
  AssertEquals('legitimation blob', 284, Length(Legit));
end;

procedure TTestS7PlusHarpoPlcSim.APublicKeyOffTheCurveIsRefused;
var
  Bad:TBytes;
  Raised:Boolean;
begin
  Bad := PlcSimKey;
  Bad[63] := Bad[63] xor 1;
  Raised := false;
  try
    EncryptPlcSimSeed(Bad, Range($50, 16), FixedScalar);
  except
    Raised := true;
  end;
  AssertTrue(Raised);
end;

//The ServerSessionVersion of a PLCSIM Advanced (6ES7 SIM-01500, the .4 bench), and what the
//reference echoes back: 315/316 = 84 00, 317/318 = 84 81 82 40 and an empty device string (319).
const
  PlcSimSessionVersion =
    '00170000013A823B00048740823C00048340823D000484818600823E000484818140823F00151A313B3645' +
    '53372053494D2D30313530302D41504C433B53342E308240001508323B33353330323682410003000300';
  PlcSimSessionVersionEcho =
    '00170000013A823B00048400823C00048400823D000484818240823E000484818240823F001500824000' +
    '1508323B33353330323682410003000300';

procedure TTestS7PlusHarpoPlcSim.TheSessionVersionEchoMatchesTheReference;
begin
  AssertEquals(PlcSimSessionVersionEcho, Hex(S7PlusPlcSimServerSessionVersion(FromHex(PlcSimSessionVersion))));
end;

procedure TTestS7PlusHarpoPlcSim.ASessionVersionThatIsNoStructIsKept;
begin
  AssertEquals('00040105', Hex(S7PlusPlcSimServerSessionVersion(FromHex('00040105'))));
  AssertEquals('', Hex(S7PlusPlcSimServerSessionVersion(nil)));
end;

initialization
  RegisterTest(TTestS7PlusHarpoPlcSim);
end.
