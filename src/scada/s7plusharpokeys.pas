unit S7PlusHarpoKeys;

{$mode objfpc}{$H+}

//: Ported from HarpoS7 (bonk-dev/HarpoS7, MIT) via python-snap7's
//: session_auth/keys.py. Public-key store for the S7CommPlus session-key handshake:
//: the PLC advertises which key to use via ObjectVariableTypeName (attribute 233) in
//: its CreateObject response - a "FF:HHHHHHHHHHHHHHHH" string (family:fingerprint).
//: Only families 0 (S7-1500), 1 (S7-1200), 3 (PlcSim) are supported, matching
//: upstream HarpoS7 1.1.0.

interface

uses SysUtils;

const
  PUBLIC_KEY_LENGTH_REAL_PLC = 40;
  PUBLIC_KEY_LENGTH_PLCSIM = 64;

type
  TS7PlusHarpoKeyFamily = (hkfS7_1500=0, hkfS7_1200=1, hkfPLCSIM=3);

  EUnknownPublicKeyError = class(Exception);

//: Parses a "FF:HHHHHHHHHHHHHHHH" fingerprint string (as advertised by the PLC).
//: Raises Exception if malformed or the family isn't supported.
function ParseFingerprint(const Fingerprint:String; out Family:TS7PlusHarpoKeyFamily; out KeyId:String):Boolean;
//: Looks up the public-key bytes for a fingerprint string. Raises
//: EUnknownPublicKeyError if the family is supported but the id isn't bundled.
function GetPublicKey(const Fingerprint:String):TBytes;
//: True when Text has the shape of a full key fingerprint, "FF:HHHHHHHHHHHHHHHH".
function IsKeyFingerprint(const Text:String):Boolean;
//: A family-only key id ("00", "01", "03"), which some PLCs advertise in attribute 233 instead
//: of a fingerprint: True and its family when Text is one of a supported family.
function ParseFamilyIdentifier(const Text:String; out Family:TS7PlusHarpoKeyFamily):Boolean;
//: The fingerprints of the bundled keys of Family, in a fixed order: the candidates to try with
//: a PLC that advertised only its family (gijzelaerr/s7commplus #321).
function FingerprintsForFamily(Family:TS7PlusHarpoKeyFamily):TStringArray;

implementation

function HexToBytes(const H:String):TBytes;
var
  i:Integer;
begin
  SetLength(Result, Length(H) div 2);
  for i:=0 to High(Result) do
    Result[i] := StrToInt('$'+Copy(H, i*2+1, 2));
end;

function ParseFingerprint(const Fingerprint:String; out Family:TS7PlusHarpoKeyFamily; out KeyId:String):Boolean;
var
  FamilyValue:Integer;
begin
  Result := false;
  KeyId := '';
  if (Length(Fingerprint)<>19) or (Fingerprint[3]<>':') then
    raise Exception.CreateFmt('Invalid fingerprint shape: %s', [Fingerprint]);
  try
    FamilyValue := StrToInt('$'+Copy(Fingerprint,1,2));
  except
    raise Exception.CreateFmt('Invalid family in fingerprint: %s', [Fingerprint]);
  end;
  case FamilyValue of
    0: Family := hkfS7_1500;
    1: Family := hkfS7_1200;
    3: Family := hkfPLCSIM;
  else
    raise Exception.CreateFmt('Unsupported public-key family 0x%.2X in fingerprint: %s', [FamilyValue, Fingerprint]);
  end;
  KeyId := UpperCase(Copy(Fingerprint, 4, 16));
  Result := true;
end;

const
  KeyCount = 25;
  Keys:array[0..KeyCount-1] of record
    Family:TS7PlusHarpoKeyFamily;
    Id, HexKey:String;
  end = (
    (Family:hkfS7_1500; Id:'0448ACCBD5A0BFD2'; HexKey:'9808369442d4f3b63f9aa40856ddf798579966bc2a9c382c3fbf13a4d00aaa98ffefc9ab38da5537'),
    (Family:hkfS7_1500; Id:'181B7B0847D11694'; HexKey:'8456a26996122216c921c571ff11e0befafdb1d70b5d4bc8390f5b0cc273ec142a03f2a04e6f1593'),
    (Family:hkfS7_1500; Id:'1B580465BB0551B2'; HexKey:'d1c451071e18c526a423a9cd21349f01b6ccd9f2dda9e4dc2ff11356c9116b6dba611dc02995c097'),
    (Family:hkfS7_1500; Id:'2C1DD211E529278D'; HexKey:'7de32536eac89a3558b82ee98f963bda6e7c179fddb3eeed2e30e446686eced971bb5478d112a3da'),
    (Family:hkfS7_1500; Id:'580B8A122D42D1C0'; HexKey:'6ca1bbad4697ed515424db6b897e9d0c33e2ead0bce5566f257c1bd1dc714bad41f14ed9536cfda2'),
    (Family:hkfS7_1500; Id:'60CDAAA33E0B5D20'; HexKey:'a21639ced1531ae99d8229a2d5b44c3c5243d73ea4a07099db98ef82c0fd7f5a21ffdce5adc77a3b'),
    (Family:hkfS7_1500; Id:'65227E2580029B7F'; HexKey:'c249c5135787859bc1e0f475798f134dec36a3df81cdc47d07d1f03060ab0311547f4ba090d7a487'),
    (Family:hkfS7_1500; Id:'6BA412F7F1D965AA'; HexKey:'576516d41c3254e9bb392215cad08f23b3ffb6bc1c588edbb424c44397b068af316f34ad26bf13fc'),
    (Family:hkfS7_1500; Id:'99E4632334CC7993'; HexKey:'3078a83781ca537d29476e26dccd3ab8fb707348c5af98054b4432c89f3601e4be66be574c875967'),
    (Family:hkfS7_1500; Id:'ACD68E9BF9901F8B'; HexKey:'4c7546b7f80fa1938f22db3e90df57a3cad9369afdbd7f51464b95cf62b8e7ce0aeb0cef1681110f'),
    (Family:hkfS7_1500; Id:'C4F47B876DA76D52'; HexKey:'67afc52ad2b7e8d81fd5d56b603ff64cb7973904775f5b0f1a8baa6e3b632274809e51a35e67aba0'),
    (Family:hkfS7_1500; Id:'D3F9CD55A57FE4EB'; HexKey:'cea2b01f2ec599f21bd602edfd168291df355e1b127c4b1313c2d601ab0c0f4f0e65119996643084'),
    (Family:hkfS7_1500; Id:'E69E7A996524AFAC'; HexKey:'f0ee32aa65f7169c09df3f75cea9bcdb8e1b0f0c90fac0ab19c3dfc1c08bb85ec60773cdef8f524e'),
    (Family:hkfS7_1200; Id:'A95850575DF7B3DE'; HexKey:'dead01d78404e753f0804d1038ebd16cef9788ccc3c78a972c978ce7efd3baf5002cb03e4fce1128'),
    (Family:hkfS7_1200; Id:'AC9BE476CB324E65'; HexKey:'6c71ed8fcc1ae94172040a14b8b1af7501b81e4cb99937491691075109300866557136c8ae848cad'),
    (Family:hkfS7_1200; Id:'BD426B091F08731A'; HexKey:'e0e1f04a5ca3f90148178689bd0c930ab9db867b4f0ab109623959aa32316b7880ed1b4f9a9b189f'),
    (Family:hkfPLCSIM; Id:'09013727CCBFBF3C'; HexKey:'2b5d9a1aec74c6cefa5fab75edd0ea202d5bff1341de87c1b6f066d291ba08714d6689ab229e147556eeac59a8a157f7b1e7c1d5c12e4eb03cb11a810757f644'),
    (Family:hkfPLCSIM; Id:'4964E2F77A386F64'; HexKey:'5ede4c30e9bd71c9c416bc43aeda7ad4e8e64a19a061847e7f6f74524fe9aaf917a8c4476085dc0af4ac2f291cd83ce422f1409ee8c23a95524e3ec344caf0b6'),
    (Family:hkfPLCSIM; Id:'5A9B6B015F48D284'; HexKey:'eca6d799ddf03eaadd16b5d7245331e426c9e6ba8997877a7394f3286532a6b053e4229818085223432483fba4d5c43bd6c354c10febc903908ed271697f39e9'),
    (Family:hkfPLCSIM; Id:'950840E428F7C7FA'; HexKey:'50f39e36c958ea5ec4982a62337c7f7319eb5c0ef501ac18a28416de86882e21640faf05304dc3b99016f2bc98fa732c2e48e7d3be380d11bf292cdf1691bc93'),
    (Family:hkfPLCSIM; Id:'AE5147B429BBA96C'; HexKey:'ab7f65871080201263d7925c34a8224136ee01164efd5b79f3ca8e12b1a881c17e3264728c49c11b82a62e03b9f309f6ba054048fe9d5d33e2201b59dbefcc5a'),
    (Family:hkfPLCSIM; Id:'B07654AC9CAA4ACA'; HexKey:'4700db8fa25d791c2a77eec9795d66e3b5f2ba9a59508add510ca9fe8762aa081dff80ea8f730ad4caa0bca7ba92892c691984338eec2047681d958dc5c5086a'),
    (Family:hkfPLCSIM; Id:'CE331E08538A26B9'; HexKey:'d2a736be8e86ad4d22a43a43fbc531cb1f30f8e35dbe4d934c8cbaeb66db96db2f1a52c59b81ff2845228e1487f02687da14229c0840b1d611cbce698eb5ece3'),
    (Family:hkfPLCSIM; Id:'D61B355B59D711A9'; HexKey:'166f0ae5b303d53bbadbb2a6268ecb1a4fcdec74f9a05f6596a6add71256b10867aee0214f05ea714f73c06ec0b71445b3eb39c8306f233756cf53653a12e924'),
    (Family:hkfPLCSIM; Id:'E90B455D3CC46013'; HexKey:'0fb15661f5953df692f3ce717f3a5b6cb70ff7da11ecdd8a27ff38958601292738f24a30c7381cf392ef2492863ee0b383ca816bd46b18e0e82a30b47a414d19')
  );

function IsHexText(const S:String):Boolean;
var
  i:Integer;
begin
  Result := S<>'';
  for i:=1 to Length(S) do
    if not (S[i] in ['0'..'9','A'..'F','a'..'f']) then
      exit(false);
end;

function IsKeyFingerprint(const Text:String):Boolean;
begin
  Result := (Length(Text)=19) and (Text[3]=':') and IsHexText(Copy(Text, 1, 2)) and IsHexText(Copy(Text, 4, 16));
end;

function ParseFamilyIdentifier(const Text:String; out Family:TS7PlusHarpoKeyFamily):Boolean;
begin
  Result := false;
  Family := hkfS7_1500;
  if (Length(Text)<>2) or not IsHexText(Text) then exit;
  case StrToInt('$'+Text) of
    0: Family := hkfS7_1500;
    1: Family := hkfS7_1200;
    3: Family := hkfPLCSIM;
  else
    exit;
  end;
  Result := true;
end;

function FingerprintsForFamily(Family:TS7PlusHarpoKeyFamily):TStringArray;
var
  i, n:Integer;
begin
  SetLength(Result, KeyCount);
  n := 0;
  for i:=0 to KeyCount-1 do
    if Keys[i].Family=Family then begin
      Result[n] := Format('%.2X:%s', [Ord(Family), Keys[i].Id]);
      Inc(n);
    end;
  SetLength(Result, n);
end;

function GetPublicKey(const Fingerprint:String):TBytes;
var
  Family:TS7PlusHarpoKeyFamily;
  KeyId:String;
  i:Integer;
begin
  ParseFingerprint(Fingerprint, Family, KeyId);
  for i:=0 to KeyCount-1 do
    if (Keys[i].Family=Family) and (Keys[i].Id=KeyId) then
      exit(HexToBytes(Keys[i].HexKey));
  raise EUnknownPublicKeyError.CreateFmt('No public key for fingerprint %s', [Fingerprint]);
end;

end.
