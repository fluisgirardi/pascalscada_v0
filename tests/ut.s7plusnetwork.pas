{$i ../src/common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Testes do nome da estação e dos parâmetros de rede (S7PlusNetwork).)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  As respostas do objeto $4D são EXPLOREs de uma CPU 1512SP F-1 PN V1.8.4 e de uma CPU 1211C
  V4.7 (gijzelaerr/s7commplus #323), com os endereços do laboratório trocados por 192.168.0.1,
  255.255.255.0 e 192.168.0.254. O atributo 7921 é o de uma CPU 1511-1 PN V2.9.9: um BLOB
  type-safe com flags 0 (#322), que a leitura do nome tem de atravessar.
}
{$ELSE}
{:
  @abstract(Tests of the station name and the network parameters (S7PlusNetwork).)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  The replies of object $4D are EXPLOREs of a CPU 1512SP F-1 PN V1.8.4 and a CPU 1211C V4.7
  (gijzelaerr/s7commplus #323), with the lab's addresses replaced by 192.168.0.1,
  255.255.255.0 and 192.168.0.254. Attribute 7921 is a CPU 1511-1 PN V2.9.9's: a type-safe
  BLOB with flags 0 (#322), which reading the name has to walk past.
}
{$ENDIF}
unit ut.s7plusnetwork;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  S7PlusAlarms, S7PlusNetwork,
  testsupport.bytes;

type

  { TTestS7PlusNetwork }

  TTestS7PlusNetwork = class(TTestCase)
  private
    function Params(const Reply:String; out P:TS7PlusNetworkParameters; out Error:String):Boolean;
    function Records(const Keys:array of Cardinal; const Hex:array of String):TS7PlusAttrValue;
    procedure ExpectError(const Value:TS7PlusAttrValue; const Fragment:String);
  published
    procedure TheParametersOfAnS71500Reply;
    procedure TheParametersOfAnS71200Reply;
    procedure TheStationNameIsReadPastATypeSafeBlob;
    procedure ACPUObjectWithoutANameHasAnEmptyOne;
    procedure RecordsGoOutAndComeBack;
    procedure OtherRecordsAreSkipped;
    procedure MalformedRecordsAreRefused;
    procedure AReplyWithoutTheParametersIsRefused;
  end;

implementation

const
  S7_1500_V18 =
    '00000000400ba10000004d9c053800a381690015124e6574776f726b20506172616d6574657273a39315000500a39316' +
    '000400a39c034014a00100143000001001000000c0a80001ffffff00c0a800fea002000c300600080101000000000000' +
    'a004001ca201001801000000000d0000706c63322d313530302d763138000000a005000c300900080101000000000000' +
    '00a39c044014a00100143000001001000000c0a80001ffffff00c0a800fea004001ca201001801000000000d0000706c' +
    '63322d313530302d76313800000000a39c024014a00100143000001001000000c0a80001ffffff00c0a800fea002000c' +
    '300600080101000000000000a004001ca201001801000000000d0000706c63322d313530302d763138000000a005000c' +
    '30090008010100000000000000a200000000';
  S7_1200_V47 =
    '000000004010a10000004d9c053000a381690015124e6574776f726b20506172616d6574657273a39315000500a39316' +
    '000400a39c034014a00100143000001001000000c0a80001ffffff00c0a800fea002000a30060006010000000000a004' +
    '001ca201001801000000000d0000706c63312d313230302d763437000000a005000a30090006010000000000a0060018' +
    '80000014010000001001000c01000000020100000000000a00a39c044014a00100143000001001000000c0a80001ffff' +
    'ff00c0a800fea004001ca201001801000000000d0000706c63312d313230302d76343700000000a39c024014a0010014' +
    '3000001001000000c0a80001ffffff00c0a800fea002000c300600080101000000000000a004001ca201001801000000' +
    '000d0000706c63312d313230302d763437000000a005000c300900080101000000000000a00600188000001401000000' +
    '1001000c01000000020100000000000a00a200000000';
  ATTRIBUTE_7921 =
    'a3bd7100148e380000000000000000008e39001400008e3a001400540100000101000002000007d000000020e2042900' +
    'd68f4d99864872284ada895cc7cc86c42e1fc2c04c6b9f557d4144cd00000020c697c1c98244be9ab2fd3af3afda75bc' +
    '99b42f2b46c9c40faac6da8b85ed19eb00';

  IP_RECORD = '3000001001000000c0a80001ffffff00c0a800fe';
  NAME_RECORD = 'a201000c01000000000300006162630000';

function Cut(const Hex:String; Last:Integer):String;
begin
  Result := Copy(Hex, 1, Length(Hex)-2*Last);
end;

function TTestS7PlusNetwork.Params(const Reply:String; out P:TS7PlusNetworkParameters; out Error:String):Boolean;
var
  V:TS7PlusAttrValues;
begin
  Error := '';
  Result := S7PlusParseObjectAttrs(BytesOf(Reply), S7PlusNetworkParametersRid, [S7PlusNetworkParametersAttribute], V);
  if not Result then begin
    Error := 'the object is not in the reply';
    exit;
  end;
  Result := S7PlusDecodeNetworkParameters(V[0], P, Error);
end;

function TTestS7PlusNetwork.Records(const Keys:array of Cardinal; const Hex:array of String):TS7PlusAttrValue;
var
  i:Integer;
begin
  Result := Default(TS7PlusAttrValue);
  Result.Found := true;
  Result.Kind := akList;
  SetLength(Result.Items, Length(Keys));
  for i:=0 to High(Keys) do begin
    Result.Items[i].Key := Keys[i];
    Result.Items[i].Kind := akBlob;
    Result.Items[i].Bytes := BytesOf(Hex[i]);
  end;
end;

procedure TTestS7PlusNetwork.ExpectError(const Value:TS7PlusAttrValue; const Fragment:String);
var
  P:TS7PlusNetworkParameters;
  Error:String;
begin
  AssertFalse(Fragment, S7PlusDecodeNetworkParameters(Value, P, Error));
  AssertTrue(Fragment+' in "'+Error+'"', Pos(Fragment, Error)>0);
end;

procedure TTestS7PlusNetwork.TheParametersOfAnS71500Reply;
var
  P:TS7PlusNetworkParameters;
  Error:String;
begin
  AssertTrue(Error, Params(S7_1500_V18, P, Error));
  AssertEquals('192.168.0.1', P.IPAddress);
  AssertEquals('255.255.255.0', P.SubnetMask);
  AssertEquals('192.168.0.254', P.Router);
  AssertTrue(P.HasDeviceName);
  AssertEquals('plc2-1500-v18', P.DeviceName);
end;

procedure TTestS7PlusNetwork.TheParametersOfAnS71200Reply;
var
  P:TS7PlusNetworkParameters;
  Error:String;
begin
  AssertTrue(Error, Params(S7_1200_V47, P, Error));
  AssertEquals('192.168.0.1', P.IPAddress);
  AssertEquals('192.168.0.254', P.Router);
  AssertEquals('plc1-1200-v47', P.DeviceName);
end;

//ReturnValue 0, ExploreId, IntegrityId, the CPU object (class 2166) with Body, its end
function StationReply(const Body:String):TBytes;
begin
  Result := BytesOf('00 00000003 01 A1 00000030 9076 00 00' + Body + 'A2 00000000');
end;

procedure TTestS7PlusNetwork.TheStationNameIsReadPastATypeSafeBlob;
var
  V:TS7PlusAttrValues;
begin
  //233 = 'PLC3-1500-V29' (WString), then 7921
  AssertTrue(S7PlusParseObjectAttrs(StationReply('A3 8169 00 15 0D 504C43332D313530302D563239' + ATTRIBUTE_7921),
                                    S7PlusStationRid, [S7PlusStationNameAttribute, 7921], V));
  AssertEquals('PLC3-1500-V29', S7PlusStationNameOf(V[0]));
  AssertTrue('7921 read too', V[1].Found);
  AssertEquals('its root', 1848, V[1].Root);
end;

procedure TTestS7PlusNetwork.ACPUObjectWithoutANameHasAnEmptyOne;
var
  V:TS7PlusAttrValues;
begin
  AssertTrue(S7PlusParseObjectAttrs(StationReply(ATTRIBUTE_7921), S7PlusStationRid, [S7PlusStationNameAttribute], V));
  AssertFalse(V[0].Found);
  AssertEquals('', S7PlusStationNameOf(V[0]));
end;

procedure TTestS7PlusNetwork.RecordsGoOutAndComeBack;

  procedure RoundTrip(const IP, Mask, Router, Name:String; HasName:Boolean);
  var
    P, Q:TS7PlusNetworkParameters;
    V:TS7PlusAttrValue;
    Error:String;
    i:Integer;
  begin
    P.IPAddress := IP; P.SubnetMask := Mask; P.Router := Router;
    P.DeviceName := Name; P.HasDeviceName := HasName;
    V := S7PlusEncodeNetworkParameterRecords(P);
    for i:=0 to High(V.Items) do
      AssertEquals('a multiple of 4', 0, Length(V.Items[i].Bytes) mod 4);
    AssertTrue(Error, S7PlusDecodeNetworkParameters(V, Q, Error));
    AssertEquals(IP, Q.IPAddress);
    AssertEquals(Mask, Q.SubnetMask);
    AssertEquals(Router, Q.Router);
    AssertEquals(Name, Q.DeviceName);
    AssertEquals(HasName, Q.HasDeviceName);
  end;

begin
  RoundTrip('10.0.0.5', '255.0.0.0', '10.0.0.1', 'a', true);
  RoundTrip('192.168.1.10', '255.255.255.0', '0.0.0.0', 'plc-with-a-name-of-sixteen', true);
  RoundTrip('172.16.0.2', '255.255.0.0', '0.0.0.0', '', true);
  RoundTrip('172.16.0.2', '255.255.0.0', '0.0.0.0', '', false);
end;

procedure TTestS7PlusNetwork.OtherRecordsAreSkipped;
var
  P:TS7PlusNetworkParameters;
  Error:String;
begin
  AssertTrue(Error, S7PlusDecodeNetworkParameters(Records([4098, 4097, 4102, 4100], ['FF', IP_RECORD, '', Cut(NAME_RECORD, 1)]), P, Error));
  AssertEquals('192.168.0.1', P.IPAddress);
  AssertEquals('abc', P.DeviceName);
end;

procedure TTestS7PlusNetwork.MalformedRecordsAreRefused;
var
  Name:String;
begin
  Name := Cut(NAME_RECORD, 1);
  ExpectError(Records([], []), 'no IP record');
  ExpectError(Records([4100], [Name]), 'no IP record');
  ExpectError(Records([4097], [Copy(IP_RECORD, 1, 6)]), 'cut short');
  ExpectError(Records([4097], [Cut(IP_RECORD, 1)]), 'says 16 bytes but holds 15');
  ExpectError(Records([4097], ['3001' + Copy(IP_RECORD, 5, MaxInt)]), 'not an IP record');
  ExpectError(Records([4097], [Copy(IP_RECORD, 1, 8) + '02' + Copy(IP_RECORD, 11, MaxInt)]), 'not an IP record');
  ExpectError(Records([4097, 4100], [IP_RECORD, 'a202' + Copy(Name, 5, MaxInt)]), 'not a name record');
  ExpectError(Records([4097, 4100], [IP_RECORD, Copy(Name, 1, 16) + '0005' + Copy(Name, 21, MaxInt)]), 'a name of 5 bytes in 4');
  ExpectError(Records([4097, 4100], [IP_RECORD, Cut(Name, 1) + '01']), 'a name of 3 bytes in 4');
end;

procedure TTestS7PlusNetwork.AReplyWithoutTheParametersIsRefused;
var
  P:TS7PlusNetworkParameters;
  Error:String;
begin
  AssertFalse(Params(StringReplace(S7_1500_V18, 'a39c02', 'a39c01', []), P, Error));
  AssertTrue(Error, Pos('attribute 3586', Error)>0);
  AssertFalse(Params('00', P, Error));
end;

initialization
  RegisterTest(TTestS7PlusNetwork);

end.
