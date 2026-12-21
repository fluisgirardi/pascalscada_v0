{$i ../common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Nome da estação e parâmetros de rede de um CLP S7-1200/1500 (S7CommPlus).)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Esta unit não fala com o CLP: dá os objetos e atributos a explorar e decodifica o que
  volta, para poder ser testada sem CLP. Quem lê é TS7PlusConnection.ReadStationName /
  ReadNetworkParameters e TS7CommPlusDriver.GetStationName / GetNetworkParameters.

  - O objeto da CPU (RID $30) traz o nome da estação no projeto do TIA (atributo 233).
  - O objeto $4D ("Network Parameters", a interface PROFINET X1) traz no atributo 3586 um
    sparse array de BLOBs, cada um um registro: tipo (UInt16), tamanho (UInt16) e dados.
    O registro 4097 (tipo $3000) tem 01 00 00 00 e o IP, a máscara e o roteador; o 4100
    (tipo $A201) tem 01 00 00 00, o tamanho do nome PROFINET (UInt16), dois zeros e o nome,
    completado com zeros até múltiplo de 4. Nenhuma resposta traz o endereço MAC.

  Fonte: gijzelaerr/s7commplus #323, EXPLOREs de uma CPU 1211C V4.7, 1512SP F-1 V1.8.4,
  1511-1 V2.9.9 e 1512SP F-1 V4.1.6. Não verificado em CLP por este driver.
}
{$ELSE}
{:
  @abstract(Station name and network parameters of an S7-1200/1500 PLC (S7CommPlus).)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  This unit does not talk to the PLC: it gives the objects and attributes to explore and
  decodes what comes back, so it can be tested without a PLC. The reads are
  TS7PlusConnection.ReadStationName / ReadNetworkParameters and
  TS7CommPlusDriver.GetStationName / GetNetworkParameters.

  - The CPU object (RID $30) carries the station name of the TIA project (attribute 233).
  - Object $4D ("Network Parameters", the PROFINET interface X1) carries in attribute 3586 a
    sparse array of BLOBs, each a record: a type (UInt16), a length (UInt16) and the data.
    Record 4097 (type $3000) holds 01 00 00 00 and the IP address, subnet mask and router;
    record 4100 (type $A201) holds 01 00 00 00, the length of the PROFINET device name
    (UInt16), two zero bytes and the name, padded with zeros to a multiple of 4. No reply
    holds the MAC address.

  Source: gijzelaerr/s7commplus #323, EXPLOREs of a CPU 1211C V4.7, 1512SP F-1 V1.8.4,
  1511-1 V2.9.9 and 1512SP F-1 V4.1.6. Not checked on a PLC by this driver.
}
{$ENDIF}
unit S7PlusNetwork;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, S7PlusAlarms;

const
  //: The CPU object, which names the station.
  S7PlusStationRid = $30;
  //: The network parameters of the PROFINET interface X1.
  S7PlusNetworkParametersRid = $4D;
  //: ObjectVariableTypeName: the station name of the CPU object.
  S7PlusStationNameAttribute = 233;
  //: The parameter records of the interface (3587 and 3588 hold more or fewer of the same records;
  //: which is the configured and which the active setting is not known).
  S7PlusNetworkParametersAttribute = 3586;
  S7PlusIpRecordKey = 4097;
  S7PlusIpRecordType = $3000;
  S7PlusNameRecordKey = 4100;
  S7PlusNameRecordType = $A201;

type
  //: The IP settings and PROFINET device name of the interface X1 of a PLC.
  TS7PlusNetworkParameters = record
    IPAddress:String;     //: e.g. '192.168.0.1'
    SubnetMask:String;    //: e.g. '255.255.255.0'
    Router:String;        //: the default gateway; '0.0.0.0' when none is set
    DeviceName:String;    //: the PROFINET device name; '' when HasDeviceName is False
    HasDeviceName:Boolean;
  end;

//: The station name in the value of attribute 233 of the CPU object ('' when not found).
function S7PlusStationNameOf(const Value:TS7PlusAttrValue):String;

//: The network parameters in the value of attribute 3586 (a sparse array of BLOB records).
//: False, with the reason in Error, when the value is not such a list, a record is cut short or
//: is not of the type its key has, or there is no IP record. Records of other keys are skipped.
function S7PlusDecodeNetworkParameters(const Value:TS7PlusAttrValue; out Params:TS7PlusNetworkParameters;
  out Error:String):Boolean;

//: The records S7PlusDecodeNetworkParameters reads back as Params, as the PLC sends them (key,
//: bytes), for tests and the emulator. Raises on an address that is not IPv4.
function S7PlusEncodeNetworkParameterRecords(const Params:TS7PlusNetworkParameters):TS7PlusAttrValue;

implementation

uses
  S7PlusTypeInfo;

function S7PlusStationNameOf(const Value:TS7PlusAttrValue):String;
begin
  Result := '';
  if Value.Found and (Value.Kind in [akText, akBlob]) then
    Result := S7PlusDecodeNameBytes(Value.Bytes);
end;

function Word16(const B:TBytes; Off:Integer):Word;
begin
  Result := (Word(B[Off]) shl 8) or B[Off+1];
end;

function HasPrefix(const B:TBytes):Boolean;
begin
  Result := (Length(B)>=8) and (B[4]=1) and (B[5]=0) and (B[6]=0) and (B[7]=0);
end;

function IPv4Text(const B:TBytes; Off:Integer):String;
begin
  Result := Format('%d.%d.%d.%d', [B[Off], B[Off+1], B[Off+2], B[Off+3]]);
end;

function S7PlusDecodeNetworkParameters(const Value:TS7PlusAttrValue; out Params:TS7PlusNetworkParameters;
  out Error:String):Boolean;
var
  i, j, Size:Integer;
  RecType, RecLen:Word;
  R:TBytes;
  HasIP:Boolean;
begin
  Result := false;
  Error := '';
  Params.IPAddress := '';
  Params.SubnetMask := '';
  Params.Router := '';
  Params.DeviceName := '';
  Params.HasDeviceName := false;
  if not Value.Found then begin
    Error := 'the reply does not carry the network parameters (attribute 3586)';
    exit;
  end;
  if Value.Kind<>akList then begin
    Error := 'the network parameters are not a sparse array of BLOBs';
    exit;
  end;
  HasIP := false;
  for i:=0 to High(Value.Items) do begin
    if (Value.Items[i].Key<>S7PlusIpRecordKey) and (Value.Items[i].Key<>S7PlusNameRecordKey) then continue;
    if Value.Items[i].Kind<>akBlob then begin
      Error := Format('network parameter record %d is not a BLOB', [Value.Items[i].Key]);
      exit;
    end;
    R := Value.Items[i].Bytes;
    if Length(R)<4 then begin
      Error := Format('network parameter record %d is cut short', [Value.Items[i].Key]);
      exit;
    end;
    RecType := Word16(R, 0);
    RecLen := Word16(R, 2);
    if RecLen<>Length(R)-4 then begin
      Error := Format('network parameter record %d says %d bytes but holds %d', [Value.Items[i].Key, RecLen, Length(R)-4]);
      exit;
    end;
    if Value.Items[i].Key=S7PlusIpRecordKey then begin
      if (RecType<>S7PlusIpRecordType) or (RecLen<>16) or not HasPrefix(R) then begin
        Error := Format('network parameter record %d is not an IP record (type $%.4X)', [Value.Items[i].Key, RecType]);
        exit;
      end;
      Params.IPAddress := IPv4Text(R, 8);
      Params.SubnetMask := IPv4Text(R, 12);
      Params.Router := IPv4Text(R, 16);
      HasIP := true;
    end else begin
      if (RecType<>S7PlusNameRecordType) or (RecLen<8) or not HasPrefix(R) then begin
        Error := Format('network parameter record %d is not a name record (type $%.4X)', [Value.Items[i].Key, RecType]);
        exit;
      end;
      Size := Word16(R, 8);
      if 8+Size>RecLen then begin
        Error := Format('network parameter record %d has a name of %d bytes in %d', [Value.Items[i].Key, Size, RecLen-8]);
        exit;
      end;
      for j:=12+Size to High(R) do
        if R[j]<>0 then begin
          Error := Format('network parameter record %d has a name of %d bytes in %d', [Value.Items[i].Key, Size, RecLen-8]);
          exit;
        end;
      SetLength(Params.DeviceName, Size);
      for j:=1 to Size do
        Params.DeviceName[j] := Chr(R[11+j]);
      Params.HasDeviceName := true;
    end;
  end;
  if not HasIP then begin
    Error := 'the network parameters have no IP record';
    exit;
  end;
  Result := true;
end;

function S7PlusEncodeNetworkParameterRecords(const Params:TS7PlusNetworkParameters):TS7PlusAttrValue;

  procedure PutIPv4(var B:TBytes; Off:Integer; const Text:String);
  var
    Parts:TStringArray;
    k, n:Integer;
  begin
    Parts := Text.Split(['.']);
    if Length(Parts)<>4 then
      raise Exception.CreateFmt('not an IPv4 address: %s', [Text]);
    for k:=0 to 3 do begin
      n := StrToInt(Parts[k]);
      if (n<0) or (n>255) then
        raise Exception.CreateFmt('not an IPv4 address: %s', [Text]);
      B[Off+k] := n;
    end;
  end;

  procedure AddRecord(Key:Cardinal; const Bytes:TBytes);
  begin
    SetLength(Result.Items, Length(Result.Items)+1);
    Result.Items[High(Result.Items)].Key := Key;
    Result.Items[High(Result.Items)].Kind := akBlob;
    Result.Items[High(Result.Items)].Num := 0;
    Result.Items[High(Result.Items)].Bytes := Bytes;
  end;

var
  B:TBytes;
  BodyLen, j:Integer;
begin
  Result.Found := true;
  Result.Kind := akList;
  Result.Num := 0;
  Result.Root := 0;
  SetLength(Result.Bytes, 0);
  SetLength(Result.Items, 0);

  SetLength(B, 20);
  FillChar(B[0], Length(B), 0);
  B[0] := Hi(S7PlusIpRecordType); B[1] := Lo(S7PlusIpRecordType);
  B[3] := 16;
  B[4] := 1;
  PutIPv4(B, 8, Params.IPAddress);
  PutIPv4(B, 12, Params.SubnetMask);
  PutIPv4(B, 16, Params.Router);
  AddRecord(S7PlusIpRecordKey, B);

  if Params.HasDeviceName then begin
    BodyLen := 8+Length(Params.DeviceName);
    BodyLen := (BodyLen+3) and not 3;
    SetLength(B, 4+BodyLen);
    FillChar(B[0], Length(B), 0);
    B[0] := Hi(S7PlusNameRecordType); B[1] := Lo(S7PlusNameRecordType);
    B[2] := Hi(BodyLen); B[3] := Lo(BodyLen);
    B[4] := 1;
    B[8] := Hi(Length(Params.DeviceName)); B[9] := Lo(Length(Params.DeviceName));
    for j:=1 to Length(Params.DeviceName) do
      B[11+j] := Ord(Params.DeviceName[j]);
    AddRecord(S7PlusNameRecordKey, B);
  end;
end;

end.
