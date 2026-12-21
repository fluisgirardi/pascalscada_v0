{$i ../src/common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Testes do S7PlusCodec: cabecalhos, primitivas e PValues do
            S7CommPlus.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Alguns testes aqui sao cerca em volta de erro que ja custou depuracao ao
  vivo e esta anotado no proprio codigo: UINT/INT sao dois bytes fixos (nao
  VLQ) e WSTRING e' um byte por caractere (nao UTF-16). Os dois desalinhavam
  todos os atributos seguintes da mensagem, com sintoma generico e longe da
  causa - exatamente o tipo de regressao que um teste de bytes pega na hora.
}
{$ELSE}
{:
  @abstract(S7PlusCodec tests: S7CommPlus headers, primitives and PValues.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Some tests here are a fence around mistakes that already cost live
  debugging and are documented in the code itself: UINT/INT are fixed two
  byte values (not VLQ) and WSTRING is one byte per character (not UTF-16).
  Both desynchronized every following attribute of the message, with a
  generic symptom far from the cause - exactly the kind of regression a byte
  level test catches immediately.
}
{$ENDIF}
unit ut.s7pluscodec;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  S7PlusCodec, S7PlusVLQ,
  testsupport.bytes;

type

  { TTestS7PlusCodec }

  TTestS7PlusCodec = class(TTestCase)
  published
    //cabecalho do quadro / frame header
    procedure TheHeaderHasIdVersionAndLength;
    procedure TheHeaderComesBackWithVersionAndLength;
    procedure AHeaderWithTheWrongIdComplains;
    procedure ATruncatedHeaderComplains;

    //cabecalhos de pedido e resposta / request and response headers
    procedure ARequestHeaderIsFourteenBytes;
    procedure AnAnswerHeaderIsReadBack;
    procedure ATruncatedAnswerHeaderComplains;

    //primitivas de tamanho fixo / fixed width primitives
    procedure IntegersAreBigEndian;
    procedure IntegersComeBackFromBigEndian;
    procedure FloatsFollowIEEE754BigEndian;
    procedure FloatsGoOutAndComeBack;

    //valores tipados / typed values
    procedure ATypedUDIntValueUsesVLQ;
    procedure ATypedDWordValueUsesFourFixedBytes;
    procedure ATypedBoolValueIsNormalisedToZeroOrOne;
    procedure ATypedValueWithAnUnsupportedTypeComplains;
    procedure ARIDIsFourFixedBytes;

    //PValues de escrita / write PValues
    procedure ABlobCarriesRootZeroAndLength;
    procedure AByteArrayUsesTheArrayFlag;
    procedure WritingADIntBecomesASignedVLQ;
    procedure WritingANegativeDIntBecomesASignedVLQ;
    procedure WritingARealPassesTheBytesStraightThrough;
    procedure WritingABoolUsesTheLastByte;
    procedure WritingTheBoolOfADBIsWrittenAsABool;
    procedure WritingAnIntIsTwoFixedBytesNotAVLQ;
    procedure WritingANegativeIntIsTwoFixedBytes;
    procedure WritingAUIntAndAWordAreTwoFixedBytes;
    procedure WritingADWordIsFourFixedBytes;
    procedure WritingALWordIsEightFixedBytes;
    procedure AFixedWidthValueKeepsTheLowOrderBytes;
    procedure AFixedWidthValueSmallerThanItsWidthIsLeftPadded;
    procedure WritingAUDIntStillBecomesAnUnsignedVLQ;
    procedure WritingAStringUsesAnArrayOfUSInt;
    procedure WritingAnUnknownTypeFallsBackToAByteArray;

    //PValues escalares / scalar PValues
    procedure UIntAndIntAreTwoFixedBytes;
    procedure UDIntUsesVLQ;
    procedure AWStringIsOneBytePerCharacter;
    procedure AnArrayOfUDIntHonoursTheFlagAskedFor;
    procedure AnArrayOfDWordIsFixedWidth;
    procedure AnArrayOfLWordIsFixedWidth;
    procedure AnArrayOfDIntComesOutAsFixedWidthSigned;
    procedure AnArrayOfUDIntComesOutAsFixedWidth;
    procedure AnArrayOfLIntAndULIntComeOutAsFixedWidth;
    procedure AnArrayOfRealsAndWordsStillComeOutRaw;
    procedure APackedStructWithTheArrayFlagIsOneStruct;
    procedure ALIntGoesOutAndBackThroughTheDecoder;

    //objetos / objects
    procedure AnObjectHasAnOpeningAttributesAndAClosing;
    procedure AnAttributeIsFoundInTheObject;
    procedure AMissingAttributeReturnsFalse;
    procedure AV1QualifierEndsWithAFixedSizeUDInt;
    procedure AnItemAddressCountsTheFields;

    //decodificacao de PValue / PValue decoding
    procedure AUDIntPValueComesBackWithFourBytes;

    //BLOBs type-safe / type-safe BLOBs (gijzelaerr/s7commplus #322)
    procedure APlainBlobComesBackWithItsRoot;
    procedure ATypeSafeBlobWithFlagsZeroHoldsItsMembers;
    procedure ATypeSafeBlobWithFlagsTwoThreeOrEightyThreeHasALength;
    procedure ATypeSafeBlobCutShortOrOfOtherFlagsComplains;
    procedure SkippingATypeSafeBlobLandsRightAfterIt;
  end;

implementation

const
  //attribute 7921 of the CPU object of a CPU 1511-1 PN FW V2.9.9, after its id and the PValue
  //header 00 14: root 1848, 8-byte time, flags 0, members 1849 (an empty BLOB) and 1850 (84
  //bytes), key 0 (gijzelaerr/s7commplus #322)
  BLOB_7921 =
    '8e380000000000000000008e39001400008e3a001400540100000101000002000007d000000020e2042900d68f4d9986' +
    '4872284ada895cc7cc86c42e1fc2c04c6b9f557d4144cd00000020c697c1c98244be9ab2fd3af3afda75bc99b42f2b46' +
    'c9c40faac6da8b85ed19eb00';

procedure TTestS7PlusCodec.APlainBlobComesBackWithItsRoot;
var
  Root:Cardinal;
  c:Integer;
begin
  AssertBytesEqual('data', BytesOf('AA BB CC'), DecodeBlobElement(BytesOf('00 03 AA BB CC A3'), 0, Root, c));
  AssertEquals('root', 0, Root);
  AssertEquals('consumed', 5, c);
end;

procedure TTestS7PlusCodec.ATypeSafeBlobWithFlagsZeroHoldsItsMembers;
var
  V, Members:TBytes;
  Root:Cardinal;
  c:Integer;
begin
  V := BytesOf(BLOB_7921);
  Members := DecodeBlobElement(BytesCat(V, BytesOf('A3')), 0, Root, c);
  AssertEquals('root', 1848, Root);
  AssertEquals('the whole BLOB, with its key 0', Length(V), c);
  AssertBytesEqual('the members as sent', Copy(V, 11, Length(V)-12), Members);
  AssertEquals('8E 39 00 14 00 00 8E 3A 00 14 00 54', HexOf(Copy(Members, 0, 12)));
  AssertBytesEqual('through the PValue', Members, DecodePValueToBytes(BytesCat(BytesOf('00 14'), V), 0, c));
  AssertEquals(2+Length(V), c);
end;

procedure TTestS7PlusCodec.ATypeSafeBlobWithFlagsTwoThreeOrEightyThreeHasALength;
var
  Root:Cardinal;
  c:Integer;
begin
  AssertBytesEqual('flags 2', BytesOf('AA BB'), DecodeBlobElement(BytesOf('02 0000000000000000 02 02 AA BB'), 0, Root, c));
  AssertEquals(13, c);
  AssertBytesEqual('flags 3', BytesOf('AA BB'), DecodeBlobElement(BytesOf('02 0000000000000000 03 02 AA BB'), 0, Root, c));
  //$83 is the VLQ 81 03 (a CPU 1512SP F-1 PN FW V1.8.4)
  AssertBytesEqual('flags $83', BytesOf('AA BB'), DecodeBlobElement(BytesOf('02 0000000000000000 81 03 02 AA BB'), 0, Root, c));
  AssertEquals(14, c);
end;

procedure TTestS7PlusCodec.ATypeSafeBlobCutShortOrOfOtherFlagsComplains;

  procedure Expect(const Msg, Hex:String);
  var
    Root:Cardinal;
    c:Integer;
    Raised:Boolean;
  begin
    Raised := false;
    try
      DecodeBlobElement(BytesOf(Hex), 0, Root, c);
    except
      Raised := true;
    end;
    AssertTrue(Msg, Raised);
  end;

begin
  Expect('no members and no key 0', '02 0000000000000000 00');
  Expect('a member cut short', '02 0000000000000000 00 05 00 14 00 03 AA');
  Expect('flags $12', '02 0000000000000000 12 00');
  Expect('flags $402', '02 0000000000000000 88 02 00');
  Expect('the time cut short', '02 00000000000000');
  Expect('a plain BLOB cut short', '00 05 AA');
end;

procedure TTestS7PlusCodec.SkippingATypeSafeBlobLandsRightAfterIt;
var
  D:TBytes;
begin
  D := BytesCat(BytesOf('00 14'), BytesCat(BytesOf(BLOB_7921), BytesOf('A3')));
  AssertEquals('on the next attribute', Length(D)-1, SkipTypedValue(D, 2, $14, $00));
  AssertEquals('a BLOB that cannot be read ends the walk', 9,
               SkipTypedValue(BytesOf('00 14 02 0000000000 00'), 2, $14, $00));
end;

procedure TTestS7PlusCodec.TheHeaderHasIdVersionAndLength;
begin
  //o $72 = id do protocolo S7CommPlus
  AssertBytesEqual('header', BytesOf('72 01 01 23'), EncodeS7PlusHeader($01, $0123));
end;

procedure TTestS7PlusCodec.TheHeaderComesBackWithVersionAndLength;
var
  versao:Byte;
  tamanho:Word;
  consumido:Integer;
begin
  consumido:=DecodeS7PlusHeader(BytesOf('72 02 00 10 AA BB'), 0, versao, tamanho);
  AssertEquals('bytes consumed', 4, consumido);
  AssertEquals('version', 2, versao);
  AssertEquals('size', 16, tamanho);
end;

procedure TTestS7PlusCodec.AHeaderWithTheWrongIdComplains;
var
  versao:Byte;
  tamanho:Word;
  reclamou:Boolean;
begin
  reclamou:=false;
  try
    DecodeS7PlusHeader(BytesOf('73 01 00 10'), 0, versao, tamanho);
  except
    on E:Exception do
      reclamou:=true;
  end;
  AssertTrue('a protocol id other than $72 must complain', reclamou);
end;

procedure TTestS7PlusCodec.ATruncatedHeaderComplains;
var
  versao:Byte;
  tamanho:Word;
  reclamou:Boolean;
begin
  reclamou:=false;
  try
    DecodeS7PlusHeader(BytesOf('72 01'), 0, versao, tamanho);
  except
    on E:Exception do
      reclamou:=true;
  end;
  AssertTrue('a header shorter than 4 bytes must complain', reclamou);
end;

procedure TTestS7PlusCodec.ARequestHeaderIsFourteenBytes;
begin
  //opcode $31 (request), funcao $04BB, sequencia 2, sessao $12345678, flags $36
  AssertBytesEqual('request header',
                   BytesOf('31 00 00 04 BB 00 00 00 02 12 34 56 78 36'),
                   EncodeRequestHeader($04BB, $0002, $12345678, $36));
end;

procedure TTestS7PlusCodec.AnAnswerHeaderIsReadBack;
var
  cab:TS7PlusResponseHeader;
begin
  cab:=DecodeResponseHeader(BytesOf('32 00 00 04 BB 00 00 00 07 36'), 0);
  AssertEquals('opcode', $32, cab.Opcode);
  AssertEquals('function', $04BB, cab.FunctionCode);
  AssertEquals('sequence', 7, cab.SequenceNumber);
  AssertEquals('transport flags', $36, cab.TransportFlags);
  //a resposta nao repete o id de sessao
  AssertEquals('session id', 0, cab.SessionId);
end;

procedure TTestS7PlusCodec.ATruncatedAnswerHeaderComplains;
var
  reclamou:Boolean;
begin
  reclamou:=false;
  try
    DecodeResponseHeader(BytesOf('32 00 00 04 BB'), 0);
  except
    on E:Exception do
      reclamou:=true;
  end;
  AssertTrue('an answer shorter than 10 bytes must complain', reclamou);
end;

procedure TTestS7PlusCodec.IntegersAreBigEndian;
begin
  AssertBytesEqual('uint8',  BytesOf('7F'), EncodeUInt8($7F));
  AssertBytesEqual('uint16', BytesOf('12 34'), EncodeUInt16($1234));
  AssertBytesEqual('uint32', BytesOf('12 34 56 78'), EncodeUInt32($12345678));
  AssertBytesEqual('uint64', BytesOf('01 02 03 04 05 06 07 08'),
                   EncodeUInt64(QWord($0102030405060708)));
end;

procedure TTestS7PlusCodec.IntegersComeBackFromBigEndian;
begin
  AssertEquals('uint16', $1234, DecodeUInt16(BytesOf('12 34'), 0));
  AssertEquals('uint32', Int64($12345678), Int64(DecodeUInt32(BytesOf('12 34 56 78'), 0)));
  AssertEquals('uint64', QWord($0102030405060708),
               DecodeUInt64(BytesOf('01 02 03 04 05 06 07 08'), 0));

  //com deslocamento, que e' como o codec anda pela mensagem
  AssertEquals('uint16 with an offset', $5678, DecodeUInt16(BytesOf('12 34 56 78'), 2));
end;

procedure TTestS7PlusCodec.FloatsFollowIEEE754BigEndian;
begin
  AssertBytesEqual('single 1.0',  BytesOf('3F 80 00 00'), EncodeFloat32(1.0));
  AssertBytesEqual('single -12.5', BytesOf('C1 48 00 00'), EncodeFloat32(-12.5));
  AssertBytesEqual('double 1.0',  BytesOf('3F F0 00 00 00 00 00 00'), EncodeFloat64(1.0));
end;

procedure TTestS7PlusCodec.FloatsGoOutAndComeBack;
begin
  AssertEquals('single', 3.5, DecodeFloat32(EncodeFloat32(3.5), 0), 0);
  AssertEquals('double', -0.125, DecodeFloat64(EncodeFloat64(-0.125), 0), 0);
end;

procedure TTestS7PlusCodec.ATypedUDIntValueUsesVLQ;
begin
  //o $04 = UDInt, valor 300 em VLQ
  AssertBytesEqual('udint', BytesOf('04 82 2C'), EncodeTypedValueUInt($04, 300));
end;

procedure TTestS7PlusCodec.ATypedDWordValueUsesFourFixedBytes;
begin
  //o $0C = DWord: mesmo valor, largura fixa
  AssertBytesEqual('dword', BytesOf('0C 00 00 01 2C'), EncodeTypedValueUInt($0C, 300));
end;

procedure TTestS7PlusCodec.ATypedBoolValueIsNormalisedToZeroOrOne;
begin
  AssertBytesEqual('bool true', BytesOf('01 01'), EncodeTypedValueUInt($01, 7));
  AssertBytesEqual('bool false',      BytesOf('01 00'), EncodeTypedValueUInt($01, 0));
end;

procedure TTestS7PlusCodec.ATypedValueWithAnUnsupportedTypeComplains;
var
  reclamou:Boolean;
begin
  //o $0E = Real: nao e' um inteiro, nao pode ser codificado por aqui
  reclamou:=false;
  try
    EncodeTypedValueUInt($0E, 1);
  except
    on E:Exception do
      reclamou:=true;
  end;
  AssertTrue('an unsupported type must complain', reclamou);
end;

procedure TTestS7PlusCodec.ARIDIsFourFixedBytes;
begin
  //o $12 = RID
  AssertBytesEqual('rid', BytesOf('12 12 34 56 78'), EncodeTypedValueRID($12345678));
end;

procedure TTestS7PlusCodec.ABlobCarriesRootZeroAndLength;
begin
  //flags $00, tipo $14 (Blob), raiz 0, tamanho 2, dados
  AssertBytesEqual('blob', BytesOf('00 14 00 02 AA BB'), EncodePValueBlob(BytesOf('AA BB')));
end;

procedure TTestS7PlusCodec.AByteArrayUsesTheArrayFlag;
begin
  //flags $10 (array), tipo $0A (Byte), contagem 2, dados
  AssertBytesEqual('array of bytes', BytesOf('10 0A 02 AA BB'),
                   EncodePValueByteArray(BytesOf('AA BB')));
end;

procedure TTestS7PlusCodec.WritingADIntBecomesASignedVLQ;
begin
  //SoftDataType 7 = DINT; 300 cru em big-endian vira tipo $08 + VLQ assinado
  AssertBytesEqual('dint 300', BytesOf('00 08 82 2C'),
                   EncodeTypedWriteValue(7, BytesOf('00 00 01 2C')));
end;

procedure TTestS7PlusCodec.WritingANegativeDIntBecomesASignedVLQ;
begin
  //-1 cru = FF FF FF FF; o VLQ assinado de -1 e' um unico byte $7F
  AssertBytesEqual('dint -1', BytesOf('00 08 7F'),
                   EncodeTypedWriteValue(7, BytesOf('FF FF FF FF')));
end;

procedure TTestS7PlusCodec.WritingARealPassesTheBytesStraightThrough;
begin
  //SoftDataType 8 = REAL: o padrao IEEE-754 vai como esta
  AssertBytesEqual('real 1.0', BytesOf('00 0E 3F 80 00 00'),
                   EncodeTypedWriteValue(8, BytesOf('3F 80 00 00')));
end;

procedure TTestS7PlusCodec.WritingABoolUsesTheLastByte;
begin
  //SoftDataType 1 = BOOL: aproveita so o byte menos significativo
  AssertBytesEqual('bool', BytesOf('00 01 01'),
                   EncodeTypedWriteValue(1, BytesOf('00 01')));
end;

procedure TTestS7PlusCodec.WritingTheBoolOfADBIsWrittenAsABool;
begin
  //the Bool of a DB is listed as SoftDataType 40 (BBOOL); as a byte array the PLC refuses it
  AssertBytesEqual('true', BytesOf('00 01 01'), EncodeTypedWriteValue(40, BytesOf('01')));
  AssertBytesEqual('false', BytesOf('00 01 00'), EncodeTypedWriteValue(40, BytesOf('00')));
end;

procedure TTestS7PlusCodec.WritingAnIntIsTwoFixedBytesNotAVLQ;
begin
  //SoftDataType 5 = INT: tipo $07, dois bytes fixos - 300 e' 01 2C, nao o VLQ 82 2C.
  //Era VLQ ate' ser conferido com ValueInt da referencia (EncodeInt16) e com o
  //encode_pvalue_typed do python-snap7; so DINT/LINT/UDINT/ULINT sao VLQ.
  AssertBytesEqual('int 300', BytesOf('00 07 01 2C'),
                   EncodeTypedWriteValue(5, BytesOf('01 2C')));
end;

procedure TTestS7PlusCodec.WritingANegativeIntIsTwoFixedBytes;
begin
  AssertBytesEqual('int -200', BytesOf('00 07 FF 38'),
                   EncodeTypedWriteValue(5, BytesOf('FF 38')));
end;

procedure TTestS7PlusCodec.WritingAUIntAndAWordAreTwoFixedBytes;
begin
  AssertBytesEqual('uint', BytesOf('00 03 FF FF'), EncodeTypedWriteValue(53, BytesOf('FF FF')));
  AssertBytesEqual('word', BytesOf('00 0B 12 34'), EncodeTypedWriteValue(4, BytesOf('12 34')));
end;

procedure TTestS7PlusCodec.WritingADWordIsFourFixedBytes;
begin
  AssertBytesEqual('dword', BytesOf('00 0C DE AD BE EF'), EncodeTypedWriteValue(6, BytesOf('DE AD BE EF')));
end;

procedure TTestS7PlusCodec.WritingALWordIsEightFixedBytes;
begin
  AssertBytesEqual('lword', BytesOf('00 0D 01 02 03 04 05 06 07 08'),
                   EncodeTypedWriteValue(51, BytesOf('01 02 03 04 05 06 07 08')));
end;

procedure TTestS7PlusCodec.AFixedWidthValueKeepsTheLowOrderBytes;
begin
  //o buffer cru do tag pode ser maior que o tipo: vale o fim (big-endian)
  AssertBytesEqual('int from 4 bytes', BytesOf('00 07 01 2C'),
                   EncodeTypedWriteValue(5, BytesOf('00 00 01 2C')));
end;

procedure TTestS7PlusCodec.AFixedWidthValueSmallerThanItsWidthIsLeftPadded;
begin
  AssertBytesEqual('word from 1 byte', BytesOf('00 0B 00 7F'),
                   EncodeTypedWriteValue(4, BytesOf('7F')));
  AssertBytesEqual('word from nothing', BytesOf('00 0B 00 00'),
                   EncodeTypedWriteValue(4, BytesOf('')));
end;

procedure TTestS7PlusCodec.WritingAUDIntStillBecomesAnUnsignedVLQ;
begin
  //SoftDataType 54 = UDINT: 300 vira VLQ 82 2C (tipo $04)
  AssertBytesEqual('udint 300', BytesOf('00 04 82 2C'),
                   EncodeTypedWriteValue(54, BytesOf('00 00 01 2C')));
end;

procedure TTestS7PlusCodec.WritingAStringUsesAnArrayOfUSInt;
begin
  //SoftDataType 19 = STRING: array de USInt ($10 $02) com a sequencia
  //classica do S7 [tamanho maximo][tamanho atual][caracteres]
  AssertBytesEqual('string', BytesOf('10 02 04 FF 02 41 42'),
                   EncodeTypedWriteValue(19, BytesOf('FF 02 41 42')));
end;

procedure TTestS7PlusCodec.WritingAnUnknownTypeFallsBackToAByteArray;
begin
  //SoftDataType 0 (desconhecido) usa o array de bytes generico
  AssertBytesEqual('unknown type', BytesOf('10 0A 02 AA BB'),
                   EncodeTypedWriteValue(0, BytesOf('AA BB')));
end;

procedure TTestS7PlusCodec.UIntAndIntAreTwoFixedBytes;
begin
  //cerca de regressao: um VLQ aqui gastaria 1 byte para o zero e desalinharia
  //todos os atributos seguintes do objeto.
  AssertBytesEqual('uint 0',  BytesOf('00 03 00 00'), EncodeValuePUInt(0));
  AssertBytesEqual('uint 300',BytesOf('00 03 01 2C'), EncodeValuePUInt(300));
  AssertBytesEqual('int -2',  BytesOf('00 07 FF FE'), EncodeValuePInt(-2));
end;

procedure TTestS7PlusCodec.UDIntUsesVLQ;
begin
  AssertBytesEqual('udint 300', BytesOf('00 04 82 2C'), EncodeValuePUDInt(300));
end;

procedure TTestS7PlusCodec.AWStringIsOneBytePerCharacter;
begin
  //cerca de regressao: apesar do nome, aqui WSTRING e' um byte por caractere;
  //em UTF-16 o tamanho declarado (2) nao bateria com os 4 bytes enviados.
  AssertBytesEqual('wstring AB', BytesOf('00 15 02 41 42'), EncodeValuePWString('AB'));
end;

procedure TTestS7PlusCodec.AnArrayOfUDIntHonoursTheFlagAskedFor;
begin
  //flags $20 = "Addressarray", usado pelo GetVarSubstreamed e pela Subscription
  AssertBytesEqual('array of udint', BytesOf('20 04 02 01 82 2C'),
                   EncodeValuePUDIntArray([1, 300], $20));
end;

procedure TTestS7PlusCodec.AnArrayOfDWordIsFixedWidth;
var
  c:Integer;
begin
  //flags $10 (array), type $0C (DWord), 2 elements, 4 bytes each - read from a DB5.Teste
  //(Array of DWord) on a PLC, where 20 elements came back as 20 bytes
  AssertBytesEqual('dword array', BytesOf('00 00 00 01 CA FE BA BE'),
                   DecodePValueToBytes(BytesOf('10 0C 02 00 00 00 01 CA FE BA BE'), 0, c));
  AssertEquals('consumed all', 11, c);
end;

procedure TTestS7PlusCodec.AnArrayOfLWordIsFixedWidth;
var
  c:Integer;
begin
  AssertBytesEqual('lword array', BytesOf('01 02 03 04 05 06 07 08'),
                   DecodePValueToBytes(BytesOf('10 0D 01 01 02 03 04 05 06 07 08'), 0, c));
  AssertEquals('consumed all', 11, c);
end;

procedure TTestS7PlusCodec.AnArrayOfDIntComesOutAsFixedWidthSigned;
var
  c:Integer;
  data:TBytes;
begin
  data:=BytesCat(BytesCat(BytesCat(BytesOf('10 08 03'), EncodeInt32VLQ(1)), EncodeInt32VLQ(-1)), EncodeInt32VLQ(70000));
  AssertBytesEqual('dint array', BytesOf('00 00 00 01 FF FF FF FF 00 01 11 70'),
                   DecodePValueToBytes(data, 0, c));
  AssertEquals('consumed all', Length(data), c);
end;

procedure TTestS7PlusCodec.AnArrayOfUDIntComesOutAsFixedWidth;
var
  c:Integer;
  data:TBytes;
begin
  data:=BytesCat(BytesCat(BytesOf('10 04 02'), EncodeUInt32VLQ(1)), EncodeUInt32VLQ($CAFEBABE));
  AssertBytesEqual('udint array', BytesOf('00 00 00 01 CA FE BA BE'),
                   DecodePValueToBytes(data, 0, c));
  AssertEquals('consumed all', Length(data), c);
end;

procedure TTestS7PlusCodec.AnArrayOfLIntAndULIntComeOutAsFixedWidth;
var
  c:Integer;
  data:TBytes;
begin
  data:=BytesCat(BytesCat(BytesOf('10 09 02'), EncodeInt64VLQ(-2)), EncodeInt64VLQ(5));
  AssertBytesEqual('lint array', BytesOf('FF FF FF FF FF FF FF FE 00 00 00 00 00 00 00 05'),
                   DecodePValueToBytes(data, 0, c));
  AssertEquals('lint consumed all', Length(data), c);

  data:=BytesCat(BytesOf('10 05 02'), BytesCat(EncodeUInt64VLQ(1), EncodeUInt64VLQ($1122334455667788)));
  AssertBytesEqual('ulint array', BytesOf('00 00 00 00 00 00 00 01 11 22 33 44 55 66 77 88'),
                   DecodePValueToBytes(data, 0, c));
  AssertEquals('ulint consumed all', Length(data), c);
end;

procedure TTestS7PlusCodec.AnArrayOfRealsAndWordsStillComeOutRaw;
var
  c:Integer;
begin
  AssertBytesEqual('reals', BytesOf('3F 80 00 00 40 00 00 00'),
                   DecodePValueToBytes(BytesOf('10 0E 02 3F 80 00 00 40 00 00 00'), 0, c));
  AssertBytesEqual('words', BytesOf('01 02 03 04'),
                   DecodePValueToBytes(BytesOf('10 0B 02 01 02 03 04'), 0, c));
end;

//A PLCSIM Advanced answers the read of a whole FB instance in a DB as [10 17]: the ARRAY flag on a
//packed struct ($91000005), with no element count - the id, an 8-byte interface timestamp, transport
//flags $403 (Count2Present) and the count twice (64), then the 64 bytes. Read as an array, the id
//was taken for a count and the VLQ decoder raised.
procedure TTestS7PlusCodec.APackedStructWithTheArrayFlagIsOneStruct;
var
  data, body:TBytes;
  c, i, next:Integer;
begin
  SetLength(body, 64);
  for i:=0 to 63 do body[i] := i;
  data := BytesOf('10 17 91 00 00 05 14 58 0C DF B5 C2 C4 B0 88 03 40 40');
  SetLength(data, 18+64+2);
  Move(body[0], data[18], 64);
  data[18+64] := 0;
  data[18+64+1] := 0;
  AssertBytesEqual('the 64 bytes', body, DecodePValueToBytes(data, 0, c));
  AssertEquals('consumed up to the end of the struct', 18+64, c);
  next := SkipTypedValue(data, 2, data[1], data[0]);
  AssertEquals('skipped the same way', 18+64, next);
end;

procedure TTestS7PlusCodec.ALIntGoesOutAndBackThroughTheDecoder;
var
  consumido:Integer;
begin
  //LInt vai em VLQ assinado e volta como 8 bytes big-endian
  AssertBytesEqual('lint -1',
                   BytesOf('FF FF FF FF FF FF FF FF'),
                   DecodePValueToBytes(EncodeValuePLInt(-1), 0, consumido));
end;

procedure TTestS7PlusCodec.AnObjectHasAnOpeningAttributesAndAClosing;
var
  atributos:TS7PlusPObjectAttributeArray;
begin
  SetLength(atributos, 1);
  atributos[0].AttrId:=1234;
  atributos[0].Value :=EncodeValuePUSInt(7);

  //o $A1 abre, $A3 marca atributo, $A2 fecha. ClassId 300 e o atributo 1234
  //vao em VLQ; o RelationId e' fixo de 4 bytes.
  AssertBytesEqual('object',
                   BytesOf('A1 12 34 56 78 82 2C 00 00 A3 89 52 00 02 07 A2'),
                   EncodePObject($12345678, 300, 0, 0, atributos));
end;

procedure TTestS7PlusCodec.AnAttributeIsFoundInTheObject;
var
  objeto, valor:TBytes;
  atributos:TS7PlusPObjectAttributeArray;
begin
  SetLength(atributos, 2);
  atributos[0].AttrId:=10;
  atributos[0].Value :=EncodeValuePUSInt(7);
  atributos[1].AttrId:=1234;
  atributos[1].Value :=EncodeValuePUDInt(300);

  objeto:=EncodePObject($00000001, 300, 0, 0, atributos);

  //achar o segundo atributo exige pular corretamente o primeiro
  AssertTrue('attribute 1234 must be found',
             ParseAttributeRawValue(objeto, 1234, valor));
  AssertBytesEqual('attribute value', BytesOf('00 00 01 2C'), valor);
end;

procedure TTestS7PlusCodec.AMissingAttributeReturnsFalse;
var
  objeto, valor:TBytes;
  atributos:TS7PlusPObjectAttributeArray;
begin
  SetLength(atributos, 1);
  atributos[0].AttrId:=10;
  atributos[0].Value :=EncodeValuePUSInt(7);

  objeto:=EncodePObject($00000001, 300, 0, 0, atributos);
  AssertFalse('attribute that does not exist', ParseAttributeRawValue(objeto, 999, valor));
  AssertEquals('the value must come back empty', 0, Length(valor));
end;

procedure TTestS7PlusCodec.AV1QualifierEndsWithAFixedSizeUDInt;
begin
  //ObjectQualifier 1256, ParentRID 1257, CompositionAID 1258, KeyQualifier 1259.
  //Na variante V1 o KeyQualifier vai em 4 bytes fixos e sem terminador.
  AssertBytesEqual('v1 qualifier',
                   BytesOf('00 00 04 E8 89 69 00 12 00 00 00 00 89 6A 00 13 00 89 6B 00 04 00 00 00 05'),
                   EncodeObjectQualifierV1(5));
end;

procedure TTestS7PlusCodec.AnItemAddressCountsTheFields;
var
  ender:TS7PlusItemAddress;
begin
  //crc 0, area 300, (numero de lids + 1), subarea 1, lid 2
  ender:=EncodeItemAddress(300, 1, [2], 0);
  AssertBytesEqual('address', BytesOf('00 82 2C 02 01 02'), ender.Data);
  //o contador informado ao PLC inclui crc, area, contagem, subarea e cada lid
  AssertEquals('fields', 5, ender.FieldCount);
end;

procedure TTestS7PlusCodec.AUDIntPValueComesBackWithFourBytes;
var
  consumido:Integer;
begin
  AssertBytesEqual('udint decoded', BytesOf('00 00 01 2C'),
                   DecodePValueToBytes(BytesOf('00 04 82 2C'), 0, consumido));
  AssertEquals('bytes consumed', 4, consumido);
end;

initialization
  RegisterTest(TTestS7PlusCodec);

end.
