{$i ../src/common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Testes do S7PlusTypeInfo: tabela de tipos, campos de bits e os
            parsers da arvore de tipos.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Esta e' a parte do S7CommPlus que mistura as duas convencoes: a arvore de
  tipos e' little-endian enquanto o resto do protocolo e' big-endian, e num
  mesmo registro (o VartypeElement) convivem as duas. Os testes escrevem os
  buffers literalmente pra fixar exatamente onde cada uma vale.
}
{$ELSE}
{:
  @abstract(S7PlusTypeInfo tests: the type table, the bit fields and the type
            tree parsers.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  This is the part of S7CommPlus that mixes both conventions: the type tree is
  little-endian while the rest of the protocol is big-endian, and a single
  record (the VartypeElement) carries both. The tests spell the buffers out
  literally to pin down exactly where each one applies.
}
{$ENDIF}
unit ut.s7plustypeinfo;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  commtypes, S7PlusTypes, S7PlusCodec, S7PlusTypeInfo,
  testsupport.bytes;

type

  { TTestS7PlusTypeInfo }

  TTestS7PlusTypeInfo = class(TTestCase)
  published
    procedure AnOptimizedStructsMembersAreLocatedByTheirOptAddr;
    procedure AMemberOfAnArrayHasNoImageOffset;
    procedure ABoolOfOffsetType8TakesItsBitFromTheFlagsByte;
    //tabela de tipos / type table
    procedure KnownScalarTypesAreSupported;
    procedure StructuralTypesAreNotSupported;
    procedure TheSizeOfTheScalarTypes;
    procedure StringAddsTwoToTheDeclaredLength;
    procedure ATypeWithNoKnownSizeGivesZero;

    //campos de bits do VartypeElement / VartypeElement bit fields
    procedure TheOffsetInfoTypeComesFromTheFourHighBits;
    procedure TheOptimisedBitOffsetComesFromTheThreeLowBits;
    procedure BitOffsetsAndClassicModeComeFromTheFlagsByte;

    //offset info (little-endian) / offset info (little endian)
    procedure OffsetInfoType8ReadsTheOptimisedOneFirst;
    procedure OffsetInfoType1ReversesTheOrder;
    procedure AStringInAStructureHasItsLengthsTheOtherWayRound;
    procedure ArrayOffsetInfoCarriesTheLowerBoundAndTheCount;
    procedure AnArrayOfFBInstancesIsAnArrayOfStructures;
    procedure HardwareAndConnectionIdsAreWords;

    //elementos e listas / elements and lists
    procedure AVartypeElementMixesLittleAndBigEndian;
    procedure AVartypeListSkipsTheStartingIdOfTheFirstBlock;
    procedure ANameListReadsTheLengthAndTheTrailingZero;

    //objetos / objects
    procedure AnObjectWithNoOpeningComplains;
    procedure TheObjectAttributesAreRead;
    procedure AMissingAttributeInTheObjectReturnsFalse;
    procedure ANestedObjectIsFoundByItsClass;
    procedure SiblingObjectsAreWalked;

    //formatacao / formatting
    procedure LidsAreFormattedInHexSeparatedByDots;
    procedure TheBlockSignatureDoesNotDependOnTheOrder;
    procedure AnotherNumberNameOrCountChangesTheBlockSignature;
    procedure AClassicStructsMembersInheritTheClassicLayout;
    procedure AnAttributeIsFoundInTheObjectOfARelation;
    procedure AnAttributeIsFoundInANestedObject;
    procedure NoObjectOrNoAttributeGivesNothing;
    procedure AnA1ByteInThePreambleIsNotTakenForAnObject;
    procedure AnA1ByteInThePreambleDoesNotHideTheTypeInfoContainer;
    procedure TheTypeRidPointsToTheStructureType;
    procedure ProgramObjectsOfEveryClassAreKept;
    procedure OnlyUdtAndFBTypesHaveAProgramObject;
    procedure TypeNamesAreFoundByTheirTypeRid;
    procedure TheDBOfATechnologyObjectIsADB;
  end;

implementation

//codigos de "software datatype" do CLP, os mesmos numeros que o TIA usa
const
  SDT_BOOL    = 1;
  SDT_BYTE    = 2;
  SDT_WORD    = 4;
  SDT_INT     = 5;
  SDT_DINT    = 7;
  SDT_REAL    = 8;
  SDT_ARRAY   = 16;
  SDT_STRUCT  = 17;
  SDT_STRING  = 19;
  SDT_POINTER = 20;
  SDT_ANY     = 22;
  SDT_LREAL   = 48;
  SDT_UDINT   = 54;
  SDT_WSTRING = 62;
  SDT_VARIANT = 63;
  SDT_DTL     = 67;
  SDT_UNKNOWN = 255;

procedure TTestS7PlusTypeInfo.KnownScalarTypesAreSupported;
begin
  AssertTrue('bool',   IsSoftDataTypeSupported(SDT_BOOL));
  AssertTrue('int',    IsSoftDataTypeSupported(SDT_INT));
  AssertTrue('real',   IsSoftDataTypeSupported(SDT_REAL));
  AssertTrue('string', IsSoftDataTypeSupported(SDT_STRING));
  AssertTrue('lreal',  IsSoftDataTypeSupported(SDT_LREAL));
  AssertTrue('udint',  IsSoftDataTypeSupported(SDT_UDINT));
end;

procedure TTestS7PlusTypeInfo.StructuralTypesAreNotSupported;
begin
  //array e struct nao sao lidos como valor: sao nos da arvore, e quem os
  //atravessa e' o construtor da lista achatada.
  AssertFalse('array',        IsSoftDataTypeSupported(SDT_ARRAY));
  AssertFalse('struct',       IsSoftDataTypeSupported(SDT_STRUCT));
  AssertFalse('variant',      IsSoftDataTypeSupported(SDT_VARIANT));
  AssertFalse('dtl',          IsSoftDataTypeSupported(SDT_DTL));
  AssertFalse('void',         IsSoftDataTypeSupported(0));
  AssertFalse('unknown', IsSoftDataTypeSupported(SDT_UNKNOWN));
end;

procedure TTestS7PlusTypeInfo.TheSizeOfTheScalarTypes;
begin
  AssertEquals('bool',    1,  S7PlusDataTypeSize(SDT_BOOL));
  AssertEquals('byte',    1,  S7PlusDataTypeSize(SDT_BYTE));
  AssertEquals('word',    2,  S7PlusDataTypeSize(SDT_WORD));
  AssertEquals('int',     2,  S7PlusDataTypeSize(SDT_INT));
  AssertEquals('dint',    4,  S7PlusDataTypeSize(SDT_DINT));
  AssertEquals('real',    4,  S7PlusDataTypeSize(SDT_REAL));
  AssertEquals('lreal',   8,  S7PlusDataTypeSize(SDT_LREAL));
  AssertEquals('pointer', 6,  S7PlusDataTypeSize(SDT_POINTER));
  AssertEquals('any',     10, S7PlusDataTypeSize(SDT_ANY));
  AssertEquals('dtl',     12, S7PlusDataTypeSize(SDT_DTL));
end;

procedure TTestS7PlusTypeInfo.StringAddsTwoToTheDeclaredLength;
begin
  //os dois bytes a mais sao o cabecalho classico do S7: tamanho maximo e atual
  AssertEquals('string[10]',  12, S7PlusDataTypeSize(SDT_STRING, 10));
  AssertEquals('wstring[4]',   6, S7PlusDataTypeSize(SDT_WSTRING, 4));
  AssertEquals('string with no length', 2, S7PlusDataTypeSize(SDT_STRING));
end;

procedure TTestS7PlusTypeInfo.ATypeWithNoKnownSizeGivesZero;
begin
  //zero aqui e' o sinal de "nao sei medir isso", nao um tipo de zero byte
  AssertEquals('array',        0, S7PlusDataTypeSize(SDT_ARRAY));
  AssertEquals('struct',       0, S7PlusDataTypeSize(SDT_STRUCT));
  AssertEquals('unknown', 0, S7PlusDataTypeSize(SDT_UNKNOWN));
end;

procedure TTestS7PlusTypeInfo.TheOffsetInfoTypeComesFromTheFourHighBits;
var
  el:TS7PlusVartypeElement;
begin
  FillChar(el, SizeOf(el), 0);

  el.AttributeFlags:=$8000;
  AssertEquals('type 8', 8, S7PlusVteOffsetInfoType(el));

  el.AttributeFlags:=$3ABC;
  AssertEquals('type 3', 3, S7PlusVteOffsetInfoType(el));

  el.AttributeFlags:=$0FFF;
  AssertEquals('type 0', 0, S7PlusVteOffsetInfoType(el));
end;

procedure TTestS7PlusTypeInfo.TheOptimisedBitOffsetComesFromTheThreeLowBits;
var
  el:TS7PlusVartypeElement;
begin
  FillChar(el, SizeOf(el), 0);

  el.AttributeFlags:=$8005;
  AssertEquals('bit 5', 5, S7PlusVteAttributeBitOffset(el));

  //so os tres bits baixos entram: o resto e' outro campo
  el.AttributeFlags:=$80F8;
  AssertEquals('bit 0', 0, S7PlusVteAttributeBitOffset(el));
end;

procedure TTestS7PlusTypeInfo.BitOffsetsAndClassicModeComeFromTheFlagsByte;
var
  el:TS7PlusVartypeElement;
begin
  FillChar(el, SizeOf(el), 0);

  //o $53 = 0101 0011: nao otimizado 5, otimizado 3, sem o bit de classico
  el.BitOffsetInfoFlags:=$53;
  AssertEquals('not optimised', 5, S7PlusVteNonOptBitOffset(el));
  AssertEquals('optimised',     3, S7PlusVteOptBitOffset(el));
  AssertFalse ('classic',         S7PlusVteClassic(el));

  //o $5B = 0101 1011: mesmos offsets, agora com o bit $08 de bloco classico
  el.BitOffsetInfoFlags:=$5B;
  AssertEquals('not optimised', 5, S7PlusVteNonOptBitOffset(el));
  AssertEquals('optimised',     3, S7PlusVteOptBitOffset(el));
  AssertTrue  ('classic',         S7PlusVteClassic(el));
end;

procedure TTestS7PlusTypeInfo.OffsetInfoType8ReadsTheOptimisedOneFirst;
var
  info:TS7PlusOffsetInfo;
  fim:Integer;
begin
  //little-endian: 01 00 = 1, 02 00 = 2
  fim:=ParseOffsetInfo(BytesOf('01 00 02 00'), 0, 8, info);
  AssertEquals('optimised',     1, info.OptAddr);
  AssertEquals('not optimised', 2, info.NonOptAddr);
  AssertEquals('bytes read',   4, fim);
  AssertEquals('code',        8, info.Code);
end;

procedure TTestS7PlusTypeInfo.OffsetInfoType1ReversesTheOrder;
var
  info:TS7PlusOffsetInfo;
begin
  //mesmos bytes do teste anterior: no tipo 1 (legado) a ordem e' a inversa
  ParseOffsetInfo(BytesOf('01 00 02 00'), 0, 1, info);
  AssertEquals('not optimised', 1, info.NonOptAddr);
  AssertEquals('optimised',     2, info.OptAddr);
end;

//A String[254] in a struct (IEnviaSyslog.message.hostname on a PLCSIM Advanced) comes as 256, 254;
//a top-level String[30] as 30, 32. Unspecified1 is the declared length in both.
procedure TTestS7PlusTypeInfo.AStringInAStructureHasItsLengthsTheOtherWayRound;
var
  info:TS7PlusOffsetInfo;
  fim:Integer;
begin
  fim := ParseOffsetInfo(BytesOf('00 01 FE 00 08 00 00 00 10 00 00 00'), 0, 2, info);
  AssertEquals('declared length', 254, info.Unspecified1);
  AssertEquals('read size', 256, S7PlusDataTypeSize(19, info.Unspecified1));
  AssertEquals('addresses after', 8, info.OptAddr);
  AssertEquals('bytes read', 12, fim);
  ParseOffsetInfo(BytesOf('1E 00 20 00 08 00 00 00 10 00 00 00'), 0, 9, info);
  AssertEquals('top level: declared length first', 30, info.Unspecified1);
end;

procedure TTestS7PlusTypeInfo.ArrayOffsetInfoCarriesTheLowerBoundAndTheCount;
var
  info:TS7PlusOffsetInfo;
  fim:Integer;
begin
  //2 nao usados, 2 nao usados, otimizado=10, nao otimizado=20,
  //limite inferior=-5 (FB FF FF FF em complemento de dois), contagem=10
  fim:=ParseOffsetInfo(BytesOf('00 00 00 00 0A 00 00 00 14 00 00 00 FB FF FF FF 0A 00 00 00'),
                       0, 3, info);
  AssertEquals('optimised',        10, info.OptAddr);
  AssertEquals('not optimised',    20, info.NonOptAddr);
  AssertEquals('lower bound',  -5, info.ArrayLowerBound);
  AssertEquals('how many elements',10, info.ArrayElementCount);
  AssertTrue  ('marked as one dimension', info.Is1Dim);
  AssertEquals('bytes read',      20, fim);
end;

procedure TTestS7PlusTypeInfo.AnArrayOfFBInstancesIsAnArrayOfStructures;
var
  info:TS7PlusOffsetInfo;
  b:TBytes;
  fim:Integer;
begin
  //OffsetInfoType 0 (FbArray) of iCommBLs.BLs on a real PLC: Array[1..34] of FBCommBL. 12 bytes of
  //addresses, the relation id, 16 more, the count (the third of 6 values) and the MDim bounds/counts
  SetLength(b, 104);
  FillChar(b[0], Length(b), 0);
  b[12] := $2A;                 //relation id = 42
  b[12+20+8] := 34;             //element count
  b[12+20+24] := 1;             //lower bound of the first dimension
  b[12+20+24+24] := 34;         //count of the first dimension
  fim := ParseOffsetInfo(b, 0, 0, info);
  AssertEquals('bytes read', 104, fim);
  AssertEquals('how many elements', 34, info.ArrayElementCount);
  AssertTrue('it has a structure type', info.HasRelation);
  AssertEquals('which one', 42, info.RelationId);
  AssertTrue('and it is an array, so its elements are listed', info.IsMDim);
end;

procedure TTestS7PlusTypeInfo.HardwareAndConnectionIdsAreWords;
var
  c:Byte;
begin
  //HW_ANY, HW_INTERFACE and CONN_OUC members (TCON_IP_v4.InterfaceId / .ID) were left out of the list
  for c in [144, 155, 170] do begin
    AssertTrue(IntToStr(c)+' is a leaf', IsSoftDataTypeSupported(c));
    AssertEquals(IntToStr(c)+' is 16 bits', 2, S7PlusDataTypeSize(c, 0));
  end;
end;

procedure TTestS7PlusTypeInfo.AVartypeElementMixesLittleAndBigEndian;
var
  el:TS7PlusVartypeElement;
  fim:Integer;
begin
  //lid e crc em little-endian, flags de atributo em BIG-endian, e o offset
  //info (aqui tipo 8, vindo do $8... das flags) de novo em little-endian.
  fim:=ParseVartypeElement(BytesOf('05 00 00 00' +   //lid = 5 (LE)
                                   '78 56 34 12' +   //crc = $12345678 (LE)
                                   '05' +            //tipo INT
                                   '80 05' +         //flags $8005 (BE): offsetinfo 8, bit 5
                                   '53' +            //nao otimizado 5, otimizado 3
                                   '0A 00 14 00'),   //otimizado 10, nao otimizado 20 (LE)
                           0, el);

  AssertEquals('lid',            5, el.Lid);
  AssertEquals('crc',            Int64($12345678), Int64(el.SymbolCrc));
  AssertEquals('type',           SDT_INT, el.SoftDataType);
  AssertEquals('offset type', 8, S7PlusVteOffsetInfoType(el));
  AssertEquals('optimised bit',  5, S7PlusVteAttributeBitOffset(el));
  AssertEquals('optimised',      10, el.OffsetInfo.OptAddr);
  AssertEquals('not optimised',  20, el.OffsetInfo.NonOptAddr);
  AssertEquals('bytes read',    16, fim);
end;

procedure TTestS7PlusTypeInfo.AVartypeListSkipsTheStartingIdOfTheFirstBlock;
var
  elementos:TS7PlusVartypeElementArray;
begin
  //bloco de $14 = 20 bytes (4 do id inicial + 16 do elemento), tamanho em
  //big-endian, terminado por um bloco de tamanho zero.
  ParseVartypeList(BytesOf('00 14' +
                           '01 00 00 00' +                 //id inicial - nao e' contagem
                           '05 00 00 00 78 56 34 12 05 80 05 53 0A 00 14 00' +
                           '00 00'),                       //bloco vazio encerra a lista
                   0, elementos);

  AssertEquals('number of elements', 1, Length(elementos));
  AssertEquals('lid of the element', 5, elementos[0].Lid);
end;

procedure TTestS7PlusTypeInfo.ANameListReadsTheLengthAndTheTrailingZero;
var
  nomes:TStringArray;
begin
  //cada nome e' [tamanho][caracteres][zero]; o bloco tem 9 bytes
  ParseVarnameList(BytesOf('00 09' +
                           '02 41 42 00' +      //"AB"
                           '03 43 44 45 00' +   //"CDE"
                           '00 00'),
                   0, nomes);

  AssertEquals('number of names', 2, Length(nomes));
  AssertEquals('first name', 'AB',  nomes[0]);
  AssertEquals('second name',  'CDE', nomes[1]);
end;

procedure TTestS7PlusTypeInfo.AnObjectWithNoOpeningComplains;
var
  obj:TS7PlusObject;
  reclamou:Boolean;
begin
  reclamou:=false;
  try
    ParseS7PlusObject(BytesOf('A3 01 00 04 00'), 0, obj);
  except
    on E:Exception do
      reclamou:=true;
  end;
  AssertTrue('without the opening $A1 it must complain', reclamou);
end;

procedure TTestS7PlusTypeInfo.TheObjectAttributesAreRead;
var
  obj:TS7PlusObject;
  atributos:TS7PlusPObjectAttributeArray;
  valor:TBytes;
begin
  SetLength(atributos, 2);
  atributos[0].AttrId:=10;
  atributos[0].Value :=EncodeValuePUSInt(7);
  atributos[1].AttrId:=1234;
  atributos[1].Value :=EncodeValuePUDInt(300);

  ParseS7PlusObject(EncodePObject($00000001, 534, 0, 0, atributos), 0, obj);

  AssertEquals('relation id', 1, obj.RelationId);
  AssertEquals('class', 534, obj.ClassId);
  AssertEquals('number of attributes', 2, Length(obj.AttrIds));

  AssertTrue('attribute 1234 found', S7PlusObjectAttr(obj, 1234, valor));
  AssertBytesEqual('attribute value', BytesOf('00 00 01 2C'), valor);
end;

procedure TTestS7PlusTypeInfo.AMissingAttributeInTheObjectReturnsFalse;
var
  obj:TS7PlusObject;
  atributos:TS7PlusPObjectAttributeArray;
  valor:TBytes;
begin
  SetLength(atributos, 1);
  atributos[0].AttrId:=10;
  atributos[0].Value :=EncodeValuePUSInt(7);

  ParseS7PlusObject(EncodePObject($00000001, 534, 0, 0, atributos), 0, obj);
  AssertFalse('attribute that does not exist', S7PlusObjectAttr(obj, 999, valor));
end;

procedure TTestS7PlusTypeInfo.ANestedObjectIsFoundByItsClass;
var
  objetos:TS7PlusObjectArray;
  achado:TS7PlusObject;
  atributos:TS7PlusPObjectAttributeArray;
  interno, externo:BYTES;
begin
  SetLength(atributos, 1);
  atributos[0].AttrId:=10;
  atributos[0].Value :=EncodeValuePUSInt(7);

  //um objeto de classe 534 (o container de type info) dentro de outro
  interno:=EncodePObject($00000002, 534, 0, 0, atributos);
  externo:=BytesCat(BytesCat(BytesOf('A1 00 00 00 01 82 2C 00 00'), interno),
                    BytesOf('A2'));

  ParseS7PlusObjectList(externo, 0, objetos);
  AssertEquals('one object at the root', 1, Length(objetos));
  AssertEquals('one child', 1, Length(objetos[0].Objects));

  //a busca precisa descer na arvore, nao so olhar a raiz
  AssertTrue('class 534 found', S7PlusFindContainer(objetos, 534, achado));
  AssertEquals('relation id of the one found', 2, achado.RelationId);

  AssertFalse('class that does not exist', S7PlusFindContainer(objetos, 999, achado));
end;

procedure TTestS7PlusTypeInfo.SiblingObjectsAreWalked;
var
  objetos:TS7PlusObjectArray;
  atributos:TS7PlusPObjectAttributeArray;
  fim:Integer;
  dados:BYTES;
begin
  SetLength(atributos, 0);
  dados:=BytesCat(EncodePObject($00000001, 300, 0, 0, atributos),
                  EncodePObject($00000002, 534, 0, 0, atributos));

  fim:=ParseS7PlusObjectList(dados, 0, objetos);

  AssertEquals('two sibling objects', 2, Length(objetos));
  AssertEquals('class of the first one', 300, objetos[0].ClassId);
  AssertEquals('class of the second one',  534, objetos[1].ClassId);
  AssertEquals('consumed everything', Length(dados), fim);
end;

procedure TTestS7PlusTypeInfo.LidsAreFormattedInHexSeparatedByDots;
var
  lids:TS7PlusLIDArray;
  vazio:TS7PlusLIDArray;
begin
  SetLength(lids, 3);
  lids[0]:=1;
  lids[1]:=10;
  lids[2]:=255;
  AssertEquals('path of lids', '1.A.FF', S7PlusFormatLids(lids));

  SetLength(vazio, 0);
  AssertEquals('empty path', '', S7PlusFormatLids(vazio));
end;

procedure TTestS7PlusTypeInfo.AnOptimizedStructsMembersAreLocatedByTheirOptAddr;
var
  Root:TS7PlusNode;
  St:TS7PlusNode;
  Flat:TS7PlusVarInfoArray;
  i:Integer;

  function Member(const AName:String; ASoftType:Byte; ANonOpt, AOpt:Cardinal):TS7PlusNode;
  begin
    FillChar(Result, SizeOf(Result), 0);
    Result.NodeType := ntVar;
    Result.Name := AName;
    Result.SoftDataType := ASoftType;
    Result.HasVte := true;
    Result.Vte.OffsetInfo.NonOptAddr := ANonOpt;
    Result.Vte.OffsetInfo.OptAddr := AOpt;
  end;

  //index in Flat of the variable with this name (-1: none)
  function IndexOf(const AName:String):Integer;
  var
    k:Integer;
  begin
    Result := -1;
    for k:=0 to High(Flat) do
      if Flat[k].Name=AName then Result := k;
  end;
begin
  //DB4 of the test PLC: Var1 (DInt) then Var26 Struct{v1 Byte, v2 Word, v3 DWord}, optimized:
  //the struct is laid out v3, v2, v1 although declared v1, v2, v3
  FillChar(Root, SizeOf(Root), 0);
  Root.NodeType := ntRoot;
  Root.Name := 'DB4';
  St := Member('Var26', 17, 4, 104);
  SetLength(St.Children, 3);
  St.Children[0] := Member('v1', 2, 4, 6);
  St.Children[1] := Member('v2', 4, 6, 4);
  St.Children[2] := Member('v3', 6, 8, 0);
  SetLength(Root.Children, 2);
  Root.Children[0] := Member('Var1', 7, 0, 4);
  Root.Children[1] := St;

  Flat := S7PlusBuildFlatList(TS7PlusNodeArray.Create(Root));
  AssertEquals('classic offset keeps the declared order', 4, Flat[IndexOf('DB4.Var26.v1')].ByteOffset - Flat[IndexOf('DB4.Var26')].ByteOffset);
  AssertEquals('v3 classic', 8, Flat[IndexOf('DB4.Var26.v3')].ByteOffset - Flat[IndexOf('DB4.Var26')].ByteOffset);
  AssertEquals('image: the struct', 104, Flat[IndexOf('DB4.Var26')].ImageOffset);
  AssertEquals('image: v3 first', 104, Flat[IndexOf('DB4.Var26.v3')].ImageOffset);
  AssertEquals('image: v2 next', 108, Flat[IndexOf('DB4.Var26.v2')].ImageOffset);
  AssertEquals('image: v1 last', 110, Flat[IndexOf('DB4.Var26.v1')].ImageOffset);
  AssertEquals('image: a top level member', 4, Flat[IndexOf('DB4.Var1')].ImageOffset);
  i := Flat[IndexOf('DB4.Var26.v1')].ImageOffset - Flat[IndexOf('DB4.Var26')].ImageOffset;
  AssertEquals('v1 inside the struct bytes', 6, i);
end;

//Seen on a PLCSIM Advanced (and gijzelaerr/s7commplus #310): the Bools of offset-info type 8 that
//share a byte all have 0 in the low bits of their AttributeFlags; the standard-access bit is in
//bits 4..6 of BitOffsetInfoFlags ($08 = classic DB, bits 0..2 = the optimized bit). A Bool of a
//structure (type 1) keeps its bit in the AttributeFlags.
procedure TTestS7PlusTypeInfo.ABoolOfOffsetType8TakesItsBitFromTheFlagsByte;
const
  Flags:array[0..3] of Byte = ($08, $19, $2A, $3B);   //iCommBLs.BLs[1]: Falha, Estabilizado, Overflow, Underflow
var
  Root:TS7PlusNode;
  Flat:TS7PlusVarInfoArray;
  i:Integer;

  function BoolOf(const AName:String; AAttr:Word; AFlags:Byte):TS7PlusNode;
  begin
    Finalize(Result);           //a loop reuses one temporary: FillChar alone would leak its name
    FillChar(Result, SizeOf(Result), 0);
    Result.NodeType := ntVar;
    Result.Name := AName;
    Result.SoftDataType := 1;
    Result.HasVte := true;
    Result.Vte.AttributeFlags := AAttr;
    Result.Vte.BitOffsetInfoFlags := AFlags;
    Result.Vte.OffsetInfo.NonOptAddr := 18;
  end;

  function BitOf(const AName:String):Integer;
  var
    k:Integer;
  begin
    Result := -1;
    for k:=0 to High(Flat) do
      if Flat[k].Name=AName then Result := Flat[k].BitOffset;
  end;

begin
  FillChar(Root, SizeOf(Root), 0);
  Root.NodeType := ntRoot;
  Root.Name := 'DB3';
  SetLength(Root.Children, 6);
  for i:=0 to 3 do
    Root.Children[i] := BoolOf('b'+IntToStr(i), $8AC0, Flags[i]);
  Root.Children[4] := BoolOf('s5', $1A85, $00);     //type 1: the bit is in the AttributeFlags
  Root.Children[5] := BoolOf('o2', $8000, $22);     //optimized DB: no $08, standard bit 2
  Flat := S7PlusBuildFlatList(TS7PlusNodeArray.Create(Root));
  for i:=0 to 3 do
    AssertEquals('type 8 bit '+IntToStr(i), i, BitOf('DB3.b'+IntToStr(i)));
  AssertEquals('type 1', 5, BitOf('DB3.s5'));
  AssertEquals('type 8 of an optimized DB', 2, BitOf('DB3.o2'));
end;

procedure TTestS7PlusTypeInfo.AMemberOfAnArrayHasNoImageOffset;
var
  Root, Arr:TS7PlusNode;
  Flat:TS7PlusVarInfoArray;
  i:Integer;
begin
  FillChar(Root, SizeOf(Root), 0);
  Root.NodeType := ntRoot;
  Root.Name := 'DB1';
  FillChar(Arr, SizeOf(Arr), 0);
  Arr.NodeType := ntArray;
  Arr.Name := '[0]';
  SetLength(Arr.Children, 1);
  FillChar(Arr.Children[0], SizeOf(Arr.Children[0]), 0);
  Arr.Children[0].NodeType := ntVar;
  Arr.Children[0].Name := 'x';
  Arr.Children[0].SoftDataType := 7;
  Arr.Children[0].HasVte := true;
  SetLength(Root.Children, 1);
  Root.Children[0] := Arr;
  Flat := S7PlusBuildFlatList(TS7PlusNodeArray.Create(Root));
  for i:=0 to High(Flat) do
    if Flat[i].SoftDataType=7 then
      AssertEquals('unknown inside an array', -1, Flat[i].ImageOffset);
end;

function Blk(const AName:String; ANumber, ARid:Cardinal):TS7PlusDataBlockInfo;
begin
  Result.Name := AName;
  Result.Number := ANumber;
  Result.Rid := ARid;
end;

procedure TTestS7PlusTypeInfo.TheBlockSignatureDoesNotDependOnTheOrder;
var
  A, B:TS7PlusDataBlockInfoArray;
begin
  SetLength(A, 2);
  A[0] := Blk('DB_A', 1, $8A0E0001);
  A[1] := Blk('DB_B', 2, $8A0E0002);
  SetLength(B, 2);
  B[0] := A[1];
  B[1] := A[0];
  AssertEquals(S7PlusBlockSignature(A), S7PlusBlockSignature(B));
end;

procedure TTestS7PlusTypeInfo.AnotherNumberNameOrCountChangesTheBlockSignature;
var
  A, B:TS7PlusDataBlockInfoArray;
  Base:String;
begin
  SetLength(A, 2);
  A[0] := Blk('DB_A', 1, $8A0E0001);
  A[1] := Blk('DB_B', 2, $8A0E0002);
  Base := S7PlusBlockSignature(A);

  B := Copy(A, 0, 2);
  B[1].Number := 3;
  AssertTrue('another number', Base<>S7PlusBlockSignature(B));
  B := Copy(A, 0, 2);
  B[1].Name := 'DB_C';
  AssertTrue('another name', Base<>S7PlusBlockSignature(B));
  B := Copy(A, 0, 2);
  B[1].Rid := $8A0E0009;
  AssertTrue('another RID', Base<>S7PlusBlockSignature(B));
  SetLength(B, 1);
  B[0] := A[0];
  AssertTrue('a DB less', Base<>S7PlusBlockSignature(B));
  SetLength(B, 3);
  B[0] := A[0];
  B[1] := A[1];
  B[2] := Blk('DB_New', 4, $8A0E0004);
  AssertTrue('a DB more', Base<>S7PlusBlockSignature(B));
end;

function ExploreReplyWith(Relation:Cardinal; AttrId:Cardinal; Value:Cardinal):TBytes;
var
  Attrs:TS7PlusPObjectAttributeArray;
begin
  SetLength(Attrs, 1);
  Attrs[0].AttrId := AttrId;
  Attrs[0].Value := EncodeValuePUDInt(Value);
  //the ReturnValue (0), then the object
  Result := BytesCat(BytesOf('00'), EncodePObject(Relation, 534, 0, 0, Attrs));
end;

procedure TTestS7PlusTypeInfo.AnAttributeIsFoundInTheObjectOfARelation;
var
  V:TBytes;
begin
  AssertTrue(S7PlusFindObjectAttr(ExploreReplyWith($00000042, S7PlusExplore_TI_ModificationTime, 300), $00000042,
                                  S7PlusExplore_TI_ModificationTime, V));
  AssertBytesEqual('the value', BytesOf('00 00 01 2C'), V);
end;

procedure TTestS7PlusTypeInfo.AnAttributeIsFoundInANestedObject;
var
  Attrs:TS7PlusPObjectAttributeArray;
  Inner, Outer, Reply, V:TBytes;
begin
  SetLength(Attrs, 1);
  Attrs[0].AttrId := S7PlusExplore_TI_ModificationTime;
  Attrs[0].Value := EncodeValuePUDInt(77);
  Inner := EncodePObject($00000050, 534, 0, 0, Attrs);
  Outer := BytesCat(BytesCat(BytesOf('A1 00 00 00 01 82 2C 00 00'), Inner), BytesOf('A2'));
  Reply := BytesCat(BytesOf('00'), Outer);
  AssertTrue('the nested one', S7PlusFindObjectAttr(Reply, $00000050, S7PlusExplore_TI_ModificationTime, V));
  AssertBytesEqual('its value', BytesOf('00 00 00 4D'), V);
end;

procedure TTestS7PlusTypeInfo.NoObjectOrNoAttributeGivesNothing;
var
  V:TBytes;
  Reply:TBytes;
begin
  Reply := ExploreReplyWith($00000042, S7PlusExplore_TI_ModificationTime, 300);
  AssertFalse('another relation', S7PlusFindObjectAttr(Reply, $00000043, S7PlusExplore_TI_ModificationTime, V));
  AssertFalse('another attribute', S7PlusFindObjectAttr(Reply, $00000042, 1234, V));
  SetLength(V, 0);
  AssertFalse('an empty reply', S7PlusFindObjectAttr(V, $00000042, S7PlusExplore_TI_ModificationTime, V));
  AssertEquals('nothing came out', 0, Length(V));
end;

procedure TTestS7PlusTypeInfo.AClassicStructsMembersInheritTheClassicLayout;
var
  Root, St:TS7PlusNode;
  Flat:TS7PlusVarInfoArray;

  function Member(const AName:String; ASoftType:Byte; ANonOpt, AOpt:Cardinal; AFlags:Byte):TS7PlusNode;
  begin
    FillChar(Result, SizeOf(Result), 0);
    Result.NodeType := ntVar;
    Result.Name := AName;
    Result.SoftDataType := ASoftType;
    Result.HasVte := true;
    Result.Vte.OffsetInfo.NonOptAddr := ANonOpt;
    Result.Vte.OffsetInfo.OptAddr := AOpt;
    Result.Vte.BitOffsetInfoFlags := AFlags;
  end;

  function ImageOf(const AName:String):Integer;
  var
    k:Integer;
  begin
    Result := -99;
    for k:=0 to High(Flat) do
      if Flat[k].Name=AName then Result := Flat[k].ImageOffset;
  end;
begin
  //a DB with "optimized access" off: only the node of the structure carries the classic flag ($08),
  //its members say nothing - but the PLC answers a read of the structure in the classic order, so
  //the image of each member is its classic offset (OptAddr, here the order by size, means nothing)
  FillChar(Root, SizeOf(Root), 0);
  Root.NodeType := ntRoot;
  Root.Name := 'DB7';
  St := Member('Mix', 17, 844, 844, $08);
  SetLength(St.Children, 3);
  St.Children[0] := Member('v1', 2, 0, 62, 0);
  St.Children[1] := Member('v2', 4, 2, 60, 0);
  St.Children[2] := Member('v3', 6, 4, 0, 0);
  SetLength(Root.Children, 1);
  Root.Children[0] := St;

  Flat := S7PlusBuildFlatList(TS7PlusNodeArray.Create(Root));
  AssertEquals('the structure', 844, ImageOf('DB7.Mix'));
  AssertEquals('v1 first, as declared', 844, ImageOf('DB7.Mix.v1'));
  AssertEquals('v2 after the padding', 846, ImageOf('DB7.Mix.v2'));
  AssertEquals('v3', 848, ImageOf('DB7.Mix.v3'));
end;

procedure TTestS7PlusTypeInfo.AnA1ByteInThePreambleIsNotTakenForAnObject;
var
  Attrs:TS7PlusPObjectAttributeArray;
  Reply, V:TBytes;
begin
  //the preamble of an EXPLORE reply holds a request counter in VLQ; a counter whose first byte is
  //$A1 looks like the start of an object (it happened on a PLC, once the counter was over 4224)
  SetLength(Attrs, 1);
  Attrs[0].AttrId := S7PlusExplore_TI_ModificationTime;
  Attrs[0].Value := EncodeValuePUDInt(300);
  Reply := BytesCat(BytesOf('00 00 00 02 19 A1 11'), EncodePObject($92000002, 534, 0, 0, Attrs));
  AssertTrue('found past the false start', S7PlusFindObjectAttr(Reply, $92000002, S7PlusExplore_TI_ModificationTime, V));
  AssertBytesEqual('its value', BytesOf('00 00 01 2C'), V);
end;

procedure TTestS7PlusTypeInfo.AnA1ByteInThePreambleDoesNotHideTheTypeInfoContainer;
var
  Attrs:TS7PlusPObjectAttributeArray;
  Inner, Outer, Reply:TBytes;
  Objs:TS7PlusObjectArray;
begin
  SetLength(Attrs, 1);
  Attrs[0].AttrId := 10;
  Attrs[0].Value := EncodeValuePUSInt(7);
  Inner := EncodePObject($00000002, 534, 0, 0, Attrs);
  Outer := BytesCat(BytesCat(BytesOf('A1 00 00 00 01 82 2C 00 00'), Inner), BytesOf('A2'));
  Reply := BytesCat(BytesOf('00 00 00 02 19 A1 13'), Outer);
  AssertTrue('the container is found past the false start', ExtractS7PlusTypeInfoObjects(Reply, Objs));
  //(without the later candidates it was "not found", and the driver cached an empty catalogue)
end;

procedure TTestS7PlusTypeInfo.TheTypeRidPointsToTheStructureType;
const
  DbType  = $8A110004;
  UdtType = $91000001;
var
  Root, One, Arr, Elem:TS7PlusNode;
  Flat:TS7PlusVarInfoArray;

  function Scalar(const AName:String):TS7PlusNode;
  begin
    FillChar(Result, SizeOf(Result), 0);
    Result.NodeType := ntVar;
    Result.Name := AName;
    Result.SoftDataType := SDT_DINT;
    Result.HasVte := true;
  end;

  function RidOf(const AName:String):Int64;
  var
    k:Integer;
  begin
    Result := -1;
    for k:=0 to High(Flat) do
      if Flat[k].Name=AName then Result := Flat[k].TypeRid;
  end;
begin
  //DB4 { Motor_One : "UDT"; Motors : Array[0..0] of "UDT"; Plain : DInt }
  FillChar(Root, SizeOf(Root), 0);
  Root.NodeType := ntRoot;
  Root.Name := 'DB4';
  Root.RelationId := DbType;

  One := Scalar('Motor_One');
  One.SoftDataType := SDT_STRUCT;
  One.Vte.OffsetInfo.HasRelation := true;
  One.Vte.OffsetInfo.RelationId := UdtType;
  SetLength(One.Children, 1);
  One.Children[0] := Scalar('Total');

  Arr := Scalar('Motors');
  Arr.SoftDataType := SDT_STRUCT;
  Arr.Vte.OffsetInfo.Is1Dim := true;
  Arr.Vte.OffsetInfo.HasRelation := true;
  Arr.Vte.OffsetInfo.RelationId := UdtType;
  FillChar(Elem, SizeOf(Elem), 0);
  Elem.NodeType := ntStructArray;
  Elem.Name := '[0]';
  Elem.SoftDataType := SDT_STRUCT;
  Elem.RelationId := UdtType;
  Elem.HasVte := true;
  Elem.Vte := Arr.Vte;
  SetLength(Elem.Children, 1);
  Elem.Children[0] := Scalar('Total');
  SetLength(Arr.Children, 1);
  Arr.Children[0] := Elem;

  SetLength(Root.Children, 3);
  Root.Children[0] := One;
  Root.Children[1] := Arr;
  Root.Children[2] := Scalar('Plain');

  Flat := S7PlusBuildFlatList(TS7PlusNodeArray.Create(Root));
  AssertEquals('the DB: its own type', DbType, RidOf('DB4'));
  AssertEquals('a UDT member', UdtType, RidOf('DB4.Motor_One'));
  AssertEquals('an array of UDTs: the type of an element', UdtType, RidOf('DB4.Motors'));
  AssertEquals('an element of it', UdtType, RidOf('DB4.Motors[0]'));
  AssertEquals('a scalar inside the UDT', 0, RidOf('DB4.Motor_One.Total'));
  AssertEquals('a scalar inside an element', 0, RidOf('DB4.Motors[0].Total'));
  AssertEquals('a top level scalar', 0, RidOf('DB4.Plain'));
end;

procedure TTestS7PlusTypeInfo.ProgramObjectsOfEveryClassAreKept;
var
  Name:TS7PlusPObjectAttributeArray;
  Db, Udt, Reply:TBytes;
  Objs:TS7PlusProgramObjectArray;
  Blocks:TS7PlusDataBlockInfoArray;
begin
  SetLength(Name, 1);
  Name[0].AttrId := S7PlusIds_ObjectVariableTypeName;
  Name[0].Value := EncodeValuePWString('TestDB_Opt');
  Db := EncodePObject($8A0E0004, S7PlusIds_DBClassRID, 0, 0, Name);
  Name[0].Value := EncodeValuePWString('UDT_TestMotor');
  Udt := EncodePObject($91000001, 1234, 0, 0, Name);
  //the ReturnValue, then the program object holding both
  Reply := BytesCat(BytesOf('00 A1 00 00 00 03 93 58 00 00'), BytesCat(BytesCat(Db, Udt), BytesOf('A2')));

  Objs := S7PlusParseExploreProgramObjects(Reply);
  AssertEquals('the two blocks and the program', 3, Length(Objs));
  AssertEquals('the DB', 'TestDB_Opt', Objs[0].Name);
  AssertEquals('the UDT', 'UDT_TestMotor', Objs[1].Name);
  AssertEquals('its RID', $91000001, Objs[1].Rid);
  AssertEquals('its class', 1234, Objs[1].ClassId);
  AssertEquals('the program, with no name', 3, Objs[2].Rid);
  AssertEquals('', Objs[2].Name);

  Blocks := S7PlusParseExploreDataBlocks(Reply);
  AssertEquals('the DB list keeps only the DB', 1, Length(Blocks));
  AssertEquals('TestDB_Opt', Blocks[0].Name);
  AssertEquals(4, Blocks[0].Number);
end;

//gijzelaerr/s7commplus #324: a SpeedAxis in DB 333 is an object of class 4600, in the DB area
procedure TTestS7PlusTypeInfo.TheDBOfATechnologyObjectIsADB;
var
  Objs:TS7PlusProgramObjectArray;
  Blocks:TS7PlusDataBlockInfoArray;
begin
  SetLength(Objs, 3);
  Objs[0].Rid := $8A0E0004; Objs[0].ClassId := S7PlusIds_DBClassRID; Objs[0].Name := 'Data';
  Objs[1].Rid := $8A0E014D; Objs[1].ClassId := S7PlusIds_TechnologyObjectClassRID; Objs[1].Name := 'SpeedAxis';
  Objs[2].Rid := $8A120003; Objs[2].ClassId := S7PlusIds_TechnologyObjectClassRID; Objs[2].Name := 'NotADB';
  Blocks := S7PlusDataBlocksOf(Objs);
  AssertEquals(2, Length(Blocks));
  AssertEquals('Data', Blocks[0].Name);
  AssertFalse(Blocks[0].TechnologyObject);
  AssertEquals('SpeedAxis', Blocks[1].Name);
  AssertEquals(333, Blocks[1].Number);
  AssertTrue(Blocks[1].TechnologyObject);
end;

procedure TTestS7PlusTypeInfo.OnlyUdtAndFBTypesHaveAProgramObject;
begin
  //measured on a PLC: UDT n and FB n; the rest has no object of its own
  AssertEquals('a UDT', $89FD0002, S7PlusTypeObjectRid($91000002));
  AssertEquals('an FB instance', $8A120003, S7PlusTypeObjectRid($93000003));
  AssertEquals('a struct inside UDT 10', 0, S7PlusTypeObjectRid($9101000A));
  AssertEquals('a struct inside an FB', 0, S7PlusTypeObjectRid($9305043C));
  AssertEquals('a system type', 0, S7PlusTypeObjectRid($0200020B));
  AssertEquals('a global DB', 0, S7PlusTypeObjectRid($92000001));
  AssertEquals('a scalar', 0, S7PlusTypeObjectRid(0));
end;

procedure TTestS7PlusTypeInfo.TypeNamesAreFoundByTheirTypeRid;

  function Obj(ARid, AClass:Cardinal; const AName:String):TS7PlusProgramObject;
  begin
    Result.Rid := ARid;
    Result.ClassId := AClass;
    Result.Name := AName;
  end;

var
  Objs:TS7PlusProgramObjectArray;
  Names:TS7PlusTypeNames;
  Vars:TS7PlusVarInfoArray;
begin
  SetLength(Objs, 6);
  Objs[0] := Obj($89FD000A, S7PlusIds_UDTClassRID, 'Samples');
  Objs[1] := Obj($8A0E0003, S7PlusIds_DBClassRID, 'iCommBLs');
  Objs[2] := Obj($89FD0002, S7PlusIds_UDTClassRID, 'Receita');
  Objs[3] := Obj($8A120003, S7PlusIds_FBClassRID, 'LeRegistradores_MBTCP');
  Objs[4] := Obj($8A130003, 2579, 'Set-ResetHWAlarm'); //an FC with the same number
  Objs[5] := Obj($89FD0001, S7PlusIds_UDTClassRID, 'Item_Receita');
  Names := S7PlusBuildTypeNames(Objs);
  AssertEquals('the UDTs and the FB only', 4, Length(Names));
  AssertEquals('Receita', S7PlusFindTypeName(Names, $91000002));
  AssertEquals('Item_Receita', S7PlusFindTypeName(Names, $91000001));
  AssertEquals('Samples', S7PlusFindTypeName(Names, $9100000A));
  AssertEquals('LeRegistradores_MBTCP', S7PlusFindTypeName(Names, $93000003));
  AssertEquals('the struct inside Samples is not Samples', '', S7PlusFindTypeName(Names, $9101000A));
  AssertEquals('a UDT not in the program', '', S7PlusFindTypeName(Names, $91000099));
  SetLength(Names, 0);
  AssertEquals('no names read', '', S7PlusFindTypeName(Names, $91000002));

  Names := S7PlusBuildTypeNames(Objs);
  SetLength(Vars, 2);
  FillChar(Vars[0], SizeOf(Vars[0]), 0);
  FillChar(Vars[1], SizeOf(Vars[1]), 0);
  Vars[0].TypeRid := $91000002;
  Vars[1].TypeRid := 0;
  S7PlusApplyTypeNames(Vars, Names);
  AssertEquals('Receita', Vars[0].TypeName);
  AssertEquals('a scalar', '', Vars[1].TypeName);
end;

initialization
  RegisterTest(TTestS7PlusTypeInfo);

end.
