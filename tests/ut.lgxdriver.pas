{$i ../src/common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Testes do LGXDriver: caminho simbolico CIP e classificacao dos
            tipos do ControlLogix.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  No protocolo dos CLPs Rockwell nao se le por endereco: pede-se pelo NOME do
  tag, codificado em segmentos CIP. O codificador e' funcao interna da unit,
  entao os testes chegam nele pela porta publica - atribuindo RequestPath num
  pedido e lendo o ReqPathData que sai.

  Os frames esperados seguem a especificacao CIP: $91 abre um segmento
  simbolico ANSI (tamanho, caracteres, e um byte de enchimento quando o nome
  tem tamanho impar); $28 e' indice de ate um byte e $29 indice de dois.
}
{$ELSE}
{:
  @abstract(LGXDriver tests: CIP symbolic path and ControlLogix type
            classification.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  On Rockwell PLCs you do not read by address: you ask by the tag NAME, encoded
  as CIP segments. The encoder is internal to the unit, so the tests reach it
  through the public door - setting RequestPath on a request and reading the
  ReqPathData that comes out.

  The expected frames follow the CIP specification: $91 opens an ANSI symbolic
  segment (length, characters, and a pad byte when the name has an odd length);
  $28 is a one byte index and $29 a two byte one.
}
{$ENDIF}
unit ut.lgxdriver;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  commtypes, Tag, ProtocolTypes, PLCTagNumber, LGXDriver,
  testsupport.bytes, testsupport.fakeport;

type


  { TRawCIP }

  //um PDU CIP que devolve os bytes que se der a ele: e' o que preenche o lugar
  //dos pacotes de resposta CIP, que a unidade so' sabe decodificar
  //a CIP PDU that gives back whatever bytes it is handed: it fills the place
  //of the CIP reply packets, which the unit only knows how to decode
  TRawCIP = class(TCIPPDU)
  public
    Raw:BYTES;
    function getPacket:BYTES; override;
  end;

  { TLGXProbe }

  //a varredura do LGX e' uma thread enorme; a sonda a desliga e abre DoRead e
  //DoWrite, que a base chama de dentro da varredura
  //the LGX scan is a huge thread; the probe turns it off and opens DoRead and
  //DoWrite, which the base calls from inside the scan
  TLGXProbe = class(TLGXDriver)
  protected
    procedure DoScanRead(Sender:TObject; var NeedSleep:LongInt); override;
  public
    function ReadNow(const aTag:AnsiString; aSize:LongInt; out aValues:TArrayOfDouble):TProtocolIOResult;
    //: a conexao TCP caiu: sessao e conexao CIP esquecidas / the TCP link dropped: CIP session and connection forgotten
    procedure LoseTheLink;
    //: o CLP tem este tag (como se a lista tivesse sido lida) / the PLC has this tag (as if the list had been read)
    procedure KnowsTag(const aTag:TLGXTag);
    function  ReloadPending:Boolean;
    function WriteNow(const aTag:AnsiString; const aValues:array of Double):TProtocolIOResult;
  end;

  { TTestLGXOverAPort }

  //o caminho inteiro pela porta de mentira: abrir sessao (RegisterSession),
  //abrir a conexao (ForwardOpen) e ler/escrever tags por SendUnitData
  //the whole path through the fake port: opening the session
  //(RegisterSession), the connection (ForwardOpen) and reading/writing tags
  //through SendUnitData
  TTestLGXOverAPort = class(TTestCase)
  private
    FPort:TFakeCommPort;
    FDrv:TLGXProbe;
    procedure QueueRegSession(aHandle:LongWord);
    procedure QueueForwardOpen(aConnID:LongWord; aService:Byte = $db);
    procedure QueueShortForwardOpen;
    procedure QueueRefusal(const aCIP:String);
    function  ForwardOpenSent(aWrite:Integer):BYTES;
    procedure QueueRegAndFO;
    procedure QueueReadReply(aStatus:Byte; aDataType:Word; const aData:array of Byte);
    procedure QueueWriteFragReply(aStatus:Byte);
    procedure QueueWriteReply(aStatus:Byte);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    //a leitura / the read
    procedure AReadOpensSessionAndConnectionThenReturnsTheValue;
    procedure TheSessionAndConnectionAreOpenedOnlyOnce;
    procedure TheReadRequestCarriesTheServiceAndThePath;
    procedure AFragmentedReadIsStitchedFromTwoReplies;
    procedure ACIPErrorStatusBecomesTheMappedResult;
    procedure ARefusedSessionMakesTheReadFail;
    procedure ARefusedConnectionMakesTheReadFail;

    //a escrita / the write
    procedure AWriteDiscoversTheTypeThenWrites;
    procedure ABoolWriteUsesTheWriteTagService;
    procedure AWriteErrorStatusBecomesTheMappedResult;

    //Large Forward Open e rota / Large Forward Open and route
    procedure ALargeForwardOpenIsTriedFirst;
    procedure ARefusedLargeFallsBackToTheNormalForwardOpen;
    procedure ARefusalWithAFailureBodyAlsoFallsBack;
    procedure ARefusedLargeIsNotTriedAgain;
    procedure TwoSilentLargeAttemptsGiveUpOnLarge;
    procedure WithLargeForwardOpenOffOnlyTheNormalIsSent;
    procedure TheNormalForwardOpenKeepsItsLayout;
    procedure TheRouteGoesInTheConnectionPath;
    procedure ChangingTheRouteOpensANewConnection;
    procedure AnEmptyRouteGoesStraightToTheMessageRouter;
    procedure AReplyOfTheOtherServiceIsNotAConnection;

    //bits / bits
    procedure AReadOfABitReadsTheIntegerAndTakesTheBit;
    procedure AClearBitReadsAsZero;
    procedure ABitOfABoolArrayReadsItsDWord;
    procedure AWriteOfABitUsesReadModifyWrite;
    procedure ClearingABitKeepsTheOthersInTheAndMask;
    procedure ABitOfAShortIntegerUsesAShortMask;
    procedure ABitOfABoolArrayIsWrittenOnItsDWord;
    procedure AWriteOfABoolElementLoadsTheTagListFirst;
    procedure AWriteOfAnElementOfAKnownTagDoesNotLoadTheList;
    procedure AReadModifyWriteErrorBecomesTheMappedResult;
    procedure ABitOfARealIsRefusedWithoutWriting;
    procedure ABitBeyondTheIntegerIsRefusedWithoutWriting;

    //Instance ID / Instance ID
    procedure AKnownTagIsReadByItsInstanceID;
    procedure AnArrayElementKeepsItsIndexAfterTheID;
    procedure AMemberKeepsItsNameAfterTheID;
    procedure AProgramTagKeepsTheProgramSegment;
    procedure AnIDAbove65535UsesA32BitSegment;
    procedure AnUnknownTagStaysByName;
    procedure InstanceIDsAreOffByDefault;
    procedure WritesStayByName;
    procedure AnotherTypeInTheReplyMeansAStaleID;
    procedure APathErrorByIDMeansAStaleID;
    procedure AnErrorByNameDoesNotReloadTheList;
  end;

  { TTestLGXBits }

  //enderecos de bit e o pedido Read-Modify-Write / bit addresses and the Read-Modify-Write request
  TTestLGXBits = class(TTestCase)
  published
    procedure ABitOfAnIntegerIsSplit;
    procedure ABitOfAMemberOrElementIsSplit;
    procedure WhatIsNotABitIsNotSplit;
    procedure ABoolArrayElementPointsAtItsDWord;
    procedure WhatIsNotOneIndexIsNotABoolElement;
    procedure SettingABitOrsItIn;
    procedure ClearingABitAndsItOut;
    procedure TheTopBitOfALIntFitsTheMask;
    procedure ABitOutsideTheMaskRaises;
  end;

  { TTestLGXRoute }

  //a rota CIP ate a CPU / the CIP route to the CPU
  TTestLGXRoute = class(TTestCase)
  private
    function Route(const aRoute:String):BYTES;
  published
    procedure AnEmptyRouteIsAnEmptyPath;
    procedure BackplaneSlotZero;
    procedure SpacesAreIgnored;
    procedure AnIPAddressIsAnExtendedLink;
    procedure AnOddExtendedLinkIsPadded;
    procedure AMultiHopRouteIsConcatenated;
    procedure APortFromFifteenOnIsExtended;
    procedure ALinkAbove255IsExtended;
    procedure InvalidRoutesAreRefused;
    procedure TheDriverStartsOnSlotZeroWithLarge;
    procedure AnInvalidRoutePropertyRaisesAndKeepsTheOldOne;
  end;

  { TTestLGXDriver }

  TTestLGXDriver = class(TTestCase)
  private
    FPedido:TCIPReadTagFragReq;
    //: codifica o caminho pela API publica e devolve os bytes gerados
    function  PathOf(const aTag:String):BYTES;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    //caminho simbolico / symbolic path
    procedure APlainNameBecomesAnAnsiSegment;
    procedure AnEvenLengthNameTakesNoPadding;
    procedure AStructureMemberGivesOneSegmentPerPart;
    procedure AnIndexUpToTwoHundredAndFiftyFiveFitsInOneByte;
    procedure ABiggerIndexUsesATwoByteSegment;
    procedure AMultiDimensionalArrayGivesOneIndexPerDimension;
    procedure AProgramTagIsASingleSegment;
    procedure ThePaddingIsZeroWhenThePreviousOneIsSmaller;
    procedure APathThatIsTooLongIsRefused;

    //lista de tags no formato comum / tag list in the common format
    procedure ListTagsReadsThePLCThroughBrowseTagList;
    procedure ASimpleTagIsAScalarWithItsTagType;
    procedure AnArrayIsOneEntryWithItsElementCount;
    procedure ABoolArrayIsNotSupported;
    procedure AStringIsOneEntryOnItsDataMember;
    procedure AStructureAndItsMembersAreListedSeparately;
    procedure AProgramTagCarriesItsProgramInTheGroup;
    procedure ArrayElementsAndSystemTypesAreLeftOut;
    procedure AnUnknownTypeIsUnsupported;

    //classificacao de tipos CIP / CIP type classification
    procedure AStructureIsRecognisedByTheHighBit;
    procedure ASystemTypeIsRecognised;
    procedure TheDimensionsComeFromTheTwoBitsAboveTheType;
    procedure TheTypeNameFollowsTheStudio;
    procedure ACipTypeBecomesAPascalSCADATagType;
    procedure AStructureHasNoMatchingTagType;
    procedure SizeInBytesPerType;

    procedure TheSegmentPaddingIsAlwaysZero;

    //lacuna conhecida / known gap
    procedure AnEncodedPathShouldBeReadableBack;
    procedure EveryKindOfPathComesBackAsItWent;
    procedure ATruncatedPathDecodesWhatIsWhole;
  end;

implementation

procedure TTestLGXDriver.SetUp;
begin
  FPedido:=TCIPReadTagFragReq.Create;
end;

procedure TTestLGXDriver.TearDown;
begin
  FreeAndNil(FPedido);
end;

function TTestLGXDriver.PathOf(const aTag:String):BYTES;
begin
  FPedido.RequestPath:=aTag;
  Result:=FPedido.ReqPathData;
end;

procedure TTestLGXDriver.APlainNameBecomesAnAnsiSegment;
begin
  //$91, tamanho 5, os caracteres de "MyTag", e um byte de enchimento porque
  //o segmento tem que terminar em fronteira de palavra
  AssertBytesEqual('MyTag', BytesOf('91 05 4D 79 54 61 67 00'), PathOf('MyTag'));
end;

procedure TTestLGXDriver.AnEvenLengthNameTakesNoPadding;
begin
  AssertBytesEqual('Ab', BytesOf('91 02 41 62'), PathOf('Ab'));
end;

procedure TTestLGXDriver.AStructureMemberGivesOneSegmentPerPart;
begin
  //cada parte separada por ponto vira o seu proprio segmento
  AssertBytesEqual('A.B', BytesOf('91 01 41 00 91 01 42 00'), PathOf('A.B'));
end;

procedure TTestLGXDriver.AnIndexUpToTwoHundredAndFiftyFiveFitsInOneByte;
begin
  //$28 = indice de um byte
  AssertBytesEqual('Tag[5]', BytesOf('91 03 54 61 67 00 28 05'), PathOf('Tag[5]'));
  AssertBytesEqual('Tag[255]', BytesOf('91 03 54 61 67 00 28 FF'), PathOf('Tag[255]'));
end;

procedure TTestLGXDriver.ABiggerIndexUsesATwoByteSegment;
begin
  //$29 = indice de dois bytes, e o valor vai em little-endian (300 = $012C)
  AssertBytesEqual('Tag[300]', BytesOf('91 03 54 61 67 00 29 00 2C 01'), PathOf('Tag[300]'));
  AssertBytesEqual('Tag[256]', BytesOf('91 03 54 61 67 00 29 00 00 01'), PathOf('Tag[256]'));
end;

procedure TTestLGXDriver.AMultiDimensionalArrayGivesOneIndexPerDimension;
begin
  //array de duas dimensoes: um segmento de indice para cada
  AssertBytesEqual('Tag[1,2]', BytesOf('91 03 54 61 67 00 28 01 28 02'), PathOf('Tag[1,2]'));
end;

procedure TTestLGXDriver.AProgramTagIsASingleSegment;
begin
  //"Program:MainProgram" tem 19 caracteres e vale como um nome unico - os dois
  //pontos nao separam nada aqui, so o ponto separa.
  AssertBytesEqual('program tag',
                   BytesOf('91 13' +                                   //segmento de 19 caracteres
                           '50 72 6F 67 72 61 6D 3A' +                 //"Program:"
                           '4D 61 69 6E 50 72 6F 67 72 61 6D' +        //"MainProgram"
                           '00' +                                      //enchimento
                           '91 02 41 62'),                             //"Ab"
                   PathOf('Program:MainProgram.Ab'));
end;

procedure TTestLGXDriver.ThePaddingIsZeroWhenThePreviousOneIsSmaller;
begin
  //o lado que funciona: com o segmento anterior menor, o enchimento sai zerado
  AssertBytesEqual('A.Tag', BytesOf('91 01 41 00 91 03 54 61 67 00'), PathOf('A.Tag'));
end;

procedure TTestLGXDriver.APathThatIsTooLongIsRefused;
var
  recusou:Boolean;
begin
  //acima de 200 caracteres o codificador recusa em vez de gerar lixo
  recusou:=false;
  try
    PathOf(StringOfChar('A', 250));
  except
    on E:Exception do
      recusou:=true;
  end;
  AssertTrue('a path over the limit must be refused', recusou);
end;

procedure TTestLGXDriver.AStructureIsRecognisedByTheHighBit;
begin
  //bit $8000 ligado = estrutura/UDT
  AssertTrue ('with the structure bit', LGXTypeIsStruct($8FCE));
  AssertFalse('DINT is not a structure',   LGXTypeIsStruct($00C4));
end;

procedure TTestLGXDriver.ASystemTypeIsRecognised;
begin
  //bit $1000 = tipo interno do CLP, que o construtor de tags ignora
  AssertTrue ('with the system bit', LGXTypeIsSystem($10C4));
  AssertFalse('plain DINT',           LGXTypeIsSystem($00C4));
end;

procedure TTestLGXDriver.TheDimensionsComeFromTheTwoBitsAboveTheType;
begin
  //bits 13 e 14 guardam de 0 a 3 dimensoes
  AssertEquals('scalar',      0, LGXTypeDimensions($00C4));
  AssertEquals('one dimension', 1, LGXTypeDimensions($20C4));
  AssertEquals('two',         2, LGXTypeDimensions($40C4));
  AssertEquals('three',         3, LGXTypeDimensions($60C4));
end;

procedure TTestLGXDriver.TheTypeNameFollowsTheStudio;
begin
  AssertEquals('bool',  'BOOL',  LGXTypeName($00C1));
  AssertEquals('dint',  'DINT',  LGXTypeName($00C4));
  AssertEquals('real',  'REAL',  LGXTypeName($00CA));
  AssertEquals('lreal', 'LREAL', LGXTypeName($00CB));

  //estrutura tem nome proprio, independente do resto do codigo
  AssertEquals('structure', 'STRUCT/UDT', LGXTypeName($8FCE));

  //tipo que o driver nao conhece aparece em hexa, para nao mentir um nome
  AssertEquals('unknown', '0x00EE', LGXTypeName($00EE));
end;

procedure TTestLGXDriver.ACipTypeBecomesAPascalSCADATagType;
var
  tipo:TTagType;
begin
  AssertTrue  ('dint converted',  LGXTypeToTagType($00C4, tipo));
  AssertEquals('dint', Ord(pttLongInt), Ord(tipo));

  AssertTrue  ('real converted',  LGXTypeToTagType($00CA, tipo));
  AssertEquals('real', Ord(pttFloat), Ord(tipo));

  AssertTrue  ('lint converted',  LGXTypeToTagType($00C5, tipo));
  AssertEquals('lint', Ord(pttInt64), Ord(tipo));

  //as dimensoes nao atrapalham: o tipo continua sendo lido dos 8 bits baixos
  AssertTrue  ('dint in an array',    LGXTypeToTagType($20C4, tipo));
  AssertEquals('dint in an array', Ord(pttLongInt), Ord(tipo));
end;

procedure TTestLGXDriver.AStructureHasNoMatchingTagType;
var
  tipo:TTagType;
begin
  //estrutura nao tem valor numerico unico: quem chama precisa saber disso
  AssertFalse('structure', LGXTypeToTagType($8FCE, tipo));
end;

procedure TTestLGXDriver.SizeInBytesPerType;
begin
  AssertEquals('bool',  1, LGXTypeSizeInBytes($00C1));
  AssertEquals('sint',  1, LGXTypeSizeInBytes($00C2));
  AssertEquals('int',   2, LGXTypeSizeInBytes($00C3));
  AssertEquals('dint',  4, LGXTypeSizeInBytes($00C4));
  AssertEquals('real',  4, LGXTypeSizeInBytes($00CA));
  AssertEquals('lint',  8, LGXTypeSizeInBytes($00C5));
  AssertEquals('lreal', 8, LGXTypeSizeInBytes($00CB));

  //tipo desconhecido cai em 1 byte - inclusive STRING, que na pratica ocupa
  //bem mais; quem trata string nao passa por aqui
  AssertEquals('unknown', 1, LGXTypeSizeInBytes($00EE));
end;

procedure TTestLGXDriver.TheSegmentPaddingIsAlwaysZero;
begin
  //nome impar depois de um nome maior: o enchimento nao pode herdar nada do
  //segmento anterior
  AssertBytesEqual('AAAA.B', BytesOf('91 04 41 41 41 41 91 01 42 00'), PathOf('AAAA.B'));
  AssertBytesEqual('program tag with an odd member',
                   BytesOf('91 13 50 72 6F 67 72 61 6D 3A 4D 61 69 6E 50 72 6F 67 72 61 6D 00' +
                           '91 03 54 61 67 00'),
                   PathOf('Program:MainProgram.Tag'));
end;

procedure TTestLGXDriver.AnEncodedPathShouldBeReadableBack;
begin
  //e' o caminho que o IDE e o depurador leem de volta dos pedidos CIP
  //it is the path the IDE and the debugger read back from the CIP requests
  FPedido.RequestPath:='MyTag';
  AssertEquals('round trip of the path', 'MyTag', FPedido.RequestPath);
end;

procedure TTestLGXDriver.EveryKindOfPathComesBackAsItWent;
const
  Caminhos: array[0..5] of String = ('A.B', 'Tag[5]', 'Tag[300]', 'Tag[256]', 'Tag[1,2]', 'Program:MainProgram.Motor.Speed[3]');
var
  c:Integer;
begin
  for c:=0 to High(Caminhos) do begin
    FPedido.RequestPath:=Caminhos[c];
    AssertEquals(Caminhos[c], Caminhos[c], FPedido.RequestPath);
  end;
end;

procedure TTestLGXDriver.ATruncatedPathDecodesWhatIsWhole;
begin
  //um segmento cortado no meio nao pode ler alem do buffer: para no que
  //estava inteiro
  //a segment cut in the middle must not read past the buffer: it stops at
  //what was whole
  FPedido.ReqPathData:=BytesOf('91 01 41 00 91 05 42');
  AssertEquals('so o primeiro', 'A', FPedido.RequestPath);
end;


{ TRawCIP }

function TRawCIP.getPacket:BYTES;
begin
  Result:=Raw;
end;

{ TLGXProbe }

procedure TLGXProbe.DoScanRead(Sender:TObject; var NeedSleep:LongInt);
begin
  NeedSleep:=500;
end;

procedure TLGXProbe.LoseTheLink;
begin
  PortDisconnected(Self);
end;

procedure TLGXProbe.KnowsTag(const aTag:TLGXTag);
begin
  AddKnownPLCTag(aTag);
end;

function TLGXProbe.ReloadPending:Boolean;
begin
  Result:=TagListReloadPending;
end;

function TLGXProbe.ReadNow(const aTag:AnsiString; aSize:LongInt; out aValues:TArrayOfDouble):TProtocolIOResult;
var
  tr:TTagRec;
begin
  FillChar(tr, SizeOf(tr), 0);
  tr.Path:=aTag;
  tr.Size:=aSize;
  Result:=DoRead(tr, aValues, true);
end;

function TLGXProbe.WriteNow(const aTag:AnsiString; const aValues:array of Double):TProtocolIOResult;
var
  tr:TTagRec;
  v:TArrayOfDouble;
  i:Integer;
begin
  FillChar(tr, SizeOf(tr), 0);
  tr.Path:=aTag;
  tr.Size:=Length(aValues);
  SetLength(v, Length(aValues));
  for i:=0 to High(aValues) do v[i]:=aValues[i];
  Result:=DoWrite(tr, v, true);
end;

{ helpers that build the reply frames with the driver's own encoders }

//: uma resposta de SendRRData (ForwardOpen), com o CIP dado no lugar do pacote
//: a SendRRData (ForwardOpen) reply, with the given CIP in the packet's place
function FrameSendRR(const aCIP:BYTES):BYTES;
var
  rr:TEIPSendRRDataPDU;
  raw:TRawCIP;
  un:TCPFUnconnectedDataItem;
begin
  rr:=TEIPSendRRDataPDU.Create;
  try
    rr.SessionHandler:=$01020304;
    rr.SendRRDataCmdData.EncapsuledCPF.Add(TCPFNullAddressItem.Create);
    un:=TCPFUnconnectedDataItem.Create;
    raw:=TRawCIP.Create;
    raw.Raw:=aCIP;
    un.Add(raw);
    rr.SendRRDataCmdData.EncapsuledCPF.Add(un);
    Result:=rr.getPacket;
  finally
    rr.Free;
  end;
end;

//: uma resposta de SendUnitData, com o CIP dado no item de dados conectado
//: a SendUnitData reply, with the given CIP in the connected data item
function FrameSendUnit(const aCIP:BYTES):BYTES;
var
  ud:TEIPSendUnitDataPDU;
  raw:TRawCIP;
  addr:TCPFAddressItem;
  cdi:TCPFConnectedDataItem;
begin
  ud:=TEIPSendUnitDataPDU.Create;
  try
    ud.SessionHandler:=$01020304;
    addr:=TCPFAddressItem.Create;
    addr.ConnectionID:=$11223344;
    ud.SendUnitDataCmdData.EncapsuledCPF.Add(addr);
    cdi:=TCPFConnectedDataItem.Create;
    raw:=TRawCIP.Create;
    raw.Raw:=aCIP;
    cdi.Add(raw);
    ud.SendUnitDataCmdData.EncapsuledCPF.Add(cdi);
    Result:=ud.getPacket;
  finally
    ud.Free;
  end;
end;

function ForwardOpenCIP(aConnID:LongWord; aService:Byte):BYTES;
begin
  //servico ($d4 ou $db), status 0, e a resposta de sucesso: OT_ConnID e o resto zerado
  //service ($d4 or $db), status 0, and the success reply: OT_ConnID and the rest zeroed
  SetLength(Result, 4+26);
  FillChar(Result[0], Length(Result), 0);
  Result[0]:=aService;
  PLongWord(@Result[4])^:=aConnID; //OT_ConnID
end;

{ TTestLGXOverAPort }

procedure TTestLGXOverAPort.SetUp;
begin
  FPort:=TFakeCommPort.Create(nil);
  FPort.Active:=true;
  FDrv:=TLGXProbe.Create(nil);
  FDrv.CommunicationPort:=FPort;
end;

procedure TTestLGXOverAPort.TearDown;
begin
  //o cache da lista do CLP e' global por porta, e as portas de mentira repetem
  //o id: sem isto um tag conhecido num teste vazaria para o seguinte
  //the PLC list cache is global per port, and the fake ports repeat their id:
  //without this a tag known in one test would leak into the next
  if Assigned(FDrv) then FDrv.ClearTagListCache;
  FreeAndNil(FDrv);
  FreeAndNil(FPort);
end;

procedure TTestLGXOverAPort.QueueRegSession(aHandle:LongWord);
var
  reg:TEIPRegSessionPDU;
begin
  //o proprio pacote de RegisterSession, com o handle que o "CLP" devolveria
  //the RegisterSession packet itself, with the handle the "PLC" would give back
  reg:=TEIPRegSessionPDU.Create;
  try
    reg.SessionHandler:=aHandle;
    FPort.QueueResponse(reg.getPacket);
  finally
    reg.Free;
  end;
end;

procedure TTestLGXOverAPort.QueueForwardOpen(aConnID:LongWord; aService:Byte);
begin
  FPort.QueueResponse(FrameSendRR(ForwardOpenCIP(aConnID, aService)));
end;

procedure TTestLGXOverAPort.QueueRefusal(const aCIP:String);
begin
  FPort.QueueResponse(FrameSendRR(BytesOf(aCIP)));
end;

//o CIP de um Forward Open enviado: depois do cabecalho (24), interface e
//timeout (6), contagem de itens (2), item nulo (4) e cabecalho do item nao
//conectado (4) = 40
//the CIP of a Forward Open sent: after the header (24), interface and timeout
//(6), item count (2), null item (4) and unconnected item header (4) = 40
function TTestLGXOverAPort.ForwardOpenSent(aWrite:Integer):BYTES;
var
  f:BYTES;
begin
  f:=FPort.WrittenFrame(aWrite);
  Result:=Copy(f, 40, Length(f)-40);
end;

procedure TTestLGXOverAPort.QueueShortForwardOpen;
begin
  //um quadro curto demais, sem nem o cabecalho inteiro: o driver desiste da conexao
  //a frame too short, not even the whole header: the driver gives up on the connection
  FPort.QueueResponse(BytesOf('6F 00 00 00 04 03 02 01 00 00'));
end;

procedure TTestLGXOverAPort.QueueRegAndFO;
begin
  QueueRegSession($01020304);
  QueueForwardOpen($11223344);
end;

procedure TTestLGXOverAPort.QueueReadReply(aStatus:Byte; aDataType:Word; const aData:array of Byte);
var
  cip:BYTES;
  i:Integer;
begin
  SetLength(cip, 6+Length(aData));
  cip[0]:=$d2; cip[1]:=0; cip[2]:=aStatus; cip[3]:=0;
  PWord(@cip[4])^:=aDataType;
  for i:=0 to High(aData) do cip[6+i]:=aData[i];
  FPort.QueueResponse(FrameSendUnit(cip));
end;

procedure TTestLGXOverAPort.QueueWriteFragReply(aStatus:Byte);
begin
  FPort.QueueResponse(FrameSendUnit(BytesOf('D3 00 '+IntToHex(aStatus,2)+' 00')));
end;

procedure TTestLGXOverAPort.QueueWriteReply(aStatus:Byte);
begin
  FPort.QueueResponse(FrameSendUnit(BytesOf('CD 00 '+IntToHex(aStatus,2)+' 00')));
end;

procedure TTestLGXOverAPort.AReadOpensSessionAndConnectionThenReturnsTheValue;
var
  v:TArrayOfDouble;
begin
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [42,0,0,0]);

  AssertEquals('leu', Ord(ioOk), Ord(FDrv.ReadNow('MyTag', 4, v)));
  AssertEquals('quatro bytes',  4,  Length(v));
  AssertEquals('o valor',       42, v[0], 0);
  AssertEquals('tudo consumido', 0, FPort.PendingResponses);
end;

procedure TTestLGXOverAPort.TheSessionAndConnectionAreOpenedOnlyOnce;
var
  v:TArrayOfDouble;
begin
  //RegisterSession e ForwardOpen sao guardados: a segunda leitura so' manda o
  //SendUnitData
  //RegisterSession and ForwardOpen are cached: the second read only sends the
  //SendUnitData
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [1,0,0,0]);
  FDrv.ReadNow('MyTag', 4, v);
  AssertEquals('tres idas na primeira: reg, fo, leitura', 3, FPort.WriteCount);

  QueueReadReply(0, TAG_CIP_TYPE_DINT, [2,0,0,0]);
  FDrv.ReadNow('MyTag', 4, v);

  AssertEquals('mais uma so',   4, FPort.WriteCount);
  AssertEquals('o novo valor',  2, v[0], 0);
end;

procedure TTestLGXOverAPort.TheReadRequestCarriesTheServiceAndThePath;
var
  v:TArrayOfDouble;
  req:BYTES;
  comoTexto:AnsiString;
begin
  //o SendUnitData que sai leva o servico de leitura fragmentada ($52) e o
  //caminho do tag no CIP; e' a terceira escrita (reg, fo, leitura)
  //the SendUnitData that goes out carries the fragmented read service ($52)
  //and the tag path in the CIP; it is the third write (reg, fo, read)
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [42,0,0,0]);
  FDrv.ReadNow('MyTag', 4, v);

  req:=FPort.WrittenFrame(2);
  //o CIP comeca depois do cabecalho (24) + SendUnitData (6) + CPF (2) +
  //item de endereco (8) + cabecalho do item conectado (6) = 46
  //the CIP starts after header (24) + SendUnitData (6) + CPF (2) + address
  //item (8) + connected item header (6) = 46
  AssertEquals('servico read tag fragmented', $52, req[46]);
  SetString(comoTexto, PAnsiChar(@req[0]), Length(req));
  AssertTrue  ('o nome do tag no pedido', Pos('MyTag', comoTexto)>0);
end;

procedure TTestLGXOverAPort.AFragmentedReadIsStitchedFromTwoReplies;
var
  v:TArrayOfDouble;
begin
  //o CLP responde em dois pedacos: status $06 "ha' mais", depois $00; o driver
  //pede de novo e junta
  //the PLC answers in two pieces: status $06 "more to come", then $00; the
  //driver asks again and stitches
  QueueRegAndFO;
  QueueReadReply($06, TAG_CIP_TYPE_DINT, [10,20]);
  QueueReadReply($00, TAG_CIP_TYPE_DINT, [30,40]);

  AssertEquals('leu', Ord(ioOk), Ord(FDrv.ReadNow('MyTag', 4, v)));
  AssertEquals('quatro bytes juntados', 4, Length(v));
  AssertEquals('do primeiro pedaco', 10, v[0], 0);
  AssertEquals('do segundo pedaco',  30, v[2], 0);
end;

procedure TTestLGXOverAPort.ACIPErrorStatusBecomesTheMappedResult;
var
  v:TArrayOfDouble;
begin
  //$05 e' "objeto inexistente" - o tag nao existe no CLP
  //$05 is "object does not exist" - the tag is not in the PLC
  QueueRegAndFO;
  QueueReadReply($05, 0, []);

  AssertEquals(Ord(ioObjectNotExists), Ord(FDrv.ReadNow('MyTag', 4, v)));
end;

procedure TTestLGXOverAPort.ARefusedSessionMakesTheReadFail;
var
  v:TArrayOfDouble;
begin
  //handle zero: o CLP recusou a sessao, nao ha' como ler
  //handle zero: the PLC refused the session, there is no way to read
  QueueRegSession(0);

  AssertTrue('nao leu', FDrv.ReadNow('MyTag', 4, v)<>ioOk);
end;

procedure TTestLGXOverAPort.ARefusedConnectionMakesTheReadFail;
var
  v:TArrayOfDouble;
begin
  //sessao aberta, mas o ForwardOpen nao veio inteiro: sem conexao, sem leitura
  //session open, but the ForwardOpen did not come whole: no connection, no read
  QueueRegSession($01020304);
  QueueShortForwardOpen;

  AssertTrue('nao leu', FDrv.ReadNow('MyTag', 4, v)<>ioOk);
end;

procedure TTestLGXOverAPort.AWriteDiscoversTheTypeThenWrites;
begin
  //o tag e' desconhecido: o driver le uma vez para descobrir o tipo e so'
  //depois escreve
  //the tag is unknown: the driver reads once to discover the type and only
  //then writes
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [0,0,0,0]); //descoberta do tipo / type discovery
  QueueWriteFragReply(0);

  AssertEquals('escreveu', Ord(ioOk), Ord(FDrv.WriteNow('MyTag', [42,0,0,0])));
  AssertEquals('reg, fo, descoberta, escrita', 4, FPort.WriteCount);
end;

procedure TTestLGXOverAPort.ABoolWriteUsesTheWriteTagService;
begin
  //descoberto como BOOL, a escrita usa o servico Write Tag ($4d), respondido
  //com $cd
  //discovered as BOOL, the write uses the Write Tag service ($4d), answered
  //with $cd
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_BOOL, [0]);
  QueueWriteReply(0);

  AssertEquals('escreveu', Ord(ioOk), Ord(FDrv.WriteNow('MyBool', [1])));
end;

procedure TTestLGXOverAPort.AWriteErrorStatusBecomesTheMappedResult;
begin
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [0,0,0,0]);
  QueueWriteFragReply($05);

  AssertEquals(Ord(ioObjectNotExists), Ord(FDrv.WriteNow('MyTag', [42,0,0,0])));
end;

//---- Large Forward Open e rota / Large Forward Open and route ----------------

procedure TTestLGXOverAPort.ALargeForwardOpenIsTriedFirst;
var
  v:TArrayOfDouble;
  fo:BYTES;
begin
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [42,0,0,0]);
  AssertEquals('leu', Ord(ioOk), Ord(FDrv.ReadNow('MyTag', 4, v)));

  fo:=ForwardOpenSent(1);
  // $5B, caminho do gerenciador de conexoes (20 06 24 01)
  // $5B, connection manager path (20 06 24 01)
  AssertBytesEqual('servico e caminho', BytesOf('5B 02 20 06 24 01'), Copy(fo, 0, 6));
  //parametros em DWORD: ponto a ponto, variavel, 4002 bytes
  //parameters as DWORD: point to point, variable, 4002 bytes
  AssertEquals('O->T', $42000FA2, PLongWord(@fo[6+26])^);
  AssertEquals('T->O', $42000FA2, PLongWord(@fo[6+34])^);
  AssertEquals('transporte', $A3, fo[6+38]);
  AssertEquals('3 palavras de caminho', 3, fo[6+39]);
  AssertBytesEqual('rota 1,0 e o roteador', BytesOf('01 00 20 02 24 01'), Copy(fo, 6+40, 6));
  AssertEquals('nada depois do caminho', 6+46, Length(fo));
  AssertEquals('conexao grande', 4002, FDrv.ConnectionSize);
end;

procedure TTestLGXOverAPort.ARefusedLargeFallsBackToTheNormalForwardOpen;
var
  v:TArrayOfDouble;
begin
  // $08: servico nao suportado, sem corpo de falha
  // $08: service not supported, no failure body
  QueueRegSession($01020304);
  QueueRefusal('DB 00 08 00');
  QueueForwardOpen($11223344, $d4);
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [42,0,0,0]);

  AssertEquals('leu', Ord(ioOk), Ord(FDrv.ReadNow('MyTag', 4, v)));
  AssertEquals('reg, large, normal, leitura', 4, FPort.WriteCount);
  AssertEquals('o primeiro e o large', $5B, ForwardOpenSent(1)[0]);
  AssertEquals('o segundo e o normal', $54, ForwardOpenSent(2)[0]);
  AssertEquals('conexao normal', 504, FDrv.ConnectionSize);
  AssertEquals('o valor', 42, v[0], 0);
end;

procedure TTestLGXOverAPort.ARefusalWithAFailureBodyAlsoFallsBack;
var
  v:TArrayOfDouble;
begin
  // $01 com status estendido $0109 (tamanho de conexao invalido) e o corpo de
  //falha: serial, vendor, serial do originador, tamanho restante, reservado
  // $01 with extended status $0109 (invalid connection size) and the failure
  //body: serial, vendor, originator serial, remaining size, reserved
  QueueRegSession($01020304);
  QueueRefusal('DB 00 01 01 09 01  89 67 06 04 32 54 76 98 00 00');
  QueueForwardOpen($11223344, $d4);
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [7,0,0,0]);

  AssertEquals('leu', Ord(ioOk), Ord(FDrv.ReadNow('MyTag', 4, v)));
  AssertEquals('conexao normal', 504, FDrv.ConnectionSize);
  AssertEquals('tudo consumido', 0, FPort.PendingResponses);
end;

procedure TTestLGXOverAPort.ARefusedLargeIsNotTriedAgain;
var
  v:TArrayOfDouble;
begin
  QueueRegSession($01020304);
  QueueRefusal('DB 00 08 00');
  QueueForwardOpen($11223344, $d4);
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [1,0,0,0]);
  FDrv.ReadNow('MyTag', 4, v);

  //a conexao cai e volta: so' o normal / the link drops and comes back: normal only
  //(as respostas de mentira levam sempre a sessao $01020304)
  //(the fake replies always carry session $01020304)
  FDrv.LoseTheLink;
  QueueRegSession($01020304);
  QueueForwardOpen($11223345, $d4);
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [2,0,0,0]);
  AssertEquals('leu', Ord(ioOk), Ord(FDrv.ReadNow('MyTag', 4, v)));

  AssertEquals('4 + reg, normal, leitura', 7, FPort.WriteCount);
  AssertEquals('so o normal', $54, ForwardOpenSent(5)[0]);
end;

procedure TTestLGXOverAPort.TwoSilentLargeAttemptsGiveUpOnLarge;
var
  v:TArrayOfDouble;
begin
  //um equipamento que nao responde ao $5B: na terceira vez vai direto ao normal
  //a device that does not answer $5B: the third time goes straight to normal
  QueueRegSession($01020304);
  FPort.QueueTimeout;
  AssertTrue('primeira falhou', FDrv.ReadNow('MyTag', 4, v)<>ioOk);
  FPort.QueueTimeout;
  AssertTrue('segunda falhou', FDrv.ReadNow('MyTag', 4, v)<>ioOk);

  QueueForwardOpen($11223344, $d4);
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [3,0,0,0]);
  AssertEquals('leu', Ord(ioOk), Ord(FDrv.ReadNow('MyTag', 4, v)));
  AssertEquals('reg, large, large, normal, leitura', 5, FPort.WriteCount);
  AssertEquals('o terceiro e o normal', $54, ForwardOpenSent(3)[0]);
end;

procedure TTestLGXOverAPort.WithLargeForwardOpenOffOnlyTheNormalIsSent;
var
  v:TArrayOfDouble;
begin
  FDrv.LargeForwardOpen:=false;
  QueueRegSession($01020304);
  QueueForwardOpen($11223344, $d4);
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [42,0,0,0]);

  AssertEquals('leu', Ord(ioOk), Ord(FDrv.ReadNow('MyTag', 4, v)));
  AssertEquals('reg, normal, leitura', 3, FPort.WriteCount);
  AssertEquals('normal', $54, ForwardOpenSent(1)[0]);
end;

procedure TTestLGXOverAPort.TheNormalForwardOpenKeepsItsLayout;
var
  v:TArrayOfDouble;
  fo:BYTES;
begin
  FDrv.LargeForwardOpen:=false;
  QueueRegSession($01020304);
  QueueForwardOpen($11223344, $d4);
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [42,0,0,0]);
  FDrv.ReadNow('MyTag', 4, v);

  fo:=ForwardOpenSent(1);
  //parametros em WORD: $4200 + 504 = $43F8, como antes
  //parameters as WORD: $4200 + 504 = $43F8, as before
  AssertEquals('O->T', $43F8, PWord(@fo[6+26])^);
  AssertEquals('T->O', $43F8, PWord(@fo[6+32])^);
  AssertEquals('transporte', $A3, fo[6+34]);
  AssertEquals('3 palavras de caminho', 3, fo[6+35]);
  AssertBytesEqual('rota 1,0 e o roteador', BytesOf('01 00 20 02 24 01'), Copy(fo, 6+36, 6));
end;

procedure TTestLGXOverAPort.TheRouteGoesInTheConnectionPath;
var
  v:TArrayOfDouble;
  fo:BYTES;
begin
  FDrv.RoutePath:='1,2,2,10.0.0.12,1,3';
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [42,0,0,0]);
  FDrv.ReadNow('MyTag', 4, v);

  fo:=ForwardOpenSent(1);
  //01 02 | 12 09 "10.0.0.12" 00 | 01 03 = 16 bytes, +4 do roteador = 10 palavras
  //01 02 | 12 09 "10.0.0.12" 00 | 01 03 = 16 bytes, +4 of the router = 10 words
  AssertEquals('10 palavras', 10, fo[6+39]);
  AssertBytesEqual('a rota', BytesOf('01 02 12 09 31 30 2E 30 2E 30 2E 31 32 00 01 03 20 02 24 01'),
                   Copy(fo, 6+40, 20));
end;

procedure TTestLGXOverAPort.ChangingTheRouteOpensANewConnection;
var
  v:TArrayOfDouble;
  fo:BYTES;
begin
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [1,0,0,0]);
  FDrv.ReadNow('MyTag', 4, v);

  //a sessao fica; so' a conexao e' aberta de novo, pela rota nova
  //the session stays; only the connection is opened again, through the new route
  FDrv.RoutePath:='1,4';
  QueueForwardOpen($11223355);
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [2,0,0,0]);
  AssertEquals('leu', Ord(ioOk), Ord(FDrv.ReadNow('MyTag', 4, v)));

  AssertEquals('3 + fo, leitura', 5, FPort.WriteCount);
  fo:=ForwardOpenSent(3);
  AssertEquals('um forward open', $5B, fo[0]);
  AssertBytesEqual('a rota nova', BytesOf('01 04'), Copy(fo, 6+40, 2));
  AssertEquals('o valor novo', 2, v[0], 0);
end;

procedure TTestLGXOverAPort.AnEmptyRouteGoesStraightToTheMessageRouter;
var
  v:TArrayOfDouble;
  fo:BYTES;
begin
  FDrv.RoutePath:='';
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [42,0,0,0]);
  AssertEquals('leu', Ord(ioOk), Ord(FDrv.ReadNow('MyTag', 4, v)));

  fo:=ForwardOpenSent(1);
  AssertEquals('2 palavras', 2, fo[6+39]);
  AssertBytesEqual('so o roteador', BytesOf('20 02 24 01'), Copy(fo, 6+40, 4));
  AssertEquals('nada depois', 6+44, Length(fo));
end;

procedure TTestLGXOverAPort.AReplyOfTheOtherServiceIsNotAConnection;
var
  v:TArrayOfDouble;
begin
  //pediu $5B, veio a resposta de $54: nao e' a resposta deste pedido
  //asked $5B, got the reply of $54: it is not the reply to this request
  QueueRegSession($01020304);
  QueueForwardOpen($11223344, $d4);

  AssertTrue('nao leu', FDrv.ReadNow('MyTag', 4, v)<>ioOk);
  AssertEquals('sem conexao', 0, FDrv.ConnectionSize);
end;

//---- bits --------------------------------------------------------------------

//o CIP de um SendUnitData escrito (ver TheReadRequestCarriesTheServiceAndThePath)
//the CIP of a written SendUnitData (see TheReadRequestCarriesTheServiceAndThePath)
function UnitCIP(const aFrame:BYTES):BYTES;
begin
  Result:=Copy(aFrame, 46, Length(aFrame)-46);
end;

procedure TTestLGXOverAPort.AReadOfABitReadsTheIntegerAndTakesTheBit;
var
  v:TArrayOfDouble;
begin
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [$20,0,0,0]); //bit 5 ligado / bit 5 on

  AssertEquals('leu', Ord(ioOk), Ord(FDrv.ReadNow('MyTag.5', 1, v)));
  AssertEquals('um valor', 1, Length(v));
  AssertEquals('o bit', 1, v[0], 0);
  //pede-se MyTag, nao MyTag.5: $52, 4 palavras de caminho, 91 05 MyTag 00, 1 elemento
  //MyTag is asked, not MyTag.5: $52, 4 path words, 91 05 MyTag 00, 1 element
  AssertBytesEqual('o inteiro inteiro', BytesOf('52 04 91 05 4D 79 54 61 67 00 01 00'),
                   Copy(UnitCIP(FPort.WrittenFrame(2)), 0, 12));
end;

procedure TTestLGXOverAPort.AClearBitReadsAsZero;
var
  v:TArrayOfDouble;
begin
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [$DF,$FF,$FF,$FF]); //so' o 5 desligado / only 5 off

  AssertEquals('leu', Ord(ioOk), Ord(FDrv.ReadNow('MyTag.5', 1, v)));
  AssertEquals('desligado', 0, v[0], 0);
end;

function BoolArray(const aName:String; aBits:Word):TLGXTag;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.name:=aName;
  Result.aType:=$2000 or TAG_CIP_TYPE_BOOL; //uma dimensao / one dimension
  Result.elem_size:=4;
  Result.elem_count:=aBits;
  Result.num_dimensions:=1;
  Result.dimensions[0]:=aBits;
end;

procedure TTestLGXOverAPort.ABitOfABoolArrayReadsItsDWord;
var
  v:TArrayOfDouble;
begin
  QueueRegAndFO;
  FDrv.KnowsTag(BoolArray('Flags', 64));
  QueueReadReply(0, TAG_CIP_TYPE_DWORD, [$20,0,0,0]);

  AssertEquals('leu', Ord(ioOk), Ord(FDrv.ReadNow('Flags[37]', 1, v)));
  AssertEquals('o bit 37 e o 5 do segundo DWORD', 1, v[0], 0);
  //Flags[32]: 91 05 Flags 00 28 20
  AssertBytesEqual('o DWORD de 32 a 63', BytesOf('52 05 91 05 46 6C 61 67 73 00 28 20 01 00'),
                   Copy(UnitCIP(FPort.WrittenFrame(2)), 0, 14));
end;

procedure TTestLGXOverAPort.AWriteOfABitUsesReadModifyWrite;
begin
  //o tipo e' descoberto com uma leitura de zero elementos, depois o $4E
  //the type is discovered with a zero-element read, then the $4E
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_DINT, []);
  FPort.QueueResponse(FrameSendUnit(BytesOf('CE 00 00 00')));

  AssertEquals('escreveu', Ord(ioOk), Ord(FDrv.WriteNow('MyTag.5', [1])));
  AssertEquals('reg, fo, tipo, rmw', 4, FPort.WriteCount);
  //$4E, 4 palavras, MyTag, mascara de 4 bytes, OR so' o bit 5, AND tudo
  //$4E, 4 words, MyTag, 4-byte mask, OR only bit 5, AND everything
  AssertBytesEqual('o pedido', BytesOf('4E 04 91 05 4D 79 54 61 67 00 04 00 20 00 00 00 FF FF FF FF'),
                   UnitCIP(FPort.WrittenFrame(3)));
end;

procedure TTestLGXOverAPort.ClearingABitKeepsTheOthersInTheAndMask;
begin
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_DINT, []);
  FPort.QueueResponse(FrameSendUnit(BytesOf('CE 00 00 00')));

  AssertEquals('escreveu', Ord(ioOk), Ord(FDrv.WriteNow('MyTag.5', [0])));
  AssertBytesEqual('OR nada, AND sem o bit 5',
                   BytesOf('04 00 00 00 00 00 DF FF FF FF'),
                   Copy(UnitCIP(FPort.WrittenFrame(3)), 10, 10));
end;

procedure TTestLGXOverAPort.ABitOfAShortIntegerUsesAShortMask;
begin
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_INT, []);
  FPort.QueueResponse(FrameSendUnit(BytesOf('CE 00 00 00')));

  AssertEquals('escreveu', Ord(ioOk), Ord(FDrv.WriteNow('MyTag.15', [1])));
  AssertBytesEqual('mascara de 2 bytes', BytesOf('02 00 00 80 FF FF'),
                   Copy(UnitCIP(FPort.WrittenFrame(3)), 10, 6));
end;

procedure TTestLGXOverAPort.ABitOfABoolArrayIsWrittenOnItsDWord;
begin
  QueueRegAndFO;
  FDrv.KnowsTag(BoolArray('Flags', 64));
  QueueReadReply(0, TAG_CIP_TYPE_DWORD, []);
  FPort.QueueResponse(FrameSendUnit(BytesOf('CE 00 00 00')));

  AssertEquals('escreveu', Ord(ioOk), Ord(FDrv.WriteNow('Flags[37]', [1])));
  AssertBytesEqual('Flags[32], bit 5',
                   BytesOf('4E 05 91 05 46 6C 61 67 73 00 28 20 04 00 20 00 00 00 FF FF FF FF'),
                   UnitCIP(FPort.WrittenFrame(3)));
end;

procedure TTestLGXOverAPort.AWriteOfABoolElementLoadsTheTagListFirst;
begin
  //nada em cache: antes de decidir, o driver le a lista do CLP ($55), que diz
  //que Flags e' BOOL[64]; so' entao escreve com Read-Modify-Write
  //nothing cached: before deciding, the driver reads the PLC list ($55), which
  //says Flags is BOOL[64]; only then it writes with Read-Modify-Write
  QueueRegAndFO;
  //D5, status 0 | instancia 1 | tipo $20C1 | tamanho 4 | dimensoes 64,0,0 | "Flags"
  //D5, status 0 | instance 1 | type $20C1 | size 4 | dimensions 64,0,0 | "Flags"
  FPort.QueueResponse(FrameSendUnit(BytesOf(
    'D5 00 00 00  01 00 00 00  C1 20  04 00  40 00 00 00 00 00 00 00 00 00 00 00  05 00 46 6C 61 67 73')));
  QueueReadReply(0, TAG_CIP_TYPE_DWORD, []);
  FPort.QueueResponse(FrameSendUnit(BytesOf('CE 00 00 00')));

  AssertEquals('escreveu', Ord(ioOk), Ord(FDrv.WriteNow('Flags[37]', [1])));
  AssertEquals('a lista foi lida', $55, UnitCIP(FPort.WrittenFrame(2))[0]);
  AssertBytesEqual('Flags[32], bit 5',
                   BytesOf('4E 05 91 05 46 6C 61 67 73 00 28 20 04 00 20 00 00 00 FF FF FF FF'),
                   UnitCIP(FPort.LastWrittenFrame));
  AssertEquals('tudo consumido', 0, FPort.PendingResponses);
end;

procedure TTestLGXOverAPort.AWriteOfAnElementOfAKnownTagDoesNotLoadTheList;
var
  t:TLGXTag;
begin
  //Valores ja' e' conhecido (DINT[10]): nao e' array de BOOL e nao ha' o que carregar
  //Valores is already known (DINT[10]): not a BOOL array, nothing to load
  FillChar(t, SizeOf(t), 0);
  t.name:='Valores';
  t.aType:=$2000 or TAG_CIP_TYPE_DINT;
  t.elem_size:=4;
  t.elem_count:=10;
  t.num_dimensions:=1;
  QueueRegAndFO;
  FDrv.KnowsTag(t);
  QueueReadReply(0, TAG_CIP_TYPE_DINT, []);
  QueueWriteFragReply(0);

  AssertEquals('escreveu', Ord(ioOk), Ord(FDrv.WriteNow('Valores[3]', [7,0,0,0])));
  AssertEquals('reg, fo, tipo, escrita: nenhuma lista', 4, FPort.WriteCount);
  AssertEquals('escrita comum', $53, UnitCIP(FPort.LastWrittenFrame)[0]);
end;

procedure TTestLGXOverAPort.AReadModifyWriteErrorBecomesTheMappedResult;
begin
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_DINT, []);
  FPort.QueueResponse(FrameSendUnit(BytesOf('CE 00 08 00'))); //servico nao suportado / not supported

  AssertEquals(Ord(ioIllegalFunction), Ord(FDrv.WriteNow('MyTag.5', [1])));
end;

procedure TTestLGXOverAPort.ABitOfARealIsRefusedWithoutWriting;
begin
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_REAL, []);

  AssertEquals(Ord(ioIllegalRegAddress), Ord(FDrv.WriteNow('MyReal.3', [1])));
  AssertEquals('reg, fo, tipo: nada escrito', 3, FPort.WriteCount);
end;

procedure TTestLGXOverAPort.ABitBeyondTheIntegerIsRefusedWithoutWriting;
begin
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_SINT, []);

  AssertEquals(Ord(ioIllegalRegAddress), Ord(FDrv.WriteNow('MySint.8', [1])));
  AssertEquals('reg, fo, tipo: nada escrito', 3, FPort.WriteCount);
end;

//---- Instance ID -------------------------------------------------------------

function PLCTag(const aName:String; aType:Word; aID:LongInt; aDims:Byte = 0):TLGXTag;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.name:=aName;
  Result.aType:=aType;
  Result.elem_size:=4;
  Result.elem_count:=1;
  Result.num_dimensions:=aDims;
  Result.instance_id:=aID;
end;

procedure TTestLGXOverAPort.AKnownTagIsReadByItsInstanceID;
var
  v:TArrayOfDouble;
begin
  FDrv.UseInstanceIDs:=true;
  QueueRegAndFO;
  FDrv.KnowsTag(PLCTag('MyTag', TAG_CIP_TYPE_DINT, $1234));
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [42,0,0,0]);

  AssertEquals('leu', Ord(ioOk), Ord(FDrv.ReadNow('MyTag', 4, v)));
  AssertEquals('o valor', 42, v[0], 0);
  //20 6B (classe Symbol) 25 00 (instancia de 16 bits) 34 12
  //20 6B (Symbol class) 25 00 (16-bit instance) 34 12
  AssertBytesEqual('pelo ID', BytesOf('52 03 20 6B 25 00 34 12 01 00'),
                   Copy(UnitCIP(FPort.WrittenFrame(2)), 0, 10));
  AssertFalse('lista boa', FDrv.ReloadPending);
end;

procedure TTestLGXOverAPort.AnArrayElementKeepsItsIndexAfterTheID;
var
  v:TArrayOfDouble;
begin
  FDrv.UseInstanceIDs:=true;
  QueueRegAndFO;
  FDrv.KnowsTag(PLCTag('Arr', $2000 or TAG_CIP_TYPE_DINT, 7, 1));
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [1,0,0,0]);

  AssertEquals('leu', Ord(ioOk), Ord(FDrv.ReadNow('Arr[3]', 4, v)));
  AssertBytesEqual('ID e o indice', BytesOf('52 04 20 6B 25 00 07 00 28 03 01 00'),
                   Copy(UnitCIP(FPort.WrittenFrame(2)), 0, 12));
end;

procedure TTestLGXOverAPort.AMemberKeepsItsNameAfterTheID;
var
  v:TArrayOfDouble;
begin
  FDrv.UseInstanceIDs:=true;
  QueueRegAndFO;
  FDrv.KnowsTag(PLCTag('Motor', $8123, 9));
  QueueReadReply(0, TAG_CIP_TYPE_REAL, [0,0,$80,$3F]);

  AssertEquals('leu', Ord(ioOk), Ord(FDrv.ReadNow('Motor.Vel', 4, v)));
  AssertBytesEqual('ID e o membro', BytesOf('52 06 20 6B 25 00 09 00 91 03 56 65 6C 00 01 00'),
                   Copy(UnitCIP(FPort.WrittenFrame(2)), 0, 16));
  AssertFalse('membro: tipo nao conferido', FDrv.ReloadPending);
end;

procedure TTestLGXOverAPort.AProgramTagKeepsTheProgramSegment;
var
  v:TArrayOfDouble;
begin
  FDrv.UseInstanceIDs:=true;
  QueueRegAndFO;
  FDrv.KnowsTag(PLCTag('Program:Main.Cnt', TAG_CIP_TYPE_DINT, 5));
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [1,0,0,0]);

  AssertEquals('leu', Ord(ioOk), Ord(FDrv.ReadNow('Program:Main.Cnt', 4, v)));
  //91 0C "Program:Main" e o ID dentro do programa
  //91 0C "Program:Main" and the ID inside the program
  AssertBytesEqual('programa e ID',
    BytesOf('52 0A 91 0C 50 72 6F 67 72 61 6D 3A 4D 61 69 6E 20 6B 25 00 05 00 01 00'),
    Copy(UnitCIP(FPort.WrittenFrame(2)), 0, 24));
end;

procedure TTestLGXOverAPort.AnIDAbove65535UsesA32BitSegment;
var
  v:TArrayOfDouble;
begin
  FDrv.UseInstanceIDs:=true;
  QueueRegAndFO;
  FDrv.KnowsTag(PLCTag('MyTag', TAG_CIP_TYPE_DINT, $12345));
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [1,0,0,0]);

  FDrv.ReadNow('MyTag', 4, v);
  AssertBytesEqual('26 00 e 4 bytes', BytesOf('52 04 20 6B 26 00 45 23 01 00 01 00'),
                   Copy(UnitCIP(FPort.WrittenFrame(2)), 0, 12));
end;

procedure TTestLGXOverAPort.AnUnknownTagStaysByName;
var
  v:TArrayOfDouble;
begin
  FDrv.UseInstanceIDs:=true;
  QueueRegAndFO;
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [1,0,0,0]);

  FDrv.ReadNow('MyTag', 4, v);
  AssertBytesEqual('pelo nome', BytesOf('52 04 91 05 4D 79 54 61 67 00'),
                   Copy(UnitCIP(FPort.WrittenFrame(2)), 0, 10));
end;

procedure TTestLGXOverAPort.InstanceIDsAreOffByDefault;
var
  v:TArrayOfDouble;
begin
  AssertFalse('desligado', FDrv.UseInstanceIDs);
  QueueRegAndFO;
  FDrv.KnowsTag(PLCTag('MyTag', TAG_CIP_TYPE_DINT, $1234));
  QueueReadReply(0, TAG_CIP_TYPE_DINT, [1,0,0,0]);

  FDrv.ReadNow('MyTag', 4, v);
  AssertBytesEqual('pelo nome', BytesOf('52 04 91 05 4D 79 54 61 67 00'),
                   Copy(UnitCIP(FPort.WrittenFrame(2)), 0, 10));
end;

procedure TTestLGXOverAPort.WritesStayByName;
begin
  //um ID velho numa escrita gravaria em outro tag: escreve-se sempre pelo nome
  //a stale ID on a write would store into another tag: writes always go by name
  FDrv.UseInstanceIDs:=true;
  QueueRegAndFO;
  FDrv.KnowsTag(PLCTag('MyTag', TAG_CIP_TYPE_DINT, $1234));
  QueueWriteFragReply(0);

  AssertEquals('escreveu', Ord(ioOk), Ord(FDrv.WriteNow('MyTag', [42,0,0,0])));
  AssertBytesEqual('pelo nome', BytesOf('53 04 91 05 4D 79 54 61 67 00'),
                   Copy(UnitCIP(FPort.WrittenFrame(2)), 0, 10));
end;

procedure TTestLGXOverAPort.AnotherTypeInTheReplyMeansAStaleID;
var
  v:TArrayOfDouble;
begin
  //o ID de um DINT trouxe um REAL: o programa foi baixado e os IDs mudaram
  //a DINT's ID brought a REAL: the program was downloaded and the IDs changed
  FDrv.UseInstanceIDs:=true;
  QueueRegAndFO;
  FDrv.KnowsTag(PLCTag('MyTag', TAG_CIP_TYPE_DINT, $1234));
  QueueReadReply(0, TAG_CIP_TYPE_REAL, [0,0,$80,$3F]);

  AssertTrue('o valor nao e entregue', FDrv.ReadNow('MyTag', 4, v)<>ioOk);
  AssertTrue('a lista sera lida de novo', FDrv.ReloadPending);
end;

procedure TTestLGXOverAPort.APathErrorByIDMeansAStaleID;
var
  v:TArrayOfDouble;
begin
  FDrv.UseInstanceIDs:=true;
  QueueRegAndFO;
  FDrv.KnowsTag(PLCTag('MyTag', TAG_CIP_TYPE_DINT, $1234));
  QueueReadReply($05, 0, []);

  AssertEquals(Ord(ioObjectNotExists), Ord(FDrv.ReadNow('MyTag', 4, v)));
  AssertTrue('a lista sera lida de novo', FDrv.ReloadPending);
end;

procedure TTestLGXOverAPort.AnErrorByNameDoesNotReloadTheList;
var
  v:TArrayOfDouble;
begin
  //pelo nome, um tag inexistente e' so' um tag inexistente
  //by name, a missing tag is just a missing tag
  FDrv.UseInstanceIDs:=true;
  QueueRegAndFO;
  QueueReadReply($05, 0, []);

  AssertEquals(Ord(ioObjectNotExists), Ord(FDrv.ReadNow('MyTag', 4, v)));
  AssertFalse('nada a recarregar', FDrv.ReloadPending);
end;

{ TTestLGXBits }

procedure TTestLGXBits.ABitOfAnIntegerIsSplit;
var
  c:String;
  b:Integer;
begin
  AssertTrue(LGXSplitBitAddress('Tag.5', c, b));
  AssertEquals('Tag', c);
  AssertEquals(5, b);
  AssertTrue(LGXSplitBitAddress('Tag.63', c, b));
  AssertEquals(63, b);
end;

procedure TTestLGXBits.ABitOfAMemberOrElementIsSplit;
var
  c:String;
  b:Integer;
begin
  AssertTrue(LGXSplitBitAddress('Motor.Status.31', c, b));
  AssertEquals('Motor.Status', c);
  AssertTrue(LGXSplitBitAddress('Arr[3].7', c, b));
  AssertEquals('Arr[3]', c);
  AssertEquals(7, b);
  AssertTrue(LGXSplitBitAddress('Program:Main.Word.0', c, b));
  AssertEquals('Program:Main.Word', c);
end;

procedure TTestLGXBits.WhatIsNotABitIsNotSplit;
var
  c:String;
  b:Integer;
begin
  AssertFalse('sem ponto',       LGXSplitBitAddress('Tag', c, b));
  AssertFalse('membro',          LGXSplitBitAddress('Tag.Member', c, b));
  AssertFalse('acima de 63',     LGXSplitBitAddress('Tag.64', c, b));
  AssertFalse('tres digitos',    LGXSplitBitAddress('Tag.100', c, b));
  AssertFalse('ponto no fim',    LGXSplitBitAddress('Tag.', c, b));
  AssertFalse('sem tag',         LGXSplitBitAddress('.5', c, b));
  AssertFalse('dois pontos',     LGXSplitBitAddress('Tag..5', c, b));
  AssertFalse('numero',          LGXSplitBitAddress('1.5', c, b));
  AssertEquals('sem bit', -1, b);
end;

procedure TTestLGXBits.ABoolArrayElementPointsAtItsDWord;
var
  w:String;
  b:Integer;
begin
  AssertTrue(LGXBoolArrayElement('Flags[37]', w, b));
  AssertEquals('Flags[32]', w);
  AssertEquals(5, b);
  AssertTrue(LGXBoolArrayElement('Flags[0]', w, b));
  AssertEquals('Flags[0]', w);
  AssertEquals(0, b);
  AssertTrue(LGXBoolArrayElement('Udt.Flags[31]', w, b));
  AssertEquals('Udt.Flags[0]', w);
  AssertEquals(31, b);
end;

procedure TTestLGXBits.WhatIsNotOneIndexIsNotABoolElement;
var
  w:String;
  b:Integer;
begin
  AssertFalse('sem indice',   LGXBoolArrayElement('Flags', w, b));
  AssertFalse('dois indices', LGXBoolArrayElement('Flags[1,2]', w, b));
  AssertFalse('nao numero',   LGXBoolArrayElement('Flags[x]', w, b));
  AssertFalse('membro depois',LGXBoolArrayElement('Arr[1].M', w, b));
end;

function RMWPacket(aSize, aBit:Integer; aValue:Boolean):BYTES;
var
  r:TCIPReadModifyWriteReq;
begin
  r:=TCIPReadModifyWriteReq.Create;
  try
    r.RequestPath:='Ab';
    r.MaskSize:=aSize;
    r.SetBit(aBit, aValue);
    Result:=r.getPacket;
  finally
    r.Free;
  end;
end;

procedure TTestLGXBits.SettingABitOrsItIn;
begin
  //$4E, 2 palavras, 91 02 "Ab", tamanho 1, OR $08, AND $FF
  AssertBytesEqual('SINT bit 3', BytesOf('4E 02 91 02 41 62 01 00 08 FF'), RMWPacket(1, 3, true));
end;

procedure TTestLGXBits.ClearingABitAndsItOut;
begin
  AssertBytesEqual('INT bit 8', BytesOf('4E 02 91 02 41 62 02 00 00 00 FF FE'), RMWPacket(2, 8, false));
end;

procedure TTestLGXBits.TheTopBitOfALIntFitsTheMask;
begin
  AssertBytesEqual('LINT bit 63',
    BytesOf('4E 02 91 02 41 62 08 00 00 00 00 00 00 00 00 80 FF FF FF FF FF FF FF FF'),
    RMWPacket(8, 63, true));
  AssertBytesEqual('LINT bit 63 off',
    BytesOf('4E 02 91 02 41 62 08 00 00 00 00 00 00 00 00 00 FF FF FF FF FF FF FF 7F'),
    RMWPacket(8, 63, false));
end;

procedure TTestLGXBits.ABitOutsideTheMaskRaises;
var
  raised:Boolean;
begin
  raised:=false;
  try
    RMWPacket(2, 16, true);
  except
    raised:=true;
  end;
  AssertTrue('bit 16 de um INT', raised);
end;

{ TTestLGXRoute }

function TTestLGXRoute.Route(const aRoute:String):BYTES;
begin
  AssertTrue('a rota "'+aRoute+'" e valida', LGXEncodeRoutePath(aRoute, Result));
end;

procedure TTestLGXRoute.AnEmptyRouteIsAnEmptyPath;
begin
  AssertEquals(0, Length(Route('')));
  AssertEquals(0, Length(Route('  ')));
end;

procedure TTestLGXRoute.BackplaneSlotZero;
begin
  AssertBytesEqual('1,0', BytesOf('01 00'), Route('1,0'));
  AssertBytesEqual('1,3', BytesOf('01 03'), Route('1,3'));
end;

procedure TTestLGXRoute.SpacesAreIgnored;
begin
  AssertBytesEqual('1, 3', BytesOf('01 03'), Route(' 1 , 3 '));
end;

procedure TTestLGXRoute.AnIPAddressIsAnExtendedLink;
begin
  // $12: porta 2 com o bit de link estendido; 12 caracteres, ja par
  // $12: port 2 with the extended link bit; 12 characters, already even
  AssertBytesEqual('2,192.168.1.10',
    BytesOf('12 0C 31 39 32 2E 31 36 38 2E 31 2E 31 30'), Route('2,192.168.1.10'));
end;

procedure TTestLGXRoute.AnOddExtendedLinkIsPadded;
begin
  //"10.0.0.1" tem 8 caracteres: 2+8 = 10, par; "10.0.0.12" tem 9: 2+9 = 11, enche
  //"10.0.0.1" has 8 characters: 2+8 = 10, even; "10.0.0.12" has 9: 2+9 = 11, padded
  AssertBytesEqual('par',   BytesOf('12 08 31 30 2E 30 2E 30 2E 31'), Route('2,10.0.0.1'));
  AssertBytesEqual('impar', BytesOf('12 09 31 30 2E 30 2E 30 2E 31 32 00'), Route('2,10.0.0.12'));
end;

procedure TTestLGXRoute.AMultiHopRouteIsConcatenated;
begin
  AssertBytesEqual('1,2,2,10.0.0.1,1,0',
    BytesOf('01 02 12 08 31 30 2E 30 2E 30 2E 31 01 00'), Route('1,2,2,10.0.0.1,1,0'));
end;

procedure TTestLGXRoute.APortFromFifteenOnIsExtended;
begin
  // $0F e a porta em WORD; 4 bytes, par / $0F and the port as WORD; 4 bytes, even
  AssertBytesEqual('18,1', BytesOf('0F 12 00 01'), Route('18,1'));
  //link estendido numa porta estendida: $1F, tamanho, porta, ASCII
  //extended link on an extended port: $1F, size, port, ASCII
  AssertBytesEqual('18,1.2.3.4', BytesOf('1F 07 12 00 31 2E 32 2E 33 2E 34 00'), Route('18,1.2.3.4'));
end;

procedure TTestLGXRoute.ALinkAbove255IsExtended;
begin
  AssertBytesEqual('1,300', BytesOf('11 03 33 30 30 00'), Route('1,300'));
end;

procedure TTestLGXRoute.InvalidRoutesAreRefused;
var
  b:BYTES;
begin
  AssertFalse('so a porta',       LGXEncodeRoutePath('1', b));
  AssertFalse('endereco vazio',   LGXEncodeRoutePath('1,', b));
  AssertFalse('porta nao numero', LGXEncodeRoutePath('x,0', b));
  AssertFalse('porta zero',       LGXEncodeRoutePath('0,1', b));
  AssertFalse('porta grande',     LGXEncodeRoutePath('70000,1', b));
  AssertFalse('itens impares',    LGXEncodeRoutePath('1,0,2', b));
  AssertFalse('endereco longo',   LGXEncodeRoutePath('2,'+StringOfChar('a',256), b));
end;

procedure TTestLGXRoute.TheDriverStartsOnSlotZeroWithLarge;
var
  d:TLGXDriver;
begin
  d:=TLGXDriver.Create(nil);
  try
    AssertEquals('rota', '1,0', d.RoutePath);
    AssertTrue('large', d.LargeForwardOpen);
    AssertEquals('sem conexao', 0, d.ConnectionSize);
  finally
    d.Free;
  end;
end;

procedure TTestLGXRoute.AnInvalidRoutePropertyRaisesAndKeepsTheOldOne;
var
  d:TLGXDriver;
  raised:Boolean;
begin
  d:=TLGXDriver.Create(nil);
  try
    d.RoutePath:='1, 2';
    AssertEquals('normalizada', '1,2', d.RoutePath);
    raised:=false;
    try
      d.RoutePath:='1,2,3';
    except
      raised:=true;
    end;
    AssertTrue('levantou', raised);
    AssertEquals('ficou a anterior', '1,2', d.RoutePath);
  finally
    d.Free;
  end;
end;

//---- ListTags ----------------------------------------------------------------

function LGXEntry(const aName:String; aType:Word; aElemSize:Integer = 4; aElemCount:Word = 1;
  aDims:Byte = 0):TLGXTag;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.name:=aName;
  Result.aType:=aType;
  Result.elem_size:=aElemSize;
  Result.elem_count:=aElemCount;
  Result.num_dimensions:=aDims;
end;

procedure TTestLGXDriver.ListTagsReadsThePLCThroughBrowseTagList;
var
  drv:TLGXDriver;
  tags:TPLCTagInfoArray;
begin
  drv:=TLGXDriver.Create(nil);
  try
    AssertTrue('Rockwell can list its tags', drv.SupportsListTags);
    //no port: nothing can be read
    AssertTrue('without a port it cannot', drv.ListTags(tags)=ioCommError);
    AssertEquals('and the list is empty', 0, Length(tags));
  finally
    drv.Free;
  end;
end;

procedure TTestLGXDriver.ASimpleTagIsAScalarWithItsTagType;
var
  l:TLGXTagInfoArray;
  r:TPLCTagInfoArray;
begin
  SetLength(l, 1);
  l[0]:=LGXEntry('Contador', TAG_CIP_TYPE_DINT);
  r:=LGXTagListToTagInfos(l);
  AssertEquals('one entry', 1, Length(r));
  AssertTrue('scalar', r[0].Kind=tkScalar);
  AssertTrue('DINT is a long int', r[0].TagType=pttLongInt);
  AssertEquals('path', 'Contador', r[0].Path);
  AssertEquals('name', 'Contador', r[0].Name);
  AssertEquals('top level', '', r[0].ParentPath);
  AssertEquals('type name', 'DINT', r[0].NativeType);
  AssertEquals('four bytes', 4, r[0].SizeInBytes);
  AssertFalse('little-endian: no swap', r[0].SwapBytes);
end;

procedure TTestLGXDriver.AnArrayIsOneEntryWithItsElementCount;
var
  l:TLGXTagInfoArray;
  r:TPLCTagInfoArray;
begin
  SetLength(l, 1);
  l[0]:=LGXEntry('Receita', TAG_CIP_TYPE_REAL, 4, 10, 1);
  r:=LGXTagListToTagInfos(l);
  AssertTrue('array', r[0].Kind=tkArray);
  AssertTrue('of floats', r[0].TagType=pttFloat);
  AssertEquals('ten elements', 10, r[0].ElementCount);
  AssertEquals('forty bytes', 40, r[0].SizeInBytes);
end;

procedure TTestLGXDriver.ABoolArrayIsNotSupported;
var
  l:TLGXTagInfoArray;
  r:TPLCTagInfoArray;
begin
  SetLength(l, 1);
  l[0]:=LGXEntry('Bits', TAG_CIP_TYPE_BOOL, 1, 32, 1);
  r:=LGXTagListToTagInfos(l);
  AssertTrue('the driver does not unpack the bits', r[0].Kind=tkUnsupported);
end;

procedure TTestLGXDriver.AStringIsOneEntryOnItsDataMember;
var
  l:TLGXTagInfoArray;
  r:TPLCTagInfoArray;
begin
  SetLength(l, 3);
  l[0]:=LGXEntry('Nome', TYPE_IS_STRUCT or $0FCE, 88);
  l[1]:=LGXEntry('Nome.LEN', TAG_CIP_TYPE_DINT);
  l[2]:=LGXEntry('Nome.DATA', TAG_CIP_TYPE_SINT, 1, 82, 1);
  r:=LGXTagListToTagInfos(l);
  AssertEquals('LEN and DATA are not tags of their own', 1, Length(r));
  AssertTrue('string', r[0].Kind=tkString);
  AssertEquals('the TPLCString reads DATA', 'Nome.DATA', r[0].Path);
  AssertEquals('name', 'Nome', r[0].Name);
  AssertEquals('81 characters', 81, r[0].ElementCount);
  AssertEquals('type name', 'STRING', r[0].NativeType);
end;

procedure TTestLGXDriver.AStructureAndItsMembersAreListedSeparately;
var
  l:TLGXTagInfoArray;
  r:TPLCTagInfoArray;
begin
  SetLength(l, 3);
  l[0]:=LGXEntry('Tanque', TYPE_IS_STRUCT or $0123, 12);
  l[1]:=LGXEntry('Tanque.nivel', TAG_CIP_TYPE_REAL);
  l[2]:=LGXEntry('Tanque.bomba', TAG_CIP_TYPE_DINT);
  r:=LGXTagListToTagInfos(l);
  AssertEquals('three entries', 3, Length(r));
  AssertTrue('the UDT', r[0].Kind=tkStructure);
  AssertEquals('twelve bytes', 12, r[0].SizeInBytes);
  AssertTrue('its member', r[1].Kind=tkScalar);
  AssertEquals('member path', 'Tanque.nivel', r[1].Path);
  AssertEquals('member name', 'nivel', r[1].Name);
  AssertEquals('member parent', 'Tanque', r[1].ParentPath);
end;

procedure TTestLGXDriver.AProgramTagCarriesItsProgramInTheGroup;
var
  l:TLGXTagInfoArray;
  r:TPLCTagInfoArray;
begin
  SetLength(l, 2);
  l[0]:=LGXEntry('Program:Main.Contador', TAG_CIP_TYPE_DINT);
  l[1]:=LGXEntry('Global', TAG_CIP_TYPE_DINT);
  r:=LGXTagListToTagInfos(l);
  AssertEquals('program', 'Program:Main', r[0].Group);
  AssertEquals('name', 'Contador', r[0].Name);
  AssertEquals('top level inside the program', '', r[0].ParentPath);
  AssertEquals('path is the whole name', 'Program:Main.Contador', r[0].Path);
  AssertEquals('a controller tag has no group', '', r[1].Group);
end;

procedure TTestLGXDriver.ArrayElementsAndSystemTypesAreLeftOut;
var
  l:TLGXTagInfoArray;
  r:TPLCTagInfoArray;
begin
  SetLength(l, 3);
  l[0]:=LGXEntry('Tabela', TAG_CIP_TYPE_DINT, 4, 3, 1);
  l[1]:=LGXEntry('Tabela[1]', TAG_CIP_TYPE_DINT);
  l[2]:=LGXEntry('__interno', TAG_CIP_TYPE_DINT or TYPE_IS_SYSTEM);
  r:=LGXTagListToTagInfos(l);
  AssertEquals('only the array', 1, Length(r));
  AssertEquals('Tabela', 'Tabela', r[0].Path);
end;

procedure TTestLGXDriver.AnUnknownTypeIsUnsupported;
var
  l:TLGXTagInfoArray;
  r:TPLCTagInfoArray;
begin
  SetLength(l, 1);
  l[0]:=LGXEntry('Estranho', $00FF);
  r:=LGXTagListToTagInfos(l);
  AssertTrue('no numeric equivalent', r[0].Kind=tkUnsupported);
end;

initialization
  RegisterTest(TTestLGXDriver);
  RegisterTest(TTestLGXOverAPort);
  RegisterTest(TTestLGXRoute);
  RegisterTest(TTestLGXBits);

end.
