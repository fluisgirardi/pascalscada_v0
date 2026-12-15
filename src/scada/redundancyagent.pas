{$i ../common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(O agente de redundancia de um driver: elege o mestre do grupo e
            faz o papel de mestre ou de seguidor.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Mestre: aceita os seguidores; cada tag de um seguidor vira um tag sombra
  (um clone, feito pelas propriedades publicadas) registrado no driver, para
  que o driver o leia como leria um tag seu. Tags iguais de varios seguidores
  dividem a mesma sombra. Uma thread pega os valores das sombras e manda a
  cada seguidor o que mudou (e, sem mudanca, um valor por UpdateTime).
  Escritas e leituras sincronas dos seguidores sao feitas pelo driver do
  mestre e respondidas.

  Seguidor: assina cada tag registrado no driver e guarda o ultimo valor que
  chegou; o driver entrega esse valor aos tags. Escritas e leituras viram
  pedidos ao mestre. Se o mestre some, o seguidor tenta virar o mestre (ou
  achar o novo); uma escrita em andamento nunca e' repetida.
}
{$ELSE}
{:
  @abstract(The redundancy agent of a driver: elects the group's master and
            plays the master or the follower.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Master: accepts the followers; each tag of a follower becomes a shadow tag
  (a clone, made through the published properties) registered in the driver,
  so that the driver reads it the way it reads a tag of its own. Equal tags of
  several followers share one shadow. A thread takes the values of the
  shadows and sends each follower what changed (and, with no change, one value
  per UpdateTime). Writes and synchronous reads of the followers are done by
  the master's driver and answered.

  Follower: subscribes every tag registered in the driver and keeps the last
  value that arrived; the driver hands that value to the tags. Writes and
  reads become requests to the master. If the master goes away the follower
  tries to become the master (or to find the new one); a write in progress is
  never repeated.
}
{$ENDIF}
unit redundancyagent;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

uses
  Classes, SysUtils, syncobjs, Generics.Collections, Tag, ProtocolTypes,
  ProtocolDriver, redundancytypes;

type
  TRedundancyAgent = class;

  { TFollowerSub }

  //: A tag of this (follower) driver and the last value the master sent for it.
  TFollowerSub = class
  public
    Tag:TTag;
    SubId:LongWord;
    TagClass:String;
    Props:TStringList;
    HasValue:Boolean;
    Pending:Boolean;  //arrived and not handed over to the tag yet
    Values:TArrayOfDouble;
    LastResult:TProtocolIOResult;
    Stamp:QWord;
    ReadsOK, ReadFaults:Cardinal;
    constructor Create;
    destructor Destroy; override;
  end;

  { TPendingRequest }

  TPendingRequest = class
  public
    Done:TEvent;
    Result:TProtocolIOResult;
    Results:array of TProtocolIOResult;
    Values:TArrayOfDouble;
    constructor Create;
    destructor Destroy; override;
  end;

  { TShadow }

  //: Master: a clone of a follower tag, registered in the driver; shared by equal subscriptions.
  TShadow = class
  public
    Key:String;
    Tag:TTag;
    Rec:TTagRec;
    RefCount:LongInt;
    Values:TArrayOfDouble;
    LastResult:TProtocolIOResult;
    Stamp:QWord;
    ReadsOK, ReadFaults:Cardinal;
    Seq:QWord;  //bumped when the value or the result changes
  end;

  { TPeerSub }

  TPeerSub = class
  public
    Shadow:TShadow;
    SentSeq, SentStamp, SentAt:QWord;
  end;

  { TMasterPeer }

  //: Master: one follower connected to it.
  TMasterPeer = class
  private
    FAgent:TRedundancyAgent;
    FChannel:TRedundancyChannel;
    FWelcomed:Boolean;
    FDetached:Boolean;  //the agent dropped it; guarded by the agent's master lock
    FNonce:TBytes;      //the challenge sent to this follower
    FPreferred:Boolean; //it wants to be the master (rmPreferMaster)
    FWelcomedAt:QWord;
    FSubs:specialize TObjectDictionary<LongWord, TPeerSub>;
    procedure HandleFrame(Sender:TRedundancyChannel; const Frame:TBytes);
    procedure HandleClosed(Sender:TObject);
    procedure Hello(var r:TRedundancyFrameReader);
    procedure Subscribe(var r:TRedundancyFrameReader);
    procedure Unsubscribe(SubId:LongWord);
    procedure DoWrite(var r:TRedundancyFrameReader);
    procedure DoMultiWrite(var r:TRedundancyFrameReader);
    procedure DoRead(var r:TRedundancyFrameReader);
  public
    constructor Create(aAgent:TRedundancyAgent; aChannel:TRedundancyChannel);
    destructor Destroy; override;
  end;

  TAgentState = (asIdle, asElecting, asMaster, asFollower);

  { TRedundancyAgentThread }

  TRedundancyAgentThread = class(TThread)
  private
    FAgent:TRedundancyAgent;
  protected
    procedure Execute; override;
  public
    constructor Create(aAgent:TRedundancyAgent);
  end;

  { TRedundancyAgent }

  TRedundancyAgent = class(TRedundancyDriverHooks)
  private
    FDriver:TProtocolDriver;
    FThread:TRedundancyAgentThread;
    FWake:TEvent;
    FState:TAgentState;   //only the agent thread writes it
    FShutDown:Boolean;

    //settings, guarded by FCfgLock
    FCfgLock:TCriticalSection;
    FCfgChanged:Boolean;
    FMode:TRedundancyMode;
    FGroup:String;
    FTransport:TRedundancyTransport;
    FRequestTimeout, FRetryInterval, FPreemptDelay:Cardinal;
    FSecret:String;
    FHoldOffUntil:QWord;   //no TryListen before it (a handover is in progress); FFollowLock
    //what the current role was elected with
    FActiveGroup:String;
    FActiveTransport:TRedundancyTransport;
    FActiveSecret:String;

    //follower side, guarded by FFollowLock
    FFollowLock:TCriticalSection;
    FSubsByTag:specialize TDictionary<Pointer, TFollowerSub>;
    FSubsById:specialize TObjectDictionary<LongWord, TFollowerSub>;
    FPending:specialize TDictionary<LongWord, TPendingRequest>;
    FChannel:TRedundancyChannel;
    FLinkUp:Boolean;
    FNextSubId, FNextReqId:LongWord;
    FWelcome:TEvent;
    FChallenge:TEvent;
    FMasterNonce:TBytes;
    FMasterProof:TBytes;
    FRejected:Boolean;
    FRejectReason:String;

    //master side, guarded by FMasterLock
    FMasterLock:TCriticalSection;
    FListener:TRedundancyListener;
    FPeers:TList;
    FShadows:specialize TObjectDictionary<String, TShadow>;
    FShadowOwner:TComponent;
    FPushInterval:Cardinal;
    FLastDeviceState:LongInt; //what the followers were told last (-1: nothing yet); agent thread
    procedure PushDeviceState;

    procedure Run;
    procedure ApplySettings;
    procedure Elect;
    procedure LeaveRole;
  private
    //the group this agent told its transport it is in (Join/Part); agent thread
    FJoinedTransport:TRedundancyTransport;
    FJoinedGroup:String;
    FJoinedCanMaster:Boolean;
    procedure UpdateJoin(Transport:TRedundancyTransport; const Group:String; Mode:TRedundancyMode);
    procedure PartJoined;
    procedure LeaveMaster;
    procedure LeaveFollower(const Why:String);
    function  ConnectAsFollower(Transport:TRedundancyTransport; const Group:String):Boolean;
    procedure CheckHandover;
    function  HoldOffTime:Cardinal;
    function  Proof(Kind:Char; const First, Second:TBytes; const Group:String):TBytes;
    procedure BecomeMaster(aListener:TRedundancyListener);
    procedure SetDriverRole(Role:TRedundancyRole);
    procedure Log(const Msg:String);

    //follower
    procedure FollowerFrame(Sender:TRedundancyChannel; const Frame:TBytes);
    procedure FollowerClosed(Sender:TObject);
    function  SendSubscribe(Sub:TFollowerSub):Boolean;
    function  NewRequest(out Id:LongWord):TPendingRequest;
    function  Request(Id:LongWord; Req:TPendingRequest; const Frame:TBytes):TProtocolIOResult;
    procedure FailPending;

    //master
    procedure AcceptPeer(Channel:TRedundancyChannel);
    procedure DropClosedPeers;
    procedure PushValues;
    function  AcquireShadow(const TagClass:String; Props:TStrings):TShadow;
    procedure ReleaseShadow(Shadow:TShadow);
  public
    constructor Create(aDriver:TProtocolDriver);
    destructor Destroy; override;
    {$IFDEF PORTUGUES}
    //: Le de novo a configuracao (Driver.Redundancy) e, se mudou, refaz a eleicao.
    {$ELSE}
    //: Reads the settings (Driver.Redundancy) again and, if they changed, elects again.
    {$ENDIF}
    procedure SettingsChanged;
    //: Leaves the role and stops the thread; the driver goes standalone.
    procedure Shutdown;
    {$IFDEF PORTUGUES}
    {:
    O transporte vai ser destruido: para a thread, deixa o papel e sai do grupo,
    antes de retornar. SettingsChanged a inicia de novo.
    }
    {$ELSE}
    {:
    The transport is about to be destroyed: stops the thread, leaves the role
    and parts from the group before returning. SettingsChanged starts it again.
    }
    {$ENDIF}
    procedure DetachTransport;

    procedure TagRegistered(TagObj:TTag); override;
    procedure TagUnregistered(TagObj:TTag); override;
    function  IsShadowTag(TagObj:TTag):Boolean; override;
    function  FollowerGetValue(TagObj:TTag; var Values:TScanReadRec; LastDelivered:QWord):Boolean; override;
    function  FollowerWrite(const TagRec:TTagRec; const Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult; override;
    procedure FollowerMultiWrite(var Writes:TMultiWriteArray; Sync:Boolean); override;
    function  FollowerRead(const TagRec:TTagRec; out Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult; override;

    //: Master: how many shadow tags (distinct subscriptions) it has. For the tests.
    function  ShadowCount:LongInt;
    //: Master: how many followers are connected. For the tests.
    function  PeerCount:LongInt;
  end;

{$IFDEF PORTUGUES}
{:
Le as propriedades publicadas simples (numeros, textos, enumerados,
conjuntos) do tag que definem o que ele le: as que se podem escrever, menos
nome, GUID, driver, contadores e eventos.
}
{$ELSE}
{:
Reads the simple published properties (numbers, strings, enumerations, sets)
of the tag that define what it reads: the writable ones, except name, GUID,
driver, counters and events.
}
{$ENDIF}
procedure ReadTagConfig(Tag:TTag; Props:TStrings);
{$IFDEF PORTUGUES}
//: Cria um tag da classe TagClass com as propriedades Props (sem driver).
{$ELSE}
//: Creates a tag of class TagClass with the properties Props (no driver).
{$ENDIF}
function  CreateTagFromConfig(Owner:TComponent; const TagClass:String; Props:TStrings):TTag;
{$IFDEF PORTUGUES}
//: Registra uma classe de tag que os seguidores podem assinar (as do PascalSCADA ja' estao).
{$ELSE}
//: Registers a tag class the followers may subscribe (PascalSCADA's are already in).
{$ENDIF}
procedure RegisterRedundancyTagClass(aClass:TComponentClass);

implementation

uses TypInfo, Math, PLCTag, PLCTagNumber, PLCBlock, PLCStruct, PLCString, pscadalog,
  redundancylocaltransport, redundancyauth;

type
  TProtocolDriverAccess = class(TProtocolDriver);
  TPLCTagAccess = class(TPLCTag);
  TComponentAccess = class(TComponent);

const
  MaxItemsPerFrame = 512;
  NoMasterResult = ioGatewayUnavailable;

var
  TagClassesLock:TCriticalSection;
  TagClasses:TList;

procedure RegisterRedundancyTagClass(aClass:TComponentClass);
begin
  TagClassesLock.Enter;
  try
    if TagClasses.IndexOf(aClass)<0 then
      TagClasses.Add(aClass);
  finally
    TagClassesLock.Leave;
  end;
end;

function FindTagClass(const Name:String):TComponentClass;
var
  i:LongInt;
begin
  Result:=nil;
  TagClassesLock.Enter;
  try
    for i:=0 to TagClasses.Count-1 do
      if SameText(TComponentClass(TagClasses[i]).ClassName, Name) then
        exit(TComponentClass(TagClasses[i]));
  finally
    TagClassesLock.Leave;
  end;
end;

function InvariantFormat:TFormatSettings;
begin
  Result:=DefaultFormatSettings;
  Result.DecimalSeparator:='.';
  Result.ThousandSeparator:=#0;
end;

function SkipProperty(const Name:String):Boolean;
const
  Skipped:array[0..10] of String = ('Name', 'Tag', 'TagGUID', 'ProtocolDriver',
    'CommReadErrors', 'CommReadsOK', 'CommWriteErrors', 'CommWritesOk',
    'RefreshTime', 'ClockMonotonicTimeStamp', 'CSVVariableName');
var
  s:String;
begin
  for s in Skipped do
    if SameText(s, Name) then exit(true);
  Result:=false;
end;

procedure ReadTagConfig(Tag:TTag; Props:TStrings);
var
  list:PPropList;
  n, i:LongInt;
  p:PPropInfo;
  v:String;
  fs:TFormatSettings;
begin
  Props.Clear;
  fs:=InvariantFormat;
  n:=GetPropList(Tag, list);
  try
    for i:=0 to n-1 do begin
      p:=list^[i];
      if (p^.SetProc=nil) or (p^.GetProc=nil) or SkipProperty(p^.Name) then continue;
      case p^.PropType^.Kind of
        tkInteger, tkChar, tkWChar:
          v:=IntToStr(GetOrdProp(Tag, p));
        tkInt64, tkQWord:
          v:=IntToStr(GetInt64Prop(Tag, p));
        tkEnumeration, tkBool:
          v:=GetEnumProp(Tag, p);
        tkSet:
          v:=GetSetProp(Tag, p, false);
        tkFloat:
          v:=FloatToStrF(GetFloatProp(Tag, p), ffGeneral, 17, 0, fs);
        tkSString, tkLString, tkAString, tkWString, tkUString:
          v:=GetStrProp(Tag, p);
      else
        continue;
      end;
      Props.Add(p^.Name+'='+v);
    end;
  finally
    FreeMem(list);
  end;
end;

function CreateTagFromConfig(Owner:TComponent; const TagClass:String; Props:TStrings):TTag;
var
  cls:TComponentClass;
  i:LongInt;
  p:PPropInfo;
  name, v:String;
  fs:TFormatSettings;
begin
  cls:=FindTagClass(TagClass);
  if cls=nil then
    raise Exception.CreateFmt('redundancy: the tag class %s is not registered', [TagClass]);
  if not cls.InheritsFrom(TTag) then
    raise Exception.CreateFmt('redundancy: %s is not a tag', [TagClass]);
  fs:=InvariantFormat;
  Result:=TTag(cls.Create(Owner));
  try
    //as if streamed: setters that check one property against another (MinValue/MaxValue)
    //accept any order while loading, and Loaded finishes the tag the usual way
    TComponentAccess(TComponent(Result)).Loading;
    for i:=0 to Props.Count-1 do begin
      name:=Props.Names[i];
      v:=Props.ValueFromIndex[i];
      if SkipProperty(name) then continue;
      p:=GetPropInfo(Result, name);
      if (p=nil) or (p^.SetProc=nil) then continue;
      case p^.PropType^.Kind of
        tkInteger, tkChar, tkWChar:
          SetOrdProp(Result, p, StrToInt64(v));
        tkInt64, tkQWord:
          SetInt64Prop(Result, p, StrToInt64(v));
        tkEnumeration, tkBool:
          SetEnumProp(Result, p, v);
        tkSet:
          SetSetProp(Result, p, v);
        tkFloat:
          SetFloatProp(Result, p, StrToFloat(v, fs));
        tkSString, tkLString, tkAString, tkWString, tkUString:
          SetStrProp(Result, p, v);
      end;
    end;
    TComponentAccess(TComponent(Result)).Loaded;
  except
    Result.Free;
    raise;
  end;
end;

function SameDoubles(const a, b:TArrayOfDouble):Boolean;
var
  i:LongInt;
begin
  if Length(a)<>Length(b) then exit(false);
  for i:=0 to High(a) do
    //bit compare: NaN equals NaN, -0 differs from 0, both are fine here
    if PQWord(@a[i])^<>PQWord(@b[i])^ then exit(false);
  Result:=true;
end;

{ TFollowerSub }

constructor TFollowerSub.Create;
begin
  inherited Create;
  Props:=TStringList.Create;
end;

destructor TFollowerSub.Destroy;
begin
  Props.Free;
  inherited Destroy;
end;

{ TPendingRequest }

constructor TPendingRequest.Create;
begin
  inherited Create;
  Done:=TEvent.Create(nil, true, false, '');
  Result:=ioNone;
end;

destructor TPendingRequest.Destroy;
begin
  Done.Free;
  inherited Destroy;
end;

{ TRedundancyAgentThread }

constructor TRedundancyAgentThread.Create(aAgent:TRedundancyAgent);
begin
  FAgent:=aAgent;
  inherited Create(false);
end;

procedure TRedundancyAgentThread.Execute;
begin
  while not Terminated do
    try
      FAgent.Run;
    except
      on E:Exception do begin
        FAgent.Log(Format('agent loop raised %s: %s', [E.ClassName, E.Message]));
        Sleep(100);
      end;
    end;
  FAgent.LeaveRole;
end;

{ TMasterPeer }

constructor TMasterPeer.Create(aAgent:TRedundancyAgent; aChannel:TRedundancyChannel);
begin
  inherited Create;
  FAgent:=aAgent;
  FChannel:=aChannel;
  FSubs:=specialize TObjectDictionary<LongWord, TPeerSub>.Create([doOwnsValues]);
  FChannel.OnFrame:=@HandleFrame;
  FChannel.OnClosed:=@HandleClosed;
end;

destructor TMasterPeer.Destroy;
begin
  FChannel.Free;  //waits for its thread
  FSubs.Free;
  inherited Destroy;
end;

procedure TMasterPeer.HandleClosed(Sender:TObject);
begin
  FAgent.FWake.SetEvent;  //the agent thread drops it
end;

procedure TMasterPeer.Hello(var r:TRedundancyFrameReader);
var
  w:TRedundancyFrameWriter;
  version:Word;
  cls, group, secret, why:String;
  flags:Byte;
  nonceF, proofF:TBytes;
begin
  version:=r.U16;
  cls:=r.Str;
  group:=r.Str;
  flags:=r.U8;
  nonceF:=r.Bin;
  proofF:=r.Bin;
  FAgent.FCfgLock.Enter;
  try
    secret:=FAgent.FSecret;
  finally
    FAgent.FCfgLock.Leave;
  end;

  why:='';
  if version<>RedundancyProtocolVersion then
    why:=Format('protocol version %d, the master speaks %d', [version, RedundancyProtocolVersion])
  else if not SameText(cls, FAgent.FDriver.ClassName) then
    why:=Format('the master is a %s, not a %s', [FAgent.FDriver.ClassName, cls])
  else if (secret<>'') and
          not RedundancySameBytes(proofF, FAgent.Proof('F', FNonce, nonceF, group)) then
    why:='wrong secret';
  if why<>'' then begin
    FAgent.Log('a follower was refused: '+why);
    w.Init(rmsgReject);
    w.Str(why);
    FChannel.Send(w.Frame);
    FChannel.Close;  //the reject goes out before the channel ends
    exit;
  end;

  FAgent.FMasterLock.Enter;
  try
    FWelcomed:=true;
    FPreferred:=(flags and rhfPreferMaster)<>0;
    FWelcomedAt:=GetTickCount64;
  finally
    FAgent.FMasterLock.Leave;
  end;
  w.Init(rmsgWelcome);
  w.U16(RedundancyProtocolVersion);
  if secret<>'' then
    w.Bin(FAgent.Proof('M', nonceF, FNonce, group))
  else
    w.Bin(nil);
  FChannel.Send(w.Frame);
  //a new follower learns at once whether the master reaches the device
  w.Init(rmsgDeviceState);
  w.U8(Ord(TProtocolDriverAccess(FAgent.FDriver).LocalDeviceConnected));
  FChannel.Send(w.Frame);
end;

procedure TMasterPeer.HandleFrame(Sender:TRedundancyChannel; const Frame:TBytes);
var
  r:TRedundancyFrameReader;
begin
  r.Init(Frame);
  try
    case r.MsgType of
      rmsgHello:         Hello(r);
      rmsgSubscribe:     Subscribe(r);
      rmsgUnsubscribe:   Unsubscribe(r.U32);
      rmsgWriteReq:      DoWrite(r);
      rmsgMultiWriteReq: DoMultiWrite(r);
      rmsgReadReq:       DoRead(r);
    end;
  except
    on E:Exception do
      FAgent.Log(Format('bad frame from a follower (%s: %s)', [E.ClassName, E.Message]));
  end;
end;

procedure TMasterPeer.Subscribe(var r:TRedundancyFrameReader);
var
  subId:LongWord;
  cls:String;
  props:TStringList;
  n, i:LongInt;
  sh:TShadow;
  ps:TPeerSub;
  w:TRedundancyFrameWriter;
  err:String;
begin
  subId:=r.U32;
  cls:=r.Str;
  props:=TStringList.Create;
  try
    n:=r.U16;
    for i:=1 to n do
      props.Add(r.Str);
    err:='';
    FAgent.FMasterLock.Enter;
    try
      if FDetached or not FWelcomed then exit;
      if FSubs.ContainsKey(subId) then
        Unsubscribe(subId);
      try
        sh:=FAgent.AcquireShadow(cls, props);
        ps:=TPeerSub.Create;
        ps.Shadow:=sh;
        FSubs.Add(subId, ps);
      except
        on E:Exception do
          err:=E.Message;
      end;
    finally
      FAgent.FMasterLock.Leave;
    end;
    if err<>'' then begin
      w.Init(rmsgSubscribeError);
      w.U32(subId);
      w.U8(Ord(ioTagError));
      w.Str(err);
      FChannel.Send(w.Frame);
    end else
      FAgent.FWake.SetEvent;  //the first value goes out at once
  finally
    props.Free;
  end;
end;

procedure TMasterPeer.Unsubscribe(SubId:LongWord);
var
  ps:TPeerSub;
begin
  FAgent.FMasterLock.Enter;
  try
    if not FSubs.TryGetValue(SubId, ps) then exit;
    FAgent.ReleaseShadow(ps.Shadow);
    FSubs.Remove(SubId);
  finally
    FAgent.FMasterLock.Leave;
  end;
end;

procedure TMasterPeer.DoWrite(var r:TRedundancyFrameReader);
var
  id:LongWord;
  sync:Boolean;
  tr:TTagRec;
  vals:TArrayOfDouble;
  res:TProtocolIOResult;
  w:TRedundancyFrameWriter;
begin
  id:=r.U32;
  sync:=r.U8<>0;
  tr:=r.TagRec;
  vals:=r.Doubles;
  if FWelcomed then
    res:=TProtocolDriverAccess(FAgent.FDriver).RedundancyWrite(tr, vals, sync)
  else
    res:=ioIllegalRequest;
  w.Init(rmsgWriteReply);
  w.U32(id);
  w.U8(Ord(res));
  FChannel.Send(w.Frame);
end;

procedure TMasterPeer.DoMultiWrite(var r:TRedundancyFrameReader);
var
  id:LongWord;
  sync:Boolean;
  n, i:LongInt;
  writes:TMultiWriteArray;
  w:TRedundancyFrameWriter;
begin
  id:=r.U32;
  sync:=r.U8<>0;
  n:=r.U32;
  SetLength(writes, n);
  for i:=0 to n-1 do begin
    writes[i].Tag:=r.TagRec;
    writes[i].Values:=r.Doubles;
    writes[i].Result:=ioNone;
  end;
  if FWelcomed then
    TProtocolDriverAccess(FAgent.FDriver).RedundancyMultiWrite(writes, sync)
  else
    for i:=0 to n-1 do writes[i].Result:=ioIllegalRequest;
  w.Init(rmsgMultiWriteReply);
  w.U32(id);
  w.U32(n);
  for i:=0 to n-1 do
    w.U8(Ord(writes[i].Result));
  FChannel.Send(w.Frame);
end;

procedure TMasterPeer.DoRead(var r:TRedundancyFrameReader);
var
  id:LongWord;
  sync:Boolean;
  tr:TTagRec;
  vals:TArrayOfDouble;
  res:TProtocolIOResult;
  w:TRedundancyFrameWriter;
begin
  id:=r.U32;
  sync:=r.U8<>0;
  tr:=r.TagRec;
  vals:=nil;
  if FWelcomed then
    res:=TProtocolDriverAccess(FAgent.FDriver).RedundancyRead(tr, vals, sync)
  else
    res:=ioIllegalRequest;
  w.Init(rmsgReadReply);
  w.U32(id);
  w.U8(Ord(res));
  w.Doubles(vals);
  FChannel.Send(w.Frame);
end;

{ TRedundancyAgent }

constructor TRedundancyAgent.Create(aDriver:TProtocolDriver);
begin
  inherited Create;
  FDriver:=aDriver;
  FWake:=TEvent.Create(nil, false, false, '');
  FWelcome:=TEvent.Create(nil, true, false, '');
  FChallenge:=TEvent.Create(nil, true, false, '');
  FCfgLock:=TCriticalSection.Create;
  FFollowLock:=TCriticalSection.Create;
  FMasterLock:=TCriticalSection.Create;
  FSubsByTag:=specialize TDictionary<Pointer, TFollowerSub>.Create;
  FSubsById:=specialize TObjectDictionary<LongWord, TFollowerSub>.Create([doOwnsValues]);
  FPending:=specialize TDictionary<LongWord, TPendingRequest>.Create;
  FPeers:=TList.Create;
  FShadows:=specialize TObjectDictionary<String, TShadow>.Create([doOwnsValues]);
  FShadowOwner:=TComponent.Create(nil);
  FPushInterval:=50;
  FState:=asIdle;
  FMode:=rmDisabled;
end;

destructor TRedundancyAgent.Destroy;
begin
  Shutdown;
  FShadowOwner.Free;
  FShadows.Free;
  FPeers.Free;
  FPending.Free;
  FSubsById.Free;
  FSubsByTag.Free;
  FMasterLock.Free;
  FFollowLock.Free;
  FCfgLock.Free;
  FWelcome.Free;
  FChallenge.Free;
  FWake.Free;
  inherited Destroy;
end;

procedure TRedundancyAgent.Log(const Msg:String);
begin
  if PSLogWants(lcConnection, llInfo) then
    PSLog(FDriver, lcConnection, llInfo, 'redundancy: '+Msg);
end;

procedure TRedundancyAgent.SettingsChanged;
var
  cfg:TDriverRedundancy;
begin
  cfg:=FDriver.Redundancy;
  FCfgLock.Enter;
  try
    FMode:=cfg.EffectiveMode;
    FGroup:=cfg.EffectiveGroup;
    FTransport:=cfg.Transport;
    if FTransport=nil then
      FTransport:=LocalRedundancyTransport;
    FSecret:=cfg.EffectiveSecret;
    FRequestTimeout:=cfg.RequestTimeout;
    FRetryInterval:=cfg.RetryInterval;
    FPreemptDelay:=cfg.PreemptDelay;
    if FRetryInterval<10 then FRetryInterval:=10;
    FCfgChanged:=true;
  finally
    FCfgLock.Leave;
  end;
  if (FThread=nil) and (FMode<>rmDisabled) and not FShutDown then
    FThread:=TRedundancyAgentThread.Create(Self);
  FWake.SetEvent;
end;

procedure TRedundancyAgent.Shutdown;
begin
  //once only: the driver calls it while its locks still exist, the destructor must not again
  if FShutDown then exit;
  FShutDown:=true;
  if FThread<>nil then begin
    FThread.Terminate;
    FWake.SetEvent;
    FThread.WaitFor;
    FreeAndNil(FThread);
  end;
  LeaveRole;
  PartJoined;
  FState:=asIdle;
  SetDriverRole(rrStandalone);
end;

procedure TRedundancyAgent.SetDriverRole(Role:TRedundancyRole);
begin
  TProtocolDriverAccess(FDriver).SetRedundancyRole(Role);
end;

procedure TRedundancyAgent.Run;
var
  changed:Boolean;
  ch:TRedundancyChannel;
begin
  FCfgLock.Enter;
  try
    changed:=FCfgChanged;
  finally
    FCfgLock.Leave;
  end;
  if changed then ApplySettings;

  case FState of
    asIdle:
      FWake.WaitFor(1000);
    asElecting: begin
      Elect;
      if FState=asElecting then
        FWake.WaitFor(FRetryInterval);
    end;
    asMaster: begin
      //the network gave the group to another host
      if (FListener<>nil) and FListener.Revoked then begin
        Log('the master role of '+FActiveGroup+' was given to another host');
        LeaveMaster;
        FState:=asElecting;
        SetDriverRole(rrElecting);
        exit;
      end;
      DropClosedPeers;
      PushDeviceState;
      PushValues;
      CheckHandover;
      if FState=asMaster then
        FWake.WaitFor(FPushInterval);
    end;
    asFollower: begin
      FFollowLock.Enter;
      try
        ch:=FChannel;
      finally
        FFollowLock.Leave;
      end;
      if (ch=nil) or ch.Closed then
        //straight to the election: no wait, the tags are without a source
        LeaveFollower('the master went away')
      else
        FWake.WaitFor(250);
    end;
  end;
end;

procedure TRedundancyAgent.ApplySettings;
var
  mode:TRedundancyMode;
  group, secret:String;
  transport:TRedundancyTransport;
begin
  FCfgLock.Enter;
  try
    mode:=FMode;
    group:=FGroup;
    transport:=FTransport;
    secret:=FSecret;
    FCfgChanged:=false;
  finally
    FCfgLock.Leave;
  end;

  if (FState in [asMaster, asFollower]) and
     ((mode=rmDisabled) or (group<>FActiveGroup) or (transport<>FActiveTransport) or
      (secret<>FActiveSecret) or
      ((mode=rmFollowerOnly) and (FState=asMaster))) then begin
    Log('settings changed, leaving the role');
    LeaveRole;
  end;

  if mode=rmDisabled then begin
    PartJoined;
    FState:=asIdle;
    SetDriverRole(rrStandalone);
  end else begin
    //a follower stays a candidate of the network while it follows (preemption)
    UpdateJoin(transport, group, mode);
  end;
  if (mode<>rmDisabled) and (FState=asIdle) then begin
    FState:=asElecting;
    SetDriverRole(rrElecting);
  end;
end;

procedure TRedundancyAgent.UpdateJoin(Transport:TRedundancyTransport; const Group:String; Mode:TRedundancyMode);
var
  canMaster:Boolean;
begin
  canMaster:=Mode in [rmAuto, rmPreferMaster];
  if (Transport=FJoinedTransport) and (Group=FJoinedGroup) and (canMaster=FJoinedCanMaster) then exit;
  PartJoined;
  FJoinedTransport:=Transport;
  FJoinedGroup:=Group;
  FJoinedCanMaster:=canMaster;
  if Transport<>nil then
    Transport.Join(Group, canMaster);
end;

procedure TRedundancyAgent.PartJoined;
begin
  if FJoinedTransport<>nil then
    FJoinedTransport.Part(FJoinedGroup, FJoinedCanMaster);
  FJoinedTransport:=nil;
  FJoinedGroup:='';
end;

procedure TRedundancyAgent.DetachTransport;
begin
  if FThread<>nil then begin
    FThread.Terminate;
    FWake.SetEvent;
    FThread.WaitFor;
    FreeAndNil(FThread);
  end;
  LeaveRole;
  PartJoined;
  FActiveTransport:=nil;
  FState:=asIdle;
  SetDriverRole(rrElecting);
  FCfgLock.Enter;
  try
    FTransport:=nil;
    FCfgChanged:=true;
  finally
    FCfgLock.Leave;
  end;
end;

procedure TRedundancyAgent.Elect;
var
  mode:TRedundancyMode;
  group, secret:String;
  transport:TRedundancyTransport;
  l:TRedundancyListener;
  holdOff:Boolean;
begin
  FCfgLock.Enter;
  try
    mode:=FMode;
    group:=FGroup;
    transport:=FTransport;
    secret:=FSecret;
  finally
    FCfgLock.Leave;
  end;
  FFollowLock.Enter;
  try
    holdOff:=GetTickCount64<FHoldOffUntil;
  finally
    FFollowLock.Leave;
  end;
  FActiveGroup:=group;
  FActiveTransport:=transport;
  FActiveSecret:=secret;
  UpdateJoin(transport, group, mode);

  //during a handover only the chosen one takes the group; the others look for it
  if (mode<>rmFollowerOnly) and not holdOff then begin
    l:=transport.TryListen(group, @AcceptPeer, secret<>'');
    if l<>nil then begin
      BecomeMaster(l);
      exit;
    end;
  end;

  ConnectAsFollower(transport, group);
end;

function TRedundancyAgent.HoldOffTime:Cardinal;
begin
  Result:=10*FRetryInterval;
  if Result<1000 then Result:=1000;
end;

function TRedundancyAgent.Proof(Kind:Char; const First, Second:TBytes; const Group:String):TBytes;
var
  data, g:TBytes;
  secret:String;
begin
  FCfgLock.Enter;
  try
    secret:=FSecret;
  finally
    FCfgLock.Leave;
  end;
  g:=RedundancyBytes(Group);
  SetLength(data, 1+Length(First)+Length(Second)+Length(g));
  data[0]:=Ord(Kind);
  if Length(First)>0 then Move(First[0], data[1], Length(First));
  if Length(Second)>0 then Move(Second[0], data[1+Length(First)], Length(Second));
  if Length(g)>0 then Move(g[0], data[1+Length(First)+Length(Second)], Length(g));
  Result:=RedundancyHMAC(RedundancyBytes(secret), data);
end;

procedure TRedundancyAgent.CheckHandover;
var
  mode:TRedundancyMode;
  delay:Cardinal;
  i:LongInt;
  peer, chosen:TMasterPeer;
  now:QWord;
  w:TRedundancyFrameWriter;
begin
  FCfgLock.Enter;
  try
    mode:=FMode;
    delay:=FPreemptDelay;
  finally
    FCfgLock.Leave;
  end;
  //a master that prefers the role itself keeps it
  if mode=rmPreferMaster then exit;

  now:=GetTickCount64;
  chosen:=nil;
  FMasterLock.Enter;
  try
    for i:=0 to FPeers.Count-1 do begin
      peer:=TMasterPeer(FPeers[i]);
      if peer.FDetached or (not peer.FWelcomed) or (not peer.FPreferred) or peer.FChannel.Closed then continue;
      if now-peer.FWelcomedAt>=delay then begin
        chosen:=peer;
        break;
      end;
    end;
    if chosen=nil then exit;
    //everybody is told; the chosen one takes the group, the others wait for it
    for i:=0 to FPeers.Count-1 do begin
      peer:=TMasterPeer(FPeers[i]);
      if peer.FDetached or (not peer.FWelcomed) then continue;
      w.Init(rmsgHandover);
      w.U8(Ord(peer=chosen));
      peer.FChannel.Send(w.Frame);
    end;
  finally
    FMasterLock.Leave;
  end;

  Log('handing the master role over to a follower that prefers it');
  LeaveMaster;
  FFollowLock.Enter;
  try
    FHoldOffUntil:=GetTickCount64+HoldOffTime;
  finally
    FFollowLock.Leave;
  end;
  FState:=asElecting;
  SetDriverRole(rrElecting);
end;

procedure TRedundancyAgent.LeaveRole;
begin
  case FState of
    asMaster:   LeaveMaster;
    asFollower: LeaveFollower('leaving the group');
  end;
  if FState in [asMaster, asFollower] then
    FState:=asElecting;
end;

////////////////////////////////////////////////////////////////////////////////
// master
////////////////////////////////////////////////////////////////////////////////

procedure TRedundancyAgent.PushDeviceState;
var
  st, i:LongInt;
  peer:TMasterPeer;
  w:TRedundancyFrameWriter;
begin
  st:=Ord(TProtocolDriverAccess(FDriver).LocalDeviceConnected);
  if st=FLastDeviceState then exit;
  FLastDeviceState:=st;
  FMasterLock.Enter;
  try
    for i:=0 to FPeers.Count-1 do begin
      peer:=TMasterPeer(FPeers[i]);
      if peer.FDetached or (not peer.FWelcomed) or peer.FChannel.Closed then continue;
      w.Init(rmsgDeviceState);
      w.U8(st);
      peer.FChannel.Send(w.Frame);
    end;
  finally
    FMasterLock.Leave;
  end;
end;

procedure TRedundancyAgent.BecomeMaster(aListener:TRedundancyListener);
var
  sub:TFollowerSub;
begin
  FLastDeviceState:=-1;
  TProtocolDriverAccess(FDriver).SetMasterDeviceConnected(false);
  FMasterLock.Enter;
  try
    FListener:=aListener;
  finally
    FMasterLock.Leave;
  end;
  //what the old master sent is not ours to hand out any more: the driver reads now
  FFollowLock.Enter;
  try
    for sub in FSubsById.Values do
      sub.HasValue:=false;
  finally
    FFollowLock.Leave;
  end;
  FState:=asMaster;
  SetDriverRole(rrMaster);
  Log('this driver is the master of '+FActiveGroup);
end;

procedure TRedundancyAgent.AcceptPeer(Channel:TRedundancyChannel);
var
  peer:TMasterPeer;
  w:TRedundancyFrameWriter;
begin
  peer:=TMasterPeer.Create(Self, Channel);
  peer.FNonce:=RedundancyNonce;
  FMasterLock.Enter;
  try
    FPeers.Add(peer);
  finally
    FMasterLock.Leave;
  end;
  Channel.Start;
  //the first frame: the follower answers it in its Hello
  w.Init(rmsgChallenge);
  w.U16(RedundancyProtocolVersion);
  w.Bin(peer.FNonce);
  Channel.Send(w.Frame);
end;

procedure TRedundancyAgent.LeaveMaster;
var
  l:TRedundancyListener;
  dead:TList;
  i:LongInt;
  peer:TMasterPeer;
  ps:TPeerSub;
  sh:TShadow;
begin
  //the listener first, and with no lock: closing it may wait for a follower being accepted
  FMasterLock.Enter;
  try
    l:=FListener;
    FListener:=nil;
  finally
    FMasterLock.Leave;
  end;
  if l<>nil then begin
    l.Close;
    l.Free;
  end;

  dead:=TList.Create;
  try
    FMasterLock.Enter;
    try
      for i:=0 to FPeers.Count-1 do begin
        peer:=TMasterPeer(FPeers[i]);
        peer.FDetached:=true;
        for ps in peer.FSubs.Values do
          ReleaseShadow(ps.Shadow);
        peer.FSubs.Clear;
        dead.Add(peer);
      end;
      FPeers.Clear;
      //whatever is left (nothing, normally) goes too
      for sh in FShadows.Values do begin
        FDriver.RemoveTag(sh.Tag);
        sh.Tag.Free;
      end;
      FShadows.Clear;
    finally
      FMasterLock.Leave;
    end;
    //freeing a peer waits for its channel thread, which may be waiting for the lock
    for i:=0 to dead.Count-1 do begin
      TMasterPeer(dead[i]).FChannel.Close;
      TMasterPeer(dead[i]).Free;
    end;
  finally
    dead.Free;
  end;
  Log('left the master role of '+FActiveGroup);
end;

procedure TRedundancyAgent.DropClosedPeers;
var
  dead:TList;
  i:LongInt;
  peer:TMasterPeer;
  ps:TPeerSub;
begin
  dead:=nil;
  FMasterLock.Enter;
  try
    for i:=FPeers.Count-1 downto 0 do begin
      peer:=TMasterPeer(FPeers[i]);
      if not peer.FChannel.Closed then continue;
      peer.FDetached:=true;
      for ps in peer.FSubs.Values do
        ReleaseShadow(ps.Shadow);
      peer.FSubs.Clear;
      FPeers.Delete(i);
      if dead=nil then dead:=TList.Create;
      dead.Add(peer);
    end;
  finally
    FMasterLock.Leave;
  end;
  if dead=nil then exit;
  try
    for i:=0 to dead.Count-1 do
      TMasterPeer(dead[i]).Free;
  finally
    dead.Free;
  end;
end;

function TRedundancyAgent.AcquireShadow(const TagClass:String; Props:TStrings):TShadow;
var
  key:String;
  t:TTag;
begin
  key:=TagClass+#1+Props.Text;
  if FShadows.TryGetValue(key, Result) then begin
    inc(Result.RefCount);
    exit;
  end;

  t:=CreateTagFromConfig(FShadowOwner, TagClass, Props);
  try
    if not (t is TPLCTag) then
      raise Exception.CreateFmt('redundancy: %s cannot be scanned by a driver', [TagClass]);
    //a follower only subscribes what its driver scans
    TPLCTagAccess(t).AutoRead:=true;
    TPLCTagAccess(t).ProtocolDriver:=FDriver;
    if not FDriver.IsMyTag(t) then
      raise Exception.Create('redundancy: the driver did not take the tag');
  except
    t.Free;
    raise;
  end;

  Result:=TShadow.Create;
  Result.Key:=key;
  Result.Tag:=t;
  Result.RefCount:=1;
  (t as IScanableTagInterface).BuildTagRec(Result.Rec, 0, 0);
  Result.Rec.CallBack:=nil;
  Result.LastResult:=ioNone;
  FShadows.Add(key, Result);
end;

procedure TRedundancyAgent.ReleaseShadow(Shadow:TShadow);
begin
  dec(Shadow.RefCount);
  if Shadow.RefCount>0 then exit;
  FDriver.RemoveTag(Shadow.Tag);
  Shadow.Tag.Free;
  FShadows.Remove(Shadow.Key);  //frees Shadow
end;

procedure TRedundancyAgent.PushValues;
var
  list:array of TShadow;
  recs:array of TTagRec;
  vals:array of TScanReadRec;
  ids:array of LongWord;
  outs:array of TShadow;
  n, i, j, cnt, first, last, minUpd:LongInt;
  sh:TShadow;
  peer:TMasterPeer;
  pair:specialize TPair<LongWord, TPeerSub>;
  ps:TPeerSub;
  now, age:QWord;
  w:TRedundancyFrameWriter;
begin
  FMasterLock.Enter;
  try
    n:=FShadows.Count;
    if n=0 then begin
      FPushInterval:=50;
      exit;
    end;
    SetLength(list, n);
    i:=0;
    for sh in FShadows.Values do begin
      list[i]:=sh;
      inc(i);
    end;
    SetLength(recs, n);
    SetLength(vals, n);
    minUpd:=High(LongInt);
    for i:=0 to n-1 do begin
      recs[i]:=list[i].Rec;
      //on change (0): the device tells each change, the followers want them as quickly
      if recs[i].UpdateTime=0 then begin
        if 50<minUpd then minUpd:=50;
      end else if recs[i].UpdateTime<minUpd then
        minUpd:=recs[i].UpdateTime;
    end;
    minUpd:=minUpd div 2;
    if minUpd<5 then minUpd:=5;
    if minUpd>250 then minUpd:=250;
    FPushInterval:=minUpd;

    TProtocolDriverAccess(FDriver).RedundancyGetValues(recs, vals);
    now:=GetTickCount64;

    for i:=0 to n-1 do begin
      sh:=list[i];
      if vals[i].ClkMonotonicTStamp>sh.Stamp then begin
        if (sh.Seq=0) or (vals[i].LastQueryResult<>sh.LastResult) or
           (not SameDoubles(vals[i].Values, sh.Values)) then
          inc(sh.Seq);
        sh.Values:=vals[i].Values;
        sh.LastResult:=vals[i].LastQueryResult;
        sh.Stamp:=vals[i].ClkMonotonicTStamp;
        sh.ReadsOK:=vals[i].ReadsOK;
        sh.ReadFaults:=vals[i].ReadFaults;
      end;
    end;

    for j:=0 to FPeers.Count-1 do begin
      peer:=TMasterPeer(FPeers[j]);
      if peer.FDetached or (not peer.FWelcomed) or peer.FChannel.Closed then continue;
      SetLength(ids, peer.FSubs.Count);
      SetLength(outs, peer.FSubs.Count);
      cnt:=0;
      for pair in peer.FSubs do begin
        ps:=pair.Value;
        sh:=ps.Shadow;
        if sh.Seq=0 then continue;  //nothing read yet
        if (sh.Seq<>ps.SentSeq) or
           ((sh.Stamp>ps.SentStamp) and (now-ps.SentAt>=QWord(Max(sh.Rec.UpdateTime, 1)))) then begin
          ids[cnt]:=pair.Key;
          outs[cnt]:=sh;
          inc(cnt);
          ps.SentSeq:=sh.Seq;
          ps.SentStamp:=sh.Stamp;
          ps.SentAt:=now;
        end;
      end;
      first:=0;
      while first<cnt do begin
        last:=first+MaxItemsPerFrame-1;
        if last>cnt-1 then last:=cnt-1;
        w.Init(rmsgValues);
        w.U32(last-first+1);
        for i:=first to last do begin
          sh:=outs[i];
          if now>=sh.Stamp then age:=now-sh.Stamp else age:=0;
          if age>High(LongWord) then age:=High(LongWord);
          w.U32(ids[i]);
          w.U8(Ord(sh.LastResult));
          w.U32(LongWord(age));
          w.U32(sh.ReadsOK);
          w.U32(sh.ReadFaults);
          w.Doubles(sh.Values);
        end;
        peer.FChannel.Send(w.Frame);
        first:=last+1;
      end;
    end;
  finally
    FMasterLock.Leave;
  end;
end;

function TRedundancyAgent.ShadowCount:LongInt;
begin
  FMasterLock.Enter;
  try
    Result:=FShadows.Count;
  finally
    FMasterLock.Leave;
  end;
end;

function TRedundancyAgent.PeerCount:LongInt;
begin
  FMasterLock.Enter;
  try
    Result:=FPeers.Count;
  finally
    FMasterLock.Leave;
  end;
end;

function TRedundancyAgent.IsShadowTag(TagObj:TTag):Boolean;
begin
  Result:=(TagObj<>nil) and (TagObj.Owner=FShadowOwner);
end;

////////////////////////////////////////////////////////////////////////////////
// follower
////////////////////////////////////////////////////////////////////////////////

function TRedundancyAgent.ConnectAsFollower(Transport:TRedundancyTransport; const Group:String):Boolean;
var
  ch:TRedundancyChannel;
  w:TRedundancyFrameWriter;
  sub:TFollowerSub;
  ok:Boolean;
  why, secret:String;
  mode:TRedundancyMode;
  nonceM, nonceF:TBytes;
begin
  Result:=false;
  FCfgLock.Enter;
  try
    secret:=FSecret;
    mode:=FMode;
  finally
    FCfgLock.Leave;
  end;
  ch:=Transport.Connect(Group, secret<>'');
  if ch=nil then exit;

  FWelcome.ResetEvent;
  FChallenge.ResetEvent;
  FFollowLock.Enter;
  try
    FRejected:=false;
    FRejectReason:='';
    FMasterNonce:=nil;
    FMasterProof:=nil;
    FChannel:=ch;
    FLinkUp:=false;
  finally
    FFollowLock.Leave;
  end;
  ch.OnFrame:=@FollowerFrame;
  ch.OnClosed:=@FollowerClosed;
  ch.Start;

  ok:=FChallenge.WaitFor(FRequestTimeout)=wrSignaled;
  if ok then begin
    FFollowLock.Enter;
    try
      nonceM:=FMasterNonce;
    finally
      FFollowLock.Leave;
    end;
    nonceF:=RedundancyNonce;
    w.Init(rmsgHello);
    w.U16(RedundancyProtocolVersion);
    w.Str(FDriver.ClassName);
    w.Str(Group);
    if mode=rmPreferMaster then w.U8(rhfPreferMaster) else w.U8(0);
    w.Bin(nonceF);
    if secret<>'' then w.Bin(Proof('F', nonceM, nonceF, Group)) else w.Bin(nil);
    ch.Send(w.Frame);
    ok:=FWelcome.WaitFor(FRequestTimeout)=wrSignaled;
  end;

  FFollowLock.Enter;
  try
    if FRejected then begin
      ok:=false;
      why:='the master refused this driver: '+FRejectReason;
    end else if not ok then
      why:='the master did not answer'
    else if ch.Closed then begin
      ok:=false;
      why:='the master closed the channel';
    end else if (secret<>'') and
                not RedundancySameBytes(FMasterProof, Proof('M', nonceF, nonceM, Group)) then begin
      //the one holding the group does not know the secret: not a master to follow
      ok:=false;
      why:='the master did not prove it knows the secret';
    end;
    if ok then begin
      FLinkUp:=true;
      for sub in FSubsById.Values do
        SendSubscribe(sub);
    end else
      FChannel:=nil;
  finally
    FFollowLock.Leave;
  end;

  if not ok then begin
    Log(why);
    ch.Close;
    ch.Free;
    exit;
  end;

  FState:=asFollower;
  SetDriverRole(rrFollower);
  Log('this driver follows the master of '+Group);
  Result:=true;
end;

procedure TRedundancyAgent.LeaveFollower(const Why:String);
var
  ch:TRedundancyChannel;
  sub:TFollowerSub;
  now:QWord;
begin
  now:=GetTickCount64;
  FFollowLock.Enter;
  try
    ch:=FChannel;
    FChannel:=nil;
    FLinkUp:=false;
    //the tags keep their values, with the error: their source is gone
    for sub in FSubsById.Values do begin
      sub.HasValue:=true;
      sub.Pending:=true;
      sub.LastResult:=NoMasterResult;
      if now>sub.Stamp then sub.Stamp:=now else inc(sub.Stamp);
    end;
    FailPending;
  finally
    FFollowLock.Leave;
  end;
  if ch<>nil then begin
    ch.Close;
    ch.Free;
  end;
  //no master: nobody known to reach the device
  TProtocolDriverAccess(FDriver).SetMasterDeviceConnected(false);
  FState:=asElecting;
  SetDriverRole(rrElecting);
  Log(Why);
end;

procedure TRedundancyAgent.FollowerClosed(Sender:TObject);
begin
  //a channel that ends during the handshake ends the wait for it at once
  FFollowLock.Enter;
  try
    if Sender=FChannel then begin
      FChallenge.SetEvent;
      FWelcome.SetEvent;
    end;
  finally
    FFollowLock.Leave;
  end;
  FWake.SetEvent;
end;

procedure TRedundancyAgent.FollowerFrame(Sender:TRedundancyChannel; const Frame:TBytes);
var
  r:TRedundancyFrameReader;
  n, i:LongInt;
  id:LongWord;
  res:TProtocolIOResult;
  ok, faults:LongWord;
  vals:TArrayOfDouble;
  sub:TFollowerSub;
  req:TPendingRequest;
  now:QWord;
  reason:String;
  devState:LongInt;
begin
  devState:=-1;
  r.Init(Frame);
  FFollowLock.Enter;
  try
    if Sender<>FChannel then exit;  //a channel already dropped
    try
      case r.MsgType of
        rmsgChallenge: begin
          if r.U16=RedundancyProtocolVersion then begin
            FMasterNonce:=r.Bin;
            FChallenge.SetEvent;
          end else begin
            FRejected:=true;
            FRejectReason:='another protocol version';
            FChallenge.SetEvent;
            FWelcome.SetEvent;
          end;
        end;
        rmsgWelcome: begin
          r.U16;
          FMasterProof:=r.Bin;
          FWelcome.SetEvent;
        end;
        rmsgDeviceState:
          devState:=r.U8;  //applied out of the lock: the port tells it to the application
        rmsgHandover: begin
          if r.U8=0 then
            //another follower takes over: wait for it instead of racing it
            FHoldOffUntil:=GetTickCount64+HoldOffTime
          else
            FHoldOffUntil:=0;
          FWake.SetEvent;
        end;
        rmsgReject: begin
          FRejected:=true;
          FRejectReason:=r.Str;
          FChallenge.SetEvent;
          FWelcome.SetEvent;
        end;
        rmsgValues: begin
          now:=GetTickCount64;
          n:=r.U32;
          for i:=1 to n do begin
            id:=r.U32;
            res:=TProtocolIOResult(r.U8);
            r.U32;  //age: the value is fresh for us when it arrives
            ok:=r.U32;
            faults:=r.U32;
            vals:=r.Doubles;
            if FSubsById.TryGetValue(id, sub) then begin
              sub.Values:=vals;
              sub.LastResult:=res;
              sub.ReadsOK:=ok;
              sub.ReadFaults:=faults;
              //always newer than what the tag has: the driver hands over only newer values
              if now>sub.Stamp then sub.Stamp:=now else inc(sub.Stamp);
              sub.HasValue:=true;
              sub.Pending:=true;
            end;
          end;
        end;
        rmsgSubscribeError: begin
          id:=r.U32;
          res:=TProtocolIOResult(r.U8);
          reason:=r.Str;
          if FSubsById.TryGetValue(id, sub) then begin
            sub.LastResult:=res;
            now:=GetTickCount64;
            if now>sub.Stamp then sub.Stamp:=now else inc(sub.Stamp);
            sub.HasValue:=true;
            sub.Pending:=true;
            Log(Format('the master refused the tag %s: %s', [sub.Tag.Name, reason]));
          end;
        end;
        rmsgWriteReply: begin
          id:=r.U32;
          res:=TProtocolIOResult(r.U8);
          if FPending.TryGetValue(id, req) then begin
            req.Result:=res;
            req.Done.SetEvent;
          end;
        end;
        rmsgMultiWriteReply: begin
          id:=r.U32;
          n:=r.U32;
          if FPending.TryGetValue(id, req) then begin
            for i:=0 to n-1 do begin
              res:=TProtocolIOResult(r.U8);
              if i<=High(req.Results) then req.Results[i]:=res;
            end;
            req.Result:=ioOk;
            req.Done.SetEvent;
          end;
        end;
        rmsgReadReply: begin
          id:=r.U32;
          res:=TProtocolIOResult(r.U8);
          vals:=r.Doubles;
          if FPending.TryGetValue(id, req) then begin
            req.Result:=res;
            req.Values:=vals;
            req.Done.SetEvent;
          end;
        end;
      end;
    except
      on E:Exception do
        Log(Format('bad frame from the master (%s: %s)', [E.ClassName, E.Message]));
    end;
  finally
    FFollowLock.Leave;
  end;
  if devState>=0 then
    TProtocolDriverAccess(FDriver).SetMasterDeviceConnected(devState<>0);
end;

function TRedundancyAgent.SendSubscribe(Sub:TFollowerSub):Boolean;
var
  w:TRedundancyFrameWriter;
  i:LongInt;
begin
  //called with FFollowLock held
  if (FChannel=nil) or not FLinkUp then exit(false);
  w.Init(rmsgSubscribe);
  w.U32(Sub.SubId);
  w.Str(Sub.TagClass);
  w.U16(Sub.Props.Count);
  for i:=0 to Sub.Props.Count-1 do
    w.Str(Sub.Props[i]);
  Result:=FChannel.Send(w.Frame);
end;

procedure TRedundancyAgent.TagRegistered(TagObj:TTag);
var
  sub:TFollowerSub;
begin
  if IsShadowTag(TagObj) then exit;
  //a class this program uses can be subscribed by the followers when this is the master
  RegisterRedundancyTagClass(TComponentClass(TagObj.ClassType));
  FFollowLock.Enter;
  try
    if FSubsByTag.ContainsKey(TagObj) then exit;
    sub:=TFollowerSub.Create;
    sub.Tag:=TagObj;
    inc(FNextSubId);
    sub.SubId:=FNextSubId;
    sub.TagClass:=TagObj.ClassName;
    ReadTagConfig(TagObj, sub.Props);
    FSubsByTag.Add(TagObj, sub);
    FSubsById.Add(sub.SubId, sub);
    if FLinkUp then
      SendSubscribe(sub);
  finally
    FFollowLock.Leave;
  end;
end;

procedure TRedundancyAgent.TagUnregistered(TagObj:TTag);
var
  sub:TFollowerSub;
  w:TRedundancyFrameWriter;
begin
  if IsShadowTag(TagObj) then exit;
  FFollowLock.Enter;
  try
    if not FSubsByTag.TryGetValue(TagObj, sub) then exit;
    FSubsByTag.Remove(TagObj);
    if FLinkUp and (FChannel<>nil) then begin
      w.Init(rmsgUnsubscribe);
      w.U32(sub.SubId);
      FChannel.Send(w.Frame);
    end;
    FSubsById.Remove(sub.SubId);  //frees sub
  finally
    FFollowLock.Leave;
  end;
end;

function TRedundancyAgent.FollowerGetValue(TagObj:TTag; var Values:TScanReadRec; LastDelivered:QWord):Boolean;
var
  sub:TFollowerSub;
begin
  FFollowLock.Enter;
  try
    if (not FSubsByTag.TryGetValue(TagObj, sub)) or (not sub.HasValue) then exit(false);
    Values.Values:=Copy(sub.Values, 0, Length(sub.Values));
    Values.LastQueryResult:=sub.LastResult;
    if sub.Pending then begin
      if sub.Stamp<=LastDelivered then sub.Stamp:=LastDelivered+1;
      sub.Pending:=false;
    end;
    Values.ClkMonotonicTStamp:=sub.Stamp;
    Values.ReadsOK:=sub.ReadsOK;
    Values.ReadFaults:=sub.ReadFaults;
    Result:=true;
  finally
    FFollowLock.Leave;
  end;
end;

procedure TRedundancyAgent.FailPending;
var
  req:TPendingRequest;
  i:LongInt;
begin
  //called with FFollowLock held
  for req in FPending.Values do begin
    req.Result:=NoMasterResult;
    for i:=0 to High(req.Results) do
      req.Results[i]:=NoMasterResult;
    req.Done.SetEvent;
  end;
  FPending.Clear;
end;

function TRedundancyAgent.NewRequest(out Id:LongWord):TPendingRequest;
begin
  //called with FFollowLock held
  inc(FNextReqId);
  if FNextReqId=0 then inc(FNextReqId);
  Id:=FNextReqId;
  Result:=TPendingRequest.Create;
  FPending.Add(Id, Result);
end;

function TRedundancyAgent.Request(Id:LongWord; Req:TPendingRequest; const Frame:TBytes):TProtocolIOResult;
var
  sent, done:Boolean;
begin
  //Req was registered by NewRequest; this sends it, waits and unregisters it (the caller frees it)
  FFollowLock.Enter;
  try
    sent:=FLinkUp and (FChannel<>nil) and FChannel.Send(Frame);
    if not sent then
      FPending.Remove(Id);
  finally
    FFollowLock.Leave;
  end;
  if not sent then exit(NoMasterResult);

  done:=Req.Done.WaitFor(FRequestTimeout)=wrSignaled;
  FFollowLock.Enter;
  try
    FPending.Remove(Id);
    //the answer may have come between the timeout and the lock
    if not done then
      done:=Req.Done.WaitFor(0)=wrSignaled;
  finally
    FFollowLock.Leave;
  end;
  if done then
    Result:=Req.Result
  else
    Result:=ioTimeOut;
end;

function TRedundancyAgent.FollowerWrite(const TagRec:TTagRec; const Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult;
var
  req:TPendingRequest;
  id:LongWord;
  w:TRedundancyFrameWriter;
begin
  FFollowLock.Enter;
  try
    if not FLinkUp then exit(NoMasterResult);
    req:=NewRequest(id);
  finally
    FFollowLock.Leave;
  end;
  try
    w.Init(rmsgWriteReq);
    w.U32(id);
    w.U8(Ord(Sync));
    w.TagRec(TagRec);
    w.Doubles(Values);
    Result:=Request(id, req, w.Frame);
  finally
    req.Free;
  end;
end;

procedure TRedundancyAgent.FollowerMultiWrite(var Writes:TMultiWriteArray; Sync:Boolean);
var
  req:TPendingRequest;
  id:LongWord;
  w:TRedundancyFrameWriter;
  i:LongInt;
  res:TProtocolIOResult;
begin
  FFollowLock.Enter;
  try
    if not FLinkUp then begin
      for i:=0 to High(Writes) do Writes[i].Result:=NoMasterResult;
      exit;
    end;
    req:=NewRequest(id);
    SetLength(req.Results, Length(Writes));
    for i:=0 to High(req.Results) do req.Results[i]:=NoMasterResult;
  finally
    FFollowLock.Leave;
  end;
  try
    w.Init(rmsgMultiWriteReq);
    w.U32(id);
    w.U8(Ord(Sync));
    w.U32(Length(Writes));
    for i:=0 to High(Writes) do begin
      w.TagRec(Writes[i].Tag);
      w.Doubles(Writes[i].Values);
    end;
    res:=Request(id, req, w.Frame);
    for i:=0 to High(Writes) do
      if res=ioOk then
        Writes[i].Result:=req.Results[i]
      else
        Writes[i].Result:=res;
  finally
    req.Free;
  end;
end;

function TRedundancyAgent.FollowerRead(const TagRec:TTagRec; out Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult;
var
  req:TPendingRequest;
  id:LongWord;
  w:TRedundancyFrameWriter;
begin
  Values:=nil;
  FFollowLock.Enter;
  try
    if not FLinkUp then exit(NoMasterResult);
    req:=NewRequest(id);
  finally
    FFollowLock.Leave;
  end;
  try
    w.Init(rmsgReadReq);
    w.U32(id);
    w.U8(Ord(Sync));
    w.TagRec(TagRec);
    Result:=Request(id, req, w.Frame);
    if Result<>ioTimeOut then
      Values:=req.Values;
  finally
    req.Free;
  end;
end;

initialization
  TagClassesLock:=TCriticalSection.Create;
  TagClasses:=TList.Create;
  RegisterRedundancyTagClass(TPLCTagNumber);
  RegisterRedundancyTagClass(TPLCBlock);
  RegisterRedundancyTagClass(TPLCStruct);
  RegisterRedundancyTagClass(TPLCString);

finalization
  FreeAndNil(TagClasses);
  FreeAndNil(TagClassesLock);
end.
