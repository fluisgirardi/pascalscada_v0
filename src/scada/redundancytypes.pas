{$i ../common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Tipos da redundancia dos drivers de protocolo: modos, papeis, a
            configuracao publicada no driver e o formato das mensagens.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Cada driver redundante pertence a um grupo. Dentro do grupo um so' driver e'
  o mestre: so' ele fala com o equipamento. Os outros sao seguidores: seus
  tags assinam os enderecos no mestre e recebem os valores lidos por ele; as
  escritas e leituras sincronas viram pedidos ao mestre.
}
{$ELSE}
{:
  @abstract(Types of the protocol driver redundancy: modes, roles, the
            configuration published by the driver and the message format.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Each redundant driver belongs to a group. Within the group only one driver
  is the master: only it talks to the device. The others are followers: their
  tags subscribe the addresses on the master and get the values it reads;
  writes and synchronous reads become requests to the master.
}
{$ENDIF}
unit redundancytypes;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

uses
  Classes, SysUtils, Tag, ProtocolTypes;

type
  {$IFDEF PORTUGUES}
  {:
  Como o driver participa do grupo redundante.
  @value rmDisabled Sem redundancia: o driver fala com o equipamento (padrao).
  @value rmAuto Quem chega primeiro e' o mestre; os outros seguem.
  @value rmPreferMaster Como rmAuto, mas este processo quer ser o mestre.
  @value rmFollowerOnly Nunca e' o mestre (processos de sessao, por exemplo).
  }
  {$ELSE}
  {:
  How the driver takes part in its redundant group.
  @value rmDisabled No redundancy: the driver talks to the device (default).
  @value rmAuto Whoever comes first is the master; the others follow.
  @value rmPreferMaster Like rmAuto, but this process wants to be the master.
  @value rmFollowerOnly Never the master (session processes, for instance).
  }
  {$ENDIF}
  TRedundancyMode = (rmDisabled, rmAuto, rmPreferMaster, rmFollowerOnly);

  {$IFDEF PORTUGUES}
  {:
  Papel atual do driver.
  @value rrStandalone Redundancia desligada.
  @value rrElecting Procurando o mestre do grupo; nao fala com o equipamento.
  @value rrMaster Fala com o equipamento e atende os seguidores.
  @value rrFollower Segue o mestre.
  }
  {$ELSE}
  {:
  Current role of the driver.
  @value rrStandalone Redundancy is off.
  @value rrElecting Looking for the group's master; does not talk to the device.
  @value rrMaster Talks to the device and serves the followers.
  @value rrFollower Follows the master.
  }
  {$ENDIF}
  TRedundancyRole = (rrStandalone, rrElecting, rrMaster, rrFollower);

  {$IFDEF PORTUGUES}
  {:
  O que o driver pede ao agente de redundancia. O driver chama estes metodos
  com os seus locks tomados (exceto as escritas e leituras): eles nao podem
  esperar por nada que precise dos locks do driver.
  }
  {$ELSE}
  {:
  What the driver asks of the redundancy agent. The driver calls these methods
  holding its locks (except writes and reads): they must not wait for anything
  that needs the driver's locks.
  }
  {$ENDIF}
  TRedundancyDriverHooks = class
  public
    //: A tag entered the driver's scan (after DoAddTag).
    procedure TagRegistered(TagObj:TTag); virtual; abstract;
    //: A tag left the driver's scan (after DoDelTag).
    procedure TagUnregistered(TagObj:TTag); virtual; abstract;
    //: A tag created by the agent itself (a subscription of a follower, on the master).
    function  IsShadowTag(TagObj:TTag):Boolean; virtual; abstract;
    {:
    Follower: the last value the master sent for the tag. False: nothing yet. A value (or an
    error) not handed over yet is stamped after LastDelivered, the stamp the tag already has:
    the tag stamps what it gets when it gets it, and a late hand-over of an older value must not
    hide what came after it.
    }
    function  FollowerGetValue(TagObj:TTag; var Values:TScanReadRec; LastDelivered:QWord):Boolean; virtual; abstract;
    //: Follower: a write done by the master.
    function  FollowerWrite(const TagRec:TTagRec; const Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult; virtual; abstract;
    //: Follower: a batch of writes done by the master; each item gets its result.
    procedure FollowerMultiWrite(var Writes:TMultiWriteArray; Sync:Boolean); virtual; abstract;
    //: Follower: a read done by the master.
    function  FollowerRead(const TagRec:TTagRec; out Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult; virtual; abstract;
  end;

  TRedundancyTransport = class;

  { TDriverRedundancy }

  {$IFDEF PORTUGUES}
  //: Configuracao da redundancia de um driver (propriedade Redundancy).
  {$ELSE}
  //: Redundancy settings of a driver (its Redundancy property).
  {$ENDIF}
  TDriverRedundancy = class(TPersistent)
  private
    FOwner:TComponent;
    FMode:TRedundancyMode;
    FGroup:String;
    FRequestTimeout:Cardinal;
    FRetryInterval:Cardinal;
    FPreemptDelay:Cardinal;
    FSharedSecret:String;
    FTransport:TRedundancyTransport;
    FOnChange:TNotifyEvent;
    FOnTransportGone:TNotifyEvent;
    procedure SetGroup(AValue:String);
    procedure SetMode(AValue:TRedundancyMode);
    procedure SetTransport(AValue:TRedundancyTransport);
    procedure SetSharedSecret(AValue:String);
    procedure Changed;
  protected
    function  GetOwner:TPersistent; override;
  public
    constructor Create(AOwner:TComponent);
    destructor Destroy; override;
    procedure Assign(Source:TPersistent); override;
    //: @exclude: the transport is being destroyed (called by it, on its thread).
    procedure TransportGone;
    {$IFDEF PORTUGUES}
    //: O modo em uso: Mode, trocado pela variavel de ambiente PASCALSCADA_REDUNDANCY se houver.
    {$ELSE}
    //: The mode in use: Mode, overridden by the PASCALSCADA_REDUNDANCY environment variable if set.
    {$ENDIF}
    function  EffectiveMode:TRedundancyMode;
    {$IFDEF PORTUGUES}
    //: O grupo em uso: Group ou, vazio, <executavel>/<dono>.<driver>.
    {$ELSE}
    //: The group in use: Group or, when empty, <executable>/<owner>.<driver>.
    {$ENDIF}
    function  EffectiveGroup:String;
    {$IFDEF PORTUGUES}
    //: O segredo em uso: a variavel de ambiente PASCALSCADA_REDUNDANCY_SECRET, se houver, ou SharedSecret.
    {$ELSE}
    //: The secret in use: the PASCALSCADA_REDUNDANCY_SECRET environment variable, if set, or SharedSecret.
    {$ENDIF}
    function  EffectiveSecret:String;
    {$IFDEF PORTUGUES}
    //: Transporte usado para eleger e falar com o mestre (nil: o padrao).
    {$ELSE}
    //: Transport used to elect and talk to the master (nil: the default one).
    {$ENDIF}
    property OnChange:TNotifyEvent read FOnChange write FOnChange;
    //: @exclude: the driver stops its agent here, synchronously.
    property OnTransportGone:TNotifyEvent read FOnTransportGone write FOnTransportGone;
  published
    property Mode:TRedundancyMode read FMode write SetMode default rmDisabled;
    property Group:String read FGroup write SetGroup;
    //: ms a follower waits for the master to answer a write or a read.
    property RequestTimeout:Cardinal read FRequestTimeout write FRequestTimeout default 5000;
    //: ms between two attempts to find (or become) the master.
    property RetryInterval:Cardinal read FRetryInterval write FRetryInterval default 200;
    {$IFDEF PORTUGUES}
    {:
    rmPreferMaster: por quanto tempo (ms) este driver segue o mestre antes de
    pedir para ele passar o papel (o tempo para o processo se estabilizar).
    }
    {$ELSE}
    {:
    rmPreferMaster: for how long (ms) this driver follows the master before
    asking it to hand the role over (time for the process to settle).
    }
    {$ENDIF}
    property PreemptDelay:Cardinal read FPreemptDelay write FPreemptDelay default 2000;
    {$IFDEF PORTUGUES}
    {:
    Segredo do grupo. Vazio: so' processos do mesmo usuario do sistema formam
    o grupo. Com segredo: mestre e seguidor provam um ao outro que o conhecem
    (HMAC-SHA256 sobre desafios aleatorios; o segredo nunca trafega) e
    processos de outros usuarios podem participar.
    }
    {$ELSE}
    {:
    Secret of the group. Empty: only processes of the same system user make
    the group. With a secret: master and follower prove to each other that
    they know it (HMAC-SHA256 over random challenges; the secret never goes
    on the wire) and processes of other users may take part.
    }
    {$ENDIF}
    property SharedSecret:String read FSharedSecret write SetSharedSecret;
    {$IFDEF PORTUGUES}
    {:
    Como o grupo se elege e se liga. Vazio: o transporte local (processos desta
    maquina). Um TRedundancyManager: redundancia entre maquinas, por
    prioridade de host.
    }
    {$ELSE}
    {:
    How the group elects and connects. Empty: the local transport (processes
    of this machine). A TRedundancyManager: redundancy between machines, by
    host priority.
    }
    {$ENDIF}
    property Transport:TRedundancyTransport read FTransport write SetTransport;
  end;

  //////////////////////////////////////////////////////////////////////////////
  // transport
  //////////////////////////////////////////////////////////////////////////////

  TRedundancyChannel = class;

  TRedundancyFrameEvent = procedure(Sender:TRedundancyChannel; const Frame:TBytes) of object;
  TRedundancyAcceptEvent = procedure(Channel:TRedundancyChannel) of object;

  {$IFDEF PORTUGUES}
  {:
  Um canal entre um seguidor e o mestre. Send pode ser chamado de qualquer
  thread e nao espera o outro lado. OnFrame e OnClosed sao chamados por uma
  thread do canal, depois de Start; OnClosed uma vez so'. Quem recebe esses
  eventos nao pode liberar o canal dentro deles.
  }
  {$ELSE}
  {:
  A channel between a follower and the master. Send may be called from any
  thread and does not wait for the other side. OnFrame and OnClosed are called
  by a thread of the channel, after Start; OnClosed only once. Whoever gets
  these events must not free the channel inside them.
  }
  {$ENDIF}
  TRedundancyChannel = class
  private
    FOnFrame:TRedundancyFrameEvent;
    FOnClosed:TNotifyEvent;
  public
    procedure Start; virtual; abstract;
    function  Send(const Frame:TBytes):Boolean; virtual; abstract;
    procedure Close; virtual; abstract;
    function  Closed:Boolean; virtual; abstract;
    property OnFrame:TRedundancyFrameEvent read FOnFrame write FOnFrame;
    property OnClosed:TNotifyEvent read FOnClosed write FOnClosed;
  end;

  {$IFDEF PORTUGUES}
  //: O lado do mestre: enquanto existir, o grupo e' dele.
  {$ELSE}
  //: The master's side: while it exists, the group is its.
  {$ENDIF}
  TRedundancyListener = class
  public
    procedure Close; virtual; abstract;
    {$IFDEF PORTUGUES}
    {:
    Verdadeiro quando o transporte tirou o papel de mestre deste listener (a
    eleicao em rede deu o grupo a outro host): o agente deixa o papel.
    }
    {$ELSE}
    {:
    True when the transport took the master role away from this listener (the
    network election gave the group to another host): the agent leaves the role.
    }
    {$ENDIF}
    function  Revoked:Boolean; virtual;
  end;

  {$IFDEF PORTUGUES}
  {:
  Elege o mestre e liga os seguidores a ele. TryListen e' atomico: um so'
  chamador por grupo consegue; o grupo e' liberado quando o listener fecha ou
  o processo morre. Os canais aceitos chegam por OnAccept (de outra thread) e
  ainda nao foram iniciados.
  }
  {$ELSE}
  {:
  Elects the master and connects the followers to it. TryListen is atomic:
  only one caller per group succeeds; the group is released when the listener
  closes or the process dies. Accepted channels arrive through OnAccept (from
  another thread) and have not been started yet.
  }
  {$ENDIF}
  TRedundancyTransport = class(TComponent)
  private
    FUsers:TList;  //of TDriverRedundancy pointing at this transport (main thread)
  protected
    {$IFDEF PORTUGUES}
    {:
    Tira este transporte de todos os drivers que o usam, esperando cada agente
    deixar o papel. Um transporte com recursos proprios chama isto no inicio do
    seu destrutor, antes de libera-los.
    }
    {$ELSE}
    {:
    Takes this transport away from every driver that uses it, waiting for each
    agent to leave its role. A transport with resources of its own calls this
    at the start of its destructor, before releasing them.
    }
    {$ENDIF}
    procedure DetachUsers;
  public
    destructor Destroy; override;
    //: @exclude (TDriverRedundancy)
    procedure AddUser(aUser:TDriverRedundancy);
    //: @exclude (TDriverRedundancy)
    procedure RemoveUser(aUser:TDriverRedundancy);
    {$IFDEF PORTUGUES}
    {:
    O agente de um driver entra no grupo (CanBeMaster: o modo deixa ser mestre)
    e sai dele (Part, com o mesmo CanBeMaster). Um transporte em rede usa isto para saber, mesmo quando o
    driver esta' seguindo, quais grupos tem candidato neste host. Padrao: nada.
    }
    {$ELSE}
    {:
    The agent of a driver joins the group (CanBeMaster: its mode allows it to be
    the master) and parts from it (Part, with the same CanBeMaster). A network transport uses this to know,
    even while the driver follows, which groups have a candidate on this host.
    Default: nothing.
    }
    {$ENDIF}
    procedure Join(const Group:String; CanBeMaster:Boolean); virtual;
    procedure Part(const Group:String; CanBeMaster:Boolean); virtual;
    {$IFDEF PORTUGUES}
    //: AllowOtherUsers: aceita seguidores de outros usuarios do sistema (so' com segredo).
    {$ELSE}
    //: AllowOtherUsers: accepts followers of other users of the system (only with a secret).
    {$ENDIF}
    function TryListen(const Group:String; OnAccept:TRedundancyAcceptEvent;
                       AllowOtherUsers:Boolean):TRedundancyListener; virtual; abstract;
    {$IFDEF PORTUGUES}
    //: AllowOtherUsers: aceita um mestre de outro usuario do sistema (so' com segredo).
    {$ELSE}
    //: AllowOtherUsers: accepts a master of another user of the system (only with a secret).
    {$ENDIF}
    function Connect(const Group:String; AllowOtherUsers:Boolean):TRedundancyChannel; virtual; abstract;
  end;

  //////////////////////////////////////////////////////////////////////////////
  // messages
  //////////////////////////////////////////////////////////////////////////////

const
  RedundancyProtocolVersion = 1;

  rmsgHello          = 1;  //follower -> master: u16 version, str driver class, str group
  rmsgWelcome        = 2;  //master -> follower: u16 version
  rmsgReject         = 3;  //master -> follower: str reason
  rmsgSubscribe      = 4;  //u32 sub id, str tag class, u16 n, n*(str name, str value)
  rmsgUnsubscribe    = 5;  //u32 sub id
  rmsgValues         = 6;  //u32 n, n*(u32 sub id, u8 result, u32 age ms, u32 reads ok, u32 read faults, doubles)
  rmsgWriteReq       = 7;  //u32 req id, u8 sync, tagrec, doubles
  rmsgWriteReply     = 8;  //u32 req id, u8 result
  rmsgMultiWriteReq  = 9;  //u32 req id, u8 sync, u32 n, n*(tagrec, doubles)
  rmsgMultiWriteReply= 10; //u32 req id, u32 n, n*u8 result
  rmsgReadReq        = 11; //u32 req id, u8 sync, tagrec
  rmsgReadReply      = 12; //u32 req id, u8 result, doubles
  rmsgSubscribeError = 13; //u32 sub id, u8 result, str reason
  rmsgChallenge      = 14; //master -> follower, first frame: u16 version, str nonce
  rmsgHandover       = 15; //master -> follower: u8 1 = you are the one taking over
  rmsgDeviceState    = 16; //master -> follower: u8 1 = the master is connected to the device

  //Hello flags
  rhfPreferMaster    = 1;

  //HMAC proofs: 'F'+master nonce+follower nonce+group (follower), 'M'+follower nonce+master nonce+group (master)

type
  ERedundancyFrame = class(Exception);

  { TRedundancyFrameWriter }

  //: Builds a frame: little endian integers, doubles as IEEE 754, strings as u32 length + bytes.
  TRedundancyFrameWriter = record
  private
    FData:TBytes;
    FLen:LongInt;
    procedure Need(n:LongInt);
  public
    procedure Init(MsgType:Byte);
    procedure U8(v:Byte);
    procedure U16(v:Word);
    procedure U32(v:LongWord);
    procedure I32(v:LongInt);
    procedure F64(v:Double);
    procedure Str(const v:AnsiString);
    procedure Bin(const v:TBytes);
    procedure Doubles(const v:TArrayOfDouble);
    procedure TagRec(const tr:TTagRec);
    function  Frame:TBytes;
  end;

  { TRedundancyFrameReader }

  //: Reads a frame written by TRedundancyFrameWriter; raises ERedundancyFrame when it is short.
  TRedundancyFrameReader = record
  private
    FData:TBytes;
    FPos:LongInt;
    procedure Need(n:LongInt);
  public
    procedure Init(const Frame:TBytes);
    function  MsgType:Byte;
    function  U8:Byte;
    function  U16:Word;
    function  U32:LongWord;
    function  I32:LongInt;
    function  F64:Double;
    function  Str:AnsiString;
    function  Bin:TBytes;
    function  Doubles:TArrayOfDouble;
    function  TagRec:TTagRec;
    function  AtEnd:Boolean;
  end;

const
  RedundancyEnvVar = 'PASCALSCADA_REDUNDANCY';
  RedundancySecretEnvVar = 'PASCALSCADA_REDUNDANCY_SECRET';

{$IFDEF PORTUGUES}
{:
Modo que troca o Mode de todos os drivers redundantes (os com Mode<>rmDisabled)
deste processo. rmDisabled: nao troca. O valor inicial vem da variavel de
ambiente PASCALSCADA_REDUNDANCY (auto, master, follower).
}
{$ELSE}
{:
Mode that replaces the Mode of every redundant driver (those with
Mode<>rmDisabled) of this process. rmDisabled: no replacement. The initial
value comes from the PASCALSCADA_REDUNDANCY environment variable (auto,
master, follower).
}
{$ENDIF}
var
  RedundancyModeOverride:TRedundancyMode = rmDisabled;

function RedundancyModeFromString(const S:String; out Mode:TRedundancyMode):Boolean;
function RedundancyRoleName(Role:TRedundancyRole):String;

implementation

function RedundancyModeFromString(const S:String; out Mode:TRedundancyMode):Boolean;
var
  v:String;
begin
  v:=LowerCase(Trim(S));
  Result:=true;
  if v='auto' then Mode:=rmAuto
  else if (v='master') or (v='prefermaster') then Mode:=rmPreferMaster
  else if (v='follower') or (v='followeronly') then Mode:=rmFollowerOnly
  else begin
    Mode:=rmDisabled;
    Result:=false;
  end;
end;

function RedundancyRoleName(Role:TRedundancyRole):String;
begin
  case Role of
    rrStandalone: Result:='standalone';
    rrElecting:   Result:='electing';
    rrMaster:     Result:='master';
    rrFollower:   Result:='follower';
  else
    Result:='?';
  end;
end;

{ TDriverRedundancy }

constructor TDriverRedundancy.Create(AOwner:TComponent);
begin
  inherited Create;
  FOwner:=AOwner;
  FMode:=rmDisabled;
  FRequestTimeout:=5000;
  FRetryInterval:=200;
  FPreemptDelay:=2000;
end;

function TDriverRedundancy.GetOwner:TPersistent;
begin
  Result:=FOwner;
end;

procedure TDriverRedundancy.Assign(Source:TPersistent);
begin
  if Source is TDriverRedundancy then begin
    FMode:=TDriverRedundancy(Source).FMode;
    FGroup:=TDriverRedundancy(Source).FGroup;
    FRequestTimeout:=TDriverRedundancy(Source).FRequestTimeout;
    FRetryInterval:=TDriverRedundancy(Source).FRetryInterval;
    FPreemptDelay:=TDriverRedundancy(Source).FPreemptDelay;
    FSharedSecret:=TDriverRedundancy(Source).FSharedSecret;
    if FTransport<>TDriverRedundancy(Source).FTransport then begin
      if FTransport<>nil then FTransport.RemoveUser(Self);
      FTransport:=TDriverRedundancy(Source).FTransport;
      if FTransport<>nil then FTransport.AddUser(Self);
    end;
    Changed;
  end else
    inherited Assign(Source);
end;

procedure TDriverRedundancy.Changed;
begin
  if Assigned(FOnChange) then FOnChange(Self);
end;

procedure TDriverRedundancy.SetMode(AValue:TRedundancyMode);
begin
  if FMode=AValue then exit;
  FMode:=AValue;
  Changed;
end;

procedure TDriverRedundancy.SetGroup(AValue:String);
begin
  if FGroup=AValue then exit;
  FGroup:=AValue;
  Changed;
end;

procedure TDriverRedundancy.SetSharedSecret(AValue:String);
begin
  if FSharedSecret=AValue then exit;
  FSharedSecret:=AValue;
  Changed;
end;

function TDriverRedundancy.EffectiveSecret:String;
begin
  Result:=GetEnvironmentVariable(RedundancySecretEnvVar);
  if Result='' then Result:=FSharedSecret;
end;

procedure TDriverRedundancy.SetTransport(AValue:TRedundancyTransport);
begin
  if FTransport=AValue then exit;
  if FTransport<>nil then FTransport.RemoveUser(Self);
  FTransport:=AValue;
  if FTransport<>nil then FTransport.AddUser(Self);
  Changed;
end;

destructor TDriverRedundancy.Destroy;
begin
  if FTransport<>nil then FTransport.RemoveUser(Self);
  FTransport:=nil;
  inherited Destroy;
end;

procedure TDriverRedundancy.TransportGone;
begin
  FTransport:=nil;
  //the driver stops its agent (it may be inside the transport) and starts it again on the
  //default transport
  if Assigned(FOnTransportGone) then FOnTransportGone(Self);
end;

{ TRedundancyListener }

function TRedundancyListener.Revoked:Boolean;
begin
  Result:=false;
end;

{ TRedundancyTransport }

destructor TRedundancyTransport.Destroy;
begin
  DetachUsers;
  FreeAndNil(FUsers);
  inherited Destroy;
end;

procedure TRedundancyTransport.AddUser(aUser:TDriverRedundancy);
begin
  if FUsers=nil then FUsers:=TList.Create;
  if FUsers.IndexOf(aUser)<0 then FUsers.Add(aUser);
end;

procedure TRedundancyTransport.RemoveUser(aUser:TDriverRedundancy);
begin
  if FUsers<>nil then FUsers.Remove(aUser);
end;

procedure TRedundancyTransport.DetachUsers;
var
  u:TDriverRedundancy;
begin
  if FUsers=nil then exit;
  //each one removes itself: the list shrinks as it goes
  while FUsers.Count>0 do begin
    u:=TDriverRedundancy(FUsers[FUsers.Count-1]);
    FUsers.Delete(FUsers.Count-1);
    u.TransportGone;
  end;
end;

procedure TRedundancyTransport.Join(const Group:String; CanBeMaster:Boolean);
begin
end;

procedure TRedundancyTransport.Part(const Group:String; CanBeMaster:Boolean);
begin
end;

function TDriverRedundancy.EffectiveMode:TRedundancyMode;
begin
  Result:=FMode;
  if (Result<>rmDisabled) and (RedundancyModeOverride<>rmDisabled) then
    Result:=RedundancyModeOverride;
end;

function TDriverRedundancy.EffectiveGroup:String;
var
  path:String;
begin
  Result:=Trim(FGroup);
  if Result<>'' then exit;
  path:='';
  if FOwner<>nil then begin
    path:=FOwner.Name;
    if (FOwner.Owner<>nil) and (FOwner.Owner.Name<>'') then
      path:=FOwner.Owner.Name+'.'+path;
  end;
  Result:=ChangeFileExt(ExtractFileName(ParamStr(0)), '')+'/'+path;
end;

{ TRedundancyFrameWriter }

procedure TRedundancyFrameWriter.Need(n:LongInt);
var
  cap:LongInt;
begin
  if FLen+n<=Length(FData) then exit;
  cap:=Length(FData)*2;
  if cap<FLen+n then cap:=FLen+n+64;
  SetLength(FData, cap);
end;

procedure TRedundancyFrameWriter.Init(MsgType:Byte);
begin
  SetLength(FData, 64);
  FLen:=0;
  U8(MsgType);
end;

procedure TRedundancyFrameWriter.U8(v:Byte);
begin
  Need(1);
  FData[FLen]:=v;
  inc(FLen);
end;

procedure TRedundancyFrameWriter.U16(v:Word);
begin
  Need(2);
  FData[FLen]  :=v and $FF;
  FData[FLen+1]:=(v shr 8) and $FF;
  inc(FLen, 2);
end;

procedure TRedundancyFrameWriter.U32(v:LongWord);
begin
  Need(4);
  FData[FLen]  :=v and $FF;
  FData[FLen+1]:=(v shr 8) and $FF;
  FData[FLen+2]:=(v shr 16) and $FF;
  FData[FLen+3]:=(v shr 24) and $FF;
  inc(FLen, 4);
end;

procedure TRedundancyFrameWriter.I32(v:LongInt);
begin
  U32(LongWord(v));
end;

procedure TRedundancyFrameWriter.F64(v:Double);
var
  q:QWord;
begin
  q:=PQWord(@v)^;
  U32(LongWord(q and $FFFFFFFF));
  U32(LongWord(q shr 32));
end;

procedure TRedundancyFrameWriter.Str(const v:AnsiString);
begin
  U32(Length(v));
  if Length(v)=0 then exit;
  Need(Length(v));
  Move(v[1], FData[FLen], Length(v));
  inc(FLen, Length(v));
end;

procedure TRedundancyFrameWriter.Bin(const v:TBytes);
begin
  U32(Length(v));
  if Length(v)=0 then exit;
  Need(Length(v));
  Move(v[0], FData[FLen], Length(v));
  inc(FLen, Length(v));
end;

procedure TRedundancyFrameWriter.Doubles(const v:TArrayOfDouble);
var
  i:LongInt;
begin
  U32(Length(v));
  for i:=0 to High(v) do
    F64(v[i]);
end;

procedure TRedundancyFrameWriter.TagRec(const tr:TTagRec);
begin
  I32(tr.Rack);
  I32(tr.Slot);
  I32(tr.Station);
  I32(tr.File_DB);
  I32(tr.Address);
  I32(tr.SubElement);
  I32(tr.Size);
  I32(tr.Count);
  I32(tr.OffSet);
  I32(tr.RealOffset);
  Str(tr.Path);
  I32(tr.ReadFunction);
  I32(tr.WriteFunction);
  I32(tr.Retries);
  I32(tr.UpdateTime);
end;

function TRedundancyFrameWriter.Frame:TBytes;
begin
  Result:=Copy(FData, 0, FLen);
end;

{ TRedundancyFrameReader }

procedure TRedundancyFrameReader.Need(n:LongInt);
begin
  if (n<0) or (FPos+n>Length(FData)) then
    raise ERedundancyFrame.CreateFmt('redundancy frame too short (%d bytes, wanted %d at %d)', [Length(FData), n, FPos]);
end;

procedure TRedundancyFrameReader.Init(const Frame:TBytes);
begin
  FData:=Frame;
  FPos:=0;
end;

function TRedundancyFrameReader.MsgType:Byte;
begin
  FPos:=0;
  Result:=U8;
end;

function TRedundancyFrameReader.U8:Byte;
begin
  Need(1);
  Result:=FData[FPos];
  inc(FPos);
end;

function TRedundancyFrameReader.U16:Word;
begin
  Need(2);
  Result:=FData[FPos] or (Word(FData[FPos+1]) shl 8);
  inc(FPos, 2);
end;

function TRedundancyFrameReader.U32:LongWord;
begin
  Need(4);
  Result:=LongWord(FData[FPos]) or (LongWord(FData[FPos+1]) shl 8) or
          (LongWord(FData[FPos+2]) shl 16) or (LongWord(FData[FPos+3]) shl 24);
  inc(FPos, 4);
end;

function TRedundancyFrameReader.I32:LongInt;
begin
  Result:=LongInt(U32);
end;

function TRedundancyFrameReader.F64:Double;
var
  q:QWord;
begin
  q:=U32;
  q:=q or (QWord(U32) shl 32);
  Result:=PDouble(@q)^;
end;

function TRedundancyFrameReader.Str:AnsiString;
var
  n:LongWord;
begin
  n:=U32;
  Need(LongInt(n));
  SetLength(Result, n);
  if n>0 then
    Move(FData[FPos], Result[1], n);
  inc(FPos, n);
end;

function TRedundancyFrameReader.Bin:TBytes;
var
  n:LongWord;
begin
  n:=U32;
  Need(LongInt(n));
  SetLength(Result, n);
  if n>0 then
    Move(FData[FPos], Result[0], n);
  inc(FPos, n);
end;

function TRedundancyFrameReader.Doubles:TArrayOfDouble;
var
  n:LongWord;
  i:LongInt;
begin
  n:=U32;
  Need(LongInt(n)*8);
  SetLength(Result, n);
  for i:=0 to LongInt(n)-1 do
    Result[i]:=F64;
end;

function TRedundancyFrameReader.TagRec:TTagRec;
begin
  Result:=Default(TTagRec);
  Result.Rack:=I32;
  Result.Slot:=I32;
  Result.Station:=I32;
  Result.File_DB:=I32;
  Result.Address:=I32;
  Result.SubElement:=I32;
  Result.Size:=I32;
  Result.Count:=I32;
  Result.OffSet:=I32;
  Result.RealOffset:=I32;
  Result.Path:=Str;
  Result.ReadFunction:=I32;
  Result.WriteFunction:=I32;
  Result.Retries:=I32;
  Result.UpdateTime:=I32;
  Result.CallBack:=nil;
end;

function TRedundancyFrameReader.AtEnd:Boolean;
begin
  Result:=FPos>=Length(FData);
end;

var
  envMode:TRedundancyMode;

initialization
  if RedundancyModeFromString(GetEnvironmentVariable(RedundancyEnvVar), envMode) then
    RedundancyModeOverride:=envMode;
end.
