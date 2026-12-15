{$i ../common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Redundancia entre maquinas: TRedundancyManager.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Cada maquina (host) da lista Hosts roda um gateway: o primeiro processo da
  maquina que usa o gerenciador o abre (eleicao local) e os outros falam com
  ele. Os gateways se conectam uns aos outros por TCP, provam que conhecem o
  SharedSecret (HMAC-SHA256 sobre desafios aleatorios) e trocam a cada
  HeartbeatInterval quais grupos tem candidato e quais tem mestre na maquina.

  Para cada grupo, o mestre fica na maquina de maior Priority (empate: menor
  nome) entre as alcancaveis que tem candidato. A eleicao nao tira o mestre de
  quem ja o tem, exceto com Preempt: uma maquina melhor que fica candidata por
  PreemptDelay recebe o papel. Dois mestres (rede partida que se junta): a pior
  maquina cede. Quorum > 0: sem ver tantas maquinas (contando a propria) nao ha
  mestre. Ao iniciar, o gateway espera ouvir as outras maquinas (ou
  HeartbeatTimeout) antes de se eleger.

  Dentro da maquina vencedora o transporte local elege o processo mestre como
  sempre. Os seguidores da propria maquina se ligam a ele localmente; os das
  outras maquinas se ligam por TCP ao gateway dela, que repassa os quadros ao
  mestre. So' o mestre usa o dispositivo: uma conexao com o CLP.

  O trafego nao e' cifrado: use uma rede de controle ou uma VPN.
}
{$ELSE}
{:
  @abstract(Redundancy between machines: TRedundancyManager.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Each machine (host) of the Hosts list runs a gateway: the first process of
  the machine that uses the manager opens it (a local election) and the
  others talk to it. The gateways connect to each other over TCP, prove that
  they know the SharedSecret (HMAC-SHA256 over random challenges) and tell
  each other every HeartbeatInterval which groups have a candidate and which
  have the master on their machine.

  For each group the master is on the machine of the highest Priority (tie:
  the lower name) among the reachable ones that have a candidate. The
  election does not take the role from a machine that has it, except with
  Preempt: a better machine that stays a candidate for PreemptDelay gets the
  role. Two masters (a split network that joins again): the worse machine
  yields. Quorum > 0: without seeing that many machines (itself included)
  there is no master. When it starts, the gateway waits to hear the other
  machines (or HeartbeatTimeout) before it elects itself.

  Inside the winning machine the local transport elects the master process
  as always. The followers of that machine connect to it locally; those of
  other machines connect over TCP to its gateway, which relays the frames to
  the master. Only the master uses the device: one connection to the PLC.

  The traffic is not encrypted: use a control network or a VPN.
}
{$ENDIF}
unit redundancynet;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, syncobjs, Generics.Collections, redundancytypes,
  redundancylocaltransport
  {$IFDEF UNIX}, BaseUnix, Unix, Sockets, netdb{$ENDIF}
  {$IFDEF WINDOWS}, WinSock2{$ENDIF};

const
  //: Default TCP port of a host's gateway.
  RedundancyDefaultPort = 5052;
  {$IFDEF PORTUGUES}
  //: Variavel de ambiente que da' o nome desta maquina na lista Hosts (vence ThisHost).
  {$ELSE}
  //: Environment variable naming this machine in the Hosts list (wins over ThisHost).
  {$ENDIF}
  RedundancyHostEnv = 'PASCALSCADA_REDUNDANCY_HOST';

type

  {$IFDEF WINDOWS}
  TNetSocket = TSocket;
  {$ELSE}
  TNetSocket = cint;
  {$ENDIF}

  { TRedundancyHost }

  {$IFDEF PORTUGUES}
  //: Uma maquina do grupo redundante.
  {$ELSE}
  //: One machine of the redundant group.
  {$ENDIF}
  TRedundancyHost = class(TCollectionItem)
  private
    FHostName:String;
    FAddress:String;
    FPort:Word;
    FPriority:LongInt;
  protected
    function GetDisplayName:String; override;
  public
    constructor Create(ACollection:TCollection); override;
    procedure Assign(Source:TPersistent); override;
    //: Address, or the name when Address is empty.
    function EffectiveAddress:String;
  published
    {$IFDEF PORTUGUES}
    //: Nome da maquina, unico na lista (ThisHost ou PASCALSCADA_REDUNDANCY_HOST o escolhem).
    {$ELSE}
    //: Name of the machine, unique in the list (ThisHost or PASCALSCADA_REDUNDANCY_HOST pick it).
    {$ENDIF}
    property HostName:String read FHostName write FHostName;
    {$IFDEF PORTUGUES}
    //: Endereco IP ou nome DNS onde o gateway dela escuta. Vazio: HostName.
    {$ELSE}
    //: IP address or DNS name where its gateway listens. Empty: HostName.
    {$ENDIF}
    property Address:String read FAddress write FAddress;
    //: TCP port of its gateway.
    property Port:Word read FPort write FPort default RedundancyDefaultPort;
    {$IFDEF PORTUGUES}
    //: Maior e' melhor: o mestre fica na maquina de maior prioridade.
    {$ELSE}
    //: Higher is better: the master is on the machine of the highest priority.
    {$ENDIF}
    property Priority:LongInt read FPriority write FPriority default 0;
  end;

  { TRedundancyHosts }

  TRedundancyHosts = class(TOwnedCollection)
  private
    function GetItem(Index:LongInt):TRedundancyHost;
  public
    constructor Create(AOwner:TPersistent);
    function Add:TRedundancyHost;
    //: The host of that name (case ignored), or nil.
    function Find(const aHostName:String):TRedundancyHost;
    property Items[Index:LongInt]:TRedundancyHost read GetItem; default;
  end;

  { TRedundancyManager }

  {$IFDEF PORTUGUES}
  {:
  Redundancia entre maquinas. Ponha um no projeto, preencha Hosts (o mesmo em
  todas as maquinas), SharedSecret, e aponte Redundancy.Transport dos drivers
  para ele. Cada driver continua elegendo pelo seu Redundancy.Group; o
  gerenciador decide em qual maquina o mestre de cada grupo fica.

  As propriedades valem quando o primeiro driver comeca a usa-lo: mude-as
  antes de ativar a redundancia dos drivers.
  }
  {$ELSE}
  {:
  Redundancy between machines. Drop one in the project, fill Hosts (the same
  on every machine) and SharedSecret, and point the drivers'
  Redundancy.Transport at it. Each driver still elects by its
  Redundancy.Group; the manager decides on which machine the master of each
  group is.

  The properties apply when the first driver starts using it: change them
  before the redundancy of the drivers is enabled.
  }
  {$ENDIF}
  TRedundancyManager = class(TRedundancyTransport)
  private
    FHosts:TRedundancyHosts;
    FThisHost:String;
    FSharedSecret:String;
    FHeartbeatInterval:Cardinal;
    FHeartbeatTimeout:Cardinal;
    FPreempt:Boolean;
    FPreemptDelay:Cardinal;
    FQuorum:LongInt;
    FLocalTransport:TRedundancyTransport;

    FLock:TCriticalSection;
    FWake:TEvent;
    FThread:TThread;
    FStarted:Boolean;
    FStopping:Boolean;
    FBroken:Boolean;            //the configuration does not allow it to run
    FHostName:String;           //the host this manager is (snapshot)
    FJoins:TStringList;         //group -> TObject(packed counters), see JoinFlags
    FView:TStringList;          //group -> TNetViewEntry, from the gateway
    FViewOk:Boolean;
    FViewLostAt:QWord;
    FListeners:TList;           //of TNetListener
    FDirty:Boolean;
    FGateway:TObject;           //TNetGateway, when this process is the gateway of the host
    FGwChannel:TRedundancyChannel;

    procedure SetHosts(AValue:TRedundancyHosts);
    function  Local:TRedundancyTransport;
    function  Scoped(const Group:String):String;
    procedure EnsureStarted;
    procedure Log(const Msg:String);
    procedure ClientStep;
    procedure GwFrame(Sender:TRedundancyChannel; const Frame:TBytes);
    procedure GwClosed(Sender:TObject);
    function  JoinsFrame:TBytes;
    procedure Changed;
    procedure ListenerGone(L:TObject; const Group:String);
    function  IsGranted(const Group:String):Boolean;
    procedure StopAll;
  public
    constructor Create(AOwner:TComponent); override;
    destructor Destroy; override;
    function TryListen(const Group:String; OnAccept:TRedundancyAcceptEvent;
                       AllowOtherUsers:Boolean):TRedundancyListener; override;
    function Connect(const Group:String; AllowOtherUsers:Boolean):TRedundancyChannel; override;
    procedure Join(const Group:String; CanBeMaster:Boolean); override;
    procedure Part(const Group:String; CanBeMaster:Boolean); override;
    {$IFDEF PORTUGUES}
    //: O nome desta maquina: PASCALSCADA_REDUNDANCY_HOST, senao ThisHost, senao o nome do sistema.
    {$ELSE}
    //: The name of this machine: PASCALSCADA_REDUNDANCY_HOST, else ThisHost, else the system's name.
    {$ENDIF}
    function EffectiveHost:String;
    {$IFDEF PORTUGUES}
    //: A maquina onde esta' o mestre do grupo, como o gateway a ve' ('' nenhuma).
    {$ELSE}
    //: The machine that has the master of the group, as the gateway sees it ('' none).
    {$ENDIF}
    function MasterHostOf(const Group:String):String;
    //: True when this process runs the gateway of its machine.
    function IsGateway:Boolean;
    {$IFDEF PORTUGUES}
    //: Transporte da eleicao dentro da maquina. nil: o transporte local do sistema.
    {$ELSE}
    //: Transport of the election inside the machine. nil: the local OS transport.
    {$ENDIF}
    property LocalTransport:TRedundancyTransport read FLocalTransport write FLocalTransport;
  published
    //: The machines of the group; the same list on every machine.
    property Hosts:TRedundancyHosts read FHosts write SetHosts;
    {$IFDEF PORTUGUES}
    //: Qual item de Hosts e' esta maquina (PASCALSCADA_REDUNDANCY_HOST vence).
    {$ELSE}
    //: Which item of Hosts this machine is (PASCALSCADA_REDUNDANCY_HOST wins).
    {$ENDIF}
    property ThisHost:String read FThisHost write FThisHost;
    {$IFDEF PORTUGUES}
    {:
    Segredo das maquinas: obrigatorio. Os gateways e os seguidores remotos
    provam que o conhecem antes de trocar qualquer dado (nunca trafega).
    }
    {$ELSE}
    {:
    Secret of the machines: required. Gateways and remote followers prove that
    they know it before any data goes through (it never travels).
    }
    {$ENDIF}
    property SharedSecret:String read FSharedSecret write FSharedSecret;
    //: Every how many ms a gateway tells the others its state.
    property HeartbeatInterval:Cardinal read FHeartbeatInterval write FHeartbeatInterval default 500;
    {$IFDEF PORTUGUES}
    //: Uma maquina que nao foi ouvida ha' tanto tempo (ms) e' dada como fora.
    {$ELSE}
    //: A machine not heard for that long (ms) is taken as gone.
    {$ENDIF}
    property HeartbeatTimeout:Cardinal read FHeartbeatTimeout write FHeartbeatTimeout default 2000;
    {$IFDEF PORTUGUES}
    //: Uma maquina melhor que fica candidata por PreemptDelay toma o papel de uma pior.
    {$ELSE}
    //: A better machine that stays a candidate for PreemptDelay takes the role from a worse one.
    {$ENDIF}
    property Preempt:Boolean read FPreempt write FPreempt default true;
    property PreemptDelay:Cardinal read FPreemptDelay write FPreemptDelay default 10000;
    {$IFDEF PORTUGUES}
    //: Quantas maquinas (contando esta) precisam se ver para haver mestre. 0: nenhum quorum.
    {$ELSE}
    //: How many machines (this one included) must see each other for a master. 0: no quorum.
    {$ENDIF}
    property Quorum:LongInt read FQuorum write FQuorum default 0;
  end;

implementation

uses
  pscadalog, redundancyauth;

const
  GatewayVersion = 1;

  //gateway protocol (TCP)
  gwChallenge = 1;  //server: u16 version, bin nonceS, str serverHost
  gwHello     = 2;  //client: u8 kind, str clientHost, bin nonceC, bin proof, str group, u8 allowOther
  gwWelcome   = 3;  //server: bin proof
  gwRelay     = 4;  //server (relay only): u8 1 = connected to the master
  gwState     = 5;  //heartbeat: str host, i32 priority, u32 n, n * (str group, u8 flags)

  kindMesh  = 1;
  kindRelay = 2;

  //local link between a process and the gateway of its host
  lgJoins = 20;     //process: u32 n, n * (str group, u8 flags)
  lgView  = 21;     //gateway: u32 n, n * (str group, u8 granted, str host, str address, u16 port)

  //flags of a group
  gfCandidate = 1;  //a driver that may be the master
  gfMaster    = 2;  //heartbeat: this host has the master. joins: a listener is held
  gfJoined    = 4;  //joins: some driver of the process is in the group

  HandshakeMaxFrame = 1024*1024;

  {$IFDEF WINDOWS}
  NoSocket = INVALID_SOCKET;
  {$ELSE}
  NoSocket = -1;
  {$ENDIF}
  TcpNoDelay = 1;

  {$IF declared(MSG_NOSIGNAL)}
  NetSendFlags = MSG_NOSIGNAL;
  {$ELSE}
  NetSendFlags = 0;
  {$ENDIF}

////////////////////////////////////////////////////////////////////////////////
// sockets
////////////////////////////////////////////////////////////////////////////////

procedure NetClose(s:TNetSocket);
begin
  if s=NoSocket then exit;
  {$IFDEF WINDOWS}
  closesocket(s);
  {$ELSE}
  CloseSocket(s);
  {$ENDIF}
end;

procedure NetShutdown(s:TNetSocket);
begin
  if s=NoSocket then exit;
  {$IFDEF WINDOWS}
  shutdown(s, SD_BOTH);
  {$ELSE}
  fpshutdown(s, SHUT_RDWR);
  {$ENDIF}
end;

//1 readable (or writable when Write), 0 timeout, -1 error
function NetWait(s:TNetSocket; Ms:LongInt; Write:Boolean = false):LongInt;
var
  fds:TFDSet;
  tv:TTimeVal;
begin
  if Ms<0 then Ms:=0;
  tv.tv_sec:=Ms div 1000;
  tv.tv_usec:=(Ms mod 1000)*1000;
  {$IFDEF WINDOWS}
  FD_ZERO(fds);
  FD_SET(s, fds);
  if Write then
    Result:=select(0, nil, @fds, nil, @tv)
  else
    Result:=select(0, @fds, nil, nil, @tv);
  {$ELSE}
  fpFD_ZERO(fds);
  fpFD_SET(s, fds);
  repeat
    if Write then
      Result:=fpSelect(s+1, nil, @fds, nil, @tv)
    else
      Result:=fpSelect(s+1, @fds, nil, nil, @tv);
  until (Result>=0) or (fpgeterrno<>ESysEINTR);
  {$ENDIF}
  if Result>0 then Result:=1;
end;

function NetRecv(s:TNetSocket; Buf:PByte; Count:LongInt):LongInt;
begin
  {$IFDEF WINDOWS}
  Result:=recv(s, Pointer(Buf), Count, 0);
  {$ELSE}
  repeat
    Result:=fprecv(s, Buf, Count, 0);
  until (Result>=0) or (fpgeterrno<>ESysEINTR);
  {$ENDIF}
end;

function NetSend(s:TNetSocket; Buf:PByte; Count:LongInt):LongInt;
begin
  {$IFDEF WINDOWS}
  Result:=send(s, Pointer(Buf), Count, 0);
  {$ELSE}
  repeat
    Result:=fpsend(s, Buf, Count, NetSendFlags);
  until (Result>=0) or (fpgeterrno<>ESysEINTR);
  {$ENDIF}
end;

procedure NetOptions(s:TNetSocket);
var
  one:LongInt;
begin
  one:=1;
  {$IFDEF WINDOWS}
  setsockopt(s, IPPROTO_TCP, TcpNoDelay, PAnsiChar(@one), SizeOf(one));
  {$ELSE}
  fpsetsockopt(s, IPPROTO_TCP, TcpNoDelay, @one, SizeOf(one));
  {$IF declared(SO_NOSIGPIPE)}
  fpsetsockopt(s, SOL_SOCKET, SO_NOSIGPIPE, @one, SizeOf(one));
  {$ENDIF}
  {$ENDIF}
end;

{$IFDEF UNIX}
const
  PS_FD_CLOEXEC = 1; //FD_CLOEXEC, the same on every POSIX system (not declared by the Linux RTL)
{$ENDIF}

{$IFDEF WINDOWS}
function RdSetHandleInformation(hObject:THandle; dwMask, dwFlags:LongWord):LongBool; stdcall;
  external 'kernel32' name 'SetHandleInformation';
{$ENDIF}

//a child process must not keep it (a gateway port or a peer held open by someone else)
procedure NetNoInherit(s:TNetSocket);
begin
  if s=NoSocket then exit;
  {$IFDEF WINDOWS}
  RdSetHandleInformation(THandle(s), 1 {HANDLE_FLAG_INHERIT}, 0);
  {$ELSE}
  fpfcntl(s, F_SETFD, PS_FD_CLOEXEC);
  {$ENDIF}
end;

procedure NetBlocking(s:TNetSocket; Blocking:Boolean);
{$IFDEF WINDOWS}
var
  arg:u_long;
begin
  if Blocking then arg:=0 else arg:=1;
  ioctlsocket(s, LongInt(FIONBIO), arg);
end;
{$ELSE}
var
  flags:cint;
begin
  flags:=fpfcntl(s, F_GETFL);
  if Blocking then
    flags:=flags and not O_NONBLOCK
  else
    flags:=flags or O_NONBLOCK;
  fpfcntl(s, F_SETFL, flags);
end;
{$ENDIF}

//the IPv4 address in network order
function NetResolve(const Host:String; out Addr:LongWord):Boolean;
{$IFDEF WINDOWS}
var
  he:PHostEnt;
begin
  Addr:=inet_addr(PAnsiChar(AnsiString(Host)));
  if (Addr<>LongWord(INADDR_NONE)) or (Host='255.255.255.255') then exit(true);
  he:=gethostbyname(PAnsiChar(AnsiString(Host)));
  Result:=(he<>nil) and (he^.h_addr_list<>nil) and (he^.h_addr_list^<>nil);
  if Result then
    Addr:=PLongWord(he^.h_addr_list^)^;
end;
{$ELSE}
var
  a:in_addr;
  e:THostEntry;
begin
  { TryStrToHostAddr, not TryStrToNetAddr: the latter is not in FPC 3.2.2 }
  if TryStrToHostAddr(Host, a) then begin
    Addr:=htonl(a.s_addr);
    exit(true);
  end;
  Result:=ResolveHostByName(Host, e);
  if Result then
    Addr:=htonl(e.Addr.s_addr);
end;
{$ENDIF}

function NetConnect(const Host:String; Port:Word; TimeoutMs:LongInt; Stop:PBoolean):TNetSocket;
var
  addr:sockaddr_in;
  ip:LongWord;
  s:TNetSocket;
  r, err:LongInt;
  t0:QWord;
  {$IFDEF WINDOWS}
  len:LongInt;
  {$ELSE}
  len:TSockLen;
  {$ENDIF}
begin
  Result:=NoSocket;
  if not NetResolve(Host, ip) then exit;
  {$IFDEF WINDOWS}
  s:=socket(AF_INET, SOCK_STREAM, IPPROTO_TCP);
  {$ELSE}
  s:=fpsocket(AF_INET, SOCK_STREAM, 0);
  {$ENDIF}
  if s=NoSocket then exit;
  NetNoInherit(s);
  FillChar(addr, SizeOf(addr), 0);
  addr.sin_family:=AF_INET;
  addr.sin_port:=htons(Port);
  addr.sin_addr.s_addr:=ip;
  NetBlocking(s, false);
  {$IFDEF WINDOWS}
  r:=WinSock2.connect(s, PSockAddr(@addr), SizeOf(addr));
  if (r<>0) and (WSAGetLastError<>WSAEWOULDBLOCK) then begin
  {$ELSE}
  r:=fpconnect(s, psockaddr(@addr), SizeOf(addr));
  if (r<>0) and (fpgeterrno<>ESysEINPROGRESS) then begin
  {$ENDIF}
    NetClose(s);
    exit;
  end;
  if r<>0 then begin
    //in slices: a stopping owner does not wait for the whole timeout
    t0:=GetTickCount64;
    repeat
      r:=NetWait(s, 100, true);
      if (r<>0) or ((Stop<>nil) and Stop^) then break;
    until GetTickCount64-t0>=QWord(TimeoutMs);
    err:=1;
    if r=1 then begin
      len:=SizeOf(err);
      {$IFDEF WINDOWS}
      getsockopt(s, SOL_SOCKET, SO_ERROR, PAnsiChar(@err), len);
      {$ELSE}
      fpgetsockopt(s, SOL_SOCKET, SO_ERROR, @err, @len);
      {$ENDIF}
    end;
    if err<>0 then begin
      NetClose(s);
      exit;
    end;
  end;
  NetBlocking(s, true);
  NetOptions(s);
  Result:=s;
end;

function NetListen(Port:Word):TNetSocket;
var
  addr:sockaddr_in;
  s:TNetSocket;
  one:LongInt;
begin
  Result:=NoSocket;
  {$IFDEF WINDOWS}
  s:=socket(AF_INET, SOCK_STREAM, IPPROTO_TCP);
  {$ELSE}
  s:=fpsocket(AF_INET, SOCK_STREAM, 0);
  {$ENDIF}
  if s=NoSocket then exit;
  NetNoInherit(s);
  one:=1;
  {$IFDEF WINDOWS}
  //no other process may take the port while it is ours
  setsockopt(s, SOL_SOCKET, SO_EXCLUSIVEADDRUSE, PAnsiChar(@one), SizeOf(one));
  {$ELSE}
  //a restarted gateway gets its port back at once (TIME_WAIT)
  fpsetsockopt(s, SOL_SOCKET, SO_REUSEADDR, @one, SizeOf(one));
  {$ENDIF}
  FillChar(addr, SizeOf(addr), 0);
  addr.sin_family:=AF_INET;
  addr.sin_port:=htons(Port);
  addr.sin_addr.s_addr:=0; //INADDR_ANY
  {$IFDEF WINDOWS}
  if (bind(s, PSockAddr(@addr), SizeOf(addr))<>0) or (listen(s, 16)<>0) then begin
  {$ELSE}
  if (fpbind(s, psockaddr(@addr), SizeOf(addr))<>0) or (fplisten(s, 16)<>0) then begin
  {$ENDIF}
    NetClose(s);
    exit;
  end;
  Result:=s;
end;

function NetAccept(s:TNetSocket):TNetSocket;
begin
  {$IFDEF WINDOWS}
  Result:=accept(s, nil, nil);
  {$ELSE}
  Result:=fpaccept(s, nil, nil);
  {$ENDIF}
  if Result<>NoSocket then begin
    NetNoInherit(Result);
    NetOptions(Result);
  end;
end;

function NetWriteAll(s:TNetSocket; Buf:PByte; Count:LongInt):Boolean;
var
  n:LongInt;
begin
  while Count>0 do begin
    n:=NetSend(s, Buf, Count);
    if n<=0 then exit(false);
    inc(Buf, n);
    dec(Count, n);
  end;
  Result:=true;
end;

function NetReadAll(s:TNetSocket; Buf:PByte; Count:LongInt; Deadline:QWord; Stop:PBoolean):Boolean;
var
  n:LongInt;
  now:QWord;
begin
  while Count>0 do begin
    if (Stop<>nil) and Stop^ then exit(false);
    now:=GetTickCount64;
    if now>=Deadline then exit(false);
    n:=Deadline-now;
    if n>100 then n:=100;
    n:=NetWait(s, n);
    if n<0 then exit(false);
    if n=0 then continue;
    n:=NetRecv(s, Buf, Count);
    if n<=0 then exit(false);
    inc(Buf, n);
    dec(Count, n);
  end;
  Result:=true;
end;

//the same framing as TStreamRedundancyChannel: u32 little-endian length, then the frame
function SockSendFrame(s:TNetSocket; const Frame:TBytes):Boolean;
var
  buf:TBytes;
  n:LongInt;
begin
  n:=Length(Frame);
  SetLength(buf, n+4);
  buf[0]:=n and $FF;
  buf[1]:=(n shr 8) and $FF;
  buf[2]:=(n shr 16) and $FF;
  buf[3]:=(n shr 24) and $FF;
  if n>0 then Move(Frame[0], buf[4], n);
  Result:=NetWriteAll(s, @buf[0], Length(buf));
end;

function SockRecvFrame(s:TNetSocket; TimeoutMs:LongInt; Stop:PBoolean; out Frame:TBytes):Boolean;
var
  hdr:array[0..3] of Byte;
  n:LongWord;
  deadline:QWord;
begin
  Frame:=nil;
  deadline:=GetTickCount64+QWord(TimeoutMs);
  Result:=false;
  if not NetReadAll(s, @hdr[0], 4, deadline, Stop) then exit;
  n:=hdr[0] or (hdr[1] shl 8) or (hdr[2] shl 16) or (LongWord(hdr[3]) shl 24);
  if (n=0) or (n>HandshakeMaxFrame) then exit;
  SetLength(Frame, n);
  Result:=NetReadAll(s, @Frame[0], n, deadline, Stop);
end;

////////////////////////////////////////////////////////////////////////////////
// authentication
////////////////////////////////////////////////////////////////////////////////

procedure AddBytes(var Dest:TBytes; const Src:TBytes);
var
  n:LongInt;
begin
  if Length(Src)=0 then exit;
  n:=Length(Dest);
  SetLength(Dest, n+Length(Src));
  Move(Src[0], Dest[n], Length(Src));
end;

function GwProof(const Secret:String; Kind:Char; const A, B:TBytes; const S1, S2, S3:String):TBytes;
var
  data:TBytes;
begin
  data:=RedundancyBytes(Kind);
  AddBytes(data, A);
  AddBytes(data, B);
  //each text with its length in front: no two splits of one string give the same data
  AddBytes(data, RedundancyBytes(IntToStr(Length(S1))+':'+S1));
  AddBytes(data, RedundancyBytes(IntToStr(Length(S2))+':'+S2));
  AddBytes(data, RedundancyBytes(IntToStr(Length(S3))+':'+S3));
  Result:=RedundancyHMAC(RedundancyBytes(Secret), data);
end;

//client side; for a relay it also waits for the answer of the gateway
function ClientHandshake(s:TNetSocket; const Secret:String; Kind:Byte;
  const MyHost, ExpectHost, Group:String; AllowOther:Boolean; TimeoutMs:LongInt; Stop:PBoolean):Boolean;
var
  f:TBytes;
  r:TRedundancyFrameReader;
  w:TRedundancyFrameWriter;
  nonceS, nonceC, proof:TBytes;
  serverHost:String;
begin
  Result:=false;
  try
    if not SockRecvFrame(s, TimeoutMs, Stop, f) then exit;
    r.Init(f);
    if (r.MsgType<>gwChallenge) or (r.U16<>GatewayVersion) then exit;
    nonceS:=r.Bin;
    serverHost:=r.Str;
    if not SameText(serverHost, ExpectHost) then exit;

    nonceC:=RedundancyNonce;
    w.Init(gwHello);
    w.U8(Kind);
    w.Str(MyHost);
    w.Bin(nonceC);
    w.Bin(GwProof(Secret, 'C', nonceS, nonceC, Chr(Kind)+MyHost, serverHost, Group));
    w.Str(Group);
    w.U8(Ord(AllowOther));
    if not SockSendFrame(s, w.Frame) then exit;

    if not SockRecvFrame(s, TimeoutMs, Stop, f) then exit;
    r.Init(f);
    if r.MsgType<>gwWelcome then exit;
    proof:=r.Bin;
    if not RedundancySameBytes(proof, GwProof(Secret, 'S', nonceC, nonceS, serverHost, MyHost, Group)) then exit;

    if Kind=kindRelay then begin
      if not SockRecvFrame(s, TimeoutMs, Stop, f) then exit;
      r.Init(f);
      if (r.MsgType<>gwRelay) or (r.U8<>1) then exit;
    end;
    Result:=true;
  except
    //a malformed frame
    Result:=false;
  end;
end;

////////////////////////////////////////////////////////////////////////////////
// TNetChannel: a TCP socket as a redundancy channel
////////////////////////////////////////////////////////////////////////////////

type

  { TNetChannel }

  TNetChannel = class(TStreamRedundancyChannel)
  private
    FSock:TNetSocket;
    FStop:Boolean;
  protected
    function  RawRead(Buf:PByte; Count:LongInt):LongInt; override;
    function  RawWrite(Buf:PByte; Count:LongInt):LongInt; override;
    procedure RawShutdown; override;
    procedure RawRelease; override;
  public
    constructor Create(aSock:TNetSocket);
  end;

constructor TNetChannel.Create(aSock:TNetSocket);
begin
  inherited Create;
  FSock:=aSock;
end;

function TNetChannel.RawRead(Buf:PByte; Count:LongInt):LongInt;
var
  r:LongInt;
begin
  //in slices: a shutdown from another thread does not always wake a blocked recv (Windows)
  repeat
    if FStop then exit(0);
    r:=NetWait(FSock, 100);
    if r<0 then exit(-1);
  until r>0;
  Result:=NetRecv(FSock, Buf, Count);
end;

function TNetChannel.RawWrite(Buf:PByte; Count:LongInt):LongInt;
begin
  if FStop then exit(-1);
  Result:=NetSend(FSock, Buf, Count);
end;

procedure TNetChannel.RawShutdown;
begin
  FStop:=true;
  NetShutdown(FSock);
end;

procedure TNetChannel.RawRelease;
begin
  NetClose(FSock);
  FSock:=NoSocket;
end;

////////////////////////////////////////////////////////////////////////////////
// gateway
////////////////////////////////////////////////////////////////////////////////

type
  TNetGateway = class;
  TByteDict = specialize TDictionary<String, Byte>;
  TTickDict = specialize TDictionary<String, QWord>;

  { TNetViewEntry }

  TNetViewEntry = class
    Granted:Boolean;
    Host, Address:String;
    Port:Word;
  end;

  { TNetPeer }

  TNetPeer = class
    HostName, Address:String;
    Port:Word;
    Priority:LongInt;
    Heard:Boolean;
    LastHeard:QWord;
    Groups:TByteDict;
    CandSince:TTickDict;   //when this gateway first saw it as a candidate, continuously
    Dialer:TThread;
    constructor Create;
    destructor Destroy; override;
  end;

  { TGwClient }

  TGwClient = class
    Channel:TRedundancyChannel;
    Joins:TByteDict;
    constructor Create;
    destructor Destroy; override;
  end;

  { TNetRelay }

  TNetRelay = class
  private
    FLock:TCriticalSection;
    FDead:Boolean;
    FNet, FLocal:TRedundancyChannel;
    procedure Frame(Sender:TRedundancyChannel; const Frame:TBytes);
    procedure Closed(Sender:TObject);
  public
    constructor Create(aNet, aLocal:TRedundancyChannel);
    destructor Destroy; override;
    procedure Start;
    function  Done:Boolean;
  end;

  { TGwThread }

  TGwThreadKind = (gtElection, gtAccept, gtDialer, gtInbound);

  TGwThread = class(TThread)
  private
    FGateway:TNetGateway;
    FKind:TGwThreadKind;
    FPeer:TNetPeer;
    FSock:TNetSocket;
  protected
    procedure Execute; override;
  public
    constructor Create(aGateway:TNetGateway; aKind:TGwThreadKind; aPeer:TNetPeer; aSock:TNetSocket);
  end;

  { TNetGateway }

  TNetGateway = class
  private
    FMgr:TRedundancyManager;
    FLock:TCriticalSection;
    FWake:TEvent;
    FStop:Boolean;
    FHostName, FSecret:String;
    FPriority:LongInt;
    FPort:Word;
    FInterval, FTimeout, FPreemptDelay:Cardinal;
    FPreempt:Boolean;
    FQuorum:LongInt;
    FStartedAt:QWord;
    FLocalListener:TRedundancyListener;
    FClients:TList;     //of TGwClient
    FPeers:TList;       //of TNetPeer
    FGranted:TStringList;
    FListenSock:TNetSocket;
    FBindLogged:Boolean;
    FElection, FAcceptor:TGwThread;
    FInbound:TList;     //of TGwThread
    FRelays:TList;      //of TNetRelay
    FLastView:TBytes;
    procedure Log(const Msg:String);
    procedure ElectionLoop;
    procedure AcceptLoop;
    procedure DialerLoop(Peer:TNetPeer);
    procedure InboundRun(s:TNetSocket);
    function  StateFrame:TBytes;
    procedure PeerState(const Frame:TBytes);
    procedure Housekeeping;
    procedure Elect;
    function  BuildView:TBytes;
    function  PeerByName(const Name:String):TNetPeer;
    procedure StartRelay(s:TNetSocket; const Group:String; AllowOther:Boolean);
    function  ServerHandshake(s:TNetSocket; out Kind:Byte; out ClientHost, Group:String;
                              out AllowOther:Boolean):Boolean;
    procedure ClientFrame(Sender:TRedundancyChannel; const Frame:TBytes);
    procedure ClientClosed(Sender:TObject);
    procedure SetGranted(const Group:String; Value:Boolean; const Why:String);
  public
    constructor Create(aMgr:TRedundancyManager);
    destructor Destroy; override;
    procedure AcceptClient(Channel:TRedundancyChannel);
    procedure Start(aListener:TRedundancyListener);
  end;

  { TNetListener }

  TNetListener = class(TRedundancyListener)
  private
    FMgr:TRedundancyManager;
    FInner:TRedundancyListener;
    FGroup:String;
    FClosed:Boolean;
  public
    destructor Destroy; override;
    procedure Close; override;
    function  Revoked:Boolean; override;
  end;

  { TNetManagerThread }

  TNetManagerThread = class(TThread)
  private
    FMgr:TRedundancyManager;
  protected
    procedure Execute; override;
  public
    constructor Create(aMgr:TRedundancyManager);
  end;

//a is better than b
function Better(PrioA:LongInt; const NameA:String; PrioB:LongInt; const NameB:String):Boolean;
begin
  if PrioA<>PrioB then exit(PrioA>PrioB);
  Result:=CompareText(NameA, NameB)<0;
end;

{ TNetPeer }

constructor TNetPeer.Create;
begin
  Groups:=TByteDict.Create;
  CandSince:=TTickDict.Create;
end;

destructor TNetPeer.Destroy;
begin
  Groups.Free;
  CandSince.Free;
  inherited Destroy;
end;

{ TGwClient }

constructor TGwClient.Create;
begin
  Joins:=TByteDict.Create;
end;

destructor TGwClient.Destroy;
begin
  Channel.Free;
  Joins.Free;
  inherited Destroy;
end;

{ TNetRelay }

constructor TNetRelay.Create(aNet, aLocal:TRedundancyChannel);
begin
  FLock:=TCriticalSection.Create;
  FNet:=aNet;
  FLocal:=aLocal;
  FNet.OnFrame:=@Frame;
  FNet.OnClosed:=@Closed;
  FLocal.OnFrame:=@Frame;
  FLocal.OnClosed:=@Closed;
end;

destructor TNetRelay.Destroy;
begin
  //no callback reaches the other end once this is set (it may be freed already)
  FLock.Enter;
  try
    FDead:=true;
  finally
    FLock.Leave;
  end;
  FNet.Close;
  FLocal.Close;
  FNet.Free;
  FLocal.Free;
  FLock.Free;
  inherited Destroy;
end;

procedure TNetRelay.Start;
begin
  FLocal.Start;
  FNet.Start;
end;

procedure TNetRelay.Frame(Sender:TRedundancyChannel; const Frame:TBytes);
begin
  FLock.Enter;
  try
    if FDead then exit;
    if Sender=FNet then
      FLocal.Send(Frame)
    else
      FNet.Send(Frame);
  finally
    FLock.Leave;
  end;
end;

procedure TNetRelay.Closed(Sender:TObject);
begin
  FLock.Enter;
  try
    if FDead then exit;
    //whatever was queued for the other end still goes, then it closes
    if Sender=FNet then
      FLocal.Close
    else
      FNet.Close;
  finally
    FLock.Leave;
  end;
end;

function TNetRelay.Done:Boolean;
begin
  Result:=FNet.Closed and FLocal.Closed;
end;

{ TGwThread }

constructor TGwThread.Create(aGateway:TNetGateway; aKind:TGwThreadKind; aPeer:TNetPeer; aSock:TNetSocket);
begin
  FGateway:=aGateway;
  FKind:=aKind;
  FPeer:=aPeer;
  FSock:=aSock;
  inherited Create(false);
end;

procedure TGwThread.Execute;
begin
  try
    case FKind of
      gtElection: FGateway.ElectionLoop;
      gtAccept:   FGateway.AcceptLoop;
      gtDialer:   FGateway.DialerLoop(FPeer);
      gtInbound:  FGateway.InboundRun(FSock);
    end;
  except
    on e:Exception do
      FGateway.Log('gateway thread failed: '+e.Message);
  end;
end;

{ TNetGateway }

constructor TNetGateway.Create(aMgr:TRedundancyManager);
var
  i:LongInt;
  h:TRedundancyHost;
  p:TNetPeer;
begin
  FMgr:=aMgr;
  FLock:=TCriticalSection.Create;
  FWake:=TEvent.Create(nil, false, false, '');
  FClients:=TList.Create;
  FPeers:=TList.Create;
  FInbound:=TList.Create;
  FRelays:=TList.Create;
  FGranted:=TStringList.Create;
  FGranted.Sorted:=true;
  FGranted.CaseSensitive:=true;
  FListenSock:=NoSocket;
  FHostName:=aMgr.FHostName;
  FSecret:=aMgr.FSharedSecret;
  FInterval:=aMgr.FHeartbeatInterval;
  FTimeout:=aMgr.FHeartbeatTimeout;
  FPreempt:=aMgr.FPreempt;
  FPreemptDelay:=aMgr.FPreemptDelay;
  FQuorum:=aMgr.FQuorum;
  for i:=0 to aMgr.FHosts.Count-1 do begin
    h:=aMgr.FHosts[i];
    if SameText(h.HostName, FHostName) then begin
      FPriority:=h.Priority;
      FPort:=h.Port;
    end else if (h.HostName<>'') and (PeerByName(h.HostName)=nil) then begin
      p:=TNetPeer.Create;
      p.HostName:=h.HostName;
      p.Address:=h.EffectiveAddress;
      p.Port:=h.Port;
      p.Priority:=h.Priority;
      FPeers.Add(p);
    end;
  end;
end;

procedure TNetGateway.Start(aListener:TRedundancyListener);
var
  i:LongInt;
begin
  FLocalListener:=aListener;
  FStartedAt:=GetTickCount64;
  Log('this process is the gateway of '+FHostName);
  FElection:=TGwThread.Create(Self, gtElection, nil, NoSocket);
  for i:=0 to FPeers.Count-1 do
    TNetPeer(FPeers[i]).Dialer:=TGwThread.Create(Self, gtDialer, TNetPeer(FPeers[i]), NoSocket);
end;

destructor TNetGateway.Destroy;
var
  i:LongInt;
  t:TGwThread;
  list:TList;
begin
  FStop:=true;
  FWake.SetEvent;
  if FElection<>nil then begin
    FElection.WaitFor;
    FreeAndNil(FElection);
  end;
  //no new process comes in
  if FLocalListener<>nil then begin
    FLocalListener.Close;
    FreeAndNil(FLocalListener);
  end;
  if FAcceptor<>nil then begin
    FAcceptor.WaitFor;
    FreeAndNil(FAcceptor);
  end;
  NetClose(FListenSock);
  FListenSock:=NoSocket;
  for i:=0 to FPeers.Count-1 do
    with TNetPeer(FPeers[i]) do
      if Dialer<>nil then begin
        Dialer.WaitFor;
        FreeAndNil(Dialer);
      end;
  FLock.Enter;
  try
    list:=FInbound;
    FInbound:=TList.Create;
  finally
    FLock.Leave;
  end;
  for i:=0 to list.Count-1 do begin
    t:=TGwThread(list[i]);
    t.WaitFor;
    t.Free;
  end;
  list.Free;
  for i:=0 to FRelays.Count-1 do
    TNetRelay(FRelays[i]).Free;
  FRelays.Free;
  for i:=0 to FClients.Count-1 do
    TGwClient(FClients[i]).Free;
  FClients.Free;
  for i:=0 to FPeers.Count-1 do
    TNetPeer(FPeers[i]).Free;
  FPeers.Free;
  FInbound.Free;
  FGranted.Free;
  FWake.Free;
  FLock.Free;
  inherited Destroy;
end;

procedure TNetGateway.Log(const Msg:String);
begin
  FMgr.Log(Msg);
end;

function TNetGateway.PeerByName(const Name:String):TNetPeer;
var
  i:LongInt;
begin
  for i:=0 to FPeers.Count-1 do
    if SameText(TNetPeer(FPeers[i]).HostName, Name) then
      exit(TNetPeer(FPeers[i]));
  Result:=nil;
end;

procedure TNetGateway.AcceptClient(Channel:TRedundancyChannel);
var
  c:TGwClient;
  view:TBytes;
begin
  c:=TGwClient.Create;
  c.Channel:=Channel;
  Channel.OnFrame:=@ClientFrame;
  Channel.OnClosed:=@ClientClosed;
  FLock.Enter;
  try
    if FStop then begin
      c.Free;
      exit;
    end;
    FClients.Add(c);
    view:=FLastView;
  finally
    FLock.Leave;
  end;
  Channel.Start;
  if Length(view)>0 then Channel.Send(view);
  FWake.SetEvent;
end;

procedure TNetGateway.ClientFrame(Sender:TRedundancyChannel; const Frame:TBytes);
var
  r:TRedundancyFrameReader;
  i, n:LongInt;
  c:TGwClient;
  g:String;
  f:Byte;
begin
  try
    r.Init(Frame);
    if r.MsgType<>lgJoins then exit;
    FLock.Enter;
    try
      c:=nil;
      for i:=0 to FClients.Count-1 do
        if TGwClient(FClients[i]).Channel=Sender then
          c:=TGwClient(FClients[i]);
      if c=nil then exit;
      c.Joins.Clear;
      n:=r.U32;
      for i:=1 to n do begin
        g:=r.Str;
        f:=r.U8;
        c.Joins.AddOrSetValue(g, f);
      end;
    finally
      FLock.Leave;
    end;
  except
    //a malformed frame is ignored
  end;
  FWake.SetEvent;
end;

procedure TNetGateway.ClientClosed(Sender:TObject);
begin
  FWake.SetEvent;
end;

function TNetGateway.StateFrame:TBytes;
var
  w:TRedundancyFrameWriter;
  groups:TByteDict;
  i:LongInt;
  c:TGwClient;
  pair:specialize TPair<String, Byte>;
  f:Byte;
  g:String;
begin
  groups:=TByteDict.Create;
  try
    FLock.Enter;
    try
      for i:=0 to FClients.Count-1 do begin
        c:=TGwClient(FClients[i]);
        if c.Channel.Closed then continue;
        for pair in c.Joins do
          if (pair.Value and gfCandidate)<>0 then begin
            if not groups.TryGetValue(pair.Key, f) then f:=0;
            groups.AddOrSetValue(pair.Key, f or gfCandidate);
          end;
      end;
      for i:=0 to FGranted.Count-1 do begin
        g:=FGranted[i];
        if not groups.TryGetValue(g, f) then f:=0;
        groups.AddOrSetValue(g, f or gfMaster);
      end;
    finally
      FLock.Leave;
    end;
    w.Init(gwState);
    w.Str(FHostName);
    w.I32(FPriority);
    w.U32(groups.Count);
    for pair in groups do begin
      w.Str(pair.Key);
      w.U8(pair.Value);
    end;
    Result:=w.Frame;
  finally
    groups.Free;
  end;
end;

procedure TNetGateway.PeerState(const Frame:TBytes);
var
  r:TRedundancyFrameReader;
  p:TNetPeer;
  host, g:String;
  i, n:LongInt;
  f:Byte;
  now:QWord;
  fresh:TByteDict;
  gone:TStringList;
  pair:specialize TPair<String, QWord>;
begin
  r.Init(Frame);
  if r.MsgType<>gwState then exit;
  host:=r.Str;
  r.I32; //its priority: the list of this host is what counts
  n:=r.U32;
  fresh:=TByteDict.Create;
  gone:=TStringList.Create;
  try
    for i:=1 to n do begin
      g:=r.Str;
      f:=r.U8;
      fresh.AddOrSetValue(g, f);
    end;
    now:=GetTickCount64;
    FLock.Enter;
    try
      p:=PeerByName(host);
      if p=nil then exit;
      if not p.Heard then
        Log('host '+p.HostName+' is reachable');
      p.Heard:=true;
      p.LastHeard:=now;
      p.Groups.Clear;
      for g in fresh.Keys do begin
        fresh.TryGetValue(g, f);
        p.Groups.AddOrSetValue(g, f);
        if ((f and gfCandidate)<>0) and not p.CandSince.ContainsKey(g) then
          p.CandSince.Add(g, now);
      end;
      for pair in p.CandSince do
        if not (fresh.TryGetValue(pair.Key, f) and ((f and gfCandidate)<>0)) then
          gone.Add(pair.Key);
      for i:=0 to gone.Count-1 do
        p.CandSince.Remove(gone[i]);
    finally
      FLock.Leave;
    end;
  finally
    gone.Free;
    fresh.Free;
  end;
end;

procedure TNetGateway.SetGranted(const Group:String; Value:Boolean; const Why:String);
var
  i:LongInt;
begin
  i:=FGranted.IndexOf(Group);
  if Value=(i>=0) then exit;
  if Value then
    FGranted.Add(Group)
  else
    FGranted.Delete(i);
  if Value then
    Log('this host is now the master of '+Group+' ('+Why+')')
  else
    Log('this host is no longer the master of '+Group+' ('+Why+')');
end;

procedure TNetGateway.Elect;
var
  now:QWord;
  i, reach:LongInt;
  p, best:TNetPeer;
  local:TByteDict;
  names:TStringList;
  c:TGwClient;
  pair:specialize TPair<String, Byte>;
  f, pf:Byte;
  g:String;
  hold, quorumOk, granted, betterCand, preemptNow:Boolean;
  since:QWord;
begin
  now:=GetTickCount64;
  local:=TByteDict.Create;
  names:=TStringList.Create;
  names.Sorted:=true;
  names.Duplicates:=dupIgnore;
  try
    reach:=0;
    hold:=false;
    for i:=0 to FPeers.Count-1 do begin
      p:=TNetPeer(FPeers[i]);
      if p.Heard and (now-p.LastHeard<=FTimeout) then
        inc(reach)
      else begin
        if p.Heard then begin
          Log('host '+p.HostName+' is unreachable');
          p.Heard:=false;
        end;
        p.Groups.Clear;
        p.CandSince.Clear;
        //at start, a host not heard yet may be the master: wait for it a little
        if now-FStartedAt<FTimeout then hold:=true;
      end;
    end;
    quorumOk:=(FQuorum<=0) or (reach+1>=FQuorum);

    for i:=0 to FClients.Count-1 do begin
      c:=TGwClient(FClients[i]);
      if c.Channel.Closed then continue;
      for pair in c.Joins do begin
        if not local.TryGetValue(pair.Key, f) then f:=0;
        local.AddOrSetValue(pair.Key, f or pair.Value);
      end;
    end;
    for g in local.Keys do names.Add(g);
    for i:=0 to FGranted.Count-1 do names.Add(FGranted[i]);

    for g in names do begin
      if not local.TryGetValue(g, f) then f:=0;
      granted:=FGranted.IndexOf(g)>=0;
      //the best reachable host that has the master, and whether a better candidate is around
      best:=nil;
      betterCand:=false;
      preemptNow:=false;
      for i:=0 to FPeers.Count-1 do begin
        p:=TNetPeer(FPeers[i]);
        if not p.Groups.TryGetValue(g, pf) then continue;
        if ((pf and gfMaster)<>0) and
           ((best=nil) or Better(p.Priority, p.HostName, best.Priority, best.HostName)) then
          best:=p;
        if ((pf and gfCandidate)<>0) and Better(p.Priority, p.HostName, FPriority, FHostName) then begin
          betterCand:=true;
          if FPreempt and p.CandSince.TryGetValue(g, since) and (now-since>=FPreemptDelay) then
            preemptNow:=true;
        end;
      end;

      if granted then begin
        if (f and (gfCandidate or gfMaster))=0 then
          SetGranted(g, false, 'no candidate left on this host')
        else if not quorumOk then
          SetGranted(g, false, 'no quorum')
        else if (best<>nil) and Better(best.Priority, best.HostName, FPriority, FHostName) then
          SetGranted(g, false, best.HostName+' is the master too and is better')
        else if preemptNow then
          SetGranted(g, false, 'handed over to a better host');
      end else begin
        if hold or not quorumOk or (best<>nil) then continue;
        if (f and gfMaster)<>0 then
          //a process here still holds the master (a new gateway): it keeps it
          SetGranted(g, true, 'the master is here')
        else if ((f and gfCandidate)<>0) and not betterCand then
          SetGranted(g, true, 'best reachable candidate');
      end;
    end;
  finally
    names.Free;
    local.Free;
  end;
end;

function TNetGateway.BuildView:TBytes;
var
  w:TRedundancyFrameWriter;
  names:TStringList;
  i, j:LongInt;
  c:TGwClient;
  g:String;
  p, best:TNetPeer;
  pf:Byte;
begin
  names:=TStringList.Create;
  names.Sorted:=true;
  names.Duplicates:=dupIgnore;
  try
    for i:=0 to FClients.Count-1 do begin
      c:=TGwClient(FClients[i]);
      if c.Channel.Closed then continue;
      for g in c.Joins.Keys do names.Add(g);
    end;
    w.Init(lgView);
    w.U32(names.Count);
    for i:=0 to names.Count-1 do begin
      g:=names[i];
      w.Str(g);
      if FGranted.IndexOf(g)>=0 then begin
        w.U8(1);
        w.Str(FHostName);
        w.Str('');
        w.U16(FPort);
        continue;
      end;
      best:=nil;
      for j:=0 to FPeers.Count-1 do begin
        p:=TNetPeer(FPeers[j]);
        if p.Groups.TryGetValue(g, pf) and ((pf and gfMaster)<>0) and
           ((best=nil) or Better(p.Priority, p.HostName, best.Priority, best.HostName)) then
          best:=p;
      end;
      w.U8(0);
      if best=nil then begin
        w.Str('');
        w.Str('');
        w.U16(0);
      end else begin
        w.Str(best.HostName);
        w.Str(best.Address);
        w.U16(best.Port);
      end;
    end;
    Result:=w.Frame;
  finally
    names.Free;
  end;
end;

procedure TNetGateway.Housekeeping;
var
  i:LongInt;
  dead:TList;
begin
  dead:=TList.Create;
  try
    FLock.Enter;
    try
      for i:=FClients.Count-1 downto 0 do
        if TGwClient(FClients[i]).Channel.Closed then begin
          dead.Add(FClients[i]);
          FClients.Delete(i);
        end;
    finally
      FLock.Leave;
    end;
    for i:=0 to dead.Count-1 do
      TGwClient(dead[i]).Free;
    dead.Clear;

    FLock.Enter;
    try
      for i:=FInbound.Count-1 downto 0 do
        if TGwThread(FInbound[i]).Finished then begin
          dead.Add(FInbound[i]);
          FInbound.Delete(i);
        end;
    finally
      FLock.Leave;
    end;
    for i:=0 to dead.Count-1 do begin
      TGwThread(dead[i]).WaitFor;
      TGwThread(dead[i]).Free;
    end;
    dead.Clear;

    FLock.Enter;
    try
      for i:=FRelays.Count-1 downto 0 do
        if TNetRelay(FRelays[i]).Done then begin
          dead.Add(FRelays[i]);
          FRelays.Delete(i);
        end;
    finally
      FLock.Leave;
    end;
    for i:=0 to dead.Count-1 do
      TNetRelay(dead[i]).Free;
  finally
    dead.Free;
  end;
end;

procedure TNetGateway.ElectionLoop;
var
  view:TBytes;
  targets:TList;
  i:LongInt;
  tick:Cardinal;
  lastBind:QWord;
begin
  tick:=FInterval div 4;
  if tick<20 then tick:=20;
  lastBind:=0;
  targets:=TList.Create;
  try
    while not FStop do begin
      //the TCP port: retried while another program holds it
      if (FListenSock=NoSocket) and (GetTickCount64-lastBind>=1000) then begin
        lastBind:=GetTickCount64;
        FListenSock:=NetListen(FPort);
        if FListenSock<>NoSocket then begin
          Log(Format('gateway listening on TCP port %d', [FPort]));
          FAcceptor:=TGwThread.Create(Self, gtAccept, nil, NoSocket);
        end else if not FBindLogged then begin
          FBindLogged:=true;
          Log(Format('gateway cannot listen on TCP port %d yet', [FPort]));
        end;
      end;

      Housekeeping;
      targets.Clear;
      FLock.Enter;
      try
        Elect;
        view:=BuildView;
        if (Length(view)<>Length(FLastView)) or
           ((Length(view)>0) and not CompareMem(@view[0], @FLastView[0], Length(view))) then begin
          FLastView:=view;
          for i:=0 to FClients.Count-1 do
            targets.Add(TGwClient(FClients[i]).Channel);
        end;
      finally
        FLock.Leave;
      end;
      //clients are freed only by this thread: the channels stay valid here
      for i:=0 to targets.Count-1 do
        TRedundancyChannel(targets[i]).Send(view);
      FWake.WaitFor(tick);
    end;
  finally
    targets.Free;
  end;
end;

procedure TNetGateway.AcceptLoop;
var
  s:TNetSocket;
  t:TGwThread;
begin
  while not FStop do begin
    if NetWait(FListenSock, 100)<=0 then continue;
    if FStop then break;
    s:=NetAccept(FListenSock);
    if s=NoSocket then continue;
    FLock.Enter;
    try
      t:=TGwThread.Create(Self, gtInbound, nil, s);
      FInbound.Add(t);
    finally
      FLock.Leave;
    end;
  end;
end;

procedure TNetGateway.DialerLoop(Peer:TNetPeer);
var
  s:TNetSocket;
  ok:Boolean;
  t0:QWord;
begin
  while not FStop do begin
    s:=NetConnect(Peer.Address, Peer.Port, FTimeout, @FStop);
    if s<>NoSocket then begin
      ok:=ClientHandshake(s, FSecret, kindMesh, FHostName, Peer.HostName, '', false, FTimeout, @FStop);
      if not ok then
        Log('the gateway of '+Peer.HostName+' did not accept this host (check SharedSecret and Hosts)');
      while ok and not FStop do begin
        ok:=SockSendFrame(s, StateFrame);
        //sleeps in slices: a stopping gateway does not wait
        t0:=GetTickCount64;
        while ok and not FStop and (GetTickCount64-t0<FInterval) do
          Sleep(10);
      end;
      NetShutdown(s);
      NetClose(s);
    end;
    t0:=GetTickCount64;
    while not FStop and (GetTickCount64-t0<FInterval) do
      Sleep(10);
  end;
end;

function TNetGateway.ServerHandshake(s:TNetSocket; out Kind:Byte; out ClientHost, Group:String;
  out AllowOther:Boolean):Boolean;
var
  w:TRedundancyFrameWriter;
  r:TRedundancyFrameReader;
  f, nonceS, nonceC, proof:TBytes;
begin
  Result:=false;
  Kind:=0;
  ClientHost:='';
  Group:='';
  AllowOther:=false;
  try
    nonceS:=RedundancyNonce;
    w.Init(gwChallenge);
    w.U16(GatewayVersion);
    w.Bin(nonceS);
    w.Str(FHostName);
    if not SockSendFrame(s, w.Frame) then exit;
    if not SockRecvFrame(s, FTimeout, @FStop, f) then exit;
    r.Init(f);
    if r.MsgType<>gwHello then exit;
    Kind:=r.U8;
    ClientHost:=r.Str;
    nonceC:=r.Bin;
    proof:=r.Bin;
    Group:=r.Str;
    AllowOther:=r.U8<>0;
    if not RedundancySameBytes(proof, GwProof(FSecret, 'C', nonceS, nonceC, Chr(Kind)+ClientHost, FHostName, Group)) then begin
      Log('a connection from another host failed the authentication (check SharedSecret)');
      exit;
    end;
    w.Init(gwWelcome);
    w.Bin(GwProof(FSecret, 'S', nonceC, nonceS, FHostName, ClientHost, Group));
    Result:=SockSendFrame(s, w.Frame);
  except
    Result:=false;
  end;
end;

procedure TNetGateway.InboundRun(s:TNetSocket);
var
  kind:Byte;
  host, group:String;
  allowOther:Boolean;
  f:TBytes;
  r:LongInt;
  last:QWord;
begin
  if not ServerHandshake(s, kind, host, group, allowOther) then begin
    NetClose(s);
    exit;
  end;
  if kind=kindRelay then begin
    StartRelay(s, group, allowOther);
    exit;
  end;
  if (kind<>kindMesh) or (PeerByName(host)=nil) then begin
    if kind=kindMesh then
      Log('host '+host+' is not in Hosts: refused');
    NetClose(s);
    exit;
  end;
  //heartbeats of that host until it goes silent
  last:=GetTickCount64;
  while not FStop do begin
    r:=NetWait(s, 100);
    if r<0 then break;
    if r=0 then begin
      if GetTickCount64-last>2*FTimeout then break;
      continue;
    end;
    if not SockRecvFrame(s, FTimeout, @FStop, f) then break;
    last:=GetTickCount64;
    try
      PeerState(f);
    except
      break;
    end;
  end;
  NetShutdown(s);
  NetClose(s);
end;

procedure TNetGateway.StartRelay(s:TNetSocket; const Group:String; AllowOther:Boolean);
var
  w:TRedundancyFrameWriter;
  granted:Boolean;
  loc:TRedundancyChannel;
  relay:TNetRelay;
begin
  FLock.Enter;
  try
    granted:=FGranted.IndexOf(Group)>=0;
  finally
    FLock.Leave;
  end;
  loc:=nil;
  if granted then
    loc:=FMgr.Local.Connect(FMgr.Scoped(Group), AllowOther);
  w.Init(gwRelay);
  w.U8(Ord(loc<>nil));
  if (not SockSendFrame(s, w.Frame)) or (loc=nil) then begin
    loc.Free;
    NetClose(s);
    exit;
  end;
  relay:=TNetRelay.Create(TNetChannel.Create(s), loc);
  FLock.Enter;
  try
    if FStop then begin
      relay.Free;
      exit;
    end;
    FRelays.Add(relay);
    relay.Start;
  finally
    FLock.Leave;
  end;
end;

{ TNetListener }

destructor TNetListener.Destroy;
begin
  Close;
  FInner.Free;
  inherited Destroy;
end;

procedure TNetListener.Close;
begin
  if FClosed then exit;
  FClosed:=true;
  FInner.Close;
  if FMgr<>nil then
    FMgr.ListenerGone(Self, FGroup);
end;

function TNetListener.Revoked:Boolean;
begin
  Result:=(FMgr=nil) or not FMgr.IsGranted(FGroup);
end;

{ TNetManagerThread }

constructor TNetManagerThread.Create(aMgr:TRedundancyManager);
begin
  FMgr:=aMgr;
  inherited Create(false);
end;

procedure TNetManagerThread.Execute;
var
  tick:Cardinal;
begin
  tick:=FMgr.FHeartbeatInterval div 4;
  if tick<20 then tick:=20;
  while not Terminated do begin
    try
      FMgr.ClientStep;
    except
      on e:Exception do
        FMgr.Log('manager step failed: '+e.Message);
    end;
    FMgr.FWake.WaitFor(tick);
  end;
end;

{ TRedundancyHost }

constructor TRedundancyHost.Create(ACollection:TCollection);
begin
  inherited Create(ACollection);
  FPort:=RedundancyDefaultPort;
end;

procedure TRedundancyHost.Assign(Source:TPersistent);
begin
  if Source is TRedundancyHost then begin
    FHostName:=TRedundancyHost(Source).FHostName;
    FAddress:=TRedundancyHost(Source).FAddress;
    FPort:=TRedundancyHost(Source).FPort;
    FPriority:=TRedundancyHost(Source).FPriority;
  end else
    inherited Assign(Source);
end;

function TRedundancyHost.GetDisplayName:String;
begin
  if FHostName<>'' then
    Result:=Format('%s (%d)', [FHostName, FPriority])
  else
    Result:=inherited GetDisplayName;
end;

function TRedundancyHost.EffectiveAddress:String;
begin
  Result:=FAddress;
  if Result='' then Result:=FHostName;
end;

{ TRedundancyHosts }

constructor TRedundancyHosts.Create(AOwner:TPersistent);
begin
  inherited Create(AOwner, TRedundancyHost);
end;

function TRedundancyHosts.GetItem(Index:LongInt):TRedundancyHost;
begin
  Result:=TRedundancyHost(inherited Items[Index]);
end;

function TRedundancyHosts.Add:TRedundancyHost;
begin
  Result:=TRedundancyHost(inherited Add);
end;

function TRedundancyHosts.Find(const aHostName:String):TRedundancyHost;
var
  i:LongInt;
begin
  for i:=0 to Count-1 do
    if SameText(Items[i].HostName, aHostName) then
      exit(Items[i]);
  Result:=nil;
end;

{ TRedundancyManager }

constructor TRedundancyManager.Create(AOwner:TComponent);
begin
  inherited Create(AOwner);
  FHosts:=TRedundancyHosts.Create(Self);
  FHeartbeatInterval:=500;
  FHeartbeatTimeout:=2000;
  FPreempt:=true;
  FPreemptDelay:=10000;
  FLock:=TCriticalSection.Create;
  FWake:=TEvent.Create(nil, false, false, '');
  FJoins:=TStringList.Create;
  FJoins.Sorted:=true;
  FJoins.CaseSensitive:=true;
  FView:=TStringList.Create;
  FView.Sorted:=true;
  FView.CaseSensitive:=true;
  FView.OwnsObjects:=true;
  FListeners:=TList.Create;
end;

destructor TRedundancyManager.Destroy;
begin
  //the drivers let go of it first: their agents may be inside it
  DetachUsers;
  StopAll;
  FListeners.Free;
  FView.Free;
  FJoins.Free;
  FWake.Free;
  FLock.Free;
  FHosts.Free;
  inherited Destroy;
end;

procedure TRedundancyManager.StopAll;
var
  i:LongInt;
begin
  FStopping:=true;
  if FThread<>nil then begin
    FThread.Terminate;
    FWake.SetEvent;
    FThread.WaitFor;
    FreeAndNil(FThread);
  end;
  FreeAndNil(FGwChannel);
  FreeAndNil(FGateway);
  //listeners nobody freed (should not happen) no longer reach this manager
  FLock.Enter;
  try
    for i:=0 to FListeners.Count-1 do
      TNetListener(FListeners[i]).FMgr:=nil;
    FListeners.Clear;
  finally
    FLock.Leave;
  end;
end;

procedure TRedundancyManager.SetHosts(AValue:TRedundancyHosts);
begin
  FHosts.Assign(AValue);
end;

function TRedundancyManager.Local:TRedundancyTransport;
begin
  Result:=FLocalTransport;
  if Result=nil then Result:=LocalRedundancyTransport;
end;

function TRedundancyManager.Scoped(const Group:String):String;
begin
  //several simulated hosts may share one machine (and one local transport)
  Result:=FHostName+'/'+Group;
end;

procedure TRedundancyManager.Log(const Msg:String);
begin
  if PSLogWants(lcConnection, llInfo) then
    PSLog(Self, lcConnection, llInfo, 'redundancy: '+Msg);
end;

function TRedundancyManager.EffectiveHost:String;
begin
  Result:=GetEnvironmentVariable(RedundancyHostEnv);
  if Result='' then Result:=FThisHost;
  if Result='' then
    {$IFDEF UNIX}
    Result:=GetHostName;
    {$ELSE}
    Result:=GetEnvironmentVariable('COMPUTERNAME');
    {$ENDIF}
end;

procedure TRedundancyManager.EnsureStarted;
var
  h:TRedundancyHost;
  why:String;
begin
  if csDesigning in ComponentState then exit;
  FLock.Enter;
  try
    if FStarted or FStopping then exit;
    FStarted:=true;
    FHostName:=EffectiveHost;
    h:=FHosts.Find(FHostName);
    why:='';
    if h=nil then
      why:='this host ('+FHostName+') is not in Hosts'
    else if FSharedSecret='' then
      why:='SharedSecret is empty';
    if why<>'' then begin
      FBroken:=true;
      Log('the manager does not run: '+why);
      exit;
    end;
    if FHeartbeatInterval<20 then FHeartbeatInterval:=20;
    if FHeartbeatTimeout<2*FHeartbeatInterval then FHeartbeatTimeout:=2*FHeartbeatInterval;
    FViewLostAt:=GetTickCount64;
    FThread:=TNetManagerThread.Create(Self);
  finally
    FLock.Leave;
  end;
end;

procedure TRedundancyManager.Changed;
begin
  FDirty:=true;
  FWake.SetEvent;
end;

procedure TRedundancyManager.Join(const Group:String; CanBeMaster:Boolean);
var
  i:LongInt;
  v:PtrInt;
begin
  EnsureStarted;
  FLock.Enter;
  try
    //packed counters: drivers in the group (low 16 bits), candidates (high bits)
    i:=FJoins.IndexOf(Group);
    if i<0 then i:=FJoins.AddObject(Group, nil);
    v:=PtrInt(FJoins.Objects[i])+1;
    if CanBeMaster then inc(v, $10000);
    FJoins.Objects[i]:=TObject(v);
    Changed;
  finally
    FLock.Leave;
  end;
end;

procedure TRedundancyManager.Part(const Group:String; CanBeMaster:Boolean);
var
  i:LongInt;
  v:PtrInt;
begin
  FLock.Enter;
  try
    i:=FJoins.IndexOf(Group);
    if i<0 then exit;
    v:=PtrInt(FJoins.Objects[i])-1;
    if CanBeMaster then dec(v, $10000);
    if (v and $FFFF)<=0 then
      FJoins.Delete(i)
    else
      FJoins.Objects[i]:=TObject(v);
    Changed;
  finally
    FLock.Leave;
  end;
end;

function TRedundancyManager.JoinsFrame:TBytes;
var
  w:TRedundancyFrameWriter;
  i, j, held:LongInt;
  v:PtrInt;
  f:Byte;
begin
  w.Init(lgJoins);
  w.U32(FJoins.Count);
  for i:=0 to FJoins.Count-1 do begin
    v:=PtrInt(FJoins.Objects[i]);
    f:=gfJoined;
    if (v shr 16)>0 then f:=f or gfCandidate;
    held:=0;
    for j:=0 to FListeners.Count-1 do
      if (TNetListener(FListeners[j]).FGroup=FJoins[i]) and not TNetListener(FListeners[j]).FClosed then
        inc(held);
    if held>0 then f:=f or gfMaster;
    w.Str(FJoins[i]);
    w.U8(f);
  end;
  Result:=w.Frame;
end;

procedure TRedundancyManager.ClientStep;
var
  ch:TRedundancyChannel;
  gw:TNetGateway;
  l:TRedundancyListener;
  frame:TBytes;
  i:LongInt;
begin
  //the link to the gateway of this host
  if (FGwChannel<>nil) and FGwChannel.Closed then begin
    FLock.Enter;
    try
      ch:=FGwChannel;
      FGwChannel:=nil;
      FViewOk:=false;
      FViewLostAt:=GetTickCount64;
    finally
      FLock.Leave;
    end;
    ch.Free;
    Log('lost the gateway of this host');
  end;
  if FGwChannel=nil then begin
    if FGateway=nil then begin
      gw:=TNetGateway.Create(Self);
      l:=Local.TryListen(Scoped('#gateway'), @gw.AcceptClient, false);
      if l<>nil then begin
        gw.Start(l);
        FGateway:=gw;
      end else
        gw.Free;
    end;
    ch:=Local.Connect(Scoped('#gateway'), false);
    if ch<>nil then begin
      ch.OnFrame:=@GwFrame;
      ch.OnClosed:=@GwClosed;
      FLock.Enter;
      try
        FGwChannel:=ch;
        FDirty:=true;
      finally
        FLock.Leave;
      end;
      ch.Start;
    end;
  end;

  FLock.Enter;
  try
    //no gateway for too long: this host can no longer tell whether it is the master
    if not FViewOk and (GetTickCount64-FViewLostAt>FHeartbeatTimeout) then
      for i:=0 to FView.Count-1 do
        with TNetViewEntry(FView.Objects[i]) do begin
          Granted:=false;
          Host:='';
        end;
    frame:=nil;
    if FDirty and (FGwChannel<>nil) then begin
      FDirty:=false;
      frame:=JoinsFrame;
    end;
  finally
    FLock.Leave;
  end;
  if frame<>nil then
    FGwChannel.Send(frame);
end;

procedure TRedundancyManager.GwFrame(Sender:TRedundancyChannel; const Frame:TBytes);
var
  r:TRedundancyFrameReader;
  i, n:LongInt;
  e:TNetViewEntry;
  g:String;
  fresh:TStringList;
begin
  fresh:=TStringList.Create;
  fresh.Sorted:=true;
  fresh.CaseSensitive:=true;
  fresh.OwnsObjects:=true;
  try
    try
      r.Init(Frame);
      if r.MsgType<>lgView then exit;
      n:=r.U32;
      for i:=1 to n do begin
        g:=r.Str;
        e:=TNetViewEntry.Create;
        fresh.AddObject(g, e);
        e.Granted:=r.U8<>0;
        e.Host:=r.Str;
        e.Address:=r.Str;
        e.Port:=r.U16;
      end;
    except
      exit;
    end;
    FLock.Enter;
    try
      //the old entries are freed, the new ones move over
      FView.Clear;
      for i:=0 to fresh.Count-1 do
        FView.AddObject(fresh[i], fresh.Objects[i]);
      fresh.OwnsObjects:=false;
      fresh.Clear;
      FViewOk:=true;
    finally
      FLock.Leave;
    end;
  finally
    fresh.Free;
  end;
end;

procedure TRedundancyManager.GwClosed(Sender:TObject);
begin
  FWake.SetEvent;
end;

function TRedundancyManager.IsGranted(const Group:String):Boolean;
var
  i:LongInt;
begin
  FLock.Enter;
  try
    i:=FView.IndexOf(Group);
    Result:=(i>=0) and TNetViewEntry(FView.Objects[i]).Granted;
  finally
    FLock.Leave;
  end;
end;

function TRedundancyManager.MasterHostOf(const Group:String):String;
var
  i:LongInt;
begin
  FLock.Enter;
  try
    i:=FView.IndexOf(Group);
    if i>=0 then
      Result:=TNetViewEntry(FView.Objects[i]).Host
    else
      Result:='';
  finally
    FLock.Leave;
  end;
end;

function TRedundancyManager.IsGateway:Boolean;
begin
  Result:=FGateway<>nil;
end;

procedure TRedundancyManager.ListenerGone(L:TObject; const Group:String);
begin
  FLock.Enter;
  try
    FListeners.Remove(L);
    Changed;
  finally
    FLock.Leave;
  end;
end;

function TRedundancyManager.TryListen(const Group:String; OnAccept:TRedundancyAcceptEvent;
  AllowOtherUsers:Boolean):TRedundancyListener;
var
  inner:TRedundancyListener;
  l:TNetListener;
begin
  Result:=nil;
  EnsureStarted;
  if FBroken or FStopping or not IsGranted(Group) then exit;
  inner:=Local.TryListen(Scoped(Group), OnAccept, AllowOtherUsers);
  if inner=nil then exit;
  l:=TNetListener.Create;
  l.FMgr:=Self;
  l.FInner:=inner;
  l.FGroup:=Group;
  FLock.Enter;
  try
    FListeners.Add(l);
    Changed;
  finally
    FLock.Leave;
  end;
  Result:=l;
end;

function TRedundancyManager.Connect(const Group:String; AllowOtherUsers:Boolean):TRedundancyChannel;
var
  i:LongInt;
  isMaster:Boolean;
  mHost, mAddress:String;
  mPort:Word;
  s:TNetSocket;
  e:TNetViewEntry;
begin
  Result:=nil;
  EnsureStarted;
  if FBroken or FStopping then exit;
  FLock.Enter;
  try
    i:=FView.IndexOf(Group);
    if i<0 then exit;
    e:=TNetViewEntry(FView.Objects[i]);
    isMaster:=e.Granted;
    mHost:=e.Host;
    mAddress:=e.Address;
    mPort:=e.Port;
  finally
    FLock.Leave;
  end;
  if isMaster then
    exit(Local.Connect(Scoped(Group), AllowOtherUsers));
  if mHost='' then exit;
  //the master is on another host: through its gateway
  s:=NetConnect(mAddress, mPort, FHeartbeatTimeout, @FStopping);
  if s=NoSocket then exit;
  if not ClientHandshake(s, FSharedSecret, kindRelay, FHostName, mHost, Group, AllowOtherUsers,
                         FHeartbeatTimeout, @FStopping) then begin
    NetClose(s);
    exit;
  end;
  Result:=TNetChannel.Create(s);
end;

{$IFDEF WINDOWS}
var
  wsa:TWSAData;
initialization
  WSAStartup($0202, wsa);
finalization
  WSACleanup;
{$ENDIF}
end.
