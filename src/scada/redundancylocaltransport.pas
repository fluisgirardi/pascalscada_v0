{$i ../common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Transporte de redundancia entre processos da mesma maquina.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  A eleicao usa o que o sistema garante ser atomico e liberado quando o
  processo morre:
  - Linux: socket Unix no namespace abstrato (bind falha se o nome existe).
  - BSD/macOS: flock num arquivo de trava + socket Unix numa pasta 0700 do
    usuario.
  - Windows: named pipe criado com FILE_FLAG_FIRST_PIPE_INSTANCE.
  O nome vem do hash do grupo. Sem segredo compartilhado so' processos do
  mesmo usuario se falam (credenciais do socket, permissoes da pasta, DACL do
  pipe e o dono do processo do outro lado); com segredo, outros usuarios
  podem se ligar e o handshake (HMAC) decide.

  Os quadros vao com 4 bytes de tamanho na frente. Cada canal tem uma thread
  de leitura e uma de escrita: Send so' enfileira, e um seguidor travado
  (que nao le) faz o canal fechar quando a fila passa do limite, em vez de
  travar o mestre.
}
{$ELSE}
{:
  @abstract(Redundancy transport between processes of the same machine.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  The election uses what the system guarantees to be atomic and released when
  the process dies:
  - Linux: a Unix socket in the abstract namespace (bind fails if the name exists).
  - BSD/macOS: flock on a lock file + a Unix socket in a 0700 folder of the user.
  - Windows: a named pipe created with FILE_FLAG_FIRST_PIPE_INSTANCE.
  The name comes from the hash of the group. With no shared secret only
  processes of the same user talk (socket credentials, folder permissions, the
  pipe's DACL and the owner of the process on the other end); with a secret,
  other users may connect and the handshake (HMAC) decides.

  Frames go with 4 bytes of length in front. Each channel has a reader thread
  and a writer thread: Send only queues, and a stuck follower (one that does
  not read) makes the channel close when the queue goes over the limit,
  instead of stalling the master.
}
{$ENDIF}
unit redundancylocaltransport;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, syncobjs, redundancytypes
  {$IFDEF UNIX}, BaseUnix, Unix, Sockets{$ENDIF}
  {$IFDEF WINDOWS}, Windows{$ENDIF};

const
  //: Largest frame accepted from the other end.
  RedundancyMaxFrame  = 16*1024*1024;
  //: Bytes waiting to be sent before the channel gives up on a peer that does not read.
  RedundancyMaxQueued = 64*1024*1024;

type

  TStreamChannelThread = class;

  { TStreamRedundancyChannel }

  //: A channel over a byte stream (socket, pipe): framing, reader and writer threads.
  TStreamRedundancyChannel = class(TRedundancyChannel)
  private
    FLock:syncobjs.TCriticalSection;
    FQueue:TList;          //of PBytes (frames with their length in front)
    FQueued:Int64;
    FSignal:syncobjs.TEvent;
    FClosing:Boolean;      //no more sends; the writer drains the queue and shuts the stream
    FShut:Boolean;
    FStarted:Boolean;
    FClosedNotified:Boolean;
    FReader, FWriter:TStreamChannelThread;
    procedure ReaderLoop;
    procedure WriterLoop;
    function  ReadExact(Buf:PByte; Count:LongInt):Boolean;
    function  WriteExact(Buf:PByte; Count:LongInt):Boolean;
    procedure ShutOnce;
  protected
    //: Blocking read: bytes read (>0), or <=0 when the stream ended or failed.
    function  RawRead(Buf:PByte; Count:LongInt):LongInt; virtual; abstract;
    //: Blocking write: bytes written (>0), or <=0 on failure.
    function  RawWrite(Buf:PByte; Count:LongInt):LongInt; virtual; abstract;
    //: Makes RawRead/RawWrite return at once, from any thread.
    procedure RawShutdown; virtual; abstract;
    //: Releases the handle; the threads are gone already.
    procedure RawRelease; virtual; abstract;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Start; override;
    function  Send(const Frame:TBytes):Boolean; override;
    procedure Close; override;
    function  Closed:Boolean; override;
  end;

  { TStreamChannelThread }

  TStreamChannelThread = class(TThread)
  private
    FChannel:TStreamRedundancyChannel;
    FReader:Boolean;
  protected
    procedure Execute; override;
  public
    constructor Create(aChannel:TStreamRedundancyChannel; aReader:Boolean);
  end;

  { TLocalRedundancyTransport }

  //: Elects and connects through the OS (see the unit description).
  TLocalRedundancyTransport = class(TRedundancyTransport)
  public
    function TryListen(const Group:String; OnAccept:TRedundancyAcceptEvent;
                       AllowOtherUsers:Boolean):TRedundancyListener; override;
    function Connect(const Group:String; AllowOtherUsers:Boolean):TRedundancyChannel; override;
    //: The OS name the group is elected under (socket name, socket path or pipe name).
    class function EndpointName(const Group:String):String;
  end;

{$IFDEF PORTUGUES}
//: O transporte local compartilhado: o padrao dos drivers redundantes.
{$ELSE}
//: The shared local transport: the default of the redundant drivers.
{$ENDIF}
function LocalRedundancyTransport:TLocalRedundancyTransport;

implementation

uses redundancyauth;

type
  PBytes = ^TBytes;

function GroupHash(const Group:String):String;
begin
  Result:=Copy(RedundancyHex(RedundancySHA256(RedundancyBytes(Group))), 1, 32);
end;

{ TStreamChannelThread }

constructor TStreamChannelThread.Create(aChannel:TStreamRedundancyChannel; aReader:Boolean);
begin
  FChannel:=aChannel;
  FReader:=aReader;
  inherited Create(false);
end;

procedure TStreamChannelThread.Execute;
begin
  if FReader then
    FChannel.ReaderLoop
  else
    FChannel.WriterLoop;
end;

{ TStreamRedundancyChannel }

constructor TStreamRedundancyChannel.Create;
begin
  inherited Create;
  FLock:=syncobjs.TCriticalSection.Create;
  FQueue:=TList.Create;
  FSignal:=syncobjs.TEvent.Create(nil, false, false, '');
end;

destructor TStreamRedundancyChannel.Destroy;
var
  i:LongInt;
  t0:QWord;
  empty:Boolean;
begin
  Close;
  if FWriter<>nil then begin
    //a short while to send what was queued (a reject, a last reply), then the stream is cut
    t0:=GetTickCount64;
    repeat
      FLock.Enter;
      try
        empty:=FQueue.Count=0;
      finally
        FLock.Leave;
      end;
      if empty or (GetTickCount64-t0>500) then break;
      Sleep(5);
    until false;
  end;
  ShutOnce;
  FSignal.SetEvent;
  if FWriter<>nil then begin
    FWriter.WaitFor;
    FreeAndNil(FWriter);
  end;
  if FReader<>nil then begin
    FReader.WaitFor;
    FreeAndNil(FReader);
  end;
  RawRelease;
  for i:=0 to FQueue.Count-1 do
    Dispose(PBytes(FQueue[i]));
  FQueue.Free;
  FSignal.Free;
  FLock.Free;
  inherited Destroy;
end;

procedure TStreamRedundancyChannel.ShutOnce;
var
  doIt:Boolean;
begin
  FLock.Enter;
  try
    doIt:=not FShut;
    FShut:=true;
  finally
    FLock.Leave;
  end;
  if doIt then RawShutdown;
end;

procedure TStreamRedundancyChannel.Start;
begin
  if FStarted then exit;
  FStarted:=true;
  FWriter:=TStreamChannelThread.Create(Self, false);
  FReader:=TStreamChannelThread.Create(Self, true);
end;

function TStreamRedundancyChannel.Send(const Frame:TBytes):Boolean;
var
  p:PBytes;
  n:LongWord;
  overflow:Boolean;
begin
  Result:=false;
  if (Length(Frame)=0) or (Length(Frame)>RedundancyMaxFrame) then exit;
  overflow:=false;
  FLock.Enter;
  try
    if FClosing then exit;
    if FQueued+Length(Frame)>RedundancyMaxQueued then
      overflow:=true
    else begin
      New(p);
      SetLength(p^, Length(Frame)+4);
      n:=Length(Frame);
      p^[0]:=n and $FF;
      p^[1]:=(n shr 8) and $FF;
      p^[2]:=(n shr 16) and $FF;
      p^[3]:=(n shr 24) and $FF;
      Move(Frame[0], p^[4], n);
      FQueue.Add(p);
      inc(FQueued, Length(p^));
      Result:=true;
    end;
  finally
    FLock.Leave;
  end;
  if overflow then begin
    //the other end does not read: better to drop it than to hold everybody
    FLock.Enter;
    try
      FClosing:=true;
    finally
      FLock.Leave;
    end;
    ShutOnce;
  end;
  FSignal.SetEvent;
end;

procedure TStreamRedundancyChannel.Close;
var
  started:Boolean;
begin
  FLock.Enter;
  try
    FClosing:=true;
    started:=FStarted;
  finally
    FLock.Leave;
  end;
  if not started then
    ShutOnce;  //no writer to drain the queue
  FSignal.SetEvent;
end;

function TStreamRedundancyChannel.Closed:Boolean;
begin
  FLock.Enter;
  try
    Result:=FClosing or FShut;
  finally
    FLock.Leave;
  end;
end;

function TStreamRedundancyChannel.ReadExact(Buf:PByte; Count:LongInt):Boolean;
var
  n:LongInt;
begin
  while Count>0 do begin
    n:=RawRead(Buf, Count);
    if n<=0 then exit(false);
    inc(Buf, n);
    dec(Count, n);
  end;
  Result:=true;
end;

function TStreamRedundancyChannel.WriteExact(Buf:PByte; Count:LongInt):Boolean;
var
  n:LongInt;
begin
  while Count>0 do begin
    n:=RawWrite(Buf, Count);
    if n<=0 then exit(false);
    inc(Buf, n);
    dec(Count, n);
  end;
  Result:=true;
end;

procedure TStreamRedundancyChannel.ReaderLoop;
var
  hdr:array[0..3] of Byte;
  len:LongWord;
  f:TBytes;
begin
  try
    while ReadExact(@hdr[0], 4) do begin
      len:=LongWord(hdr[0]) or (LongWord(hdr[1]) shl 8) or (LongWord(hdr[2]) shl 16) or (LongWord(hdr[3]) shl 24);
      if (len=0) or (len>RedundancyMaxFrame) then break;
      SetLength(f, len);
      if not ReadExact(@f[0], len) then break;
      if Assigned(OnFrame) then
        try
          OnFrame(Self, f);
        except
          //a handler must not kill the channel
        end;
    end;
  finally
    FLock.Enter;
    try
      FClosing:=true;
    finally
      FLock.Leave;
    end;
    ShutOnce;
    FSignal.SetEvent;
    if not FClosedNotified then begin
      FClosedNotified:=true;
      if Assigned(OnClosed) then
        try
          OnClosed(Self);
        except
        end;
    end;
  end;
end;

procedure TStreamRedundancyChannel.WriterLoop;
var
  p:PBytes;
  closing, shut:Boolean;
begin
  repeat
    p:=nil;
    FLock.Enter;
    try
      shut:=FShut;
      closing:=FClosing;
      if (not shut) and (FQueue.Count>0) then begin
        p:=PBytes(FQueue[0]);
        FQueue.Delete(0);
        dec(FQueued, Length(p^));
      end;
    finally
      FLock.Leave;
    end;
    if shut then exit;
    if p=nil then begin
      if closing then begin
        //everything queued before the close went out: now the stream ends
        ShutOnce;
        exit;
      end;
      FSignal.WaitFor(200);
      continue;
    end;
    try
      if not WriteExact(@p^[0], Length(p^)) then begin
        ShutOnce;
        exit;
      end;
    finally
      Dispose(p);
    end;
  until false;
end;

{$IFDEF UNIX}
////////////////////////////////////////////////////////////////////////////////
// Unix: Unix sockets
////////////////////////////////////////////////////////////////////////////////

type

  { TUnixSocketChannel }

  TUnixSocketChannel = class(TStreamRedundancyChannel)
  private
    FSock:cint;
  protected
    function  RawRead(Buf:PByte; Count:LongInt):LongInt; override;
    function  RawWrite(Buf:PByte; Count:LongInt):LongInt; override;
    procedure RawShutdown; override;
    procedure RawRelease; override;
  public
    constructor Create(aSock:cint);
  end;

  TUnixListener = class;

  TUnixAcceptThread = class(TThread)
  private
    FListener:TUnixListener;
  protected
    procedure Execute; override;
  end;

  { TUnixListener }

  TUnixListener = class(TRedundancyListener)
  private
    FSock:cint;
    FLockFd:cint;          //BSD/macOS: the flock'ed file
    FSocketPath:String;    //BSD/macOS: removed on close
    FAllowOthers:Boolean;
    FOnAccept:TRedundancyAcceptEvent;
    FThread:TUnixAcceptThread;
    FClosed:Boolean;
  public
    destructor Destroy; override;
    procedure Close; override;
  end;

const
  {$IF declared(MSG_NOSIGNAL)}
  SendFlags = MSG_NOSIGNAL;
  {$ELSE}
  SendFlags = 0;
  {$ENDIF}

procedure NoSigPipe(aSock:cint);
{$IF declared(SO_NOSIGPIPE)}
var
  one:cint;
{$ENDIF}
begin
  {$IF declared(SO_NOSIGPIPE)}
  one:=1;
  fpsetsockopt(aSock, SOL_SOCKET, SO_NOSIGPIPE, @one, SizeOf(one));
  {$ENDIF}
end;

//: Whether the process on the other end of aSock runs as this user.
function PeerIsSameUser(aSock:cint):Boolean;
{$IFDEF LINUX}
var
  cred:ucred;
  len:TSockLen;
begin
  len:=SizeOf(cred);
  if fpgetsockopt(aSock, SOL_SOCKET, SO_PEERCRED, @cred, @len)<>0 then exit(false);
  Result:=cred.uid=fpgeteuid;
end;
{$ELSE}
begin
  //the socket lives in a 0700 folder of this user: nobody else reaches it
  Result:=true;
end;
{$ENDIF}

{$IFNDEF LINUX}
function UserFolder:String;
var
  base:String;
  st:Stat;
begin
  base:=GetEnvironmentVariable('TMPDIR');
  if base='' then base:='/tmp';
  Result:=IncludeTrailingPathDelimiter(base)+'pascalscada-'+IntToStr(fpgeteuid);
  fpMkdir(Result, &700);
  //it must be ours and closed to the others (and not a link put there by someone else)
  if (fpLStat(Result, st)<>0) or (not fpS_ISDIR(st.st_mode)) or
     (st.st_uid<>fpgeteuid) or ((st.st_mode and &077)<>0) then
    raise Exception.CreateFmt('redundancy: the folder %s is not private to this user', [Result]);
end;
{$ENDIF}

{$IFDEF UNIX}
const
  PS_FD_CLOEXEC = 1; //FD_CLOEXEC, the same on every POSIX system (not declared by the Linux RTL)
{$ENDIF}

//a child process (a session, the dbus-daemon a session starts...) must not keep it: a
//listener left open in a process that never accepts takes the group away for good
procedure CloseOnExec(fd:cint);
begin
  if fd>=0 then fpfcntl(fd, F_SETFD, PS_FD_CLOEXEC);
end;

function MakeAddress(const Group:String; out Addr:sockaddr_un; out Len:TSockLen):Boolean;
var
  name:String;
begin
  FillChar(Addr, SizeOf(Addr), 0);
  Addr.sun_family:=AF_UNIX;
  {$IFDEF LINUX}
  //abstract namespace: sun_path starts with a zero byte, no file anywhere
  name:='pascalscada-redundancy/'+GroupHash(Group);
  Move(name[1], Addr.sun_path[1], Length(name));
  Len:=SizeOf(Addr.sun_family)+1+Length(name);
  {$ELSE}
  name:=UserFolder+'/'+GroupHash(Group)+'.sock';
  if Length(name)>=100 then exit(false);
  Move(name[1], Addr.sun_path[0], Length(name));
  //the size of the address up to the end of the path (SUN_LEN), not SizeOf(Addr): FPC
  //declares 108 bytes of path, the BSD kernels take 104 and refuse a longer address
  //(bind and connect failed with EINVAL on FreeBSD)
  Len:=SizeOf(Addr)-SizeOf(Addr.sun_path)+Length(name)+1;
  {$ENDIF}
  //the same condition under which the Sockets unit declares sun_len
  {$IF defined(FreeBSD) or defined(Darwin) or defined(Haiku) or defined(OpenBSD)}
  Addr.sun_len:=Len;
  {$IFEND}
  Result:=true;
end;

{ TUnixSocketChannel }

constructor TUnixSocketChannel.Create(aSock:cint);
begin
  inherited Create;
  FSock:=aSock;
  NoSigPipe(FSock);
end;

function TUnixSocketChannel.RawRead(Buf:PByte; Count:LongInt):LongInt;
begin
  repeat
    Result:=fprecv(FSock, Buf, Count, 0);
  until (Result>=0) or (fpgeterrno<>ESysEINTR);
end;

function TUnixSocketChannel.RawWrite(Buf:PByte; Count:LongInt):LongInt;
begin
  repeat
    Result:=fpsend(FSock, Buf, Count, SendFlags);
  until (Result>=0) or (fpgeterrno<>ESysEINTR);
end;

procedure TUnixSocketChannel.RawShutdown;
begin
  fpshutdown(FSock, SHUT_RDWR);
end;

procedure TUnixSocketChannel.RawRelease;
begin
  if FSock>=0 then CloseSocket(FSock);
  FSock:=-1;
end;

{ TUnixAcceptThread }

procedure TUnixAcceptThread.Execute;
var
  fds:TFDSet;
  tv:TTimeVal;
  fd:cint;
  ch:TUnixSocketChannel;
begin
  while not Terminated do begin
    fpFD_ZERO(fds);
    fpFD_SET(FListener.FSock, fds);
    tv.tv_sec:=0;
    tv.tv_usec:=100000;
    if fpSelect(FListener.FSock+1, @fds, nil, nil, @tv)<=0 then continue;
    if Terminated then break;
    fd:=fpaccept(FListener.FSock, nil, nil);
    if fd<0 then continue;
    CloseOnExec(fd);
    if not (FListener.FAllowOthers or PeerIsSameUser(fd)) then begin
      CloseSocket(fd);
      continue;
    end;
    ch:=TUnixSocketChannel.Create(fd);
    if Assigned(FListener.FOnAccept) then
      FListener.FOnAccept(ch)
    else
      ch.Free;
  end;
end;

{ TUnixListener }

procedure TUnixListener.Close;
begin
  if FClosed then exit;
  FClosed:=true;
  if FThread<>nil then begin
    FThread.Terminate;
    FThread.WaitFor;
    FreeAndNil(FThread);
  end;
  if FSock>=0 then CloseSocket(FSock);
  FSock:=-1;
  //the file goes while the lock is still held: a new master never loses its socket to it
  if FSocketPath<>'' then fpUnlink(FSocketPath);
  if FLockFd>=0 then fpClose(FLockFd);
  FLockFd:=-1;
end;

destructor TUnixListener.Destroy;
begin
  Close;
  inherited Destroy;
end;

{ TLocalRedundancyTransport (Unix) }

function TLocalRedundancyTransport.TryListen(const Group:String; OnAccept:TRedundancyAcceptEvent;
  AllowOtherUsers:Boolean):TRedundancyListener;
var
  addr:sockaddr_un;
  len:TSockLen;
  s, lockFd:cint;
  l:TUnixListener;
  path:String;
begin
  Result:=nil;
  if not MakeAddress(Group, addr, len) then exit;
  lockFd:=-1;
  path:='';
  {$IFNDEF LINUX}
  path:=StrPas(@addr.sun_path[0]);
  lockFd:=fpOpen(ChangeFileExt(path, '.lock'), O_RDWR or O_CREAT, &600);
  if lockFd<0 then exit;
  CloseOnExec(lockFd);
  if fpFlock(lockFd, LOCK_EX or LOCK_NB)<>0 then begin
    fpClose(lockFd);
    exit;
  end;
  //we hold the lock: a socket file there is from a master that died
  fpUnlink(path);
  {$ENDIF}
  s:=fpsocket(AF_UNIX, SOCK_STREAM, 0);
  if s<0 then begin
    if lockFd>=0 then fpClose(lockFd);
    exit;
  end;
  CloseOnExec(s);
  if (fpbind(s, psockaddr(@addr), len)<>0) or (fplisten(s, 16)<>0) then begin
    CloseSocket(s);
    if lockFd>=0 then fpClose(lockFd);
    exit;
  end;
  {$IFNDEF LINUX}
  fpChmod(path, &600);
  {$ENDIF}
  l:=TUnixListener.Create;
  l.FSock:=s;
  l.FLockFd:=lockFd;
  l.FSocketPath:=path;
  l.FAllowOthers:=AllowOtherUsers;
  l.FOnAccept:=OnAccept;
  l.FThread:=TUnixAcceptThread.Create(true);
  l.FThread.FListener:=l;
  l.FThread.Start;
  Result:=l;
end;

function TLocalRedundancyTransport.Connect(const Group:String; AllowOtherUsers:Boolean):TRedundancyChannel;
var
  addr:sockaddr_un;
  len, errLen:TSockLen;
  s, flags, err:cint;
  ok:Boolean;
  fds:TFDSet;
  tv:TTimeVal;
begin
  Result:=nil;
  if not MakeAddress(Group, addr, len) then exit;
  s:=fpsocket(AF_UNIX, SOCK_STREAM, 0);
  if s<0 then exit;
  CloseOnExec(s);
  //not blocking: a master that does not accept (its queue is full) must not hold the
  //election thread in connect forever; it is tried again on the next round
  flags:=fpfcntl(s, F_GETFL);
  fpfcntl(s, F_SETFL, flags or O_NONBLOCK);
  if fpconnect(s, psockaddr(@addr), len)<>0 then begin
    ok:=false;
    if fpgeterrno=ESysEINPROGRESS then begin
      fpFD_ZERO(fds);
      fpFD_SET(s, fds);
      tv.tv_sec:=1;
      tv.tv_usec:=0;
      if fpSelect(s+1, nil, @fds, nil, @tv)=1 then begin
        err:=1;
        errLen:=SizeOf(err);
        fpgetsockopt(s, SOL_SOCKET, SO_ERROR, @err, @errLen);
        ok:=err=0;
      end;
    end;
    if not ok then begin
      CloseSocket(s);
      exit;
    end;
  end;
  fpfcntl(s, F_SETFL, flags);
  //a master of another user (one that took the name first) is not ours to follow
  if not (AllowOtherUsers or PeerIsSameUser(s)) then begin
    CloseSocket(s);
    exit;
  end;
  Result:=TUnixSocketChannel.Create(s);
end;

class function TLocalRedundancyTransport.EndpointName(const Group:String):String;
var
  addr:sockaddr_un;
  len:TSockLen;
begin
  if not MakeAddress(Group, addr, len) then exit('');
  {$IFDEF LINUX}
  Result:='@'+StrPas(@addr.sun_path[1]);
  {$ELSE}
  Result:=StrPas(@addr.sun_path[0]);
  {$ENDIF}
end;
{$ENDIF UNIX}

{$IFDEF WINDOWS}
////////////////////////////////////////////////////////////////////////////////
// Windows: named pipes, overlapped
////////////////////////////////////////////////////////////////////////////////

const
  RD_FILE_FLAG_FIRST_PIPE_INSTANCE = $00080000;
  RD_PIPE_REJECT_REMOTE_CLIENTS    = $00000008;
  RD_SECURITY_SQOS_PRESENT         = $00100000;
  RD_SECURITY_IDENTIFICATION       = $00010000;
  RD_SDDL_REVISION_1               = 1;
  RD_PIPE_UNLIMITED_INSTANCES      = 255;
  RD_TOKEN_USER                    = 1;  //TokenUser of TOKEN_INFORMATION_CLASS
  RD_PROCESS_QUERY_LIMITED_INFORMATION = $1000;
  //authenticated users, the system and the administrators
  OthersSDDL = 'D:(A;;GA;;;AU)(A;;GA;;;SY)(A;;GA;;;BA)';

function ConvertStringSecurityDescriptorToSecurityDescriptorA(StringSecurityDescriptor:PAnsiChar;
  StringSDRevision:DWORD; var SecurityDescriptor:Pointer; SecurityDescriptorSize:PDWORD):BOOL;
  stdcall; external 'advapi32.dll';
function ConvertSidToStringSidA(Sid:PSID; var StringSid:PAnsiChar):BOOL;
  stdcall; external 'advapi32.dll';
function GetNamedPipeServerProcessId(Pipe:THandle; var ServerProcessId:ULONG):BOOL;
  stdcall; external 'kernel32.dll';
function GetNamedPipeClientProcessId(Pipe:THandle; var ClientProcessId:ULONG):BOOL;
  stdcall; external 'kernel32.dll';

type

  { TPipeChannel }

  TPipeChannel = class(TStreamRedundancyChannel)
  private
    FPipe:THandle;
    FServer:Boolean;
    FStop:THandle;        //manual reset: set by RawShutdown
    FReadEvt, FWriteEvt:THandle;
    function  DoIO(Buf:PByte; Count:LongInt; Write:Boolean):LongInt;
  protected
    function  RawRead(Buf:PByte; Count:LongInt):LongInt; override;
    function  RawWrite(Buf:PByte; Count:LongInt):LongInt; override;
    procedure RawShutdown; override;
    procedure RawRelease; override;
  public
    constructor Create(aPipe:THandle; aServer:Boolean);
  end;

  TPipeListener = class;

  TPipeAcceptThread = class(TThread)
  private
    FListener:TPipeListener;
    procedure AcceptLoop;
  protected
    procedure Execute; override;
  end;

  { TPipeListener }

  TPipeListener = class(TRedundancyListener)
  private
    FName:String;
    FPipe:THandle;         //the instance waiting for the next follower
    FStop:THandle;
    FMutex:THandle;        //the election: owned by the accept thread while it lives
    FReady, FGo:THandle;   //the thread tells whether it got the mutex; TryListen lets it go on
    FAcquired:Boolean;
    FAllowOthers:Boolean;
    FOnAccept:TRedundancyAcceptEvent;
    FThread:TPipeAcceptThread;
    FClosed:Boolean;
  public
    destructor Destroy; override;
    procedure Close; override;
  end;

function PipeName(const Group:String):String;
begin
  Result:='\\.\pipe\pascalscada-redundancy-'+GroupHash(Group);
end;

//: The SID of the user running process Pid, as text ('' if it cannot be told).
function ProcessUserSid(Pid:DWORD):String;
var
  proc, tok:THandle;
  buf:array[0..511] of Byte;
  len:DWORD;
  sidStr:PAnsiChar;
begin
  Result:='';
  proc:=OpenProcess(RD_PROCESS_QUERY_LIMITED_INFORMATION, false, Pid);
  if proc=0 then exit;
  try
    if not OpenProcessToken(proc, TOKEN_QUERY, tok) then exit;
    try
      if not GetTokenInformation(tok, TTokenInformationClass(RD_TOKEN_USER), @buf[0], SizeOf(buf), len) then exit;
      sidStr:=nil;
      if ConvertSidToStringSidA(PSIDAndAttributes(@buf[0])^.Sid, sidStr) then begin
        Result:=StrPas(sidStr);
        LocalFree(HLOCAL(sidStr));
      end;
    finally
      CloseHandle(tok);
    end;
  finally
    CloseHandle(proc);
  end;
end;

function PeerIsSameUser(Pipe:THandle; Server:Boolean):Boolean;
var
  pid:ULONG;
  mine:String;
begin
  pid:=0;
  if Server then begin
    if not GetNamedPipeClientProcessId(Pipe, pid) then exit(false);
  end else begin
    if not GetNamedPipeServerProcessId(Pipe, pid) then exit(false);
  end;
  mine:=ProcessUserSid(GetCurrentProcessId);
  Result:=(mine<>'') and (ProcessUserSid(pid)=mine);
end;

function NewGroupMutex(const Group:String; AllowOthers:Boolean):THandle;
var
  sa:TSecurityAttributes;
  sd:Pointer;
  psa:PSecurityAttributes;
begin
  sd:=nil;
  psa:=nil;
  if AllowOthers and ConvertStringSecurityDescriptorToSecurityDescriptorA(OthersSDDL, RD_SDDL_REVISION_1, sd, nil) then begin
    sa.nLength:=SizeOf(sa);
    sa.lpSecurityDescriptor:=sd;
    sa.bInheritHandle:=false;
    psa:=@sa;
  end;
  Result:=CreateMutexA(psa, false, PAnsiChar('Local\pascalscada-redundancy-'+GroupHash(Group)));
  if sd<>nil then LocalFree(HLOCAL(sd));
end;

function NewPipeInstance(const Name:String; First, AllowOthers:Boolean):THandle;
var
  sa:TSecurityAttributes;
  sd:Pointer;
  mode:DWORD;
  psa:PSecurityAttributes;
begin
  sd:=nil;
  psa:=nil;
  if AllowOthers and ConvertStringSecurityDescriptorToSecurityDescriptorA(OthersSDDL, RD_SDDL_REVISION_1, sd, nil) then begin
    sa.nLength:=SizeOf(sa);
    sa.lpSecurityDescriptor:=sd;
    sa.bInheritHandle:=false;
    psa:=@sa;
  end;
  mode:=PIPE_ACCESS_DUPLEX or FILE_FLAG_OVERLAPPED;
  if First then mode:=mode or RD_FILE_FLAG_FIRST_PIPE_INSTANCE;
  Result:=CreateNamedPipeA(PAnsiChar(Name), mode,
            PIPE_TYPE_BYTE or PIPE_READMODE_BYTE or PIPE_WAIT or RD_PIPE_REJECT_REMOTE_CLIENTS,
            RD_PIPE_UNLIMITED_INSTANCES, 65536, 65536, 0, psa);
  if sd<>nil then LocalFree(HLOCAL(sd));
end;

{ TPipeChannel }

constructor TPipeChannel.Create(aPipe:THandle; aServer:Boolean);
begin
  inherited Create;
  FPipe:=aPipe;
  FServer:=aServer;
  FStop:=CreateEvent(nil, true, false, nil);
  FReadEvt:=CreateEvent(nil, true, false, nil);
  FWriteEvt:=CreateEvent(nil, true, false, nil);
end;

function TPipeChannel.DoIO(Buf:PByte; Count:LongInt; Write:Boolean):LongInt;
var
  ov:TOverlapped;
  n:DWORD;
  ok:Boolean;
  handles:array[0..1] of THandle;
begin
  Result:=-1;
  FillChar(ov, SizeOf(ov), 0);
  if Write then ov.hEvent:=FWriteEvt else ov.hEvent:=FReadEvt;
  ResetEvent(ov.hEvent);
  n:=0;
  if Write then
    ok:=WriteFile(FPipe, Buf^, Count, n, @ov)
  else
    ok:=ReadFile(FPipe, Buf^, Count, n, @ov);
  if not ok then begin
    if GetLastError<>ERROR_IO_PENDING then exit;
    handles[0]:=ov.hEvent;
    handles[1]:=FStop;
    if WaitForMultipleObjects(2, @handles[0], false, INFINITE)<>WAIT_OBJECT_0 then begin
      //stopped: this thread issued the I/O, so this thread cancels it
      CancelIo(FPipe);
      GetOverlappedResult(FPipe, ov, n, true);
      exit;
    end;
  end;
  if not GetOverlappedResult(FPipe, ov, n, false) then exit;
  if n=0 then exit;
  Result:=n;
end;

function TPipeChannel.RawRead(Buf:PByte; Count:LongInt):LongInt;
begin
  Result:=DoIO(Buf, Count, false);
end;

function TPipeChannel.RawWrite(Buf:PByte; Count:LongInt):LongInt;
begin
  Result:=DoIO(Buf, Count, true);
end;

procedure TPipeChannel.RawShutdown;
begin
  SetEvent(FStop);
end;

procedure TPipeChannel.RawRelease;
begin
  if FPipe<>INVALID_HANDLE_VALUE then begin
    if FServer then DisconnectNamedPipe(FPipe);
    CloseHandle(FPipe);
    FPipe:=INVALID_HANDLE_VALUE;
  end;
  CloseHandle(FStop);
  CloseHandle(FReadEvt);
  CloseHandle(FWriteEvt);
end;

{ TPipeAcceptThread }

procedure TPipeAcceptThread.Execute;
var
  handles:array[0..1] of THandle;
  l:TPipeListener;
begin
  l:=FListener;
  //the election: a mutex is let go by the system when its owner dies, and only its owning
  //thread may release it, so this thread holds it for as long as the listener lives
  case WaitForSingleObject(l.FMutex, 0) of
    WAIT_OBJECT_0, WAIT_ABANDONED: l.FAcquired:=true;
  else
    l.FAcquired:=false;
  end;
  Windows.SetEvent(l.FReady);
  if not l.FAcquired then exit;
  try
    handles[0]:=l.FGo;
    handles[1]:=l.FStop;
    if WaitForMultipleObjects(2, @handles[0], false, INFINITE)<>WAIT_OBJECT_0 then exit;
    AcceptLoop;
  finally
    ReleaseMutex(l.FMutex);
  end;
end;

procedure TPipeAcceptThread.AcceptLoop;
var
  ov:TOverlapped;
  evt:THandle;
  handles:array[0..1] of THandle;
  n:DWORD;
  connected:Boolean;
  next:THandle;
  ch:TPipeChannel;
  l:TPipeListener;
begin
  l:=FListener;
  evt:=CreateEvent(nil, true, false, nil);
  try
    while not Terminated do begin
      FillChar(ov, SizeOf(ov), 0);
      ov.hEvent:=evt;
      ResetEvent(evt);
      connected:=ConnectNamedPipe(l.FPipe, @ov);
      if not connected then
        case GetLastError of
          ERROR_PIPE_CONNECTED: connected:=true;
          ERROR_IO_PENDING: begin
            handles[0]:=evt;
            handles[1]:=l.FStop;
            if WaitForMultipleObjects(2, @handles[0], false, INFINITE)<>WAIT_OBJECT_0 then begin
              CancelIo(l.FPipe);
              GetOverlappedResult(l.FPipe, ov, n, true);
              break;
            end;
            connected:=GetOverlappedResult(l.FPipe, ov, n, false);
          end;
        end;
      if not connected then begin
        //a client that came and went: this instance starts over
        DisconnectNamedPipe(l.FPipe);
        Sleep(10);
        continue;
      end;
      //the next instance is made before this one is handed over: the name never goes free
      next:=NewPipeInstance(l.FName, false, l.FAllowOthers);
      if not (l.FAllowOthers or PeerIsSameUser(l.FPipe, true)) then begin
        DisconnectNamedPipe(l.FPipe);
        if next<>INVALID_HANDLE_VALUE then begin
          CloseHandle(l.FPipe);
          l.FPipe:=next;
        end;
        continue;
      end;
      ch:=TPipeChannel.Create(l.FPipe, true);
      if next=INVALID_HANDLE_VALUE then begin
        //no new instance: the group would be lost if this one closed; keep serving it alone
        l.FPipe:=INVALID_HANDLE_VALUE;
        if Assigned(l.FOnAccept) then l.FOnAccept(ch) else ch.Free;
        break;
      end;
      l.FPipe:=next;
      if Assigned(l.FOnAccept) then l.FOnAccept(ch) else ch.Free;
    end;
  finally
    CloseHandle(evt);
  end;
end;

{ TPipeListener }

procedure TPipeListener.Close;
begin
  if FClosed then exit;
  FClosed:=true;
  SetEvent(FStop);
  if FThread<>nil then begin
    FThread.WaitFor;
    FreeAndNil(FThread);
  end;
  if FPipe<>INVALID_HANDLE_VALUE then CloseHandle(FPipe);
  FPipe:=INVALID_HANDLE_VALUE;
  CloseHandle(FStop);
  CloseHandle(FGo);
  CloseHandle(FReady);
  if FMutex<>0 then CloseHandle(FMutex);
  FMutex:=0;
end;

destructor TPipeListener.Destroy;
begin
  Close;
  inherited Destroy;
end;

{ TLocalRedundancyTransport (Windows) }

function TLocalRedundancyTransport.TryListen(const Group:String; OnAccept:TRedundancyAcceptEvent;
  AllowOtherUsers:Boolean):TRedundancyListener;
var
  h:THandle;
  l:TPipeListener;
begin
  Result:=nil;
  l:=TPipeListener.Create;
  l.FName:=PipeName(Group);
  l.FPipe:=INVALID_HANDLE_VALUE;
  l.FStop:=CreateEvent(nil, true, false, nil);
  l.FGo:=CreateEvent(nil, true, false, nil);
  l.FReady:=CreateEvent(nil, true, false, nil);
  l.FMutex:=NewGroupMutex(Group, AllowOtherUsers);
  l.FAllowOthers:=AllowOtherUsers;
  l.FOnAccept:=OnAccept;
  if l.FMutex=0 then begin
    l.Free;
    exit;
  end;
  l.FThread:=TPipeAcceptThread.Create(true);
  l.FThread.FListener:=l;
  l.FThread.Start;
  WaitForSingleObject(l.FReady, INFINITE);
  if not l.FAcquired then begin
    l.Free;
    exit;
  end;
  //the first instance too: on Windows it also fails for a master of another session
  h:=NewPipeInstance(l.FName, true, AllowOtherUsers);
  if h=INVALID_HANDLE_VALUE then begin
    l.Free;
    exit;
  end;
  l.FPipe:=h;
  Windows.SetEvent(l.FGo);
  Result:=l;
end;

function TLocalRedundancyTransport.Connect(const Group:String; AllowOtherUsers:Boolean):TRedundancyChannel;
var
  h:THandle;
  pname:String;
  tries:LongInt;
begin
  Result:=nil;
  pname:=PipeName(Group);
  for tries:=1 to 3 do begin
    //identification only: a master that took the name cannot act as this process
    h:=CreateFileA(PAnsiChar(pname), GENERIC_READ or GENERIC_WRITE, 0, nil, OPEN_EXISTING,
                   FILE_FLAG_OVERLAPPED or RD_SECURITY_SQOS_PRESENT or RD_SECURITY_IDENTIFICATION, 0);
    if h<>INVALID_HANDLE_VALUE then break;
    if GetLastError<>ERROR_PIPE_BUSY then exit;
    if not WaitNamedPipeA(PAnsiChar(pname), 500) then exit;
  end;
  if h=INVALID_HANDLE_VALUE then exit;
  if not (AllowOtherUsers or PeerIsSameUser(h, false)) then begin
    CloseHandle(h);
    exit;
  end;
  Result:=TPipeChannel.Create(h, false);
end;

class function TLocalRedundancyTransport.EndpointName(const Group:String):String;
begin
  Result:=PipeName(Group);
end;
{$ENDIF WINDOWS}

var
  SharedTransport:TLocalRedundancyTransport;

function LocalRedundancyTransport:TLocalRedundancyTransport;
begin
  Result:=SharedTransport;
end;

initialization
  SharedTransport:=TLocalRedundancyTransport.Create(nil);
finalization
  FreeAndNil(SharedTransport);
end.
