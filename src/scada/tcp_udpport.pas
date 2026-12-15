{$i ../common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Unit que implementa um socket TCP/UDP sobre IP cliente.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)
}
{$ELSE}
{:
  @abstract(Unit that implements a socket client TCP/UDP over IP.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)
}
{$ENDIF}
unit tcp_udpport;

{$I ../common/delphiver.inc}

interface

uses
  Classes, CommPort, commtypes, socket_types, CrossEvent, MessageSpool,
  syncobjs, crossthreads
  {$IFDEF ANDROID}, psjavatcp{$ENDIF}
  {$IF defined(WIN32) or defined(WIN64)} //delphi or lazarus over windows
    , Windows, {$IF defined(WIN32)}JwaWinBase,{$ENDIF}
    {$IFDEF FPC}
    WinSock2,
    {$ELSE}
    WinSock,
    {$ENDIF}
    sockets_w32_w64
  {$ELSE}
  {$IF defined(FPC) AND (defined(UNIX) or defined(WINCE))}
  , Sockets {$IFDEF UNIX}  , sockets_unix, netdb, Unix{$ENDIF}
            {$IFDEF WINCE} , sockets_wince {$ENDIF}
            {$IFDEF FDEBUG}, LCLProc{$ENDIF}
  {$IFEND}
  {$IFEND};

type

  { TConnectThread }

  TConnectThread = class(TpSCADACoreAffinityThread)
  private
    FActive:Boolean;
    FCheckSocket,
    FConnectSocket,
    FDisconnectSocket: TConnectEvent;
    FEnd:TCrossEvent;
    FReconnectSocket: TConnectEvent;
    FMessageQueue:TMessageSpool;

    FAutoReconnect,
    FReconnectInterval,
    FReconnectRetries:Integer;
    function GetEnableAutoReconnect:Boolean;

    function GetReconnectInterval:Integer;
    function GetReconnectRetries:Integer;

    procedure SetReconnectInterval(aValue:Integer);
    procedure SetEnableAutoReconnect(aValue:Boolean);
    procedure SetReconnectRetries(AValue: Integer);
  protected
    procedure Execute; override;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Connect;
    procedure Disconnect;
    procedure NotifyDisconnect;
    procedure WaitEnd;
    procedure StopAutoReconnect;
  published
    property ConnectSocket:TConnectEvent read FConnectSocket write FConnectSocket;
    property ReconnectSocket:TConnectEvent read FReconnectSocket write FReconnectSocket;
    property DisconnectSocket:TConnectEvent read FDisconnectSocket write FDisconnectSocket;
    property CheckSocket:TConnectEvent read FCheckSocket write FCheckSocket;

    property EnableAutoReconnect:Boolean read GetEnableAutoReconnect write SetEnableAutoReconnect;
    property ReconnectInterval:Integer read GetReconnectInterval write SetReconnectInterval;

  end;

  {$IFDEF PORTUGUES}
  {:
  @abstract(Driver genérico para portas TCP/UDP sobre IP. Atualmente funcionando
            para Windows, Linux e FreeBSD.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)
  @seealso(TCommPortDriver)
  }
  {$ELSE}
  {:
  @abstract(TCP/UDP over IP client port driver. Currently working on Windows,
            Linux and FreeBSD.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)
  @seealso(TCommPortDriver)
  }
  {$ENDIF}

  { TTCP_UDPPort }

  TTCP_UDPPort = class(TCommPortDriver)
  private
    fPortID:TPortUniqueID;
    //qualified with the unit name because the Windows unit also declares a
    //TCriticalSection (the win32 api record) and it comes later on the uses.
    fPortIDCS:syncobjs.TCriticalSection;
    FHostName:AnsiString;
    FPortNumber:LongInt;
    FTimeout:LongInt;
    FSocket:Tsocket;
    FPortType:TPortType;
    FExclusiveReaded:Boolean;

    FConnectThread:TConnectThread;
    PRWTimeout: LongInt;
{$IFDEF ANDROID}
    FJavaTcp: TPsJavaTcp;
    function GetJavaTcpLastError: AnsiString;
{$ENDIF}
    procedure DoReconnect;

    function  GetEnableAutoReconect: Boolean;
    function  GetReconnectInterval:Integer;

    procedure setEnableAutoReconnect(v:Boolean);
    procedure SetReconnectInterval(v:Integer);

    procedure SetHostname(target:Ansistring);
    procedure SetPortNumber(pn:LongInt);
    procedure SetRWTimeout(AValue: LongInt);
    procedure SetTimeout(t:LongInt);
    procedure SetPortType(pt:TPortType);
    procedure SetExclusive(b:Boolean);
    procedure RecalcPortId;
  protected
    //: @exclude
    procedure Loaded; override;
    //: 'host:port TCP' or 'host:port UDP'.
    function LogDescription:String; override;
    //: @seealso(TCommPortDriver.Read)
    procedure Read(Packet:PIOPacket); override;
    //: @seealso(TCommPortDriver.Write)
    procedure Write(Packet:PIOPacket); override;
    //: @seealso(TCommPortDriver.NeedSleepBetweenRW)
    procedure NeedSleepBetweenRW; override;
    //: @seealso(TCommPortDriver.PortStart)
    procedure PortStart(var Ok:Boolean); override;
    //: @seealso(TCommPortDriver.PortStop)
    procedure PortStop(var Ok:Boolean); override;
    //: @seealso(TCommPortDriver.ComSettingsOK)
    function  ComSettingsOK:Boolean; override;
    //: @seealso(TCommPortDriver.ClearALLBuffers)
    procedure ClearALLBuffers; override;

    //: @seealso(TCommPortDriver.DoPortDisconnected)
    procedure DoPortDisconnected(sender: TObject); override;
    //: @seealso(TCommPortDriver.DoPortOpenError)
    procedure DoPortOpenError(sender: TObject); override;

    procedure connectSocket(var Ok: Boolean);
    procedure CloseMySocket(var closed: Boolean);
    procedure reconnectSocket(var Ok:Boolean);
    procedure CheckSocket(var Ok:Boolean);
  public
    //: @exclude
    constructor Create(AOwner:TComponent); override;
    //: @exclude
    destructor  Destroy; override;

    //: @seealso TCommPortDriver.LocalReallyActive
    function LocalReallyActive: Boolean; override;

    //: @seealso TCommPortDriver.WaitForData
    function WaitForData(TimeoutMs:LongInt):Boolean; override;

    //: @seealso TCommPortDriver.RenewHandle
    procedure RenewHandle; override;

    //: @seealso TCommPortDriver.getPortId
    function getPortId: TPortUniqueID; override;

    class function ValidIPv4(aIPv4:String):Boolean;
  published
    {$IFDEF PORTUGUES}
    //: Nome ou endereço do servidor onde se deseja conectar.
    {$ELSE}
    //: Hostname or address of the server to connect.
    {$ENDIF}
    property Host:AnsiString read FHostName write SetHostname nodefault;

    {$IFDEF PORTUGUES}
    //: Porta do servidor que se deseja conectar. Para Modbus TCP use 502 e para Siemens ISOTCP use 102.
    {$ELSE}
    //: Server port to connect. To use Modbus, set this to 502 and to use Siemens ISOTCP set it to 102.
    {$ENDIF}
    property Port:LongInt read FPortNumber write SetPortNumber default 102;

    {$IFDEF PORTUGUES}
    //: Timeout em milisegundos para operações de leitura/escrita.
    {$ELSE}
    //: Timeout in milliseconds to I/O operations.
    {$ENDIF}
    property Timeout:LongInt read FTimeout write SetTimeout default 1000;

    {$IFDEF PORTUGUES}
    {:
    Tipo da porta (TCP ou UDP).
    @seealso(TPortType).
    }
    {$ELSE}
    {:
    Port kind (TCP or UDP).
    @seealso(TPortType).
    }
    {$ENDIF}
    property PortType:TPortType read FPortType write SetPortType default ptTCP;


    {$IFDEF PORTUGUES}
    //: Informa se a porta é de acesso exclusivo (evita que a porta seja aberta em tempo de desenvolvimento).
    {$ELSE}
    //: Tells if the communication port is exclusive (avoid it to be opened in design time).
    {$ENDIF}
    property ExclusiveDevice:Boolean read FExclusiveDevice write SetExclusive;


    {$IFDEF PORTUGUES}
    //: Informa se a porta deve se auto reconectar após uma perda ou falha de conexão.
    {$ELSE}
    //: Enables the auto reconnection if a connection is lost or failed.
    {$ENDIF}
    property EnableAutoReconnect:Boolean read GetEnableAutoReconect write setEnableAutoReconnect  stored true default true;

    {$IFDEF PORTUGUES}
    //: Define o tempo após a perda de conexão a porta deve tentar reconectar. Tempo em milisegundos.
    {$ELSE}
    //: Time to retry a lost connection in milliseconds.
    {$ENDIF}
    property ReconnectRetryInterval:Integer read GetReconnectInterval write SetReconnectInterval stored true default 5000;

    {$IFDEF PORTUGUES}
    {: Informa o tempo em milisegundos entre uma leitura e uma escrita. }
    {$ELSE}
    {: Delay between commands of read and write. }
    {$ENDIF}
    property WriteReadDelay:LongInt read PRWTimeout write SetRWTimeout stored true default 0;

    //: @seealso TCommPortDriver.OnCommPortOpened
    property OnCommPortOpened;
    //: @seealso TCommPortDriver.OnCommPortOpenError
    property OnCommPortOpenError;
    //: @seealso TCommPortDriver.OnCommPortClosed
    property OnCommPortClosed;
    //: @seealso TCommPortDriver.OnCommPortCloseError
    property OnCommPortCloseError;
    //: @seealso TCommPortDriver.OnCommErrorReading
    property OnCommErrorReading;
    //: @seealso TCommPortDriver.OnCommErrorWriting
    property OnCommErrorWriting;
    //: @seealso TCommPortDriver.OnCommPortDisconnected
    property OnCommPortDisconnected;
{$IFDEF ANDROID}
    { Last error from the java.net.Socket path (PsJavaTcp), empty if unused. }
    property JavaTcpLastError: AnsiString read GetJavaTcpLastError;
{$ENDIF}
  end;

implementation

uses hsstrings, dateutils, sysutils, hsutils, math, pscadalog
  {$IFDEF UNIX}, BaseUnix{$ENDIF};

{ TConnectThread }

function TConnectThread.GetEnableAutoReconnect: Boolean;
var
  res: LongInt;
begin
  InterLockedExchange(res,FAutoReconnect);
  Result:=res=1;
end;

function TConnectThread.GetReconnectInterval: Integer;
begin
  Result:=0;
  InterLockedExchange(Result,FReconnectInterval);
end;

function TConnectThread.GetReconnectRetries: Integer;
begin
  Result:=0;
  InterLockedExchange(Result,FReconnectRetries);
end;

procedure TConnectThread.SetReconnectInterval(aValue: Integer);
begin
  InterLockedExchange(FReconnectInterval,aValue);
end;

procedure TConnectThread.SetEnableAutoReconnect(aValue: Boolean);
begin
  if aValue then
    InterLockedExchange(FAutoReconnect,1)
  else
    InterLockedExchange(FAutoReconnect,0);
end;

procedure TConnectThread.SetReconnectRetries(AValue: Integer);
begin
  InterLockedExchange(FReconnectRetries,AValue);
end;

procedure TConnectThread.Execute;
var
  msg: TMSMsg;
  Ok, ReconnectTimerRunning:Boolean;
  ReconnectStarted:QWord;
  msbetween: Int64;
begin
  ReconnectTimerRunning:=false;
  ReconnectStarted:=GetTickCount64;
  while FEnd.ResetEvent=false do ;
  while not Terminated do begin
    while FMessageQueue.PeekMessage(msg,0,100,true) and not Terminated do begin
      Ok:=false;
      case msg.MsgID of
        0: begin
          FActive:=true;
          if Assigned(FConnectSocket) then begin
             FConnectSocket(Ok);
             if (Ok) then
               ReconnectTimerRunning:=false
             else
               if(FAutoReconnect=1) then begin
                  if ReconnectTimerRunning=false then
                    ReconnectStarted:=GetTickCount64;
                  ReconnectTimerRunning:=true;
               end;
           end;
        end;
        1: begin
          if FActive then begin
            if ReconnectTimerRunning=false then
              ReconnectStarted:=GetTickCount64;
            ReconnectTimerRunning:=true;
          end;
        end;
        2: begin
          ReconnectTimerRunning:=false;
        end;
        3: begin
            FActive:=false;
            if Assigned(DisconnectSocket) then
              DisconnectSocket(Ok);
            ReconnectTimerRunning:=false;
           end;
      end;
    end;

    if FActive and not Terminated then begin
      OK:=true;
      if assigned(FCheckSocket) then
        FCheckSocket(Ok);
      if not ok then begin
        if ReconnectTimerRunning=false then
          ReconnectStarted:=GetTickCount64;
        ReconnectTimerRunning:=true;
      end;
    end;


    msbetween:=(GetTickCount64 - ReconnectStarted);
    if (FAutoReconnect=1) and (ReconnectTimerRunning)
       and (msbetween>=ReconnectInterval) and not Terminated then begin
      ReconnectStarted:=GetTickCount64;
      Ok:=false;
      if Assigned(FReconnectSocket) then
        FReconnectSocket(Ok);
      if Ok then
        ReconnectTimerRunning:=false;
    end;

    if not Terminated then
      Sleep(250);
  end;

  //terminated, close the socket...
  FActive:=false;
  if Assigned(DisconnectSocket) then
    DisconnectSocket(Ok);
  ReconnectTimerRunning:=false;

  FEnd.SetEvent;
end;

constructor TConnectThread.Create;
begin
  inherited Create(True);
  FMessageQueue:=TMessageSpool.Create;
  FEnd:=TCrossEvent.Create(true, false);
end;

destructor TConnectThread.Destroy;
begin
  FreeAndNil(FMessageQueue);
  FreeAndNil(FEnd);
  inherited;
end;

procedure TConnectThread.Connect;
begin
  if Assigned(FMessageQueue) then
    FMessageQueue.PostMessage(0,nil,nil,false);
end;

procedure TConnectThread.Disconnect;
begin
  if Assigned(FMessageQueue) then
    FMessageQueue.PostMessage(3,nil,nil,false);
end;

procedure TConnectThread.NotifyDisconnect;
begin
  if Assigned(FMessageQueue) then
    FMessageQueue.PostMessage(1,nil,nil,false);
end;

procedure TConnectThread.WaitEnd;
begin
  //FEnd so' e' sinalizado no fim do Execute - e a RTL nao chama Execute quando
  //a thread foi criada suspensa e ja' esta terminada na hora em que enfim e'
  //escalonada (ver "if not(LThread.FTerminated)" em rtl/unix/tthread.inc).
  //Destruir a porta logo depois de cria-la caia exatamente nisso: o evento
  //nunca vinha e este laco nao terminava mais. TThread.WaitFor espera a thread
  //acabar de verdade, tenha o Execute rodado ou nao, e ja' faz por dentro o
  //CheckSynchronize que era feito aqui a mao.
  //FEnd is only signaled at the end of Execute - and the RTL does not call
  //Execute when the thread was created suspended and is already terminated by
  //the time it finally gets scheduled (see "if not(LThread.FTerminated)" in
  //rtl/unix/tthread.inc). Destroying the port right after creating it fell
  //exactly into that: the event never came and this loop never ended.
  //TThread.WaitFor waits for the thread to actually finish, whether Execute ran
  //or not, and already does the CheckSynchronize that was done here by hand.
  WaitFor;
end;

procedure TConnectThread.StopAutoReconnect;
begin
  if Assigned(FMessageQueue) then
    FMessageQueue.PostMessage(2,nil,nil,false);
end;

////////////////////////////////////////////////////////////////////////////////

constructor TTCP_UDPPort.Create(AOwner:TComponent);
begin
  inherited Create(AOwner);
  fPortIDCS:=syncobjs.TCriticalSection.Create;
  FPortNumber:=102;
  FTimeout:=1000;
  {$IF defined(WIN32) or defined(WIN64)}
  FSocket:=INVALID_SOCKET;
  {$ELSE}
  FSocket:=-1;
  {$ENDIF}

  FConnectThread:=TConnectThread.Create;
  FConnectThread.EnableAutoReconnect:=true;
  FConnectThread.ReconnectInterval:=5000;
  FConnectThread.ConnectSocket:=@connectSocket;
  FConnectThread.ReconnectSocket:=@reconnectSocket;
  FConnectThread.DisconnectSocket:=@CloseMySocket;
  FConnectThread.CheckSocket:=@CheckSocket;
  FConnectThread.WakeUp;
{$IFDEF ANDROID}
  FJavaTcp := nil;
{$ENDIF}
end;

destructor  TTCP_UDPPort.Destroy;
begin
  Active := false;
  FConnectThread.Terminate;
  FConnectThread.WaitEnd;
  FreeAndNil(FConnectThread);
{$IFDEF ANDROID}
  FreeAndNil(FJavaTcp);
{$ENDIF}
  FreeAndNil(fPortIDCS);
  inherited Destroy;
end;

function TTCP_UDPPort.WaitForData(TimeoutMs:LongInt):Boolean;
var
  s:Tsocket;
{$IFDEF ANDROID}
  Deadline: QWord;
{$ENDIF}
begin
{$IFDEF ANDROID}
  if (FJavaTcp = nil) or (not FJavaTcp.Connected) then begin
    Result := True;
    Exit;
  end;
  if FJavaTcp.Available > 0 then begin
    Result := True;
    Exit;
  end;
  if TimeoutMs < 0 then
    TimeoutMs := 0;
  Deadline := GetTickCount64 + QWord(TimeoutMs);
  while GetTickCount64 < Deadline do begin
    if FJavaTcp.Available > 0 then begin
      Result := True;
      Exit;
    end;
    Sleep(10);
  end;
  Result := FJavaTcp.Available > 0;
  Exit;
{$ENDIF}
  s := FSocket;
  //no socket yet/anymore: let the regular read report the failure properly.
  if {$IFDEF WINDOWS}s=INVALID_SOCKET{$ELSE}s<0{$ENDIF} then begin
    Result := true;
    exit;
  end;
  //<0 (poll failure) also returns true for the same reason: the read will say what is wrong.
  Result := socket_wait_readable(s, TimeoutMs)<>0;
end;

{$IFDEF ANDROID}
function TTCP_UDPPort.GetJavaTcpLastError: AnsiString;
begin
  if Assigned(FJavaTcp) then
    Result := FJavaTcp.LastError
  else
    Result := '';
end;
{$ENDIF}

function TTCP_UDPPort.LocalReallyActive: Boolean;
var
  x:Tsocket;
begin
{$IFDEF ANDROID}
  Result := Assigned(FJavaTcp) and FJavaTcp.Connected and (not RedundancyStandby);
  Exit;
{$ENDIF}
  {$IF defined(WINDOWS)}
    {$IF defined(CPU64)}
    InterLockedExchange64(x, FSocket);
    {$ELSE}
    InterLockedExchange(LongInt(x), LongInt(FSocket));
    {$ENDIF}
  {$ELSE}
  InterLockedExchange(x, FSocket);
  {$ENDIF}

  {$IF defined(FPC) AND (defined(UNIX) or defined(WINCE))}
  Result:=x>=0;
  {$ELSE}
  Result:=x<>INVALID_SOCKET;
  {$ENDIF}
  //redundancy standby: the socket is closed by the connection thread, maybe not yet
  Result:=Result and not RedundancyStandby;
end;

procedure TTCP_UDPPort.RenewHandle;
begin
  if LocalReallyActive then begin
    FConnectThread.Disconnect;
    FConnectThread.Connect;
  end;
end;

function TTCP_UDPPort.getPortId: TPortUniqueID;
begin
  //the 64 bit interlocked functions are not available on every target
  //(the RTL declares them only under {$ifdef cpu64}), so the port id is
  //serialized by a lock on all platforms.
  fPortIDCS.Enter;
  try
    Result:=fPortID;
  finally
    fPortIDCS.Leave;
  end;
end;

class function TTCP_UDPPort.ValidIPv4(aIPv4: String): Boolean;
var
  ip: TStringArray;
  i, ZeroCount, FFCount: Integer;
  octeto: Longint;

begin
  ip:=ExplodeString('.',aIPv4);
  if Length(ip)<>4 then
    exit(false);

  ZeroCount:=0;
  FFCount:=0;
  for i:=0 to 3 do begin
    if TryStrToInt(ip[i],octeto)=false then exit(false);
    if not (octeto in [0..255]) then exit(false);
    if ((i=0) or (i=3)) and ((octeto=0) or (octeto=255)) then exit(false);
    if octeto=0   then ZeroCount:=ZeroCount + 1;
    if octeto=255 then FFCount  :=FFCount   + 1;
  end;
  if ZeroCount=4 then exit(false);
  if FFCount=4   then exit(false);
  Result:=true;
end;

function TTCP_UDPPort.LogDescription:String;
begin
  if FPortType=ptUDP then
    Result := Format('%s:%d UDP', [FHostName, FPortNumber])
  else
    Result := Format('%s:%d TCP', [FHostName, FPortNumber]);
end;

procedure TTCP_UDPPort.reconnectSocket(var Ok: Boolean);
begin
  LogConnection(llInfo, 'reconnecting');
  CloseMySocket(Ok);
  connectSocket(Ok);
end;

procedure TTCP_UDPPort.CheckSocket(var Ok:Boolean);
begin
  Ok:=LocalReallyActive;
end;

procedure TTCP_UDPPort.SetHostname(target:Ansistring);

begin
  DoExceptionInActive;

  if (FHostName=trim(target)) then exit;

  if (trim(target)='') then begin
    FHostName:=trim(target);
    RecalcPortId;
    exit;
  end;

  if (FHostName<>target) then begin
    if ValidIPv4(target) then begin
      FHostName:=target;
      RecalcPortId;
      exit;
    end else
      raise Exception.Create(Format('The address "%s" is not a valid IPv4 address',[target]));
  end;
end;

procedure TTCP_UDPPort.SetPortNumber(pn:LongInt);
begin
  DoExceptionInActive;
  if (pn>=1) or (pn<=65535) then
    FPortNumber:=pn
  else
    raise Exception.Create(SportNumberRangeError);

  RecalcPortID;
end;

procedure TTCP_UDPPort.SetRWTimeout(AValue: LongInt);
begin
  if PRWTimeout=AValue then Exit;
  PRWTimeout:=AValue;
end;

procedure TTCP_UDPPort.SetTimeout(t:LongInt);
begin
  DoExceptionInActive;
  FTimeout:=t;
end;

procedure TTCP_UDPPort.SetPortType(pt:TPortType);
begin
  DoExceptionInActive;
  FPortType:=pt;
  RecalcPortId;
end;

procedure TTCP_UDPPort.SetExclusive(b:Boolean);
var
  oldstate:Boolean;
begin
  if csReading in ComponentState then begin
    FExclusiveReaded:=b;
    exit;
  end;

  //only at design-time
  if csDesigning in ComponentState then begin
    //stores the old state.
    oldstate:=Active;
    //close the communication port.
    Active:=False;
    //set the new state.
    FExclusiveDevice := b;
    //restores the old state.
    Active:=oldstate;
  end else
    FExclusiveDevice := b;
end;

procedure TTCP_UDPPort.RecalcPortId;
var
  aID:TPortUniqueID = 0;
  abytes:array[0..7] of byte absolute aID;
  ip: TStringArray;
  aux: Longint;
  i: Integer;
begin
  aID:=0;
  case FPortType of
    ptTCP: abytes[7]:=2;
    ptUDP: abytes[7]:=3;
  end;
  if ValidIPv4(FHostName) then begin
    ip:=ExplodeString('.',FHostName);
    for i:=0 to 3 do begin
      if TryStrToInt(ip[i],aux) then
        abytes[i]:=aux
      else begin
        abytes[0]:=0;
        abytes[1]:=1;
        abytes[2]:=2;
        abytes[3]:=3;
        abytes[7]:= abytes[7] or $80;
        break;
      end;
    end;
  end else begin
    abytes[7]:= abytes[7] or $80;
  end;

  PWord(@abytes[4])^:=FPortNumber;

  fPortIDCS.Enter;
  try
    fPortID:=aID;
  finally
    fPortIDCS.Leave;
  end;
end;

procedure TTCP_UDPPort.setEnableAutoReconnect(v:Boolean);
begin
  FConnectThread.EnableAutoReconnect:=v;
  if v=false then
    FConnectThread.StopAutoReconnect;
 end;

function  TTCP_UDPPort.GetReconnectInterval:Integer;
begin
  Result:=FConnectThread.ReconnectInterval;
end;

procedure TTCP_UDPPort.SetReconnectInterval(v: Integer);
begin
  FConnectThread.ReconnectInterval:=v;
end;

procedure TTCP_UDPPort.Loaded;
begin
  ExclusiveDevice:=FExclusiveReaded;
  inherited Loaded;
end;

procedure TTCP_UDPPort.Read(Packet:PIOPacket);
var
  lidos:LongInt;
  tentativas:Cardinal;
  incretries:Boolean;
{$IFDEF ANDROID}
  closed: Boolean;
{$ENDIF}
begin
  tentativas := 0;
  lidos := 0;

  Packet^.Received := 0;
  while (Packet^.Received<Packet^.ToRead) and (tentativas<Packet^.ReadRetries) do begin
    try
{$IFDEF ANDROID}
      if Assigned(FJavaTcp) then
        lidos := FJavaTcp.Recv(@Packet^.BufferToRead[Packet^.Received],
          Integer(Packet^.ToRead-Packet^.Received), FTimeout)
      else
        lidos := -1;
{$ELSE}
      lidos := socket_recv(FSocket, @Packet^.BufferToRead[Packet^.Received], Packet^.ToRead-Packet^.Received, 0, FTimeout);
{$ENDIF}
    finally
    end;

    if lidos<=0 then begin
{$IFDEF ANDROID}
      { -2 timeout: retry. 0 EOF / -1 error: drop Java socket. }
      if lidos < 0 then begin
        Packet^.ReadIOResult := iorTimeOut;
        incretries := true;
        Inc(tentativas);
        Continue;
      end;
      CloseMySocket(closed);
      CommPortDisconected;
      Packet^.ReadIOResult := iorNotReady;
      Break;
{$ELSE}
      if not CheckConnection(Packet^.ReadIOResult, incretries, FSocket, @CloseMySocket, @CommPortDisconected) then
        break;
      if incRetries then
        inc(tentativas);
{$ENDIF}
    end else
      Packet^.Received := Packet^.Received + lidos;

  end;

  Packet^.ReadRetries := tentativas;
  if Packet^.ToRead>Packet^.Received then begin
    Packet^.ReadIOResult := iorTimeOut;
    if PClearBufOnErr then InternalClearALLBuffers;
  end else
    Packet^.ReadIOResult := iorOK;

  if Packet^.ReadIOResult<>iorOK then
    CommError(false, Packet^.ReadIOResult);
end;

procedure TTCP_UDPPort.Write(Packet:PIOPacket);
var
  escritos:LongInt;
  tentativas:Cardinal;
  incretries:Boolean;
{$IFDEF ANDROID}
  closed: Boolean;
{$ENDIF}
begin
  tentativas := 0;
  escritos := 0;

  Packet^.Written := 0;
  while (Packet^.Written<Packet^.ToWrite) and (tentativas<Packet^.WriteRetries) do begin
    try
{$IFDEF ANDROID}
      if Assigned(FJavaTcp) then
        escritos := FJavaTcp.Send(@Packet^.BufferToWrite[Packet^.Written],
          Integer(Packet^.ToWrite-Packet^.Written))
      else
        escritos := -1;
{$ELSE}
      escritos := socket_send(FSocket, @Packet^.BufferToWrite[Packet^.Written], Packet^.ToWrite-Packet^.Written, 0, FTimeout);
{$ENDIF}
    finally
    end;

    if escritos<=0 then begin
{$IFDEF ANDROID}
      CloseMySocket(closed);
      CommPortDisconected;
      Packet^.WriteIOResult := iorPortError;
      Break;
{$ELSE}
      if not CheckConnection(Packet^.ReadIOResult, incretries, FSocket, @CloseMySocket, @CommPortDisconected) then
        break;
      if incRetries then
        inc(tentativas);
{$ENDIF}
    end else
      Packet^.Written := Packet^.Written + escritos;
  end;

  Packet^.WriteRetries := tentativas;
  if Packet^.ToWrite>Packet^.Written then begin
    Packet^.WriteIOResult := iorTimeOut;
    if PClearBufOnErr then
      InternalClearALLBuffers;
  end else
    Packet^.WriteIOResult := iorOK;

  if Packet^.WriteIOResult<>iorOK then
    CommError(true, Packet^.WriteIOResult);
end;

procedure TTCP_UDPPort.NeedSleepBetweenRW;
begin
  if (FDelayBetweenCmds>0) or (PRWTimeout>0)  then
    Sleep(max(FDelayBetweenCmds, PRWTimeout));
end;

procedure TTCP_UDPPort.PortStart(var Ok:Boolean);
begin
  //at design time only an exclusive device is left closed (see TCommPortDriver.SetActive,
  //which never gets here for it): a network port may connect inside the IDE, which is what
  //lets the Tag Builders read the PLC.
  if ([csDesigning]*ComponentState=[]) or (not FExclusiveDevice) then
    FConnectThread.Connect;
  Ok:=true;
end;

procedure TTCP_UDPPort.CloseMySocket(var closed:Boolean);
var
  buffer:BYTES;
  lidos:LongInt;
  ASocket: Tsocket;
begin
{$IFDEF ANDROID}
  LogConnection(llDebug, 'closing the Java TCP socket');
  if Assigned(FJavaTcp) then
    FJavaTcp.Close;
  InterLockedExchange(FSocket, -1);
  closed := True;
  Exit;
{$ENDIF}
  {$IF defined(WINDOWS)}
    {$IF defined(CPU64)}
    InterLockedExchange64(ASocket, FSocket);
    InterLockedExchange64(FSocket, INVALID_SOCKET);
    {$ELSE}
    InterLockedExchange(LongInt(ASocket), LongInt(FSocket));
    InterLockedExchange(LongInt(FSocket), LongInt(INVALID_SOCKET));
    {$ENDIF}
  {$ELSE}
  InterLockedExchange(ASocket, FSocket);
  InterLockedExchange(FSocket, -1);
  {$ENDIF}

  closed:=false;
  if {$IFDEF WINDOWS}ASocket<>INVALID_SOCKET{$ELSE}ASocket>=0{$ENDIF} then begin
    LogConnection(llDebug, 'closing the socket');
    SetLength(buffer,5);
    {$IF defined(FPC) AND (defined(UNIX) or defined(WINCE))}
    fpshutdown(ASocket,SHUT_WR);
    lidos := fprecv(ASocket, @Buffer[0], 1, MSG_PEEK);
    while lidos>0 do begin
      lidos := fprecv(ASocket, @Buffer[0], 1, 0);
      lidos := fprecv(ASocket, @Buffer[0], 1, MSG_PEEK);
    end;
    {$ELSE}
    Shutdown(ASocket,1);
    lidos := Recv(ASocket, Buffer[0], 1, MSG_PEEK);
    while lidos>0 do begin
      lidos := Recv(ASocket, Buffer[0], 1, 0);
      lidos := Recv(ASocket, Buffer[0], 1, MSG_PEEK);
    end;
    {$IFEND}
    CloseSocket(ASocket);
  end;
  closed:=true;
  SetLength(Buffer,0);
end;

procedure TTCP_UDPPort.PortStop(var Ok:Boolean);
begin
  //a destroyed port closes its socket on its own; the other ones, at design time too (a
  //non-exclusive port may be connected there, see PortStart), ask the connection thread to
  if (not (csDestroying in ComponentState)) and
     (([csDesigning]*ComponentState=[]) or (not FExclusiveDevice)) and
     Assigned(FConnectThread) then
    FConnectThread.Disconnect;
  Ok:=true;
end;

function  TTCP_UDPPort.ComSettingsOK:Boolean;
begin
  Result := (FHostName<>'') and ((FPortNumber>0) and (FPortNumber<65536));
end;

procedure TTCP_UDPPort.DoReconnect;
begin
    FConnectThread.NotifyDisconnect;
end;

function TTCP_UDPPort.GetEnableAutoReconect: Boolean;
begin
  Result:=FConnectThread.EnableAutoReconnect;
end;

procedure TTCP_UDPPort.DoPortDisconnected(sender: TObject);
begin
  DoReconnect;

  inherited DoPortDisconnected(sender);
end;

procedure TTCP_UDPPort.DoPortOpenError(sender: TObject);
begin
  DoReconnect;

  inherited DoPortOpenError(sender);
end;

procedure TTCP_UDPPort.connectSocket(var Ok: Boolean);
var
{$IF defined(FPC) and defined(UNIX)}
  ServerAddr:THostEntry;
  channel:sockaddr_in;
{$IFEND}

{$IF defined(FPC) and defined(WINCE)}
  channel:sockaddr_in;
{$IFEND}

{$IF defined(WIN32) or defined(WIN64)}
  channel:sockaddr_in;
{$IFEND}

  flag, bufsize, sockType, sockProto:LongInt;
  ASocket:Tsocket;
  MustCloseSocket: Boolean;
begin
  Ok:=false;
  MustCloseSocket:=false;
{$IFDEF ANDROID}
  { S7Comm+ on Android: java.net.Socket (PsJavaTcp). FPC sockets write COTP CR
    but never read the CC (received=0); Java blocking I/O matches toybox nc. }
  if FPortType = ptTCP then begin
    if FJavaTcp = nil then
      FJavaTcp := TPsJavaTcp.Create;
    if FJavaTcp.Connect(FHostName, FPortNumber, FTimeout) then begin
      InterLockedExchange(FSocket, 1); { sentinel for legacy checks; I/O is Java }
      Ok := True;
      LogConnection(llInfo, 'connected (Java TCP)');
      DoPortOpened(Self);
    end else begin
      LogConnection(llError, 'Java TCP connect failed: ' + FJavaTcp.LastError);
      RefreshLastOSError;
    end;
    Exit;
  end;
{$ENDIF}
  try
    //##########################################################################
    // RESOLUCAO DE NOMES SOBRE LINUX/FREEBSD e outros.
    // NAME RESOLUTION OVER LINUX/FREEBSD and others.
    //##########################################################################
    {$IF defined(FPC) and defined(UNIX)}
      if not GetHostByName(FHostName,{%H-}ServerAddr) then begin
        ServerAddr.Addr:=StrToHostAddr(FHostName);
        if ServerAddr.Addr.s_addr=0 then begin
          RefreshLastOSError;
          exit;
        end;
      end;
    {$IFEND}

    //##########################################################################
    // CRIA O SOCKET
    // CREATE THE SOCKET.
    //##########################################################################
    case FPortType of
      ptTCP:
        begin
          sockProto := IPPROTO_TCP;
          sockType  := SOCK_STREAM;
        end;
      ptUDP:
        begin
          sockProto := IPPROTO_UDP;
          sockType  := SOCK_DGRAM;
        end
      else begin
        exit;
      end;
    end;

    {$IF defined(FPC) AND (defined(UNIX) or defined(WINCE))}
    //UNIX and WINDOWS CE
    ASocket := fpSocket(PF_INET, sockType, sockProto);

    if ASocket<0 then begin
      RefreshLastOSError;
      exit;
    end;
    {$IFDEF UNIX}
    //a child process (e.g. a session started by this program) must not keep
    //the device connection open after this process closes it or dies
    fpfcntl(ASocket, F_SETFD, 1 {FD_CLOEXEC, not declared by the Linux RTL});
    {$ENDIF}
    {$ELSE}
    //WINDOWS
    ASocket :=   Socket(PF_INET, sockType, sockProto);

    if ASocket=INVALID_SOCKET then begin
      RefreshLastOSError;
      exit;
    end;
    //a child process must not keep the device connection open
    SetHandleInformation(THandle(ASocket), HANDLE_FLAG_INHERIT, 0);
    {$IFEND}
    MustCloseSocket:=true;

    //##########################################################################
    //SETA AS OPCOES DO SOCKET
    //OPCOES DE TIMEOUT IRÃO SER FEITAS USANDO SELECT/FPSELECT
    //POIS ESTAS OPÇÕES NÃO SAO SUPORTADAS POR ALGUNS SISTEMAS OPERACIONAIS
    //
    //SOCKET OPTIONS
    //TIMEOUT OPTIONS ARE MADE USING SELECT/FPSELECT, BECAUSE THIS OPTIONS
    //AREN'T SUPPORTED BY SOME OSes LIKE WINDOWS CE
    //##########################################################################
    flag:=1;
    //2026-08-12 Fabio Luis Girardi <fabio@pascalscada.com>
    //256KB: big enough that the advertised TCP receive window can hold a large
    //single-burst response (e.g. S7CommPlus EXPLORE of the OMS TypeInfo container,
    //which can be tens of KB) without the window ever being the limiting factor.
    //Some PLC firmware aborts a large response outright if it doesn't fit within
    //the client's currently advertised window rather than blocking on flow control -
    //confirmed against real S7-1500 hardware, where a 16KB window (the old default,
    //fine for classic S7's small PDUs) caused a large S7CommPlus Explore response to
    //be aborted by the PLC (diagnostic fragment + RST) while a >64KB window did not.
    bufsize := 1024*256;
    //UNIX AND WINDOWS CE
    {$IF defined(FPC) AND (defined(UNIX) or defined(WINCE))}
    fpsetsockopt(ASocket, SOL_SOCKET,  SO_RCVBUF,    @bufsize,  sizeof(LongInt));
    fpsetsockopt(ASocket, SOL_SOCKET,  SO_SNDBUF,    @bufsize,  sizeof(LongInt));
    fpsetsockopt(ASocket, IPPROTO_TCP, TCP_NODELAY,  @flag,     sizeof(LongInt));
    {$IFEND}
    //WINDOWS
    {$IF defined(WIN32) or defined(WIN64)}
    setsockopt(ASocket, SOL_SOCKET,  SO_RCVBUF,    PAnsiChar(@bufsize), sizeof(LongInt));
    setsockopt(ASocket, SOL_SOCKET,  SO_SNDBUF,    PAnsiChar(@bufsize), sizeof(LongInt));
    setsockopt(ASocket, IPPROTO_TCP, TCP_NODELAY,  PAnsiChar(@flag),    sizeof(LongInt));
    {$IFEND}

    //##########################################################################
    //CONFIGURA E ENDERECO QUE O SOCKET VAI CONECTAR
    //SETS THE TARGET ADDRESS TO SOCKET CONNECT
    //##########################################################################
    channel.sin_family      := AF_INET;            //FAMILY
    channel.sin_port        := htons(FPortNumber); //PORT NUMBER

    {$IF defined(FPC) AND defined(UNIX)}
    channel.sin_addr.S_addr := longword(htonl(LongWord(ServerAddr.Addr.s_addr)));
    {$IFEND}

    {$IF defined(FPC) AND defined(WINCE)}
    channel.sin_addr := StrToNetAddr(FHostName);
    {$IFEND}

    {$IF defined(WIN32) OR defined(WIN64)}
    channel.sin_addr.S_addr := inet_addr(PAnsiChar(FHostName));
    {$IFEND}

    //##########################################################################
    //SETA O MODO DE OPERACAO DE NAO BLOQUEIO DE CHAMADA.
    //SET THE NON-BLOCKING OPERATING MODE OF THE SOCKET
    //##########################################################################
    setblockingmode(ASocket,MODE_NONBLOCKING);

    if connect_with_timeout(ASocket,@channel,sizeof(channel),FTimeout)<>0 then begin
      RefreshLastOSError;
      exit;
    end;

    Ok:=true;
    {$IF defined(WINDOWS)}
    {$IF defined(CPU64)}
    InterLockedExchange64(FSocket,ASocket);
    {$ELSE}
    InterLockedExchange(LongInt(FSocket),LongInt(ASocket));
    {$ENDIF}
    {$ELSE}
    InterLockedExchange(FSocket,ASocket);
    {$ENDIF}
    LogConnection(llInfo, 'connected');
    DoPortOpened(Self);
  finally
    if not Ok then begin
      if MustCloseSocket then begin
        {$IF defined(FPC) AND (defined(UNIX) or defined(WINCE))}
        fpshutdown(ASocket,SHUT_WR);
        {$ELSE}
        shutdown(ASocket, 1);
        {$IFEND}
        CloseSocket(ASocket);
      end;
      CloseMySocket(Ok);
      Ok:=false;
      CommPortOpenError;
    end;
  end;
end;

procedure TTCP_UDPPort.ClearALLBuffers;
begin

end;

end.
