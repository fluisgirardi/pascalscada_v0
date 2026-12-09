{$i ../src/common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Testes da redundancia com o equipamento: a porta de um seguidor
            fica em espera (fechada, Active mantido, ReallyActive mostrando o
            mestre), abre quando o driver vira mestre e fecha quando deixa de
            ser; drivers sem porta sao avisados (DeviceAccessChanged) e o
            estado da conexao do mestre chega aos seguidores.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)
}
{$ELSE}
{:
  @abstract(Tests of the redundancy with the device: the port of a follower
            stands by (closed, Active kept, ReallyActive showing the master),
            opens when the driver becomes the master and closes when it stops
            being it; drivers without a port are told (DeviceAccessChanged)
            and the state of the master's connection reaches the followers.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)
}
{$ENDIF}
unit ut.redundancyport;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  CommPort, commtypes, socket_types, ProtocolDriver, tcp_udpport,
  redundancytypes, redundancymemtransport,
  testsupport.reddriver, testsupport.fakeport, testsupport.fakeserver;

type

  TCheckFunc = function:Boolean;

  { TCountingPort }

  //: The fake port, counting how many times the device was opened and closed.
  TCountingPort = class(TFakeCommPort)
  public
    Starts, Stops:LongInt;
  protected
    procedure PortStart(var Ok:Boolean); override;
    procedure PortStop(var Ok:Boolean); override;
  end;

  { TAccessDriver }

  //: A driver "with a connection of its own": records what it is told and says whether it is connected.
  TAccessDriver = class(TRedDriver)
  public
    Told:String;         //'T' (allowed) and 'F' (not allowed), in order
    Connected:LongInt;   //what LocalDeviceConnected answers
  protected
    procedure DeviceAccessChanged(Allowed:Boolean); override;
  public
    function LocalDeviceConnected:Boolean; override;
  end;

  { TTestRedundancyPort }

  TTestRedundancyPort = class(TTestCase)
  private
    FGroup:String;
    FObjs:TList;
    FEvents:String;    //'O'pened, 'D'isconnected, 'C'losed, as the port told them
    procedure PortOpened(Sender:TObject);
    procedure PortDisconnected(Sender:TObject);
    procedure PortClosed(Sender:TObject);
    function  WaitEvents(const aExpected:String; aMs:LongInt = 3000):String;
    function  Own(O:TObject):TObject;
    procedure Release(O:TObject);
    function  NewDriver(aMode:TRedundancyMode; aClass:TComponentClass = nil):TRedDriver;
    function  NewPort:TCountingPort;
    function  WaitRole(aDriver:TProtocolDriver; aRole:TRedundancyRole; aMs:LongInt = 3000):Boolean;
    function  WaitTrue(aCheck:TCheckFunc; aMs:LongInt = 3000):Boolean;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TheMasterPortOpensTheFollowerPortNever;
    procedure AStandbyPortShowsTheConnectionOfTheMaster;
    procedure AStandbyPortTellsTheMasterConnectionByItsEvents;
    procedure WhenTheFollowerTakesOverItsPortOpens;
    procedure AMasterThatHandsTheRoleOverClosesItsPort;
    procedure APortSharedWithAStandaloneDriverStaysOpen;
    procedure ActiveIsKeptWhileStandingBy;
    procedure ADriverWithoutAPortIsTold;
    procedure TheFollowerSeesWhetherTheMasterIsConnected;
    procedure AtDesignTimeThereIsNoRedundancy;
    procedure AFollowerTcpPortNeverConnects;
  end;

implementation

type
  TComponentAccess = class(TComponent);

var
  //the checks of WaitTrue (nested functions cannot be method pointers here)
  CheckPort:TCommPortDriver;
  CheckDriver:TProtocolDriver;
  CheckServer:TServidorDeTeste;
  CheckCount:LongInt;

function PortReallyActive:Boolean; begin Result:=CheckPort.ReallyActive; end;
function PortNotReallyActive:Boolean; begin Result:=not CheckPort.ReallyActive; end;
function PortStandby:Boolean; begin Result:=CheckPort.RedundancyStandby; end;
function DriverConnected:Boolean; begin Result:=CheckDriver.DeviceConnected; end;
function DriverNotConnected:Boolean; begin Result:=not CheckDriver.DeviceConnected; end;
function ServerConnections:Boolean; begin Result:=CheckServer.Conexoes>=CheckCount; end;

{ TCountingPort }

procedure TCountingPort.PortStart(var Ok:Boolean);
begin
  InterLockedIncrement(Starts);
  inherited PortStart(Ok);
end;

procedure TCountingPort.PortStop(var Ok:Boolean);
begin
  InterLockedIncrement(Stops);
  inherited PortStop(Ok);
end;

{ TAccessDriver }

procedure TAccessDriver.DeviceAccessChanged(Allowed:Boolean);
begin
  if Allowed then Told:=Told+'T' else Told:=Told+'F';
end;

function TAccessDriver.LocalDeviceConnected:Boolean;
begin
  Result:=InterLockedExchangeAdd(Connected, 0)<>0;
end;

{ TTestRedundancyPort }

procedure TTestRedundancyPort.SetUp;
begin
  FObjs:=TList.Create;
  FGroup:=Format('ut.redport/%s/%d', [TestName, Random(1000000)]);
end;

procedure TTestRedundancyPort.TearDown;
var
  i:LongInt;
begin
  //drivers first (they hold the ports), as they were created last
  for i:=FObjs.Count-1 downto 0 do
    TObject(FObjs[i]).Free;
  FObjs.Free;
  CheckSynchronize;
end;

procedure TTestRedundancyPort.PortOpened(Sender:TObject);
begin
  FEvents:=FEvents+'O';
end;

procedure TTestRedundancyPort.PortDisconnected(Sender:TObject);
begin
  FEvents:=FEvents+'D';
end;

procedure TTestRedundancyPort.PortClosed(Sender:TObject);
begin
  FEvents:=FEvents+'C';
end;

function TTestRedundancyPort.WaitEvents(const aExpected:String; aMs:LongInt):String;
var
  t0:QWord;
begin
  //the events come on the main thread; a few more ms show whether anything else follows
  t0:=GetTickCount64;
  repeat
    CheckSynchronize(5);
  until (Length(FEvents)>=Length(aExpected)) or (GetTickCount64-t0>=QWord(aMs));
  t0:=GetTickCount64;
  while GetTickCount64-t0<100 do
    CheckSynchronize(5);
  Result:=FEvents;
end;

function TTestRedundancyPort.Own(O:TObject):TObject;
begin
  FObjs.Add(O);
  Result:=O;
end;

procedure TTestRedundancyPort.Release(O:TObject);
begin
  FObjs.Remove(O);
  O.Free;
end;

function TTestRedundancyPort.NewDriver(aMode:TRedundancyMode; aClass:TComponentClass):TRedDriver;
begin
  if aClass=nil then aClass:=TRedDriver;
  Result:=TRedDriver(Own(aClass.Create(nil)));
  Result.Redundancy.Transport:=MemoryRedundancyTransport;
  Result.Redundancy.Group:=FGroup;
  Result.Redundancy.RetryInterval:=20;
  Result.Redundancy.RequestTimeout:=2000;
  Result.Redundancy.Mode:=aMode;
end;

function TTestRedundancyPort.NewPort:TCountingPort;
begin
  Result:=TCountingPort(Own(TCountingPort.Create(nil)));
  Result.ConfiguracaoOK:=true;
end;

function TTestRedundancyPort.WaitRole(aDriver:TProtocolDriver; aRole:TRedundancyRole; aMs:LongInt):Boolean;
var
  t0:QWord;
begin
  t0:=GetTickCount64;
  repeat
    if aDriver.RedundancyRole=aRole then exit(true);
    CheckSynchronize(5);
  until GetTickCount64-t0>=QWord(aMs);
  Result:=aDriver.RedundancyRole=aRole;
end;

function TTestRedundancyPort.WaitTrue(aCheck:TCheckFunc; aMs:LongInt):Boolean;
var
  t0:QWord;
begin
  t0:=GetTickCount64;
  repeat
    if aCheck() then exit(true);
    CheckSynchronize(5);
  until GetTickCount64-t0>=QWord(aMs);
  Result:=aCheck();
end;

procedure TTestRedundancyPort.TheMasterPortOpensTheFollowerPortNever;
var
  d1, d2:TRedDriver;
  p1, p2:TCountingPort;
begin
  //as a form is loaded: the driver is redundant and linked before its port is activated
  p1:=NewPort;
  d1:=NewDriver(rmAuto);
  d1.CommunicationPort:=p1;
  p1.Active:=true;
  AssertTrue('master', WaitRole(d1, rrMaster));
  CheckPort:=p1;
  AssertTrue('the master port is open', WaitTrue(@PortReallyActive));
  AssertEquals('opened once', 1, p1.Starts);
  AssertFalse('it does not stand by', p1.RedundancyStandby);

  p2:=NewPort;
  d2:=NewDriver(rmAuto);
  d2.CommunicationPort:=p2;
  p2.Active:=true;
  AssertTrue('follower', WaitRole(d2, rrFollower));
  AssertEquals('the follower port never opened the device', 0, p2.Starts);
  AssertTrue('it stands by', p2.RedundancyStandby);
  AssertTrue('Active is what was asked', p2.Active);
  AssertFalse('no I/O on it', p2.LocalReallyActive);
end;

procedure TTestRedundancyPort.AStandbyPortShowsTheConnectionOfTheMaster;
var
  d1, d2:TRedDriver;
  p1, p2:TCountingPort;
begin
  p1:=NewPort;
  d1:=NewDriver(rmAuto);
  d1.CommunicationPort:=p1;
  p1.Active:=true;
  AssertTrue('master', WaitRole(d1, rrMaster));
  p2:=NewPort;
  d2:=NewDriver(rmAuto);
  d2.CommunicationPort:=p2;
  p2.Active:=true;
  AssertTrue('follower', WaitRole(d2, rrFollower));

  CheckPort:=p2;
  AssertTrue('the master is connected: the follower port says so', WaitTrue(@PortReallyActive));
  p1.Active:=false;
  AssertTrue('the master port closed: so does the follower say', WaitTrue(@PortNotReallyActive));
  p1.Active:=true;
  AssertTrue('and open again', WaitTrue(@PortReallyActive));
  AssertEquals('all along without opening the device', 0, p2.Starts);

  //no master at all: nobody reaches the device
  d2.Redundancy.Mode:=rmFollowerOnly;
  AssertTrue('still following', WaitRole(d2, rrFollower));
  Release(d1);
  AssertTrue('looking for the master', WaitRole(d2, rrElecting));
  AssertTrue('nothing reaches the device', WaitTrue(@PortNotReallyActive));
end;

procedure TTestRedundancyPort.AStandbyPortTellsTheMasterConnectionByItsEvents;
var
  d1, d2:TRedDriver;
  p1, p2:TCountingPort;
begin
  p1:=NewPort;
  d1:=NewDriver(rmAuto);
  d1.CommunicationPort:=p1;
  p1.Active:=true;
  AssertTrue('master', WaitRole(d1, rrMaster));

  p2:=NewPort;
  p2.OnCommPortOpened:=@PortOpened;
  p2.OnCommPortDisconnected:=@PortDisconnected;
  p2.OnCommPortClosed:=@PortClosed;
  d2:=NewDriver(rmAuto);
  d2.CommunicationPort:=p2;
  p2.Active:=true;
  AssertTrue('follower', WaitRole(d2, rrFollower));
  AssertEquals('the master reaches the device', 'O', WaitEvents('O'));

  p1.Active:=false;
  AssertEquals('it lost it', 'OD', WaitEvents('OD'));
  p1.Active:=true;
  AssertEquals('it reaches it again', 'ODO', WaitEvents('ODO'));

  p2.Active:=false;
  AssertEquals('closed here', 'ODOC', WaitEvents('ODOC'));
  p1.Active:=false;
  p1.Active:=true;
  AssertEquals('a closed port tells nothing', 'ODOC', WaitEvents('ODOCx', 500));
  p2.Active:=true;
  AssertEquals('open here, the master connected', 'ODOCO', WaitEvents('ODOCO'));

  Release(d1);
  AssertTrue('takes over', WaitRole(d2, rrMaster));
  AssertEquals('the master went away, then this port opened the device itself', 'ODOCODO',
               WaitEvents('ODOCODO'));
  AssertEquals('really', 1, p2.Starts);
end;

procedure TTestRedundancyPort.WhenTheFollowerTakesOverItsPortOpens;
var
  d1, d2:TRedDriver;
  p1, p2:TCountingPort;
begin
  p1:=NewPort;
  d1:=NewDriver(rmAuto);
  d1.CommunicationPort:=p1;
  p1.Active:=true;
  AssertTrue('master', WaitRole(d1, rrMaster));
  p2:=NewPort;
  d2:=NewDriver(rmAuto);
  d2.CommunicationPort:=p2;
  p2.Active:=true;
  AssertTrue('follower', WaitRole(d2, rrFollower));

  Release(d1);
  AssertTrue('takes over', WaitRole(d2, rrMaster));
  CheckPort:=p2;
  AssertTrue('its port opens', WaitTrue(@PortReallyActive));
  AssertEquals('once', 1, p2.Starts);
  AssertFalse('no longer standing by', p2.RedundancyStandby);
  AssertTrue('and it is its own I/O', p2.LocalReallyActive);
end;

procedure TTestRedundancyPort.AMasterThatHandsTheRoleOverClosesItsPort;
var
  d1, d2:TRedDriver;
  p1, p2:TCountingPort;
begin
  p1:=NewPort;
  d1:=NewDriver(rmAuto);
  d1.CommunicationPort:=p1;
  p1.Active:=true;
  AssertTrue('master', WaitRole(d1, rrMaster));

  p2:=NewPort;
  d2:=NewDriver(rmDisabled);
  d2.Redundancy.Transport:=MemoryRedundancyTransport;
  d2.Redundancy.Group:=FGroup;
  d2.Redundancy.RetryInterval:=20;
  d2.Redundancy.PreemptDelay:=100;
  d2.CommunicationPort:=p2;
  d2.Redundancy.Mode:=rmPreferMaster;
  p2.Active:=true;

  AssertTrue('the preferred one becomes the master', WaitRole(d2, rrMaster, 5000));
  AssertTrue('the other one follows', WaitRole(d1, rrFollower));
  AssertEquals('its device was closed', 1, p1.Stops);
  AssertTrue('its port stands by', p1.RedundancyStandby);
  AssertTrue('still Active', p1.Active);
  AssertEquals('the new master opened its own', 1, p2.Starts);
end;

procedure TTestRedundancyPort.APortSharedWithAStandaloneDriverStaysOpen;
var
  d1, d2, d3:TRedDriver;
  p1, p2:TCountingPort;
begin
  p1:=NewPort;
  d1:=NewDriver(rmAuto);
  d1.CommunicationPort:=p1;
  p1.Active:=true;
  AssertTrue('master', WaitRole(d1, rrMaster));

  p2:=NewPort;
  d2:=NewDriver(rmAuto);
  d3:=NewDriver(rmDisabled);
  d2.CommunicationPort:=p2;
  d3.CommunicationPort:=p2;
  p2.Active:=true;
  AssertTrue('follower', WaitRole(d2, rrFollower));
  AssertFalse('the standalone driver still uses it', p2.RedundancyStandby);
  AssertEquals('open', 1, p2.Starts);

  //the standalone one goes: nobody left uses the device here
  d3.CommunicationPort:=nil;
  AssertTrue('stands by', p2.RedundancyStandby);
  AssertEquals('closed', 1, p2.Stops);
end;

procedure TTestRedundancyPort.ActiveIsKeptWhileStandingBy;
var
  d1, d2:TRedDriver;
  p1, p2:TCountingPort;
begin
  p1:=NewPort;
  d1:=NewDriver(rmAuto);
  d1.CommunicationPort:=p1;
  p1.Active:=true;
  AssertTrue('master', WaitRole(d1, rrMaster));
  p2:=NewPort;
  d2:=NewDriver(rmAuto);
  d2.CommunicationPort:=p2;
  p2.Active:=true;
  AssertTrue('follower', WaitRole(d2, rrFollower));

  p2.Active:=false;
  AssertFalse('deactivated', p2.Active);
  AssertEquals('nothing to close', 0, p2.Stops);
  Release(d1);
  AssertTrue('takes over', WaitRole(d2, rrMaster));
  AssertEquals('an inactive port is not opened by the takeover', 0, p2.Starts);
  AssertFalse('not standing by', p2.RedundancyStandby);
  p2.Active:=true;
  AssertEquals('it opens when asked', 1, p2.Starts);
end;

procedure TTestRedundancyPort.ADriverWithoutAPortIsTold;
var
  d1, d2:TAccessDriver;
begin
  d1:=TAccessDriver(NewDriver(rmAuto, TAccessDriver));
  AssertTrue('master', WaitRole(d1, rrMaster));
  d2:=TAccessDriver(NewDriver(rmAuto, TAccessDriver));
  AssertTrue('follower', WaitRole(d2, rrFollower));
  CheckSynchronize;
  AssertEquals('the master: looking (no access), then master', 'FT', d1.Told);
  AssertEquals('the follower: no access, and still none', 'F', d2.Told);
  Release(d1);
  AssertTrue('takes over', WaitRole(d2, rrMaster));
  AssertEquals('the new master is told', 'FT', d2.Told);
  d2.Redundancy.Mode:=rmDisabled;
  AssertTrue('standalone', WaitRole(d2, rrStandalone));
  AssertEquals('no change of access out of the redundancy', 'FT', d2.Told);
end;

procedure TTestRedundancyPort.TheFollowerSeesWhetherTheMasterIsConnected;
var
  d1, d2:TAccessDriver;
begin
  d1:=TAccessDriver(NewDriver(rmAuto, TAccessDriver));
  AssertTrue('master', WaitRole(d1, rrMaster));
  d2:=TAccessDriver(NewDriver(rmAuto, TAccessDriver));
  AssertTrue('follower', WaitRole(d2, rrFollower));
  CheckDriver:=d2;
  AssertTrue('the master is not connected', WaitTrue(@DriverNotConnected));
  InterLockedExchange(d1.Connected, 1);
  AssertTrue('now it is', WaitTrue(@DriverConnected));
  InterLockedExchange(d1.Connected, 0);
  AssertTrue('and not again', WaitTrue(@DriverNotConnected));
  InterLockedExchange(d1.Connected, 1);
  AssertTrue('connected', WaitTrue(@DriverConnected));
  //a new master tells its own connection, not what the old one said
  InterLockedExchange(d2.Connected, 0);
  Release(d1);
  AssertTrue('takes over', WaitRole(d2, rrMaster));
  AssertFalse('its own connection', d2.DeviceConnected);
  InterLockedExchange(d2.Connected, 1);
  AssertTrue(d2.DeviceConnected);
end;

procedure TTestRedundancyPort.AtDesignTimeThereIsNoRedundancy;
var
  d:TRedDriver;
  p:TCountingPort;
begin
  d:=TRedDriver(Own(TRedDriver.Create(nil)));
  TComponentAccess(TComponent(d)).SetDesigning(true);
  p:=NewPort;
  d.CommunicationPort:=p;
  d.Redundancy.Transport:=MemoryRedundancyTransport;
  d.Redundancy.Group:=FGroup;
  d.Redundancy.Mode:=rmFollowerOnly;
  Sleep(100);
  CheckSynchronize;
  AssertTrue('standalone in the IDE', d.RedundancyRole=rrStandalone);
  AssertTrue('it may use the device (the Tag Builders read through it)', d.DeviceAccessAllowed);
  AssertFalse('its port does not stand by', p.RedundancyStandby);
end;

procedure TTestRedundancyPort.AFollowerTcpPortNeverConnects;
var
  srv:TServidorDeTeste;
  d1, d2:TRedDriver;
  p1, p2:TTCP_UDPPort;

  function NewTcpPort:TTCP_UDPPort;
  begin
    Result:=TTCP_UDPPort(Own(TTCP_UDPPort.Create(nil)));
    Result.Host:='127.0.0.1';
    Result.Port:=srv.Porta;
    Result.PortType:=ptTCP;
    Result.Timeout:=300;
    Result.ReconnectRetryInterval:=200;
  end;

begin
  srv:=TServidorDeTeste(Own(TServidorDeTeste.Create));
  CheckServer:=srv;
  p1:=NewTcpPort;
  d1:=NewDriver(rmAuto);
  d1.CommunicationPort:=p1;
  p1.Active:=true;
  AssertTrue('master', WaitRole(d1, rrMaster));
  CheckCount:=1;
  AssertTrue('the master connects', WaitTrue(@ServerConnections));

  p2:=NewTcpPort;
  d2:=NewDriver(rmAuto);
  d2.CommunicationPort:=p2;
  p2.Active:=true;
  AssertTrue('follower', WaitRole(d2, rrFollower));
  CheckPort:=p2;
  AssertTrue('the follower port shows the master connected', WaitTrue(@PortReallyActive));
  AssertFalse('but has no socket', p2.LocalReallyActive);
  Sleep(600);  //longer than the reconnect interval
  AssertEquals('only the master reached the server', 1, srv.Conexoes);

  Release(d1);
  Release(p1);
  AssertTrue('takes over', WaitRole(d2, rrMaster));
  CheckCount:=2;
  AssertTrue('and connects', WaitTrue(@ServerConnections));
  AssertTrue('with a socket of its own', WaitTrue(@PortReallyActive));
  AssertTrue(p2.LocalReallyActive);
end;

initialization
  Randomize;
  RegisterTest(TTestRedundancyPort);
end.
