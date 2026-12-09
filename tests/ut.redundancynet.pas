{$i ../src/common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Testes da redundancia entre maquinas (TRedundancyManager).)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Cada "maquina" e' um TRedundancyManager com ThisHost proprio e o
  transporte em memoria como transporte local (os nomes dos grupos levam o
  nome da maquina, entao varias convivem num processo). Os gateways falam
  TCP de verdade em 127.0.0.1, cada um na sua porta.
}
{$ELSE}
{:
  @abstract(Tests of the redundancy between machines (TRedundancyManager).)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Each "machine" is a TRedundancyManager with a ThisHost of its own and the
  in-memory transport as its local transport (group names carry the name of
  the machine, so several live in one process). The gateways speak real TCP
  on 127.0.0.1, each on its own port.
}
{$ENDIF}
unit ut.redundancynet;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, Math,
  Tag, ProtocolTypes, ProtocolDriver, PLCTagNumber,
  redundancytypes, redundancymemtransport, redundancynet, testsupport.reddriver;

type

  { TTestRedundancyNet }

  TTestRedundancyNet = class(TTestCase)
  private
    FObjs:TList;
    FGroup:String;
    FHostA, FHostB:String;
    FPortA, FPortB:Word;
    function  Own(O:TObject):TObject;
    procedure Release(O:TObject);
    function  NewManager(const Host:String; const Secret:String = 'net-secret'):TRedundancyManager;
    function  NewDriver(aMgr:TRedundancyManager; aMode:TRedundancyMode = rmAuto):TRedDriver;
    function  NewTag(aDriver:TProtocolDriver; aAddress:LongInt):TPLCTagNumber;
    function  WaitRole(aDriver:TProtocolDriver; aRole:TRedundancyRole; aMs:LongInt = 5000):Boolean;
    function  WaitValue(aTag:TPLCTagNumber; aValue:Double; aMs:LongInt = 5000):Boolean;
    procedure Pump(aMs:LongInt);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TheBetterHostIsTheMaster;
    procedure AFollowerOnAnotherHostGetsTheValues;
    procedure AFollowerWriteIsDoneOnTheMasterHost;
    procedure WhenTheMasterHostGoesTheOtherTakesOver;
    procedure TheBetterHostTakesTheRoleAfterPreemptDelay;
    procedure WithoutPreemptTheMasterKeepsTheRole;
    procedure AHostWithAnotherSecretIsNotHeard;
    procedure WithoutQuorumThereIsNoMaster;
    procedure TwoProcessesOfOneHostShareOneGateway;
    procedure WithoutASecretTheManagerDoesNotRun;
    procedure DestroyingTheManagerFreesItsDrivers;
    procedure OverTheLocalTransportOfTheSystem;
  end;

implementation

uses redundancylocaltransport;

var
  Counter:LongInt = 0;
  NextPort:LongInt = 0;

function TakePort:Word;
begin
  //below the ephemeral ranges (Linux 32768+, Windows 49152+); a new one for every manager:
  //a closed one may still be in TIME_WAIT
  if NextPort=0 then begin
    Randomize;
    NextPort:=23000+Random(5000);
  end;
  Result:=InterLockedIncrement(NextPort);
end;

{ TTestRedundancyNet }

procedure TTestRedundancyNet.SetUp;
var
  n:LongInt;
begin
  FObjs:=TList.Create;
  n:=InterLockedIncrement(Counter);
  FGroup:=Format('ut.net/%s/%d', [TestName, n]);
  FHostA:=Format('hostA%d', [n]);
  FHostB:=Format('hostB%d', [n]);
  FPortA:=TakePort;
  FPortB:=TakePort;
end;

procedure TTestRedundancyNet.TearDown;
var
  i:LongInt;
begin
  for i:=FObjs.Count-1 downto 0 do
    TObject(FObjs[i]).Free;
  FObjs.Free;
  CheckSynchronize;
end;

function TTestRedundancyNet.Own(O:TObject):TObject;
begin
  FObjs.Add(O);
  Result:=O;
end;

procedure TTestRedundancyNet.Release(O:TObject);
begin
  FObjs.Remove(O);
  O.Free;
end;

function TTestRedundancyNet.NewManager(const Host:String; const Secret:String):TRedundancyManager;
var
  h:TRedundancyHost;
begin
  Result:=TRedundancyManager(Own(TRedundancyManager.Create(nil)));
  Result.LocalTransport:=MemoryRedundancyTransport;
  Result.ThisHost:=Host;
  Result.SharedSecret:=Secret;
  Result.HeartbeatInterval:=50;
  Result.HeartbeatTimeout:=300;
  Result.PreemptDelay:=600;
  h:=Result.Hosts.Add;
  h.HostName:=FHostA;
  h.Address:='127.0.0.1';
  h.Port:=FPortA;
  h.Priority:=2;
  h:=Result.Hosts.Add;
  h.HostName:=FHostB;
  h.Address:='127.0.0.1';
  h.Port:=FPortB;
  h.Priority:=1;
end;

function TTestRedundancyNet.NewDriver(aMgr:TRedundancyManager; aMode:TRedundancyMode):TRedDriver;
begin
  Result:=TRedDriver(Own(TRedDriver.Create(nil)));
  Result.Redundancy.Transport:=aMgr;
  Result.Redundancy.Group:=FGroup;
  Result.Redundancy.RetryInterval:=20;
  Result.Redundancy.RequestTimeout:=2000;
  Result.Redundancy.Mode:=aMode;
end;

function TTestRedundancyNet.NewTag(aDriver:TProtocolDriver; aAddress:LongInt):TPLCTagNumber;
begin
  Result:=TPLCTagNumber(Own(TPLCTagNumber.Create(nil)));
  Result.MemAddress:=aAddress;
  Result.UpdateTime:=50;
  Result.ProtocolDriver:=aDriver;
end;

function TTestRedundancyNet.WaitRole(aDriver:TProtocolDriver; aRole:TRedundancyRole; aMs:LongInt):Boolean;
var
  t:QWord;
begin
  t:=GetTickCount64;
  repeat
    if aDriver.RedundancyRole=aRole then exit(true);
    CheckSynchronize(5);
  until GetTickCount64-t>=QWord(aMs);
  Result:=aDriver.RedundancyRole=aRole;
end;

function TTestRedundancyNet.WaitValue(aTag:TPLCTagNumber; aValue:Double; aMs:LongInt):Boolean;
var
  t:QWord;
begin
  t:=GetTickCount64;
  repeat
    CheckSynchronize(5);
    if SameValue(aTag.Value, aValue, 1e-9) then exit(true);
  until GetTickCount64-t>=QWord(aMs);
  Result:=SameValue(aTag.Value, aValue, 1e-9);
end;

procedure TTestRedundancyNet.Pump(aMs:LongInt);
var
  t:QWord;
begin
  t:=GetTickCount64;
  while GetTickCount64-t<QWord(aMs) do
    CheckSynchronize(5);
end;

procedure TTestRedundancyNet.TheBetterHostIsTheMaster;
var
  ma, mb:TRedundancyManager;
  da, db:TRedDriver;
begin
  ma:=NewManager(FHostA);
  mb:=NewManager(FHostB);
  //the worse host first: at start it waits to hear the others
  db:=NewDriver(mb);
  da:=NewDriver(ma);
  AssertTrue('A (priority 2) is the master', WaitRole(da, rrMaster));
  AssertTrue('B follows it', WaitRole(db, rrFollower));
  AssertEquals('B sees the master on A', FHostA, mb.MasterHostOf(FGroup));
  AssertEquals('A sees itself', FHostA, ma.MasterHostOf(FGroup));
  AssertTrue('each host runs its gateway', ma.IsGateway and mb.IsGateway);
  Pump(400);
  AssertTrue('it stays so', (da.RedundancyRole=rrMaster) and (db.RedundancyRole=rrFollower));
end;

procedure TTestRedundancyNet.AFollowerOnAnotherHostGetsTheValues;
var
  ma, mb:TRedundancyManager;
  da, db:TRedDriver;
  t:TPLCTagNumber;
begin
  ma:=NewManager(FHostA);
  mb:=NewManager(FHostB);
  da:=NewDriver(ma);
  db:=NewDriver(mb);
  AssertTrue('master', WaitRole(da, rrMaster));
  AssertTrue('follower', WaitRole(db, rrFollower));
  //the scan thread starts with the driver, before its properties are set
  InterLockedExchange(db.ScanReads, 0);
  da.Mem[3]:=42;
  t:=NewTag(db, 3);
  AssertTrue('the value the master reads reaches the other host', WaitValue(t, 42));
  da.Mem[3]:=43;
  AssertTrue('and its changes', WaitValue(t, 43));
  AssertEquals('the follower never scans the device', 0, db.ScanReads);
end;

procedure TTestRedundancyNet.AFollowerWriteIsDoneOnTheMasterHost;
var
  ma, mb:TRedundancyManager;
  da, db:TRedDriver;
  t:TPLCTagNumber;
begin
  ma:=NewManager(FHostA);
  mb:=NewManager(FHostB);
  da:=NewDriver(ma);
  db:=NewDriver(mb);
  AssertTrue('master', WaitRole(da, rrMaster));
  AssertTrue('follower', WaitRole(db, rrFollower));
  t:=NewTag(db, 8);
  t.Value:=7;
  AssertTrue('the value comes back', WaitValue(t, 7));
  AssertTrue('the master host wrote it', da.Writes>=1);
  AssertEquals('at the address of the tag', 8, da.LastWriteAddress);
  AssertEquals('the follower wrote nothing', 0, db.Writes);
end;

procedure TTestRedundancyNet.WhenTheMasterHostGoesTheOtherTakesOver;
var
  ma, mb:TRedundancyManager;
  da, db:TRedDriver;
  t:TPLCTagNumber;
begin
  ma:=NewManager(FHostA);
  mb:=NewManager(FHostB);
  da:=NewDriver(ma);
  db:=NewDriver(mb);
  AssertTrue('master', WaitRole(da, rrMaster));
  AssertTrue('follower', WaitRole(db, rrFollower));
  db.Mem[5]:=11;
  t:=NewTag(db, 5);
  //host A goes away
  Release(da);
  Release(ma);
  AssertTrue('B takes over', WaitRole(db, rrMaster));
  AssertEquals('B sees itself as the master', FHostB, mb.MasterHostOf(FGroup));
  AssertTrue('and reads the device itself', WaitValue(t, 11));
end;

procedure TTestRedundancyNet.TheBetterHostTakesTheRoleAfterPreemptDelay;
var
  ma, mb:TRedundancyManager;
  da, db:TRedDriver;
  t0, took:QWord;
begin
  mb:=NewManager(FHostB);
  db:=NewDriver(mb);
  AssertTrue('B alone is the master', WaitRole(db, rrMaster));
  ma:=NewManager(FHostA);
  da:=NewDriver(ma);
  AssertTrue('A follows first', WaitRole(da, rrFollower));
  t0:=GetTickCount64;
  AssertTrue('then A takes the role', WaitRole(da, rrMaster, 6000));
  took:=GetTickCount64-t0;
  AssertTrue('not before PreemptDelay ('+IntToStr(took)+' ms)', took>=500);
  AssertTrue('B follows A', WaitRole(db, rrFollower));
end;

procedure TTestRedundancyNet.WithoutPreemptTheMasterKeepsTheRole;
var
  ma, mb:TRedundancyManager;
  da, db:TRedDriver;
begin
  mb:=NewManager(FHostB);
  mb.Preempt:=false;
  db:=NewDriver(mb);
  AssertTrue('B alone is the master', WaitRole(db, rrMaster));
  ma:=NewManager(FHostA);
  ma.Preempt:=false;
  da:=NewDriver(ma);
  AssertTrue('A follows', WaitRole(da, rrFollower));
  Pump(1500);
  AssertTrue('B keeps the role', db.RedundancyRole=rrMaster);
  AssertTrue('A still follows', da.RedundancyRole=rrFollower);
end;

procedure TTestRedundancyNet.AHostWithAnotherSecretIsNotHeard;
var
  ma, mb:TRedundancyManager;
  da, db:TRedDriver;
begin
  ma:=NewManager(FHostA, 'one secret');
  mb:=NewManager(FHostB, 'another secret');
  da:=NewDriver(ma);
  db:=NewDriver(mb);
  AssertTrue('A is the master of what it sees', WaitRole(da, rrMaster));
  AssertTrue('B too: it never heard A', WaitRole(db, rrMaster));
  AssertEquals('B never sees A as the master', FHostB, mb.MasterHostOf(FGroup));
end;

procedure TTestRedundancyNet.WithoutQuorumThereIsNoMaster;
var
  ma, mb:TRedundancyManager;
  da, db:TRedDriver;
begin
  ma:=NewManager(FHostA);
  ma.Quorum:=2;
  da:=NewDriver(ma);
  Pump(800);
  AssertTrue('alone, A does not become the master', da.RedundancyRole=rrElecting);
  mb:=NewManager(FHostB);
  mb.Quorum:=2;
  db:=NewDriver(mb);
  AssertTrue('with B around, A is the master', WaitRole(da, rrMaster));
  AssertTrue('and B follows', WaitRole(db, rrFollower));
  //B goes: no quorum, no master
  Release(db);
  Release(mb);
  AssertTrue('A leaves the role', WaitRole(da, rrElecting, 3000));
end;

procedure TTestRedundancyNet.TwoProcessesOfOneHostShareOneGateway;
var
  m1, m2:TRedundancyManager;
  d1, d2:TRedDriver;
begin
  //two managers of host A in one process stand for two processes of that host
  m1:=NewManager(FHostA);
  m2:=NewManager(FHostA);
  d1:=NewDriver(m1);
  AssertTrue('the first is the master', WaitRole(d1, rrMaster));
  d2:=NewDriver(m2);
  AssertTrue('the second follows it, locally', WaitRole(d2, rrFollower));
  AssertTrue('one gateway for the host', m1.IsGateway xor m2.IsGateway);
end;

procedure TTestRedundancyNet.WithoutASecretTheManagerDoesNotRun;
var
  m:TRedundancyManager;
  d:TRedDriver;
begin
  m:=NewManager(FHostA, '');
  d:=NewDriver(m);
  Pump(600);
  AssertTrue('no master without a secret', d.RedundancyRole=rrElecting);
  AssertFalse('and no gateway', m.IsGateway);
end;

procedure TTestRedundancyNet.DestroyingTheManagerFreesItsDrivers;
var
  m:TRedundancyManager;
  d:TRedDriver;
begin
  m:=NewManager(FHostA);
  d:=NewDriver(m);
  AssertTrue('master through the manager', WaitRole(d, rrMaster));
  Release(m);
  AssertTrue('the driver no longer points at it', d.Redundancy.Transport=nil);
  AssertTrue('it elects on the local transport', WaitRole(d, rrMaster));
end;

procedure TTestRedundancyNet.OverTheLocalTransportOfTheSystem;
var
  ma, mb:TRedundancyManager;
  da, db:TRedDriver;
  t:TPLCTagNumber;
begin
  //what a real installation uses inside each machine (sockets/pipes)
  ma:=NewManager(FHostA);
  ma.LocalTransport:=nil;
  mb:=NewManager(FHostB);
  mb.LocalTransport:=nil;
  da:=NewDriver(ma);
  db:=NewDriver(mb);
  AssertTrue('master', WaitRole(da, rrMaster));
  AssertTrue('follower', WaitRole(db, rrFollower));
  da.Mem[2]:=5;
  t:=NewTag(db, 2);
  AssertTrue('the value crosses both transports', WaitValue(t, 5));
end;

initialization
  RegisterTest(TTestRedundancyNet);
end.
