{$i ../src/common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Testes da redundancia entre processos: SHA-256/HMAC, o transporte
            local (eleicao pelo sistema, canais) e drivers em processos
            diferentes - valores, escritas, morte do mestre, preferencia,
            eleicao simultanea e segredo.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  O outro processo e' o proprio executavel dos testes, em modo peer (ver
  testsupport.redundancypeer). Cada teste usa um grupo com o pid, para nao
  cruzar com outra execucao na mesma maquina.
}
{$ELSE}
{:
  @abstract(Tests of the redundancy between processes: SHA-256/HMAC, the local
            transport (election through the system, channels) and drivers in
            different processes - values, writes, death of the master,
            preference, simultaneous election and secret.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  The other process is the test executable itself, in peer mode (see
  testsupport.redundancypeer). Each test uses a group with the pid, so as not
  to cross another run on the same machine.
}
{$ENDIF}
unit ut.redundancylocal;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, syncobjs, Math,
  Tag, ProtocolTypes, ProtocolDriver, PLCTagNumber,
  redundancytypes, redundancyauth, redundancylocaltransport,
  testsupport.reddriver, testsupport.redundancypeer
  {$IFDEF UNIX}, Process, BaseUnix, Sockets{$ENDIF};

type

  { TTestRedundancyAuth }

  TTestRedundancyAuth = class(TTestCase)
  published
    procedure SHA256OfTheStandardVectors;
    procedure HMACOfTheRFC4231Vectors;
    procedure NoncesDiffer;
    procedure SameBytesComparesEverything;
  end;

  { TTestLocalTransport }

  TTestLocalTransport = class(TTestCase)
  private
    FGroup:String;
    FLock:TCriticalSection;
    FAccepted:TList;
    FFrames:TList;      //of PBytes, received by the accepted side
    FClosedCount:LongInt;
    procedure Accept(Channel:TRedundancyChannel);
    procedure Frame(Sender:TRedundancyChannel; const F:TBytes);
    procedure Closed(Sender:TObject);
    function  WaitAccepted(n, Ms:LongInt):Boolean;
    function  WaitFrames(n, Ms:LongInt):Boolean;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure OnlyOneListenerPerGroup;
    procedure TheGroupIsFreeAgainWhenTheListenerCloses;
    procedure WithNoMasterThereIsNothingToConnectTo;
    procedure FramesArriveWholeAndInOrder;
    procedure WhatIsSentBeforeACloseStillArrives;
    procedure ClosingOneEndTellsTheOther;
    {$IFDEF UNIX}
    procedure AChildProcessDoesNotKeepTheGroup;
    procedure AMasterThatDoesNotAcceptDoesNotHoldTheConnect;
    {$ENDIF}
  end;

  { TTestRedundancyProcesses }

  TTestRedundancyProcesses = class(TTestCase)
  private
    FGroup:String;
    FObjs:TList;
    function  Own(O:TObject):TObject;
    procedure Release(O:TObject);
    function  NewDriver(aMode:TRedundancyMode; const aSecret:String = ''; aPreempt:LongInt = 2000):TRedDriver;
    function  NewTag(aDriver:TProtocolDriver; aAddress:LongInt):TPLCTagNumber;
    function  NewPeer(const aMode:String; const aSecret:String = ''; aPreempt:LongInt = 2000):TRedundancyPeer;
    function  WaitRole(aDriver:TProtocolDriver; aRole:TRedundancyRole; aMs:LongInt = 5000):Boolean;
    function  WaitValue(aTag:TPLCTagNumber; aValue:Double; aMs:LongInt = 5000):Boolean;
    function  WaitPeerValue(aPeer:TRedundancyPeer; aAddress:LongInt; aValue:Double; aMs:LongInt = 5000):Boolean;
    procedure Pump(aMs:LongInt);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure AMasterProcessFeedsAFollowerHere;
    procedure AMasterHereFeedsAFollowerProcess;
    procedure AWriteHereIsDoneByTheMasterProcess;
    procedure WhenTheMasterProcessDiesThisOneTakesOver;
    procedure TheOneThatPrefersTheRoleGetsIt;
    procedure OfManyStartingTogetherOnlyOneIsTheMaster;
    procedure AWrongSecretIsRefused;
    procedure WithTheSameSecretTheyFormAGroup;
  end;

implementation

type
  PBytes = ^TBytes;

function Hex(const S:String):String;
begin
  Result:=RedundancyHex(RedundancySHA256(RedundancyBytes(S)));
end;

function Bytes(const S:String):TBytes;
begin
  Result:=RedundancyBytes(S);
end;

function Filled(B:Byte; N:LongInt):TBytes;
begin
  SetLength(Result, N);
  if N>0 then FillChar(Result[0], N, B);
end;

{ TTestRedundancyAuth }

procedure TTestRedundancyAuth.SHA256OfTheStandardVectors;
begin
  AssertEquals('empty', 'e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855', Hex(''));
  AssertEquals('abc', 'ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad', Hex('abc'));
  AssertEquals('two blocks', '248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1',
               Hex('abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq'));
  //55 and 56 bytes: the padding goes into one block or spills into a second one
  AssertEquals('55 bytes', '9f4390f8d30c2dd92ec9f095b65e2b9ae9b0a925a5258e241c9f1e910f734318',
               Hex(StringOfChar('a', 55)));
  AssertEquals('56 bytes', 'b35439a4ac6f0948b6d6f9e3c6af0f5f590ce20f1bde7090ef7970686ec6738a',
               Hex(StringOfChar('a', 56)));
end;

procedure TTestRedundancyAuth.HMACOfTheRFC4231Vectors;
begin
  AssertEquals('case 1', 'b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7',
               RedundancyHex(RedundancyHMAC(Filled($0b, 20), Bytes('Hi There'))));
  AssertEquals('case 2', '5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843',
               RedundancyHex(RedundancyHMAC(Bytes('Jefe'), Bytes('what do ya want for nothing?'))));
  AssertEquals('case 6 (key longer than a block)',
               '60e431591ee0b67f0d8a26aacbf5b77f8e0bc6213728c5140546040f0ee37f54',
               RedundancyHex(RedundancyHMAC(Filled($aa, 131),
                 Bytes('Test Using Larger Than Block-Size Key - Hash Key First'))));
end;

procedure TTestRedundancyAuth.NoncesDiffer;
var
  a, b:TBytes;
begin
  a:=RedundancyNonce;
  b:=RedundancyNonce;
  AssertEquals('32 bytes', 32, Length(a));
  AssertFalse('two nonces are never the same', RedundancySameBytes(a, b));
end;

procedure TTestRedundancyAuth.SameBytesComparesEverything;
begin
  AssertTrue(RedundancySameBytes(Bytes('abc'), Bytes('abc')));
  AssertFalse('last byte', RedundancySameBytes(Bytes('abc'), Bytes('abd')));
  AssertFalse('length', RedundancySameBytes(Bytes('abc'), Bytes('abcd')));
  AssertTrue('both empty', RedundancySameBytes(nil, nil));
end;

{ TTestLocalTransport }

procedure TTestLocalTransport.SetUp;
begin
  FGroup:=Format('ut.redlocal/%s/%d/%d', [TestName, GetProcessID, Random(1000000)]);
  FLock:=TCriticalSection.Create;
  FAccepted:=TList.Create;
  FFrames:=TList.Create;
  FClosedCount:=0;
end;

procedure TTestLocalTransport.TearDown;
var
  i:LongInt;
begin
  for i:=0 to FAccepted.Count-1 do
    TObject(FAccepted[i]).Free;
  for i:=0 to FFrames.Count-1 do
    Dispose(PBytes(FFrames[i]));
  FAccepted.Free;
  FFrames.Free;
  FLock.Free;
end;

procedure TTestLocalTransport.Accept(Channel:TRedundancyChannel);
begin
  Channel.OnFrame:=@Frame;
  Channel.OnClosed:=@Closed;
  FLock.Enter;
  try
    FAccepted.Add(Channel);
  finally
    FLock.Leave;
  end;
  Channel.Start;
end;

procedure TTestLocalTransport.Frame(Sender:TRedundancyChannel; const F:TBytes);
var
  p:PBytes;
begin
  New(p);
  p^:=F;
  FLock.Enter;
  try
    FFrames.Add(p);
  finally
    FLock.Leave;
  end;
end;

procedure TTestLocalTransport.Closed(Sender:TObject);
begin
  InterLockedIncrement(FClosedCount);
end;

function TTestLocalTransport.WaitAccepted(n, Ms:LongInt):Boolean;
var
  t0:QWord;
begin
  t0:=GetTickCount64;
  repeat
    FLock.Enter;
    try
      Result:=FAccepted.Count>=n;
    finally
      FLock.Leave;
    end;
    if Result then exit;
    Sleep(5);
  until GetTickCount64-t0>=QWord(Ms);
end;

function TTestLocalTransport.WaitFrames(n, Ms:LongInt):Boolean;
var
  t0:QWord;
begin
  t0:=GetTickCount64;
  repeat
    FLock.Enter;
    try
      Result:=FFrames.Count>=n;
    finally
      FLock.Leave;
    end;
    if Result then exit;
    Sleep(5);
  until GetTickCount64-t0>=QWord(Ms);
end;

procedure TTestLocalTransport.OnlyOneListenerPerGroup;
var
  l1, l2:TRedundancyListener;
begin
  l1:=LocalRedundancyTransport.TryListen(FGroup, @Accept, false);
  try
    AssertNotNull('the first one takes the group', l1);
    l2:=LocalRedundancyTransport.TryListen(FGroup, @Accept, false);
    AssertNull('the second one does not', l2);
  finally
    l1.Free;
  end;
end;

procedure TTestLocalTransport.TheGroupIsFreeAgainWhenTheListenerCloses;
var
  l:TRedundancyListener;
begin
  l:=LocalRedundancyTransport.TryListen(FGroup, @Accept, false);
  AssertNotNull('taken', l);
  l.Free;
  l:=LocalRedundancyTransport.TryListen(FGroup, @Accept, false);
  AssertNotNull('taken again after the close', l);
  l.Free;
end;

procedure TTestLocalTransport.WithNoMasterThereIsNothingToConnectTo;
begin
  AssertNull(LocalRedundancyTransport.Connect(FGroup, false));
end;

{$IFDEF UNIX}
//a program that starts other programs (lazWebDesktop: its sessions, their dbus-daemon)
//must not hand them the group's listener: they never accept, nobody could take it again
procedure TTestLocalTransport.AChildProcessDoesNotKeepTheGroup;
var
  l:TRedundancyListener;
  child:TProcess;
begin
  l:=LocalRedundancyTransport.TryListen(FGroup, @Accept, false);
  AssertNotNull('taken', l);
  child:=TProcess.Create(nil);
  try
    child.Executable:='/bin/sleep';
    child.Parameters.Add('10');
    child.Execute;
    l.Free;
    l:=LocalRedundancyTransport.TryListen(FGroup, @Accept, false);
    AssertNotNull('taken again while the child still runs', l);
    l.Free;
  finally
    child.Terminate(0);
    child.Free;
  end;
end;

type
  TConnectThread = class(TThread)
  public
    Group:String;
    Done:TEvent;
    Channels:array[1..4] of TRedundancyChannel;
    Connected:LongInt;
    procedure Execute; override;
  end;

procedure TConnectThread.Execute;
var
  i:LongInt;
  ch:TRedundancyChannel;
begin
  for i:=1 to 4 do begin
    //kept open: they stay in the queue of the master that does not accept
    ch:=LocalRedundancyTransport.Connect(Group, false);
    Channels[i]:=ch;
    if ch<>nil then Inc(Connected);
  end;
  Done.SetEvent;
end;

//something holds the group's name and never accepts (its queue fills): the connect
//of a follower fails and the election goes on instead of waiting there forever
procedure TTestLocalTransport.AMasterThatDoesNotAcceptDoesNotHoldTheConnect;
var
  s:cint;
  addr:sockaddr_un;
  name:String;
  len:TSockLen;
  t:TConnectThread;
  done:TEvent;
  finished:Boolean;
  i:LongInt;
begin
  finished:=false;
  name:=TLocalRedundancyTransport.EndpointName(FGroup);
  FillChar(addr, SizeOf(addr), 0);
  addr.sun_family:=AF_UNIX;
  if name[1]='@' then begin
    Move(name[2], addr.sun_path[1], Length(name)-1);
    len:=SizeOf(addr.sun_family)+Length(name);
  end else begin
    fpUnlink(name);
    Move(name[1], addr.sun_path[0], Length(name));
    //up to the end of the path (SUN_LEN), as MakeAddress does: the BSD kernels refuse
    //SizeOf(addr) (FPC declares 108 bytes of path, they take 104)
    len:=SizeOf(addr)-SizeOf(addr.sun_path)+Length(name)+1;
  end;
  {$IF defined(FreeBSD) or defined(Darwin) or defined(Haiku) or defined(OpenBSD)}
  addr.sun_len:=len;
  {$IFEND}
  s:=fpsocket(AF_UNIX, SOCK_STREAM, 0);
  AssertTrue('socket', s>=0);
  done:=TEvent.Create(nil, true, false, '');
  t:=TConnectThread.Create(true);
  try
    AssertEquals('bind', 0, fpbind(s, psockaddr(@addr), len));
    AssertEquals('listen', 0, fplisten(s, 0));
    t.Group:=FGroup;
    t.Done:=done;
    t.Start;
    finished:=done.WaitFor(10000)=wrSignaled;
    AssertTrue('the connects returned', finished);
    AssertTrue('a full queue is not a connection', t.Connected<4);
  finally
    CloseSocket(s);
    if name[1]<>'@' then fpUnlink(name);
    if finished then begin
      t.WaitFor;
      for i:=1 to 4 do t.Channels[i].Free;
      t.Free;
      done.Free;
    end;
  end;
end;
{$ENDIF}

procedure TTestLocalTransport.FramesArriveWholeAndInOrder;
var
  l:TRedundancyListener;
  c:TRedundancyChannel;
  i:LongInt;
  f, big:TBytes;
begin
  l:=LocalRedundancyTransport.TryListen(FGroup, @Accept, false);
  AssertNotNull(l);
  c:=nil;
  try
    c:=LocalRedundancyTransport.Connect(FGroup, false);
    AssertNotNull('connected', c);
    c.Start;
    AssertTrue('accepted', WaitAccepted(1, 3000));
    for i:=1 to 100 do begin
      SetLength(f, 4);
      f[0]:=i; f[1]:=i xor $FF; f[2]:=0; f[3]:=$55;
      AssertTrue('queued', c.Send(f));
    end;
    SetLength(big, 1024*1024+3);
    for i:=0 to High(big) do big[i]:=Byte(i*7);
    AssertTrue('a big frame', c.Send(big));
    AssertTrue('all arrived', WaitFrames(101, 5000));
    for i:=1 to 100 do begin
      f:=PBytes(FFrames[i-1])^;
      AssertEquals('length', 4, Length(f));
      AssertEquals('order', i, f[0]);
      AssertEquals('content', i xor $FF, f[1]);
    end;
    f:=PBytes(FFrames[100])^;
    AssertEquals('big length', Length(big), Length(f));
    AssertTrue('big content', CompareMem(@f[0], @big[0], Length(big)));
  finally
    c.Free;
    l.Free;
  end;
end;

procedure TTestLocalTransport.WhatIsSentBeforeACloseStillArrives;
var
  l:TRedundancyListener;
  c:TRedundancyChannel;
  f:TBytes;
begin
  l:=LocalRedundancyTransport.TryListen(FGroup, @Accept, false);
  c:=nil;
  try
    c:=LocalRedundancyTransport.Connect(FGroup, false);
    c.Start;
    SetLength(f, 3);
    f[0]:=1; f[1]:=2; f[2]:=3;
    c.Send(f);
    c.Close;  //as the master does with a reject
    AssertTrue('the last frame arrived', WaitFrames(1, 3000));
    AssertEquals(3, Length(PBytes(FFrames[0])^));
  finally
    c.Free;
    l.Free;
  end;
end;

procedure TTestLocalTransport.ClosingOneEndTellsTheOther;
var
  l:TRedundancyListener;
  c:TRedundancyChannel;
  t0:QWord;
begin
  l:=LocalRedundancyTransport.TryListen(FGroup, @Accept, false);
  try
    c:=LocalRedundancyTransport.Connect(FGroup, false);
    c.Start;
    AssertTrue('accepted', WaitAccepted(1, 3000));
    c.Free;
    t0:=GetTickCount64;
    while (FClosedCount=0) and (GetTickCount64-t0<3000) do Sleep(5);
    AssertEquals('the other end saw it', 1, FClosedCount);
    AssertTrue('and says so', TRedundancyChannel(FAccepted[0]).Closed);
  finally
    l.Free;
  end;
end;

{ TTestRedundancyProcesses }

procedure TTestRedundancyProcesses.SetUp;
begin
  FObjs:=TList.Create;
  FGroup:=Format('ut.redproc/%s/%d/%d', [TestName, GetProcessID, Random(1000000)]);
end;

procedure TTestRedundancyProcesses.TearDown;
var
  i:LongInt;
begin
  for i:=FObjs.Count-1 downto 0 do
    TObject(FObjs[i]).Free;
  FObjs.Free;
  CheckSynchronize;
end;

function TTestRedundancyProcesses.Own(O:TObject):TObject;
begin
  FObjs.Add(O);
  Result:=O;
end;

procedure TTestRedundancyProcesses.Release(O:TObject);
begin
  FObjs.Remove(O);
  O.Free;
end;

function TTestRedundancyProcesses.NewDriver(aMode:TRedundancyMode; const aSecret:String; aPreempt:LongInt):TRedDriver;
begin
  Result:=TRedDriver(Own(TRedDriver.Create(nil)));
  Result.Redundancy.Group:=FGroup;
  Result.Redundancy.RetryInterval:=20;
  Result.Redundancy.RequestTimeout:=2000;
  Result.Redundancy.SharedSecret:=aSecret;
  Result.Redundancy.PreemptDelay:=aPreempt;
  Result.Redundancy.Mode:=aMode;
end;

function TTestRedundancyProcesses.NewTag(aDriver:TProtocolDriver; aAddress:LongInt):TPLCTagNumber;
begin
  Result:=TPLCTagNumber(Own(TPLCTagNumber.Create(nil)));
  Result.MemAddress:=aAddress;
  Result.UpdateTime:=50;
  Result.ProtocolDriver:=aDriver;
end;

function TTestRedundancyProcesses.NewPeer(const aMode:String; const aSecret:String; aPreempt:LongInt):TRedundancyPeer;
begin
  Result:=TRedundancyPeer(Own(TRedundancyPeer.Create(FGroup, aMode, aSecret, aPreempt)));
end;

procedure TTestRedundancyProcesses.Pump(aMs:LongInt);
var
  t0:QWord;
begin
  t0:=GetTickCount64;
  while GetTickCount64-t0<QWord(aMs) do
    CheckSynchronize(5);
end;

function TTestRedundancyProcesses.WaitRole(aDriver:TProtocolDriver; aRole:TRedundancyRole; aMs:LongInt):Boolean;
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

function TTestRedundancyProcesses.WaitValue(aTag:TPLCTagNumber; aValue:Double; aMs:LongInt):Boolean;
var
  t0:QWord;
begin
  t0:=GetTickCount64;
  repeat
    CheckSynchronize(5);
    if SameValue(aTag.Value, aValue, 1e-9) then exit(true);
  until GetTickCount64-t0>=QWord(aMs);
  Result:=SameValue(aTag.Value, aValue, 1e-9);
end;

function TTestRedundancyProcesses.WaitPeerValue(aPeer:TRedundancyPeer; aAddress:LongInt; aValue:Double; aMs:LongInt):Boolean;
var
  t0:QWord;
  line:String;
  parts:TStringArray;
begin
  t0:=GetTickCount64;
  repeat
    line:=aPeer.Ask('value '+IntToStr(aAddress), 'value', 1000);
    parts:=line.Split([' ']);
    if (Length(parts)>=3) and SameValue(StrToFloatDef(parts[2], NaN), aValue, 1e-9) then exit(true);
    Pump(50);
  until GetTickCount64-t0>=QWord(aMs);
  Result:=false;
end;

procedure TTestRedundancyProcesses.AMasterProcessFeedsAFollowerHere;
var
  p:TRedundancyPeer;
  d:TRedDriver;
  t:TPLCTagNumber;
begin
  p:=NewPeer('auto');
  AssertEquals('the peer is the master', 'role master', p.WaitLine('role master'));
  AssertEquals('ok', p.Ask('set 5 42', 'ok'));
  d:=NewDriver(rmAuto);
  AssertTrue('this one follows it', WaitRole(d, rrFollower));
  d.Mem[5]:=-1;
  t:=NewTag(d, 5);
  AssertTrue('with the value the other process read', WaitValue(t, 42));
  AssertEquals('ok', p.Ask('set 5 43', 'ok'));
  AssertTrue('and its changes', WaitValue(t, 43));
end;

procedure TTestRedundancyProcesses.AMasterHereFeedsAFollowerProcess;
var
  p:TRedundancyPeer;
  d:TRedDriver;
begin
  d:=NewDriver(rmAuto);
  AssertTrue('this one is the master', WaitRole(d, rrMaster));
  p:=NewPeer('auto');
  AssertEquals('the peer follows', 'role follower', p.WaitLine('role follower'));
  d.Mem[3]:=77;
  AssertEquals('ok', p.Ask('tag 3', 'ok'));
  AssertTrue('the peer tag shows what this one read', WaitPeerValue(p, 3, 77));
end;

procedure TTestRedundancyProcesses.AWriteHereIsDoneByTheMasterProcess;
var
  p:TRedundancyPeer;
  d:TRedDriver;
  t:TPLCTagNumber;
  line:String;
  t0:QWord;
begin
  p:=NewPeer('auto');
  AssertEquals('role master', p.WaitLine('role master'));
  d:=NewDriver(rmAuto);
  AssertTrue('follower', WaitRole(d, rrFollower));
  t:=NewTag(d, 8);
  t.Value:=7;
  t0:=GetTickCount64;
  repeat
    Pump(20);
    line:=p.Ask('writes', 'writes', 1000);
  until (line='writes 1 8 7') or (GetTickCount64-t0>5000);
  AssertEquals('the other process wrote it', 'writes 1 8 7', line);
  AssertEquals('this one did not', 0, d.Writes);
end;

procedure TTestRedundancyProcesses.WhenTheMasterProcessDiesThisOneTakesOver;
var
  p:TRedundancyPeer;
  d:TRedDriver;
  t:TPLCTagNumber;
begin
  p:=NewPeer('auto');
  AssertEquals('role master', p.WaitLine('role master'));
  AssertEquals('ok', p.Ask('set 6 1', 'ok'));
  d:=NewDriver(rmAuto);
  AssertTrue('follower', WaitRole(d, rrFollower));
  d.Mem[6]:=2;
  t:=NewTag(d, 6);
  AssertTrue('value from the other process', WaitValue(t, 1));
  p.Kill;
  AssertTrue('this one becomes the master', WaitRole(d, rrMaster));
  AssertTrue('and reads the device itself', WaitValue(t, 2));
end;

procedure TTestRedundancyProcesses.TheOneThatPrefersTheRoleGetsIt;
var
  p:TRedundancyPeer;
  d:TRedDriver;
  t:TPLCTagNumber;
begin
  p:=NewPeer('auto');
  AssertEquals('role master', p.WaitLine('role master'));
  AssertEquals('ok', p.Ask('set 2 10', 'ok'));
  d:=NewDriver(rmPreferMaster, '', 300);
  d.Mem[2]:=20;
  t:=NewTag(d, 2);
  AssertTrue('it follows first', WaitRole(d, rrFollower));
  AssertTrue('with the value of the master', WaitValue(t, 10));
  AssertTrue('then the role is handed over to it', WaitRole(d, rrMaster));
  AssertEquals('the other process follows now', 'role follower', p.WaitLine('role follower'));
  AssertTrue('and this one reads the device', WaitValue(t, 20));
  Pump(500);
  AssertTrue('and keeps the role', d.RedundancyRole=rrMaster);
end;

procedure TTestRedundancyProcesses.OfManyStartingTogetherOnlyOneIsTheMaster;
var
  peers:array[0..3] of TRedundancyPeer;
  i, masters, followers:LongInt;
  line:String;
begin
  for i:=0 to High(peers) do
    peers[i]:=NewPeer('auto');
  Pump(1500);
  masters:=0;
  followers:=0;
  for i:=0 to High(peers) do begin
    line:=peers[i].Ask('role', 'role');
    if line='role master' then inc(masters);
    if line='role follower' then inc(followers);
  end;
  AssertEquals('one master', 1, masters);
  AssertEquals('the others follow it', 3, followers);
end;

procedure TTestRedundancyProcesses.AWrongSecretIsRefused;
var
  p:TRedundancyPeer;
  d1, d2:TRedDriver;
begin
  p:=NewPeer('auto', 'right secret');
  AssertEquals('role master', p.WaitLine('role master'));
  d1:=NewDriver(rmFollowerOnly, 'wrong secret');
  d2:=NewDriver(rmFollowerOnly);  //no secret at all
  Pump(1000);
  AssertTrue('a wrong secret does not join', d1.RedundancyRole=rrElecting);
  AssertTrue('no secret does not join either', d2.RedundancyRole=rrElecting);
end;

procedure TTestRedundancyProcesses.WithTheSameSecretTheyFormAGroup;
var
  p:TRedundancyPeer;
  d:TRedDriver;
  t:TPLCTagNumber;
begin
  p:=NewPeer('auto', 'right secret');
  AssertEquals('role master', p.WaitLine('role master'));
  AssertEquals('ok', p.Ask('set 1 5', 'ok'));
  d:=NewDriver(rmFollowerOnly, 'right secret');
  AssertTrue('the same secret joins', WaitRole(d, rrFollower));
  t:=NewTag(d, 1);
  AssertTrue('and gets the values', WaitValue(t, 5));
end;

initialization
  Randomize;
  RegisterTest(TTestRedundancyAuth);
  RegisterTest(TTestLocalTransport);
  RegisterTest(TTestRedundancyProcesses);
end.
