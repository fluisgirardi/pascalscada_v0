{$i ../src/common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Testes da redundancia dos drivers: eleicao do mestre, valores do
            mestre nos tags dos seguidores, escritas pelo mestre, troca de
            mestre e o formato das mensagens.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Os drivers ficam no mesmo processo e conversam pelo transporte em memoria;
  cada teste usa um grupo so' seu. O driver de teste guarda um valor por
  endereco: o que o mestre "le" e' esse valor, e um seguidor so' pode ve-lo
  se o mestre o mandou.
}
{$ELSE}
{:
  @abstract(Tests of the driver redundancy: election of the master, the
            master's values in the followers' tags, writes done by the master,
            change of master and the message format.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  The drivers live in the same process and talk through the in-memory
  transport; each test uses a group of its own. The test driver keeps one
  value per address: what the master "reads" is that value, and a follower can
  only see it if the master sent it.
}
{$ENDIF}
unit ut.redundancy;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, syncobjs, Math,
  Tag, ProtocolTypes, ProtocolDriver, PLCTagNumber, PLCTag,
  redundancytypes, redundancyagent, redundancymemtransport;

type

  { TRedDriver }

  //: Fake driver: one value per address (0..99); counts scans, reads and writes.
  TRedDriver = class(TProtocolDriver)
  public
    Mem:array[0..99] of Double;
    ScanReads, Writes, Reads:LongInt;  //touched by several threads: InterLocked*
    LastWriteAddress:LongInt;
    LastWriteValue:Double;
  protected
    procedure DoAddTag(TagObj:TTag; TagValid:Boolean); override;
    procedure DoScanRead(Sender:TObject; var NeedSleep:LongInt); override;
    procedure DoGetValue(TagRec:TTagRec; var values:TScanReadRec); override;
    function  DoWrite(const tagrec:TTagRec; const Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult; override;
    function  DoRead (const tagrec:TTagRec; out   Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult; override;
  public
    function  NeedsExternalPort:Boolean; override;
    function  SizeOfTag(aTag:TTag; isWrite:Boolean; var ProtocolTagType:TProtocolTagType):BYTE; override;
  end;

  //: Same as TRedDriver, another class: a master of one must refuse a follower of the other.
  TOtherRedDriver = class(TRedDriver);

  { TTestRedundancy }

  TTestRedundancy = class(TTestCase)
  private
    FGroup:String;
    FObjs:TList;  //freed in reverse order: tags before drivers
    FCbResult:TProtocolIOResult;
    FCbCount:LongInt;
    function  Own(O:TObject):TObject;
    function  NewDriver(aMode:TRedundancyMode; aClass:TComponentClass = nil):TRedDriver;
    function  NewTag(aDriver:TProtocolDriver; aAddress:LongInt; aUpdate:LongInt = 50):TPLCTagNumber;
    function  WaitRole(aDriver:TProtocolDriver; aRole:TRedundancyRole; aMs:LongInt = 3000):Boolean;
    function  WaitValue(aTag:TPLCTagNumber; aValue:Double; aMs:LongInt = 3000):Boolean;
    function  WaitTagCount(aDriver:TProtocolDriver; aCount:LongInt; aMs:LongInt = 3000):Boolean;
    procedure Pump(aMs:LongInt);
    procedure Free(O:TObject);
    procedure Callback(const ReqID:LongWord; Values:TArrayOfDouble; ValuesTimeStamp:QWord;
                       TagCommand:TTagCommand; LastResult:TProtocolIOResult; OffSet:LongInt);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    //message format
    procedure AFrameKeepsEveryKindOfField;
    procedure AShortFrameRaises;
    procedure ATagIsClonedByItsPublishedProperties;

    //election
    procedure ADisabledDriverIsStandalone;
    procedure TheFirstDriverOfAGroupIsTheMaster;
    procedure TheSecondDriverOfAGroupFollows;
    procedure AFollowerOnlyDriverNeverBecomesTheMaster;
    procedure AMasterRefusesAFollowerOfAnotherClass;
    procedure ModeFromTheEnvironmentName;

    //values
    procedure AFollowerTagGetsTheValueTheMasterReads;
    procedure AFollowerNeverScansTheDevice;
    procedure EqualTagsShareOneShadowOnTheMaster;
    procedure ATagRemovedFromTheFollowerLeavesTheMaster;
    procedure TheShadowsGoWhenTheFollowerGoes;

    //writes and reads
    procedure AFollowerWriteIsDoneByTheMaster;
    procedure AFollowerSyncReadIsDoneByTheMaster;
    procedure AWriteWithNoMasterFails;

    //failover
    procedure WhenTheMasterGoesTheFollowerTakesOver;
    procedure WithTheMasterGoneTheTagsReportTheError;
  end;

implementation

var
  GroupCounter:LongInt = 0;

{ TRedDriver }

procedure TRedDriver.DoAddTag(TagObj:TTag; TagValid:Boolean);
begin
  //every address of this fake device exists
  inherited DoAddTag(TagObj, true);
end;

procedure TRedDriver.DoScanRead(Sender:TObject; var NeedSleep:LongInt);
begin
  InterLockedIncrement(ScanReads);
  NeedSleep:=5;
end;

procedure TRedDriver.DoGetValue(TagRec:TTagRec; var values:TScanReadRec);
var
  i:LongInt;
begin
  SetLength(values.Values, Max(TagRec.Size, 1));
  for i:=0 to High(values.Values) do
    if (TagRec.Address+i>=0) and (TagRec.Address+i<=High(Mem)) then
      values.Values[i]:=Mem[TagRec.Address+i];
  values.LastQueryResult:=ioOk;
  values.ClkMonotonicTStamp:=GetTickCount64;
end;

function TRedDriver.DoWrite(const tagrec:TTagRec; const Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult;
begin
  LastWriteAddress:=tagrec.Address;
  if Length(Values)>0 then begin
    LastWriteValue:=Values[0];
    if (tagrec.Address>=0) and (tagrec.Address<=High(Mem)) then
      Mem[tagrec.Address]:=Values[0];
  end;
  InterLockedIncrement(Writes);
  Result:=ioOk;
end;

function TRedDriver.DoRead(const tagrec:TTagRec; out Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult;
begin
  InterLockedIncrement(Reads);
  SetLength(Values, 1);
  Values[0]:=Mem[tagrec.Address];
  Result:=ioOk;
end;

function TRedDriver.NeedsExternalPort:Boolean;
begin
  Result:=false;
end;

function TRedDriver.SizeOfTag(aTag:TTag; isWrite:Boolean; var ProtocolTagType:TProtocolTagType):BYTE;
begin
  ProtocolTagType:=ptWord;
  Result:=16;
end;

{ TTestRedundancy }

procedure TTestRedundancy.SetUp;
begin
  FObjs:=TList.Create;
  FGroup:=Format('ut.redundancy/%s/%d', [TestName, InterLockedIncrement(GroupCounter)]);
  FCbCount:=0;
  FCbResult:=ioNone;
end;

procedure TTestRedundancy.TearDown;
var
  i:LongInt;
begin
  for i:=FObjs.Count-1 downto 0 do
    TObject(FObjs[i]).Free;
  FObjs.Free;
  CheckSynchronize;
end;

function TTestRedundancy.Own(O:TObject):TObject;
begin
  FObjs.Add(O);
  Result:=O;
end;

procedure TTestRedundancy.Free(O:TObject);
begin
  FObjs.Remove(O);
  O.Free;
end;

function TTestRedundancy.NewDriver(aMode:TRedundancyMode; aClass:TComponentClass):TRedDriver;
begin
  if aClass=nil then aClass:=TRedDriver;
  Result:=TRedDriver(Own(aClass.Create(nil)));
  Result.Redundancy.Group:=FGroup;
  Result.Redundancy.RetryInterval:=20;
  Result.Redundancy.RequestTimeout:=2000;
  Result.Redundancy.Mode:=aMode;
end;

function TTestRedundancy.NewTag(aDriver:TProtocolDriver; aAddress:LongInt; aUpdate:LongInt):TPLCTagNumber;
begin
  Result:=TPLCTagNumber(Own(TPLCTagNumber.Create(nil)));
  Result.MemAddress:=aAddress;
  Result.UpdateTime:=aUpdate;
  Result.ProtocolDriver:=aDriver;
end;

procedure TTestRedundancy.Pump(aMs:LongInt);
var
  t:QWord;
begin
  t:=GetTickCount64;
  while GetTickCount64-t<QWord(aMs) do begin
    CheckSynchronize(5);
  end;
end;

function TTestRedundancy.WaitRole(aDriver:TProtocolDriver; aRole:TRedundancyRole; aMs:LongInt):Boolean;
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

function TTestRedundancy.WaitValue(aTag:TPLCTagNumber; aValue:Double; aMs:LongInt):Boolean;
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

function TTestRedundancy.WaitTagCount(aDriver:TProtocolDriver; aCount:LongInt; aMs:LongInt):Boolean;
var
  t:QWord;
begin
  t:=GetTickCount64;
  repeat
    if aDriver.TagCount=aCount then exit(true);
    CheckSynchronize(5);
  until GetTickCount64-t>=QWord(aMs);
  Result:=aDriver.TagCount=aCount;
end;

procedure TTestRedundancy.Callback(const ReqID:LongWord; Values:TArrayOfDouble; ValuesTimeStamp:QWord;
  TagCommand:TTagCommand; LastResult:TProtocolIOResult; OffSet:LongInt);
begin
  FCbResult:=LastResult;
  InterLockedIncrement(FCbCount);
end;

////////////////////////////////////////////////////////////////////////////////
// message format
////////////////////////////////////////////////////////////////////////////////

procedure TTestRedundancy.AFrameKeepsEveryKindOfField;
var
  w:TRedundancyFrameWriter;
  r:TRedundancyFrameReader;
  tr, back:TTagRec;
  d:TArrayOfDouble;
begin
  tr:=Default(TTagRec);
  tr.Rack:=-1; tr.Slot:=2; tr.Station:=3; tr.File_DB:=400; tr.Address:=$12345678;
  tr.SubElement:=6; tr.Size:=7; tr.Count:=8; tr.OffSet:=9; tr.RealOffset:=10;
  tr.Path:='ns=3;s="DB".x'; tr.ReadFunction:=3; tr.WriteFunction:=16; tr.Retries:=2; tr.UpdateTime:=250;
  SetLength(d, 3);
  d[0]:=1.5; d[1]:=-0.0; d[2]:=NaN;

  w.Init(rmsgWriteReq);
  w.U8($AB);
  w.U16($BEEF);
  w.U32($DEADBEEF);
  w.I32(-5);
  w.F64(Pi);
  w.Str('');
  w.Str('acentuação');
  w.Doubles(d);
  w.TagRec(tr);

  r.Init(w.Frame);
  AssertEquals('type', rmsgWriteReq, r.MsgType);
  AssertEquals('u8', $AB, r.U8);
  AssertEquals('u16', $BEEF, r.U16);
  AssertEquals('u32', $DEADBEEF, r.U32);
  AssertEquals('i32', -5, r.I32);
  AssertEquals('f64', Pi, r.F64, 0);
  AssertEquals('empty string', '', r.Str);
  AssertEquals('string', 'acentuação', r.Str);
  d:=r.Doubles;
  AssertEquals('3 doubles', 3, Length(d));
  AssertEquals('1.5', 1.5, d[0], 0);
  AssertTrue('NaN survives', IsNan(d[2]));
  back:=r.TagRec;
  AssertEquals('rack', -1, back.Rack);
  AssertEquals('db', 400, back.File_DB);
  AssertEquals('address', $12345678, back.Address);
  AssertEquals('real offset', 10, back.RealOffset);
  AssertEquals('path', tr.Path, back.Path);
  AssertEquals('write function', 16, back.WriteFunction);
  AssertEquals('update time', 250, back.UpdateTime);
  AssertTrue('no callback crosses', not Assigned(back.CallBack));
  AssertTrue('read to the end', r.AtEnd);
end;

procedure TTestRedundancy.AShortFrameRaises;
var
  w:TRedundancyFrameWriter;
  r:TRedundancyFrameReader;
  f:TBytes;
  raised:Boolean;
begin
  w.Init(rmsgValues);
  w.Str('abcdef');
  f:=w.Frame;
  SetLength(f, Length(f)-2);  //the string lost its last bytes
  r.Init(f);
  r.MsgType;
  raised:=false;
  try
    r.Str;
  except
    on E:ERedundancyFrame do raised:=true;
  end;
  AssertTrue('a truncated frame must raise, not read past the end', raised);
end;

procedure TTestRedundancy.ATagIsClonedByItsPublishedProperties;
var
  src, clone:TPLCTagNumber;
  props:TStringList;
begin
  src:=TPLCTagNumber(Own(TPLCTagNumber.Create(nil)));
  src.Name:='Original';
  src.PLCStation:=7;
  src.MemAddress:=1234;
  src.MemReadFunction:=3;
  src.MemWriteFunction:=16;
  src.UpdateTime:=321;
  src.LongAddress:='x/y';
  src.SwapBytes:=true;
  src.MaxValue:=12.5;
  props:=TStringList.Create;
  try
    ReadTagConfig(src, props);
    AssertEquals('no name', -1, props.IndexOfName('Name'));
    AssertEquals('no GUID', -1, props.IndexOfName('TagGUID'));
    AssertEquals('no driver', -1, props.IndexOfName('ProtocolDriver'));
    clone:=TPLCTagNumber(Own(CreateTagFromConfig(nil, 'TPLCTagNumber', props)));
  finally
    props.Free;
  end;
  AssertEquals('station', 7, clone.PLCStation);
  AssertEquals('address', 1234, clone.MemAddress);
  AssertEquals('read function', 3, clone.MemReadFunction);
  AssertEquals('write function', 16, clone.MemWriteFunction);
  AssertEquals('update time', 321, clone.UpdateTime);
  AssertEquals('long address', 'x/y', clone.LongAddress);
  AssertTrue('swap bytes', clone.SwapBytes);
  AssertEquals('max value (a float)', 12.5, clone.MaxValue, 0);
  AssertEquals('the clone is nameless', '', clone.Name);
  AssertTrue('and has a GUID of its own', clone.TagGUID<>src.TagGUID);
end;

////////////////////////////////////////////////////////////////////////////////
// election
////////////////////////////////////////////////////////////////////////////////

procedure TTestRedundancy.ADisabledDriverIsStandalone;
var
  d:TRedDriver;
begin
  d:=NewDriver(rmDisabled);
  Pump(100);
  AssertTrue('standalone', d.RedundancyRole=rrStandalone);
  AssertTrue('and it scans', d.ScanReads>0);
end;

procedure TTestRedundancy.TheFirstDriverOfAGroupIsTheMaster;
var
  d:TRedDriver;
begin
  d:=NewDriver(rmAuto);
  AssertTrue('the only driver of the group is its master', WaitRole(d, rrMaster));
  Pump(50);
  AssertTrue('and the master scans', d.ScanReads>0);
end;

procedure TTestRedundancy.TheSecondDriverOfAGroupFollows;
var
  m, f:TRedDriver;
begin
  m:=NewDriver(rmAuto);
  AssertTrue('master', WaitRole(m, rrMaster));
  f:=NewDriver(rmAuto);
  AssertTrue('the second one follows', WaitRole(f, rrFollower));
  Pump(100);
  AssertTrue('the first stays the master', m.RedundancyRole=rrMaster);
end;

procedure TTestRedundancy.AFollowerOnlyDriverNeverBecomesTheMaster;
var
  f:TRedDriver;
begin
  f:=NewDriver(rmFollowerOnly);
  //the scan thread starts with the driver, before its properties are set (or loaded)
  InterLockedExchange(f.ScanReads, 0);
  Pump(200);
  AssertTrue('alone, it keeps looking for a master', f.RedundancyRole=rrElecting);
  AssertEquals('and never touches the device', 0, f.ScanReads);
end;

procedure TTestRedundancy.AMasterRefusesAFollowerOfAnotherClass;
var
  m, f:TRedDriver;
begin
  m:=NewDriver(rmAuto);
  AssertTrue('master', WaitRole(m, rrMaster));
  f:=NewDriver(rmFollowerOnly, TOtherRedDriver);
  Pump(300);
  AssertTrue('a driver of another class cannot follow it', f.RedundancyRole=rrElecting);
end;

procedure TTestRedundancy.ModeFromTheEnvironmentName;
var
  m:TRedundancyMode;
begin
  AssertTrue(RedundancyModeFromString('Follower', m));
  AssertTrue('follower', m=rmFollowerOnly);
  AssertTrue(RedundancyModeFromString(' master ', m));
  AssertTrue('master', m=rmPreferMaster);
  AssertTrue(RedundancyModeFromString('auto', m));
  AssertTrue('auto', m=rmAuto);
  AssertFalse('anything else is no override', RedundancyModeFromString('', m));
  AssertTrue('disabled', m=rmDisabled);
end;

////////////////////////////////////////////////////////////////////////////////
// values
////////////////////////////////////////////////////////////////////////////////

procedure TTestRedundancy.AFollowerTagGetsTheValueTheMasterReads;
var
  m, f:TRedDriver;
  t:TPLCTagNumber;
begin
  m:=NewDriver(rmAuto);
  AssertTrue('master', WaitRole(m, rrMaster));
  f:=NewDriver(rmAuto);
  AssertTrue('follower', WaitRole(f, rrFollower));
  m.Mem[5]:=42;
  f.Mem[5]:=-1;  //what the follower would read itself: it must never show up
  t:=NewTag(f, 5);
  AssertTrue('the follower tag shows what the master read', WaitValue(t, 42));
  m.Mem[5]:=43;
  AssertTrue('and follows its changes', WaitValue(t, 43));
end;

procedure TTestRedundancy.AFollowerNeverScansTheDevice;
var
  m, f:TRedDriver;
begin
  m:=NewDriver(rmAuto);
  AssertTrue('master', WaitRole(m, rrMaster));
  f:=NewDriver(rmAuto);
  AssertTrue('follower', WaitRole(f, rrFollower));
  NewTag(f, 1);
  InterLockedExchange(f.ScanReads, 0);
  Pump(200);
  AssertEquals('the follower does not scan', 0, f.ScanReads);
end;

procedure TTestRedundancy.EqualTagsShareOneShadowOnTheMaster;
var
  m, f1, f2:TRedDriver;
begin
  m:=NewDriver(rmAuto);
  AssertTrue('master', WaitRole(m, rrMaster));
  f1:=NewDriver(rmAuto);
  f2:=NewDriver(rmAuto);
  AssertTrue('follower 1', WaitRole(f1, rrFollower));
  AssertTrue('follower 2', WaitRole(f2, rrFollower));
  NewTag(f1, 10);
  NewTag(f1, 10);
  NewTag(f2, 10);
  NewTag(f2, 11);
  AssertTrue('three equal tags make one shadow, the other one its own', WaitTagCount(m, 2));
  Pump(100);
  AssertEquals('no more than that', 2, m.TagCount);
end;

procedure TTestRedundancy.ATagRemovedFromTheFollowerLeavesTheMaster;
var
  m, f:TRedDriver;
  t:TPLCTagNumber;
begin
  m:=NewDriver(rmAuto);
  AssertTrue('master', WaitRole(m, rrMaster));
  f:=NewDriver(rmAuto);
  AssertTrue('follower', WaitRole(f, rrFollower));
  t:=NewTag(f, 3);
  AssertTrue('subscribed', WaitTagCount(m, 1));
  Free(t);
  AssertTrue('unsubscribed', WaitTagCount(m, 0));
end;

procedure TTestRedundancy.TheShadowsGoWhenTheFollowerGoes;
var
  m, f:TRedDriver;
  t1, t2:TPLCTagNumber;
begin
  m:=NewDriver(rmAuto);
  AssertTrue('master', WaitRole(m, rrMaster));
  f:=NewDriver(rmAuto);
  AssertTrue('follower', WaitRole(f, rrFollower));
  t1:=NewTag(f, 3);
  t2:=NewTag(f, 4);
  AssertTrue('subscribed', WaitTagCount(m, 2));
  //the driver goes with its tags still on it, as when the follower's process ends
  Free(f);
  AssertTrue('the tags were let go', (t1.ProtocolDriver=nil) and (t2.ProtocolDriver=nil));
  AssertTrue('the master drops what the follower had', WaitTagCount(m, 0));
end;

////////////////////////////////////////////////////////////////////////////////
// writes and reads
////////////////////////////////////////////////////////////////////////////////

procedure TTestRedundancy.AFollowerWriteIsDoneByTheMaster;
var
  m, f:TRedDriver;
  t:TPLCTagNumber;
  tr:TTagRec;
  vals:TArrayOfDouble;
begin
  m:=NewDriver(rmAuto);
  AssertTrue('master', WaitRole(m, rrMaster));
  f:=NewDriver(rmAuto);
  AssertTrue('follower', WaitRole(f, rrFollower));
  t:=NewTag(f, 8);

  //through the tag (scan write, asynchronous)
  t.Value:=7;
  AssertTrue('the master wrote it', WaitValue(t, 7));
  AssertTrue('one write on the master', m.Writes>=1);
  AssertEquals('at the address of the tag', 8, m.LastWriteAddress);
  AssertEquals('the value', 7, m.LastWriteValue, 0);
  AssertEquals('the follower wrote nothing itself', 0, f.Writes);

  //synchronous, with the result through the callback
  (t as IScanableTagInterface).BuildTagRec(tr, 0, 0);
  tr.CallBack:=@Callback;
  SetLength(vals, 1);
  vals[0]:=9;
  f.Write(tr, vals);
  AssertEquals('one answer', 1, FCbCount);
  AssertTrue('the master result reaches the follower', FCbResult=ioOk);
  AssertEquals('master memory', 9, m.Mem[8], 0);
end;

procedure TTestRedundancy.AFollowerSyncReadIsDoneByTheMaster;
var
  m, f:TRedDriver;
  t:TPLCTagNumber;
  tr:TTagRec;
begin
  m:=NewDriver(rmAuto);
  AssertTrue('master', WaitRole(m, rrMaster));
  f:=NewDriver(rmAuto);
  AssertTrue('follower', WaitRole(f, rrFollower));
  t:=NewTag(f, 2);
  m.Mem[2]:=55;
  (t as IScanableTagInterface).BuildTagRec(tr, 0, 0);
  tr.CallBack:=@Callback;
  f.Read(tr);
  AssertEquals('one answer', 1, FCbCount);
  AssertTrue('ok', FCbResult=ioOk);
  AssertEquals('the master did the read', 1, m.Reads);
  AssertEquals('not the follower', 0, f.Reads);
end;

procedure TTestRedundancy.AWriteWithNoMasterFails;
var
  f:TRedDriver;
  t:TPLCTagNumber;
  tr:TTagRec;
  vals:TArrayOfDouble;
begin
  f:=NewDriver(rmFollowerOnly);
  t:=NewTag(f, 1);
  (t as IScanableTagInterface).BuildTagRec(tr, 0, 0);
  tr.CallBack:=@Callback;
  SetLength(vals, 1);
  vals[0]:=1;
  f.Write(tr, vals);
  AssertEquals('answered at once', 1, FCbCount);
  AssertTrue('with no master to write it', FCbResult=ioGatewayUnavailable);
  AssertEquals('and nothing written', 0, f.Writes);
end;

////////////////////////////////////////////////////////////////////////////////
// failover
////////////////////////////////////////////////////////////////////////////////

procedure TTestRedundancy.WhenTheMasterGoesTheFollowerTakesOver;
var
  m, f:TRedDriver;
  t:TPLCTagNumber;
begin
  m:=NewDriver(rmAuto);
  AssertTrue('master', WaitRole(m, rrMaster));
  f:=NewDriver(rmAuto);
  AssertTrue('follower', WaitRole(f, rrFollower));
  m.Mem[6]:=1;
  f.Mem[6]:=2;
  t:=NewTag(f, 6);
  AssertTrue('value from the master', WaitValue(t, 1));

  Free(m);
  AssertTrue('the follower becomes the master', WaitRole(f, rrMaster));
  AssertTrue('and now reads the device itself', WaitValue(t, 2));
end;

procedure TTestRedundancy.WithTheMasterGoneTheTagsReportTheError;
var
  m, f:TRedDriver;
  t:TPLCTagNumber;
  t0:QWord;
begin
  m:=NewDriver(rmAuto);
  AssertTrue('master', WaitRole(m, rrMaster));
  f:=NewDriver(rmFollowerOnly);  //cannot take over
  AssertTrue('follower', WaitRole(f, rrFollower));
  m.Mem[4]:=10;
  t:=NewTag(f, 4);
  AssertTrue('value from the master', WaitValue(t, 10));

  Free(m);
  AssertTrue('looking for a master', WaitRole(f, rrElecting));
  t0:=GetTickCount64;
  repeat
    CheckSynchronize(5);
  until (t.LastASyncReadStatus=ioGatewayUnavailable) or (GetTickCount64-t0>3000);
  AssertTrue('the tag tells its source is gone', t.LastASyncReadStatus=ioGatewayUnavailable);
  AssertEquals('and keeps the last value', 10, t.Value, 0);
end;

initialization
  RegisterTest(TTestRedundancy);
end.
