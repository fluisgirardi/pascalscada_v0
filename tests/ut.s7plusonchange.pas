{$i ../src/common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Testes dos tags "on change" (RefreshTime=0) do TS7CommPlusDriver: como as
            notificacoes de uma subscricao viram o valor do tag.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Nao precisa de CLP: o que se testa e' a contabilidade - qual tag um id de referencia
  designa, o que uma notificacao faz com os dados e com o carimbo de tempo (o carimbo e'
  o que faz o framework entregar o valor ao tag), e o que acontece quando a sessao se
  perde. A parte de rede (criar a subscricao, receber, renovar o credito) so se valida
  contra um CLP ou simulador.
}
{$ELSE}
{:
  @abstract(Tests for the on change (RefreshTime=0) tags of TS7CommPlusDriver: how the
            notifications of a subscription become the tag's value.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  No PLC needed: what is tested is the bookkeeping - which tag a reference id
  designates, what a notification does to the data and to the timestamp (the timestamp
  is what makes the framework deliver the value to the tag), and what happens when the
  session is lost. The network side (creating the subscription, receiving, renewing the
  credit) can only be validated against a PLC or simulator.
}
{$ENDIF}
unit ut.s7plusonchange;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, S7PlusTypes,
  Tag, ProtocolTypes, PLCTagNumber, CommTypes,
  S7PlusFamily, S7PlusConnection, S7PlusTypeInfo,
  testsupport.bytes;

type

  { TS7DriverProbe }

  //Opens the protected steps of the driver; everything else is the real driver.
  TS7DriverProbe = class(TS7CommPlusDriver)
  public
    function Attach(const Path:AnsiString; RefBase:Cardinal):Boolean;
    function AttachTo(const Path:AnsiString; RefBase, ObjectId:Cardinal):Boolean;
    function Unused:TS7PlusCardinalArray;
    procedure Forget(ObjectId:Cardinal);
    function Resolved(const Path:AnsiString; const Composite:TS7PlusCompositeItemArray):Boolean;
    procedure Apply(const Values:TS7PlusNotificationValueArray; const Errors:TS7PlusNotificationErrorArray; Now_:QWord);
    procedure LoseSession;
    function ValueOf(const Path:AnsiString; Size:LongInt = 0):TScanReadRec;
    function Expand(const Composite:TS7PlusCompositeItemArray; const Values:TArrayOfDouble; var Items:TS7PlusMultiWriteItemArray; BaseOffset:Integer = 0):Integer;
    function WriteSizeOf(SoftDataType:Byte):Integer;
    //authentication state / what the tests drive
    procedure SetAccess(ALevel:Cardinal; ALegitimated:Boolean);
    function  NeedsAuth:Boolean;
    function  Fail:TProtocolIOResult;
    procedure MarkAuth(Now_:QWord);
    procedure ClearAuth;
    function  ReadAuthPending:Boolean;
    procedure SetAuthPending(AValue:Boolean);
    function  WantedPortEvents:TNotifyThisEvents;
    //subscription watchdog
    procedure AddSub(ObjectId:Cardinal; Now_:QWord);
    procedure TouchSub(ObjectId:Cardinal; Now_:QWord);
    procedure Watch(Now_:QWord);
    function  ResetScheduled:Boolean;
    procedure SetResetScheduled(AValue:Boolean);
    function  TimeoutNow:Integer;
    function  IsResolved(const Path:AnsiString):Boolean;
    function  BrowsedDBs:Integer;
    procedure Watch_(DBNumber, TiRid:Cardinal);
    function  Watched:Integer;
    function  ElementsOf(const Vars:TS7PlusVarInfoArray; const APath:AnsiString; ASize:Integer; out Items:TS7PlusCompositeItemArray):Integer;
    //the program as the PLC shows it: two DBs, each with the modification time of its type
    function  Observe(const Sig:String; Rid1:Cardinal; Has1:Boolean; Time1:Cardinal;
                      Rid2:Cardinal; Has2:Boolean; Time2:Cardinal):Boolean;
  end;

  { TTestS7PlusOnChange }

  TTestS7PlusOnChange = class(TTestCase)
  private
    FDriver:TS7DriverProbe;
    FTags:array of TPLCTagNumber;
    function NewTag(const Path:AnsiString; RefreshTime:Integer):TPLCTagNumber;
    function Value(RefId:Cardinal; const HexData:String):TS7PlusNotificationValue;
    function Err(RefId:Cardinal; Status:Byte):TS7PlusNotificationError;
    procedure Notify(const V:array of TS7PlusNotificationValue; const E:array of TS7PlusNotificationError; Now_:QWord);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure ATagIsRegisteredWithTheDriverByItsPath;
    procedure TwoTagsOfOnePathKeepItWhenEitherGoes;
    procedure AValueBecomesTheDataAndStampsTheEntry;
    procedure AnErrorMarksTheTagAsFailed;
    procedure AnErrorOutweighsAValueOfTheSameTagInOneNotification;
    procedure AValueAfterAnErrorRecoversTheTag;
    procedure AnUnknownReferenceIdIsIgnored;
    procedure NothingIsAppliedToATagThatIsNotSubscribed;
    procedure EachTagReceivesOnlyItsOwnReferenceId;
    procedure ACompositeMemberOnlyChangesItsOwnBytes;
    procedure ACompositeKeepsTheMembersThatDidNotChange;
    procedure LosingTheSessionFlagsTheTagAndForgetsTheIds;
    procedure TheRequestAndScanLimitsHaveTheirDefaults;
    procedure TheLimitsCannotBeSetBelowOne;
    procedure TheSubscriptionCycleDefaultsTo100AndNeverGoesBelowIt;
    //autenticacao / authentication
    procedure ASessionWithNoKnownProtectionNeedsNoLogin;
    procedure FullAccessNeedsNoLogin;
    procedure NoAccessNeedsALoginUntilTheSessionLogsIn;
    procedure AFailureIsAnAuthErrorOnlyWhenTheLoginIsMissing;
    procedure ATagThatCannotBeResolvedIsToldItNeedsALogin;
    procedure ATagThatReadsFineIsLeftAlone;
    procedure NothingIsMarkedWhileTheSessionHasAccess;
    procedure TheLoginReleasesTheTagsThatWaitedForIt;
    procedure ChangingUsernameOrPasswordSchedulesANewLogin;
    procedure SettingTheSameCredentialsSchedulesNothing;
    procedure AuthWithNoConnectionStoresTheCredentialsAndFails;
    procedure ThePortTellsTheDriverWhenItClosesOrDropsTheConnection;
    procedure ASilentSubscriptionMakesTheSubscriptionsBeCreatedAgain;
    procedure ASubscriptionThatKeepsNotifyingIsLeftAlone;
    procedure ANotificationRestartsTheSilence;
    procedure OnlyTheSilentOneOfSeveralSubscriptionsTriggersIt;
    procedure ZeroTurnsTheWatchdogOff;
    procedure TheTimeoutIsNeverUnderTenCycles;
    procedure ANegativeTimeoutIsZero;
    procedure WithNoSubscriptionsThereIsNothingToWatch;
    //assinaturas sem tags / subscriptions left with no tags
    procedure ASubscriptionWhoseTagsAreAllGoneIsUnused;
    procedure OneTagLeftKeepsItsSubscription;
    procedure AForgottenSubscriptionIsNoLongerUnused;
    procedure LosingTheSessionLeavesNoSubscriptionToDelete;
    procedure RefreshingTheCachesMakesTheTagsResolveAgain;
    procedure RefreshingTheCachesSubscribesAgain;
    procedure RefreshingTheCachesKeepsTheTags;
    procedure RefreshingWithNothingBrowsedIsHarmless;
    procedure TheFirstObservationOfTheProgramIsTheBaseline;
    procedure AnUnchangedProgramIsNotAChange;
    procedure AnotherListOfDBsIsAChange;
    procedure AnotherModificationTimeOfAnyDBIsAChange;
    procedure ATimeThatStoppedAnsweringIsAChange;
    procedure ATypeThatNeverHadATimeIsNotWatchedByIt;
    procedure ADBBrowsedLaterJoinsTheBaseline;
    procedure AChangeDropsTheCachesAndLearnsAgain;
    procedure TheProgramCheckIntervalIsAtLeastASecondOrOff;
    procedure ABrowsedDBIsWatchedOnce;
    procedure ADBWithNoTypeInfoIsNotWatched;
    procedure AChangeStopsWatchingWhatWasBrowsed;
  private
    function Member(Offset:Integer; SoftDataType:Byte; LidTag:Cardinal):TS7PlusCompositeItem;
    function Bytes(const B:array of Byte):TArrayOfDouble;
  published
    procedure WriteSizesFollowTheScalarTypes;
    procedure AWholeDbWriteIsCutAtEachMembersOffset;
    procedure MembersThatCannotBeWrittenAreSkipped;
    procedure MembersBeyondTheTagsBytesAreSkipped;
    procedure ExpandingAppendsToTheItemsAlreadyThere;
    procedure APartialWriteOnlyReachesTheMembersInsideIt;
    procedure AWriteOfPartOfTheDBStartsAtItsOwnByte;
    procedure TheElementsOfAnArrayOfScalarsAreItsWriteItems;
    procedure ElementsThatDoNotAddUpToTheArrayAreNotUsed;
    procedure AnArrayOfStringsHasNoElementItems;
  end;

implementation

{ TS7DriverProbe }

function TS7DriverProbe.Attach(const Path:AnsiString; RefBase:Cardinal):Boolean;
begin
  Result := MarkSubscribed(Path, RefBase);
end;

function TS7DriverProbe.AttachTo(const Path:AnsiString; RefBase, ObjectId:Cardinal):Boolean;
begin
  Result := MarkSubscribed(Path, RefBase, ObjectId);
end;

function TS7DriverProbe.Unused:TS7PlusCardinalArray;
begin
  Result := UnusedSubscriptions;
end;

procedure TS7DriverProbe.Forget(ObjectId:Cardinal);
begin
  ForgetSubscription(ObjectId);
end;

function TS7DriverProbe.Resolved(const Path:AnsiString; const Composite:TS7PlusCompositeItemArray):Boolean;
begin
  Result := MarkResolved(Path, Composite);
end;

procedure TS7DriverProbe.Apply(const Values:TS7PlusNotificationValueArray; const Errors:TS7PlusNotificationErrorArray; Now_:QWord);
begin
  ProcessNotification(Values, Errors, Now_);
end;

procedure TS7DriverProbe.LoseSession;
begin
  ResetSubscriptions;
end;

function TS7DriverProbe.ValueOf(const Path:AnsiString; Size:LongInt):TScanReadRec;
var
  tr:TTagRec;
begin
  FillChar(tr, SizeOf(tr), 0);
  tr.Path := Path;
  tr.Size := Size;
  FillChar(Result, SizeOf(Result), 0);
  DoGetValue(tr, Result);
end;

function TS7DriverProbe.Expand(const Composite:TS7PlusCompositeItemArray; const Values:TArrayOfDouble; var Items:TS7PlusMultiWriteItemArray; BaseOffset:Integer):Integer;
begin
  Result := ExpandCompositeWrite(Composite, Values, Items, BaseOffset);
end;

procedure TS7DriverProbe.SetAccess(ALevel:Cardinal; ALegitimated:Boolean);
begin
  AccessLevel := ALevel;
  Legitimated := ALegitimated;
end;

function TS7DriverProbe.NeedsAuth:Boolean;
begin
  Result := SessionNeedsAuth;
end;

function TS7DriverProbe.Fail:TProtocolIOResult;
begin
  Result := FailResult;
end;

procedure TS7DriverProbe.MarkAuth(Now_:QWord);
begin
  MarkAuthErrors(Now_);
end;

procedure TS7DriverProbe.ClearAuth;
begin
  ClearAuthErrors;
end;

function TS7DriverProbe.ReadAuthPending:Boolean;
begin
  Result := AuthPending;
end;

procedure TS7DriverProbe.SetAuthPending(AValue:Boolean);
begin
  AuthPending := AValue;
end;

function TS7DriverProbe.WantedPortEvents:TNotifyThisEvents;
begin
  Result:=NotifyThisEvents;
end;

procedure TS7DriverProbe.AddSub(ObjectId:Cardinal; Now_:QWord);
begin
  RegisterSubscription(ObjectId, 10, Now_);
end;

procedure TS7DriverProbe.TouchSub(ObjectId:Cardinal; Now_:QWord);
begin
  TouchSubscription(ObjectId, Now_);
end;

procedure TS7DriverProbe.Watch(Now_:QWord);
begin
  CheckSubscriptionWatchdog(Now_);
end;

function TS7DriverProbe.ResetScheduled:Boolean;
begin
  Result:=SubResetPending;
end;

procedure TS7DriverProbe.SetResetScheduled(AValue:Boolean);
begin
  SubResetPending:=AValue;
end;

function TS7DriverProbe.TimeoutNow:Integer;
begin
  Result:=SubscriptionTimeoutMsNow;
end;

function TS7DriverProbe.IsResolved(const Path:AnsiString):Boolean;
begin
  Result:=EntryResolved(Path);
end;

function TS7DriverProbe.BrowsedDBs:Integer;
begin
  Result:=BrowsedDBCount;
end;

procedure TS7DriverProbe.Watch_(DBNumber, TiRid:Cardinal);
begin
  WatchDB(DBNumber, TiRid);
end;

function TS7DriverProbe.Watched:Integer;
begin
  Result:=WatchedDBCount;
end;

function TS7DriverProbe.ElementsOf(const Vars:TS7PlusVarInfoArray; const APath:AnsiString; ASize:Integer; out Items:TS7PlusCompositeItemArray):Integer;
begin
  SetLength(Items, 0);
  CollectArrayElements(Vars, APath, $8A0E0004, ASize, Items);
  Result:=Length(Items);
end;

function TS7DriverProbe.Observe(const Sig:String; Rid1:Cardinal; Has1:Boolean; Time1:Cardinal;
  Rid2:Cardinal; Has2:Boolean; Time2:Cardinal):Boolean;
var
  T:TS7PlusTypeTimeArray;
  procedure Fill(Idx:Integer; Rid:Cardinal; Has:Boolean; V:Cardinal);
  begin
    T[Idx].TiRid := Rid;
    T[Idx].HasTime := Has;
    SetLength(T[Idx].Time, 0);
    if Has then begin
      SetLength(T[Idx].Time, 4);
      T[Idx].Time[0] := V shr 24;
      T[Idx].Time[1] := (V shr 16) and $FF;
      T[Idx].Time[2] := (V shr 8) and $FF;
      T[Idx].Time[3] := V and $FF;
    end;
  end;
begin
  SetLength(T, 0);
  if Rid1<>0 then begin
    SetLength(T, 1);
    Fill(0, Rid1, Has1, Time1);
  end;
  if Rid2<>0 then begin
    SetLength(T, Length(T)+1);
    Fill(High(T), Rid2, Has2, Time2);
  end;
  Result:=NoteProgram(Sig, T);
end;

function TS7DriverProbe.WriteSizeOf(SoftDataType:Byte):Integer;
begin
  Result := CompositeWriteSize(SoftDataType);
end;

{ TTestS7PlusOnChange }

procedure TTestS7PlusOnChange.SetUp;
begin
  inherited SetUp;
  FDriver := TS7DriverProbe.Create(nil);
end;

procedure TTestS7PlusOnChange.TearDown;
var
  i:Integer;
begin
  for i:=0 to High(FTags) do
    FTags[i].Free;
  FDriver.Free;
  inherited TearDown;
end;

function TTestS7PlusOnChange.NewTag(const Path:AnsiString; RefreshTime:Integer):TPLCTagNumber;
begin
  Result := TPLCTagNumber.Create(nil);
  Result.RefreshTime := RefreshTime;
  Result.LongAddress := Path;
  Result.ProtocolDriver := FDriver;
  SetLength(FTags, Length(FTags)+1);
  FTags[High(FTags)] := Result;
end;

function TTestS7PlusOnChange.Value(RefId:Cardinal; const HexData:String):TS7PlusNotificationValue;
begin
  Result.RefId := RefId;
  Result.Data := BytesOf(HexData);
end;

function TTestS7PlusOnChange.Err(RefId:Cardinal; Status:Byte):TS7PlusNotificationError;
begin
  Result.RefId := RefId;
  Result.Status := Status;
end;

procedure TTestS7PlusOnChange.Notify(const V:array of TS7PlusNotificationValue;
                                     const E:array of TS7PlusNotificationError; Now_:QWord);
var
  Vs:TS7PlusNotificationValueArray;
  Es:TS7PlusNotificationErrorArray;
  i:Integer;
begin
  SetLength(Vs, Length(V));
  for i:=0 to High(V) do
    Vs[i] := V[i];
  SetLength(Es, Length(E));
  for i:=0 to High(E) do
    Es[i] := E[i];
  FDriver.Apply(Vs, Es, Now_);
end;

procedure TTestS7PlusOnChange.ATagIsRegisteredWithTheDriverByItsPath;
begin
  NewTag('DB4.Var1', 0);
  AssertTrue('attached', FDriver.Attach('DB4.Var1', 1));
end;

//one entry serves every tag of a path: the one that stays must keep it (a redundancy
//master scans a second tag of the address for its followers; when the last follower
//left, the form of the master stopped)
procedure TTestS7PlusOnChange.TwoTagsOfOnePathKeepItWhenEitherGoes;
var
  R:TScanReadRec;
begin
  NewTag('DB4.Var1', 0);
  NewTag('DB4.Var1', 0);
  FreeAndNil(FTags[1]);
  AssertTrue('the second went, the first still reads it', FDriver.Attach('DB4.Var1', 1));
  NewTag('DB4.Var1', 0);
  FreeAndNil(FTags[0]);
  AssertTrue('the first went, the third still reads it', FDriver.Attach('DB4.Var1', 1));
  Notify([Value(1, '2A')], [], 1000);
  R := FDriver.ValueOf('DB4.Var1');
  AssertEquals('and gets its values', Ord(ioOk), Ord(R.LastQueryResult));
  AssertEquals('the value', $2A, Trunc(R.Values[0]));
  FreeAndNil(FTags[2]);
  AssertFalse('the last went, the path is gone', FDriver.Attach('DB4.Var1', 1));
end;

procedure TTestS7PlusOnChange.AValueBecomesTheDataAndStampsTheEntry;
var
  R:TScanReadRec;
begin
  NewTag('DB4.Var1', 0);
  FDriver.Attach('DB4.Var1', 1);
  Notify([Value(1, '12 34')], [], 5000);
  R := FDriver.ValueOf('DB4.Var1');
  AssertEquals('result', Ord(ioOk), Ord(R.LastQueryResult));
  AssertEquals('stamp', 5000, R.ClkMonotonicTStamp);
  AssertEquals('length', 2, Length(R.Values));
  AssertEquals('byte 0', $12, Trunc(R.Values[0]));
  AssertEquals('byte 1', $34, Trunc(R.Values[1]));
end;

procedure TTestS7PlusOnChange.AnErrorMarksTheTagAsFailed;
var
  R:TScanReadRec;
begin
  NewTag('DB4.Var1', 0);
  FDriver.Attach('DB4.Var1', 1);
  Notify([], [Err(1, $13)], 7000);
  R := FDriver.ValueOf('DB4.Var1');
  AssertEquals('result', Ord(ioCommError), Ord(R.LastQueryResult));
  AssertEquals('stamp', 7000, R.ClkMonotonicTStamp);
  AssertEquals('faults', 1, R.ReadFaults);
end;

procedure TTestS7PlusOnChange.AnErrorOutweighsAValueOfTheSameTagInOneNotification;
var
  R:TScanReadRec;
begin
  NewTag('DB4.Var1', 0);
  FDriver.Attach('DB4.Var1', 1);
  Notify([Value(1, '01')], [Err(1, $03)], 100);
  R := FDriver.ValueOf('DB4.Var1');
  AssertEquals('result', Ord(ioCommError), Ord(R.LastQueryResult));
end;

procedure TTestS7PlusOnChange.AValueAfterAnErrorRecoversTheTag;
var
  R:TScanReadRec;
begin
  NewTag('DB4.Var1', 0);
  FDriver.Attach('DB4.Var1', 1);
  Notify([], [Err(1, $13)], 100);
  Notify([Value(1, '2A')], [], 200);
  R := FDriver.ValueOf('DB4.Var1');
  AssertEquals('result', Ord(ioOk), Ord(R.LastQueryResult));
  AssertEquals('stamp', 200, R.ClkMonotonicTStamp);
  AssertEquals('value', $2A, Trunc(R.Values[0]));
end;

procedure TTestS7PlusOnChange.AnUnknownReferenceIdIsIgnored;
var
  R:TScanReadRec;
begin
  NewTag('DB4.Var1', 0);
  FDriver.Attach('DB4.Var1', 1);
  //id 99 belonged to a tag that was removed while its subscription lives on
  Notify([Value(99, 'FF')], [Err(98, $13)], 300);
  R := FDriver.ValueOf('DB4.Var1');
  AssertEquals('stamp untouched', 0, R.ClkMonotonicTStamp);
  AssertEquals('no data', 0, Length(R.Values));
end;

procedure TTestS7PlusOnChange.NothingIsAppliedToATagThatIsNotSubscribed;
var
  R:TScanReadRec;
begin
  NewTag('DB4.Var1', 0);
  Notify([Value(1, 'FF')], [], 300);
  R := FDriver.ValueOf('DB4.Var1');
  AssertEquals('stamp untouched', 0, R.ClkMonotonicTStamp);
end;

procedure TTestS7PlusOnChange.EachTagReceivesOnlyItsOwnReferenceId;
var
  A, B:TScanReadRec;
begin
  NewTag('DB4.A', 0);
  NewTag('DB4.B', 0);
  FDriver.Attach('DB4.A', 1);
  FDriver.Attach('DB4.B', 2);
  Notify([Value(2, '0B')], [], 400);
  A := FDriver.ValueOf('DB4.A');
  B := FDriver.ValueOf('DB4.B');
  AssertEquals('A untouched', 0, A.ClkMonotonicTStamp);
  AssertEquals('B stamp', 400, B.ClkMonotonicTStamp);
  AssertEquals('B value', $0B, Trunc(B.Values[0]));
end;

procedure TTestS7PlusOnChange.ACompositeMemberOnlyChangesItsOwnBytes;
var
  Members:TS7PlusCompositeItemArray;
  R:TScanReadRec;
begin
  SetLength(Members, 2);
  Members[0].ByteOffset := 0;
  Members[1].ByteOffset := 2;
  NewTag('DB4', 0);
  FDriver.Resolved('DB4', Members);
  //a composite of two members owns ids 10 and 11
  FDriver.Attach('DB4', 10);
  Notify([Value(11, 'CC DD')], [], 500);
  R := FDriver.ValueOf('DB4');
  AssertEquals('length', 4, Length(R.Values));
  AssertEquals('member 1 byte 0', $CC, Trunc(R.Values[2]));
  AssertEquals('member 1 byte 1', $DD, Trunc(R.Values[3]));
end;

procedure TTestS7PlusOnChange.ACompositeKeepsTheMembersThatDidNotChange;
var
  Members:TS7PlusCompositeItemArray;
  R:TScanReadRec;
begin
  SetLength(Members, 2);
  Members[0].ByteOffset := 0;
  Members[1].ByteOffset := 2;
  NewTag('DB4', 0);
  FDriver.Resolved('DB4', Members);
  FDriver.Attach('DB4', 10);
  Notify([Value(10, 'AA BB'), Value(11, 'CC DD')], [], 600);
  Notify([Value(11, 'EE FF')], [], 700);
  R := FDriver.ValueOf('DB4');
  AssertEquals('stamp', 700, R.ClkMonotonicTStamp);
  AssertEquals('member 0 kept', $AA, Trunc(R.Values[0]));
  AssertEquals('member 0 kept (2)', $BB, Trunc(R.Values[1]));
  AssertEquals('member 1 new', $EE, Trunc(R.Values[2]));
  AssertEquals('member 1 new (2)', $FF, Trunc(R.Values[3]));
end;

procedure TTestS7PlusOnChange.LosingTheSessionFlagsTheTagAndForgetsTheIds;
var
  R:TScanReadRec;
begin
  NewTag('DB4.Var1', 0);
  FDriver.Attach('DB4.Var1', 1);
  Notify([Value(1, '01')], [], 800);
  FDriver.LoseSession;
  R := FDriver.ValueOf('DB4.Var1');
  AssertEquals('flagged as failed', Ord(ioCommError), Ord(R.LastQueryResult));
  //the old id means nothing now: a stray late notification must not revive the tag
  Notify([Value(1, '02')], [], 900);
  R := FDriver.ValueOf('DB4.Var1');
  AssertEquals('still failed', Ord(ioCommError), Ord(R.LastQueryResult));
end;

procedure TTestS7PlusOnChange.TheRequestAndScanLimitsHaveTheirDefaults;
begin
  //100 items per request is what a PLC was measured to accept; a subscription is bounded by
  //size (~2000 items measured) so it gets a conservative 500
  AssertEquals('items per request', 100, FDriver.MaxItemsPerRequest);
  AssertEquals('tags per scan round', 500, FDriver.MaxTagsPerScan);
  AssertEquals('items per subscription', 500, FDriver.MaxItemsPerSubscription);
end;

procedure TTestS7PlusOnChange.ASessionWithNoKnownProtectionNeedsNoLogin;
begin
  //nothing is known until a session reports its protection level
  AssertFalse('no level', FDriver.NeedsAuth);
  AssertTrue ('so a failure is a comm error', FDriver.Fail=ioCommError);
end;

procedure TTestS7PlusOnChange.FullAccessNeedsNoLogin;
begin
  FDriver.SetAccess(S7PlusAccessLevel_FullAccess, false);
  AssertFalse('full access', FDriver.NeedsAuth);
  AssertTrue ('a failure is a comm error', FDriver.Fail=ioCommError);
end;

procedure TTestS7PlusOnChange.NoAccessNeedsALoginUntilTheSessionLogsIn;
begin
  FDriver.SetAccess(S7PlusAccessLevel_NoAccess, false);
  AssertTrue('no access, no login', FDriver.NeedsAuth);
  FDriver.SetAccess(S7PlusAccessLevel_NoAccess, true);
  AssertFalse('logged in', FDriver.NeedsAuth);
  FDriver.SetAccess(S7PlusAccessLevel_ReadAccess, false);
  AssertTrue('read only without a login also needs one (writes are refused)', FDriver.NeedsAuth);
end;

procedure TTestS7PlusOnChange.AFailureIsAnAuthErrorOnlyWhenTheLoginIsMissing;
begin
  FDriver.SetAccess(S7PlusAccessLevel_NoAccess, false);
  AssertTrue('missing login', FDriver.Fail=ioAuthError);
  FDriver.SetAccess(S7PlusAccessLevel_NoAccess, true);
  AssertTrue('logged in: an ordinary failure', FDriver.Fail=ioCommError);
end;

procedure TTestS7PlusOnChange.ATagThatCannotBeResolvedIsToldItNeedsALogin;
var
  R:TScanReadRec;
begin
  NewTag('DB4.Var1', 500);
  FDriver.SetAccess(S7PlusAccessLevel_NoAccess, false);
  FDriver.MarkAuth(1000);
  R := FDriver.ValueOf('DB4.Var1');
  AssertTrue('the tag is told', R.LastQueryResult=ioAuthError);
  AssertEquals('as a failed read', 1, R.ReadFaults);
  AssertEquals('and the framework gets a new stamp to deliver it', 1000, Int64(R.ClkMonotonicTStamp));
end;

procedure TTestS7PlusOnChange.ATagThatReadsFineIsLeftAlone;
var
  Members:TS7PlusCompositeItemArray;
  R:TScanReadRec;
begin
  //a tag the PLC does answer (here: through a notification) keeps its own result
  SetLength(Members, 0);
  NewTag('DB4.Var1', 0);
  FDriver.Resolved('DB4.Var1', Members);
  FDriver.Attach('DB4.Var1', 10);
  Notify([Value(10, '00 00 00 05')], [], 500);
  FDriver.SetAccess(S7PlusAccessLevel_ReadAccess, false);
  FDriver.MarkAuth(2000);
  R := FDriver.ValueOf('DB4.Var1');
  AssertTrue('still ok', R.LastQueryResult=ioOk);
end;

procedure TTestS7PlusOnChange.NothingIsMarkedWhileTheSessionHasAccess;
var
  R:TScanReadRec;
begin
  NewTag('DB4.Var1', 500);
  FDriver.SetAccess(S7PlusAccessLevel_FullAccess, false);
  FDriver.MarkAuth(1000);
  R := FDriver.ValueOf('DB4.Var1');
  AssertFalse('not an authentication problem', R.LastQueryResult=ioAuthError);
end;

procedure TTestS7PlusOnChange.TheLoginReleasesTheTagsThatWaitedForIt;
var
  R:TScanReadRec;
begin
  NewTag('DB4.Var1', 500);
  FDriver.SetAccess(S7PlusAccessLevel_NoAccess, false);
  FDriver.MarkAuth(1000);
  AssertTrue('waiting', FDriver.ValueOf('DB4.Var1').LastQueryResult=ioAuthError);

  FDriver.SetAccess(S7PlusAccessLevel_NoAccess, true);
  FDriver.ClearAuth;
  R := FDriver.ValueOf('DB4.Var1');
  AssertFalse('no longer an authentication error', R.LastQueryResult=ioAuthError);

  //and a later pass marks nothing: the session has logged in
  FDriver.MarkAuth(3000);
  AssertFalse('still released', FDriver.ValueOf('DB4.Var1').LastQueryResult=ioAuthError);
end;

procedure TTestS7PlusOnChange.ChangingUsernameOrPasswordSchedulesANewLogin;
begin
  FDriver.SetAuthPending(false);
  FDriver.Password := 'abc';
  AssertTrue('password', FDriver.ReadAuthPending);
  FDriver.SetAuthPending(false);
  FDriver.Username := 'User';
  AssertTrue('username', FDriver.ReadAuthPending);
end;

procedure TTestS7PlusOnChange.SettingTheSameCredentialsSchedulesNothing;
begin
  FDriver.Username := 'User';
  FDriver.Password := 'abc';
  FDriver.SetAuthPending(false);
  FDriver.Username := 'User';
  FDriver.Password := 'abc';
  AssertFalse('same values: no new login', FDriver.ReadAuthPending);
end;

procedure TTestS7PlusOnChange.AuthWithNoConnectionStoresTheCredentialsAndFails;
begin
  //no port: there is no session to log in to
  AssertTrue('no connection', FDriver.Auth('User', 'abc')=ioCommError);
  AssertEquals('username kept', 'User', FDriver.Username);
  AssertEquals('password kept', 'abc', FDriver.Password);
  AssertFalse('and no second login is waiting', FDriver.ReadAuthPending);
end;

procedure TTestS7PlusOnChange.TheSubscriptionCycleDefaultsTo100AndNeverGoesBelowIt;
begin
  AssertEquals('default', 100, FDriver.SubscriptionCycleMs);
  AssertEquals('the minimum a PLC took', 100, S7PlusMinSubscriptionCycleMs);
  FDriver.SubscriptionCycleMs := 20;
  AssertEquals('20 ms is set to the minimum', 100, FDriver.SubscriptionCycleMs);
  FDriver.SubscriptionCycleMs := 99;
  AssertEquals('so is 99', 100, FDriver.SubscriptionCycleMs);
  FDriver.SubscriptionCycleMs := 0;
  AssertEquals('and zero', 100, FDriver.SubscriptionCycleMs);
  FDriver.SubscriptionCycleMs := -5;
  AssertEquals('and a negative one', 100, FDriver.SubscriptionCycleMs);
  FDriver.SubscriptionCycleMs := 100;
  AssertEquals('100 is accepted', 100, FDriver.SubscriptionCycleMs);
  FDriver.SubscriptionCycleMs := 250;
  AssertEquals('and a longer one is kept', 250, FDriver.SubscriptionCycleMs);
end;

procedure TTestS7PlusOnChange.TheLimitsCannotBeSetBelowOne;
begin
  FDriver.MaxItemsPerRequest := 0;
  FDriver.MaxTagsPerScan := -3;
  FDriver.MaxItemsPerSubscription := 0;
  AssertEquals('items per request', 1, FDriver.MaxItemsPerRequest);
  AssertEquals('tags per scan round', 1, FDriver.MaxTagsPerScan);
  AssertEquals('items per subscription', 1, FDriver.MaxItemsPerSubscription);
  FDriver.MaxItemsPerRequest := 250;
  AssertEquals('and a larger one is kept', 250, FDriver.MaxItemsPerRequest);
end;

function TTestS7PlusOnChange.Member(Offset:Integer; SoftDataType:Byte; LidTag:Cardinal):TS7PlusCompositeItem;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.AccessArea := $8A0E0004;
  SetLength(Result.Lids, 1);
  Result.Lids[0] := LidTag;
  Result.ByteOffset := Offset;
  Result.SoftDataType := SoftDataType;
  Result.WriteSize := FDriver.WriteSizeOf(SoftDataType);
end;

function TTestS7PlusOnChange.Bytes(const B:array of Byte):TArrayOfDouble;
var
  i:Integer;
begin
  SetLength(Result, Length(B));
  for i:=0 to High(B) do
    Result[i] := B[i];
end;

procedure TTestS7PlusOnChange.WriteSizesFollowTheScalarTypes;
begin
  AssertEquals('BYTE', 1, FDriver.WriteSizeOf(2));
  AssertEquals('INT', 2, FDriver.WriteSizeOf(5));
  AssertEquals('WORD', 2, FDriver.WriteSizeOf(4));
  AssertEquals('DINT', 4, FDriver.WriteSizeOf(7));
  AssertEquals('REAL', 4, FDriver.WriteSizeOf(8));
  AssertEquals('LREAL', 8, FDriver.WriteSizeOf(48));
  AssertEquals('LWORD', 8, FDriver.WriteSizeOf(51));
  AssertEquals('BOOL shares its byte', 0, FDriver.WriteSizeOf(1));
  AssertEquals('STRING', 0, FDriver.WriteSizeOf(19));
  AssertEquals('unknown', 0, FDriver.WriteSizeOf(0));
end;

procedure TTestS7PlusOnChange.AWholeDbWriteIsCutAtEachMembersOffset;
var
  Members:TS7PlusCompositeItemArray;
  Items:TS7PlusMultiWriteItemArray;
begin
  SetLength(Members, 3);
  Members[0] := Member(0, 7, 11);  //DINT at 0
  Members[1] := Member(4, 5, 12);  //INT at 4
  Members[2] := Member(6, 2, 13);  //BYTE at 6
  SetLength(Items, 0);
  AssertEquals('items', 3, FDriver.Expand(Members, Bytes([1,2,3,4, 5,6, 7]), Items));
  AssertEquals('count', 3, Length(Items));
  AssertEquals('dint len', 4, Length(Items[0].Data));
  AssertEquals('dint b0', 1, Items[0].Data[0]);
  AssertEquals('dint b3', 4, Items[0].Data[3]);
  AssertEquals('dint type', 7, Items[0].SoftDataType);
  AssertEquals('dint lid', 11, Items[0].Lids[0]);
  AssertEquals('dint area', $8A0E0004, Items[0].AccessArea);
  AssertEquals('int len', 2, Length(Items[1].Data));
  AssertEquals('int b0', 5, Items[1].Data[0]);
  AssertEquals('int b1', 6, Items[1].Data[1]);
  AssertEquals('byte len', 1, Length(Items[2].Data));
  AssertEquals('byte', 7, Items[2].Data[0]);
end;

procedure TTestS7PlusOnChange.MembersThatCannotBeWrittenAreSkipped;
var
  Members:TS7PlusCompositeItemArray;
  Items:TS7PlusMultiWriteItemArray;
begin
  SetLength(Members, 3);
  Members[0] := Member(0, 1, 11);  //BOOL
  Members[1] := Member(2, 7, 12);  //DINT
  Members[2] := Member(6, 19, 13); //STRING
  SetLength(Items, 0);
  AssertEquals('only the DINT', 1, FDriver.Expand(Members, Bytes([0,0, 9,8,7,6, 0,0,0,0]), Items));
  AssertEquals('lid', 12, Items[0].Lids[0]);
  AssertEquals('b0', 9, Items[0].Data[0]);
end;

procedure TTestS7PlusOnChange.MembersBeyondTheTagsBytesAreSkipped;
var
  Members:TS7PlusCompositeItemArray;
  Items:TS7PlusMultiWriteItemArray;
begin
  SetLength(Members, 2);
  Members[0] := Member(0, 7, 11);
  Members[1] := Member(4, 7, 12);
  SetLength(Items, 0);
  //6 bytes: the second DINT would end at byte 8
  AssertEquals('items', 1, FDriver.Expand(Members, Bytes([1,2,3,4,5,6]), Items));
  AssertEquals('lid', 11, Items[0].Lids[0]);
  AssertEquals('nothing to write', 0, FDriver.Expand(Members, Bytes([1,2]), Items));
end;

procedure TTestS7PlusOnChange.ExpandingAppendsToTheItemsAlreadyThere;
var
  Members:TS7PlusCompositeItemArray;
  Items:TS7PlusMultiWriteItemArray;
begin
  SetLength(Members, 1);
  Members[0] := Member(0, 2, 11);
  SetLength(Items, 2);
  AssertEquals('added', 1, FDriver.Expand(Members, Bytes([5]), Items));
  AssertEquals('total', 3, Length(Items));
  AssertEquals('appended last', 11, Items[2].Lids[0]);
end;

procedure TTestS7PlusOnChange.ThePortTellsTheDriverWhenItClosesOrDropsTheConnection;
begin
  //the base class asks for no port events: without these two the session stayed "open" over a
  //TCP connection that was gone, and nothing was made again when the port came back
  AssertTrue('closing', ntePortClosed in FDriver.WantedPortEvents);
  AssertTrue('dropping', ntePortDisconnected in FDriver.WantedPortEvents);
end;

procedure TTestS7PlusOnChange.ASilentSubscriptionMakesTheSubscriptionsBeCreatedAgain;
begin
  //a live subscription notifies every cycle: silence past the timeout means it was lost
  FDriver.AddSub($70000001, 1000);
  FDriver.SetResetScheduled(false);
  FDriver.Watch(1000+5001);
  AssertTrue('silent for more than 5 s', FDriver.ResetScheduled);
end;

procedure TTestS7PlusOnChange.ASubscriptionThatKeepsNotifyingIsLeftAlone;
begin
  FDriver.AddSub($70000001, 1000);
  FDriver.SetResetScheduled(false);
  FDriver.Watch(1000+5000);
  AssertFalse('exactly at the timeout is still fine', FDriver.ResetScheduled);
  FDriver.Watch(1000+2000);
  AssertFalse('and so is less', FDriver.ResetScheduled);
end;

procedure TTestS7PlusOnChange.ANotificationRestartsTheSilence;
begin
  FDriver.AddSub($70000001, 1000);
  FDriver.TouchSub($70000001, 5000);
  FDriver.SetResetScheduled(false);
  FDriver.Watch(5000+4000);
  AssertFalse('counted from the last notification', FDriver.ResetScheduled);
  FDriver.Watch(5000+5001);
  AssertTrue('and it runs out from there', FDriver.ResetScheduled);
end;

procedure TTestS7PlusOnChange.OnlyTheSilentOneOfSeveralSubscriptionsTriggersIt;
begin
  FDriver.AddSub($70000001, 1000);
  FDriver.AddSub($70000002, 1000);
  FDriver.TouchSub($70000001, 9000);
  FDriver.SetResetScheduled(false);
  FDriver.Watch(9000+100);
  AssertTrue('the second one has been silent since 1000', FDriver.ResetScheduled);
  FDriver.SetResetScheduled(false);
  FDriver.TouchSub($70000002, 9050);
  FDriver.Watch(9000+100);
  AssertFalse('both alive', FDriver.ResetScheduled);
end;

//The PLC keeps sampling a subscription until it is deleted; when every tag it served is gone,
//the driver deletes it (only it: the session's container stays, gijzelaerr/s7commplus #239).
procedure TTestS7PlusOnChange.ASubscriptionWhoseTagsAreAllGoneIsUnused;
var
  U:TS7PlusCardinalArray;
begin
  NewTag('DB4.Var1', 0);
  NewTag('DB4.Var2', 0);
  FDriver.AddSub($70000001, 1000);
  FDriver.AddSub($70000002, 1000);
  FDriver.AttachTo('DB4.Var1', 1, $70000001);
  FDriver.AttachTo('DB4.Var2', 2, $70000002);
  AssertEquals('both in use', 0, Length(FDriver.Unused));
  FreeAndNil(FTags[1]);
  U := FDriver.Unused;
  AssertEquals('one left with no tag', 1, Length(U));
  AssertEquals('the one of Var2', $70000002, U[0]);
end;

procedure TTestS7PlusOnChange.OneTagLeftKeepsItsSubscription;
begin
  NewTag('DB4.Var1', 0);
  NewTag('DB4.Var2', 0);
  FDriver.AddSub($70000001, 1000);
  FDriver.AttachTo('DB4.Var1', 1, $70000001);
  FDriver.AttachTo('DB4.Var2', 2, $70000001);
  FreeAndNil(FTags[0]);
  AssertEquals('Var2 still uses it', 0, Length(FDriver.Unused));
  FreeAndNil(FTags[1]);
  AssertEquals('now nothing does', 1, Length(FDriver.Unused));
end;

procedure TTestS7PlusOnChange.AForgottenSubscriptionIsNoLongerUnused;
begin
  NewTag('DB4.Var1', 0);
  FDriver.AddSub($70000001, 1000);
  FDriver.AddSub($70000002, 1000);
  FDriver.AttachTo('DB4.Var1', 1, $70000001);
  FDriver.Forget($70000002);
  AssertEquals('deleted once, not again', 0, Length(FDriver.Unused));
  //and the one that was kept is still watched
  FDriver.SetResetScheduled(false);
  FDriver.Watch(1000+600000);
  AssertTrue('the other one is still watched', FDriver.ResetScheduled);
end;

procedure TTestS7PlusOnChange.LosingTheSessionLeavesNoSubscriptionToDelete;
begin
  NewTag('DB4.Var1', 0);
  FDriver.AddSub($70000001, 1000);
  FDriver.AttachTo('DB4.Var1', 1, $70000001);
  FreeAndNil(FTags[0]);
  FDriver.LoseSession;
  AssertEquals('the session took them along', 0, Length(FDriver.Unused));
end;

procedure TTestS7PlusOnChange.ZeroTurnsTheWatchdogOff;
begin
  FDriver.SubscriptionTimeoutMs := 0;
  FDriver.AddSub($70000001, 1000);
  FDriver.SetResetScheduled(false);
  FDriver.Watch(1000+600000);
  AssertFalse('never fires', FDriver.ResetScheduled);
  AssertEquals('and asks for no timeout', 0, FDriver.TimeoutNow);
end;

procedure TTestS7PlusOnChange.TheTimeoutIsNeverUnderTenCycles;
begin
  AssertEquals('default', 5000, FDriver.SubscriptionTimeoutMs);
  FDriver.SubscriptionTimeoutMs := 500;
  AssertEquals('10 cycles of 100 ms', 1000, FDriver.TimeoutNow);
  FDriver.SubscriptionCycleMs := 300;
  AssertEquals('10 cycles of 300 ms', 3000, FDriver.TimeoutNow);
  FDriver.SubscriptionTimeoutMs := 8000;
  AssertEquals('a bigger one is kept', 8000, FDriver.TimeoutNow);
end;

procedure TTestS7PlusOnChange.ANegativeTimeoutIsZero;
begin
  FDriver.SubscriptionTimeoutMs := -1;
  AssertEquals(0, FDriver.SubscriptionTimeoutMs);
end;

procedure TTestS7PlusOnChange.WithNoSubscriptionsThereIsNothingToWatch;
begin
  FDriver.SetResetScheduled(false);
  FDriver.Watch(999999999);
  AssertFalse(FDriver.ResetScheduled);
end;

procedure TTestS7PlusOnChange.RefreshingTheCachesMakesTheTagsResolveAgain;
var
  C:TS7PlusCompositeItemArray;
begin
  //after a download the address of a tag (LIDs, offsets) may be another: it is resolved again
  SetLength(C, 0);
  NewTag('DB4.Var1', 0);
  AssertTrue(FDriver.Resolved('DB4.Var1', C));
  AssertTrue('resolved', FDriver.IsResolved('DB4.Var1'));
  FDriver.RefreshCaches;
  AssertFalse('not any more', FDriver.IsResolved('DB4.Var1'));
end;

procedure TTestS7PlusOnChange.RefreshingTheCachesSubscribesAgain;
begin
  NewTag('DB4.Var1', 0);
  FDriver.SetResetScheduled(false);
  FDriver.RefreshCaches;
  AssertTrue('the subscriptions are made again', FDriver.ResetScheduled);
end;

procedure TTestS7PlusOnChange.RefreshingTheCachesKeepsTheTags;
var
  C:TS7PlusCompositeItemArray;
begin
  SetLength(C, 0);
  NewTag('DB4.Var1', 0);
  NewTag('DB4.Var2', 500);
  FDriver.RefreshCaches;
  //still registered: a new resolution brings them back
  AssertTrue('Var1 is still there', FDriver.Resolved('DB4.Var1', C));
  AssertTrue('Var2 is still there', FDriver.Resolved('DB4.Var2', C));
  AssertTrue(FDriver.IsResolved('DB4.Var1') and FDriver.IsResolved('DB4.Var2'));
end;

procedure TTestS7PlusOnChange.RefreshingWithNothingBrowsedIsHarmless;
begin
  AssertEquals('nothing browsed', 0, FDriver.BrowsedDBs);
  FDriver.RefreshCaches;
  FDriver.RefreshCaches;
  AssertEquals(0, FDriver.BrowsedDBs);
end;

procedure TTestS7PlusOnChange.TheFirstObservationOfTheProgramIsTheBaseline;
begin
  AssertFalse('nothing to compare with yet', FDriver.Observe('a', 1, true, 100, 2, true, 200));
end;

procedure TTestS7PlusOnChange.AnUnchangedProgramIsNotAChange;
begin
  FDriver.Observe('a', 1, true, 100, 2, true, 200);
  AssertFalse(FDriver.Observe('a', 1, true, 100, 2, true, 200));
  AssertFalse('and again', FDriver.Observe('a', 1, true, 100, 2, true, 200));
end;

procedure TTestS7PlusOnChange.AnotherListOfDBsIsAChange;
begin
  FDriver.Observe('a', 1, true, 100, 2, true, 200);
  AssertTrue('a DB was added or removed', FDriver.Observe('b', 1, true, 100, 2, true, 200));
end;

procedure TTestS7PlusOnChange.AnotherModificationTimeOfAnyDBIsAChange;
begin
  FDriver.Observe('a', 1, true, 100, 2, true, 200);
  AssertTrue('the second DB was downloaded again', FDriver.Observe('a', 1, true, 100, 2, true, 201));
  FDriver.Observe('a', 1, true, 100, 2, true, 200);
  AssertTrue('the first one', FDriver.Observe('a', 1, true, 101, 2, true, 200));
end;

procedure TTestS7PlusOnChange.ATimeThatStoppedAnsweringIsAChange;
begin
  FDriver.Observe('a', 1, true, 100, 2, true, 200);
  //a download may have replaced the type: the object is not the one that was asked about
  AssertTrue('the time is not reported now', FDriver.Observe('a', 1, true, 100, 2, false, 0));
end;

procedure TTestS7PlusOnChange.ATypeThatNeverHadATimeIsNotWatchedByIt;
begin
  FDriver.Observe('a', 1, true, 100, 2, false, 0);
  AssertFalse('a PLC that does not report it is checked by the list only',
              FDriver.Observe('a', 1, true, 100, 2, false, 0));
  AssertTrue('and still by the list', FDriver.Observe('b', 1, true, 100, 2, false, 0));
end;

procedure TTestS7PlusOnChange.ADBBrowsedLaterJoinsTheBaseline;
begin
  FDriver.Observe('a', 1, true, 100, 0, false, 0);
  AssertFalse('a second DB browsed after the baseline', FDriver.Observe('a', 1, true, 100, 2, true, 200));
  AssertFalse('is the same now', FDriver.Observe('a', 1, true, 100, 2, true, 200));
  AssertTrue('and a change of its time counts', FDriver.Observe('a', 1, true, 100, 2, true, 999));
end;

procedure TTestS7PlusOnChange.AChangeDropsTheCachesAndLearnsAgain;
var
  C:TS7PlusCompositeItemArray;
begin
  SetLength(C, 0);
  NewTag('DB4.Var1', 0);
  FDriver.Resolved('DB4.Var1', C);
  FDriver.SetResetScheduled(false);
  FDriver.Observe('a', 1, true, 100, 2, true, 200);
  AssertTrue(FDriver.Observe('b', 1, true, 100, 2, true, 200));
  AssertFalse('the tag is resolved again', FDriver.IsResolved('DB4.Var1'));
  AssertTrue('and subscribes again', FDriver.ResetScheduled);
  //what the program is now is the new baseline
  AssertFalse(FDriver.Observe('b', 1, true, 100, 2, true, 200));
  AssertFalse(FDriver.Observe('b', 1, true, 100, 2, true, 200));
end;

procedure TTestS7PlusOnChange.TheProgramCheckIntervalIsAtLeastASecondOrOff;
begin
  AssertEquals('default', 10000, FDriver.ProgramCheckIntervalMs);
  FDriver.ProgramCheckIntervalMs := 500;
  AssertEquals('a smaller one is a second', 1000, FDriver.ProgramCheckIntervalMs);
  FDriver.ProgramCheckIntervalMs := 0;
  AssertEquals('zero turns it off', 0, FDriver.ProgramCheckIntervalMs);
  FDriver.ProgramCheckIntervalMs := -3;
  AssertEquals('negative too', 0, FDriver.ProgramCheckIntervalMs);
  FDriver.ProgramCheckIntervalMs := 30000;
  AssertEquals(30000, FDriver.ProgramCheckIntervalMs);
end;

procedure TTestS7PlusOnChange.ABrowsedDBIsWatchedOnce;
begin
  FDriver.Watch_(4, $90010004);
  FDriver.Watch_(5, $90010005);
  FDriver.Watch_(4, $90010004);
  AssertEquals('two DBs', 2, FDriver.Watched);
  FDriver.Watch_(4, $90010099);
  AssertEquals('the same DB with another type object is the same DB', 2, FDriver.Watched);
end;

procedure TTestS7PlusOnChange.ADBWithNoTypeInfoIsNotWatched;
begin
  FDriver.Watch_(4, 0);
  AssertEquals(0, FDriver.Watched);
end;

procedure TTestS7PlusOnChange.AChangeStopsWatchingWhatWasBrowsed;
begin
  FDriver.Watch_(4, 1);
  FDriver.Watch_(5, 2);
  FDriver.Observe('a', 1, true, 100, 2, true, 200);
  AssertTrue(FDriver.Observe('b', 1, true, 100, 2, true, 200));
  AssertEquals('browsing again watches them again', 0, FDriver.Watched);
end;

procedure TTestS7PlusOnChange.APartialWriteOnlyReachesTheMembersInsideIt;
var
  Members:TS7PlusCompositeItemArray;
  Items:TS7PlusMultiWriteItemArray;
begin
  SetLength(Members, 3);
  Members[0] := Member(0, 7, 11);   //DINT at 0..3
  Members[1] := Member(4, 5, 12);   //INT at 4..5
  Members[2] := Member(6, 2, 13);   //BYTE at 6
  SetLength(Items, 0);
  //the 4 bytes of an item that sits at byte 4: only the INT and the BYTE lie in 4..7
  AssertEquals('two members inside', 2, FDriver.Expand(Members, Bytes([9,8, 7]), Items, 4));
  AssertEquals(2, Length(Items));
  AssertEquals('the INT', 12, Items[0].Lids[0]);
  AssertEquals(9, Items[0].Data[0]);
  AssertEquals(8, Items[0].Data[1]);
  AssertEquals('the BYTE', 13, Items[1].Lids[0]);
  AssertEquals(7, Items[1].Data[0]);
end;

procedure TTestS7PlusOnChange.AWriteOfPartOfTheDBStartsAtItsOwnByte;
var
  Members:TS7PlusCompositeItemArray;
  Items:TS7PlusMultiWriteItemArray;
begin
  SetLength(Members, 2);
  Members[0] := Member(0, 7, 11);   //DINT at 0..3
  Members[1] := Member(4, 7, 12);   //DINT at 4..7
  SetLength(Items, 0);
  //4 bytes at byte 4 are the second DINT, not the first
  AssertEquals(1, FDriver.Expand(Members, Bytes([1,2,3,4]), Items, 4));
  AssertEquals('the second DInt', 12, Items[0].Lids[0]);
  AssertEquals(1, Items[0].Data[0]);
  AssertEquals(4, Items[0].Data[3]);
  //a write that cuts a member in half reaches neither
  SetLength(Items, 0);
  AssertEquals('half of the first and half of the second', 0, FDriver.Expand(Members, Bytes([1,2,3,4]), Items, 2));
end;

function ArrVar(const AName:String; ASoftType:Byte; ALid:Cardinal):TS7PlusVarInfo;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Name := AName;
  Result.SoftDataType := ASoftType;
  SetLength(Result.Lids, 2);
  Result.Lids[0] := 7;
  Result.Lids[1] := ALid;
end;

procedure TTestS7PlusOnChange.TheElementsOfAnArrayOfScalarsAreItsWriteItems;
var
  Vars:TS7PlusVarInfoArray;
  Items:TS7PlusCompositeItemArray;
  Wr:TS7PlusMultiWriteItemArray;
begin
  SetLength(Vars, 5);
  Vars[0] := ArrVar('DB4.Arr', 7, 1);          //the array itself
  Vars[1] := ArrVar('DB4.Arr[0]', 7, 10);
  Vars[2] := ArrVar('DB4.Arr[1]', 7, 11);
  Vars[3] := ArrVar('DB4.Arr[2]', 7, 12);
  Vars[4] := ArrVar('DB4.Other', 7, 99);
  AssertEquals('three elements of 4 bytes = the array', 3, FDriver.ElementsOf(Vars, 'DB4.Arr', 12, Items));
  AssertEquals(0, Items[0].ByteOffset);
  AssertEquals(4, Items[1].ByteOffset);
  AssertEquals(8, Items[2].ByteOffset);
  AssertEquals(4, Items[1].WriteSize);
  AssertEquals(11, Items[1].Lids[1]);
  //a write of the 4 bytes of element 1 (byte 4 of the array) reaches that element only
  SetLength(Wr, 0);
  AssertEquals(1, FDriver.Expand(Items, Bytes([1,2,3,4]), Wr, 4));
  AssertEquals(11, Wr[0].Lids[1]);
  AssertEquals(1, Wr[0].Data[0]);
  //the whole array: three writes
  SetLength(Wr, 0);
  AssertEquals(3, FDriver.Expand(Items, Bytes([1,2,3,4, 5,6,7,8, 9,10,11,12]), Wr));
end;

procedure TTestS7PlusOnChange.ElementsThatDoNotAddUpToTheArrayAreNotUsed;
var
  Vars:TS7PlusVarInfoArray;
  Items:TS7PlusCompositeItemArray;
begin
  SetLength(Vars, 3);
  Vars[0] := ArrVar('DB4.Arr', 7, 1);
  Vars[1] := ArrVar('DB4.Arr[0]', 7, 10);
  Vars[2] := ArrVar('DB4.Arr[1]', 7, 11);
  AssertEquals('2 x 4 is not 12', 0, FDriver.ElementsOf(Vars, 'DB4.Arr', 12, Items));
  AssertEquals('a path that is no array', 0, FDriver.ElementsOf(Vars, 'DB4.Nothing', 8, Items));
end;

procedure TTestS7PlusOnChange.AnArrayOfStringsHasNoElementItems;
var
  Vars:TS7PlusVarInfoArray;
  Items:TS7PlusCompositeItemArray;
begin
  SetLength(Vars, 2);
  Vars[0] := ArrVar('DB4.Arr', 19, 1);
  Vars[1] := ArrVar('DB4.Arr[0]', 19, 10);
  AssertEquals(0, FDriver.ElementsOf(Vars, 'DB4.Arr', 22, Items));
end;

initialization
  RegisterTest(TTestS7PlusOnChange);

end.
