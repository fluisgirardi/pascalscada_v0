{$i ../common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Transporte de redundancia dentro do proprio processo.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Os grupos ficam numa tabela do processo e os canais sao filas em memoria.
  Serve para os testes e para drivers do mesmo processo; entre processos e
  entre maquinas os transportes de verdade usam o mesmo protocolo.
}
{$ELSE}
{:
  @abstract(Redundancy transport inside the process itself.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Groups live in a table of the process and channels are in-memory queues. It
  serves the tests and drivers of the same process; between processes and
  between machines the real transports use the same protocol.
}
{$ENDIF}
unit redundancymemtransport;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, syncobjs, redundancytypes;

type

  TMemoryRedundancyChannel = class;

  { TMemoryChannelThread }

  TMemoryChannelThread = class(TThread)
  private
    FChannel:TMemoryRedundancyChannel;
  protected
    procedure Execute; override;
  public
    constructor Create(aChannel:TMemoryRedundancyChannel);
  end;

  { TMemoryRedundancyChannel }

  //: One end of an in-memory channel: frames sent here are delivered to the peer.
  TMemoryRedundancyChannel = class(TRedundancyChannel)
  private
    FPeer:TMemoryRedundancyChannel;
    FLock:TCriticalSection;  //shared by both ends
    FInbox:TList;            //of PBytes, guarded by FLock
    FSignal:TEvent;
    FThread:TMemoryChannelThread;
    FClosed:Boolean;          //guarded by FLock
    FClosedNotified:Boolean;
    FStarted:Boolean;
    FOwnsLock:Boolean;
    function  TakeFrame(out Frame:TBytes; out WasClosed:Boolean):Boolean;
  public
    constructor Create(aLock:TCriticalSection; aOwnsLock:Boolean);
    destructor Destroy; override;
    procedure Start; override;
    function  Send(const Frame:TBytes):Boolean; override;
    procedure Close; override;
    function  Closed:Boolean; override;
  end;

  { TMemoryRedundancyTransport }

  //: Elects and connects within the process. Every instance shares one table of groups.
  TMemoryRedundancyTransport = class(TRedundancyTransport)
  public
    function TryListen(const Group:String; OnAccept:TRedundancyAcceptEvent;
                       AllowOtherUsers:Boolean):TRedundancyListener; override;
    function Connect(const Group:String; AllowOtherUsers:Boolean):TRedundancyChannel; override;
  end;

{$IFDEF PORTUGUES}
//: O transporte em memoria compartilhado (usado quando o driver nao indica outro).
{$ELSE}
//: The shared in-memory transport (used when the driver names no other).
{$ENDIF}
function MemoryRedundancyTransport:TMemoryRedundancyTransport;

implementation

type
  PBytes = ^TBytes;

  { TMemoryListener }

  TMemoryListener = class(TRedundancyListener)
  private
    FGroup:String;
    FOnAccept:TRedundancyAcceptEvent;
    FClosed:Boolean;
  public
    procedure Close; override;
    destructor Destroy; override;
  end;

var
  GroupsLock:TCriticalSection;
  Groups:TStringList;  //group -> TMemoryListener
  SharedTransport:TMemoryRedundancyTransport;

function MemoryRedundancyTransport:TMemoryRedundancyTransport;
begin
  Result:=SharedTransport;
end;

{ TMemoryChannelThread }

constructor TMemoryChannelThread.Create(aChannel:TMemoryRedundancyChannel);
begin
  FChannel:=aChannel;
  inherited Create(false);
end;

procedure TMemoryChannelThread.Execute;
var
  f:TBytes;
  wasClosed:Boolean;
begin
  while not Terminated do begin
    if FChannel.TakeFrame(f, wasClosed) then begin
      if Assigned(FChannel.OnFrame) then
        try
          FChannel.OnFrame(FChannel, f);
        except
          //a handler must not kill the channel thread
        end;
      continue;
    end;
    if wasClosed then begin
      if not FChannel.FClosedNotified then begin
        FChannel.FClosedNotified:=true;
        if Assigned(FChannel.OnClosed) then
          try
            FChannel.OnClosed(FChannel);
          except
          end;
      end;
      exit;
    end;
    FChannel.FSignal.WaitFor(50);
  end;
end;

{ TMemoryRedundancyChannel }

constructor TMemoryRedundancyChannel.Create(aLock:TCriticalSection; aOwnsLock:Boolean);
begin
  inherited Create;
  FLock:=aLock;
  FOwnsLock:=aOwnsLock;
  FInbox:=TList.Create;
  FSignal:=TEvent.Create(nil, false, false, '');
end;

destructor TMemoryRedundancyChannel.Destroy;
var
  i:LongInt;
  peer:TMemoryRedundancyChannel;
  lockToFree:TCriticalSection;
begin
  Close;
  if FThread<>nil then begin
    FThread.Terminate;
    FSignal.SetEvent;
    FThread.WaitFor;
    FreeAndNil(FThread);
  end;
  lockToFree:=nil;
  FLock.Enter;
  try
    for i:=0 to FInbox.Count-1 do
      Dispose(PBytes(FInbox[i]));
    FInbox.Clear;
    peer:=FPeer;
    if peer<>nil then begin
      //the other end now owns the shared lock
      peer.FPeer:=nil;
      peer.FOwnsLock:=true;
    end else if FOwnsLock then
      lockToFree:=FLock;
  finally
    FLock.Leave;
  end;
  lockToFree.Free;
  FInbox.Free;
  FSignal.Free;
  inherited Destroy;
end;

function TMemoryRedundancyChannel.TakeFrame(out Frame:TBytes; out WasClosed:Boolean):Boolean;
var
  p:PBytes;
begin
  Result:=false;
  Frame:=nil;
  FLock.Enter;
  try
    WasClosed:=FClosed;
    //frames already queued are still delivered after a close: the peer sent them before
    if FInbox.Count>0 then begin
      p:=PBytes(FInbox[0]);
      FInbox.Delete(0);
      Frame:=p^;
      Dispose(p);
      Result:=true;
    end;
  finally
    FLock.Leave;
  end;
end;

procedure TMemoryRedundancyChannel.Start;
begin
  if FStarted then exit;
  FStarted:=true;
  FThread:=TMemoryChannelThread.Create(Self);
end;

function TMemoryRedundancyChannel.Send(const Frame:TBytes):Boolean;
var
  p:PBytes;
  peer:TMemoryRedundancyChannel;
begin
  Result:=false;
  FLock.Enter;
  try
    if FClosed then exit;
    peer:=FPeer;
    if peer=nil then exit;
    New(p);
    p^:=Copy(Frame, 0, Length(Frame));
    peer.FInbox.Add(p);
    //inside the lock: once it is released the peer may be destroyed
    peer.FSignal.SetEvent;
    Result:=true;
  finally
    FLock.Leave;
  end;
end;

procedure TMemoryRedundancyChannel.Close;
var
  peer:TMemoryRedundancyChannel;
begin
  FLock.Enter;
  try
    FClosed:=true;
    peer:=FPeer;
    if peer<>nil then begin
      peer.FClosed:=true;
      //inside the lock: once it is released the peer may be destroyed
      peer.FSignal.SetEvent;
    end;
  finally
    FLock.Leave;
  end;
  FSignal.SetEvent;
end;

function TMemoryRedundancyChannel.Closed:Boolean;
begin
  FLock.Enter;
  try
    Result:=FClosed;
  finally
    FLock.Leave;
  end;
end;

{ TMemoryListener }

procedure TMemoryListener.Close;
var
  i:LongInt;
begin
  GroupsLock.Enter;
  try
    if FClosed then exit;
    FClosed:=true;
    i:=Groups.IndexOf(FGroup);
    if (i>=0) and (Groups.Objects[i]=Self) then
      Groups.Delete(i);
  finally
    GroupsLock.Leave;
  end;
end;

destructor TMemoryListener.Destroy;
begin
  Close;
  inherited Destroy;
end;

{ TMemoryRedundancyTransport }

function TMemoryRedundancyTransport.TryListen(const Group:String; OnAccept:TRedundancyAcceptEvent;
  AllowOtherUsers:Boolean):TRedundancyListener;
var
  l:TMemoryListener;
begin
  GroupsLock.Enter;
  try
    if Groups.IndexOf(Group)>=0 then exit(nil);
    l:=TMemoryListener.Create;
    l.FGroup:=Group;
    l.FOnAccept:=OnAccept;
    Groups.AddObject(Group, l);
    Result:=l;
  finally
    GroupsLock.Leave;
  end;
end;

function TMemoryRedundancyTransport.Connect(const Group:String; AllowOtherUsers:Boolean):TRedundancyChannel;
var
  i:LongInt;
  l:TMemoryListener;
  lock:TCriticalSection;
  mine, theirs:TMemoryRedundancyChannel;
begin
  Result:=nil;
  GroupsLock.Enter;
  try
    i:=Groups.IndexOf(Group);
    if i<0 then exit;
    l:=TMemoryListener(Groups.Objects[i]);
    lock:=TCriticalSection.Create;
    mine:=TMemoryRedundancyChannel.Create(lock, true);
    theirs:=TMemoryRedundancyChannel.Create(lock, false);
    mine.FPeer:=theirs;
    theirs.FPeer:=mine;
    //handed over while the group is locked: the listener cannot close halfway
    if Assigned(l.FOnAccept) then
      l.FOnAccept(theirs)
    else
      theirs.Free;
    Result:=mine;
  finally
    GroupsLock.Leave;
  end;
end;

initialization
  GroupsLock:=TCriticalSection.Create;
  Groups:=TStringList.Create;
  Groups.Sorted:=true;
  Groups.CaseSensitive:=true;
  SharedTransport:=TMemoryRedundancyTransport.Create(nil);

finalization
  FreeAndNil(SharedTransport);
  FreeAndNil(Groups);
  FreeAndNil(GroupsLock);
end.
