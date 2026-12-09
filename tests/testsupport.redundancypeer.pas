{$i ../src/common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(O outro processo dos testes de redundancia entre processos.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  O proprio executavel dos testes, chamado com --redundancy-peer, vira um
  processo com um driver redundante (TRedDriver) que obedece comandos pela
  entrada padrao e responde pela saida padrao, uma linha por resposta. Assim o
  CI nao precisa compilar outro programa.

  Linha de comando: --redundancy-peer <grupo> <auto|master|follower> [secret:<segredo>] [preempt:<ms>]
  Comandos: set <end> <valor> | tag <end> | value <end> | writes | role | quit
  Respostas: ok | value <end> <valor> <status> | writes <n> <end> <valor> | role <papel>
  Cada mudanca de papel tambem sai como "role <papel>".
}
{$ELSE}
{:
  @abstract(The other process of the cross-process redundancy tests.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  The test executable itself, started with --redundancy-peer, becomes a
  process with one redundant driver (TRedDriver) that obeys commands from the
  standard input and answers on the standard output, one line per answer. So
  the CI does not have to build another program.

  Command line: --redundancy-peer <group> <auto|master|follower> [secret:<secret>] [preempt:<ms>]
  Commands: set <addr> <value> | tag <addr> | value <addr> | writes | role | quit
  Answers: ok | value <addr> <value> <status> | writes <n> <addr> <value> | role <role>
  Each change of role also goes out as "role <role>".
}
{$ENDIF}
unit testsupport.redundancypeer;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, process, syncobjs;

const
  RedundancyPeerSwitch = '--redundancy-peer';

{$IFDEF PORTUGUES}
//: Se o programa foi chamado como peer, roda o peer e devolve true (o programa deve sair).
{$ELSE}
//: If the program was started as a peer, runs the peer and returns true (the program must end).
{$ENDIF}
function RunRedundancyPeerIfAsked:Boolean;

type

  { TRedundancyPeer }

  //: Test side: one peer process.
  TRedundancyPeer = class
  private
    FProc:TProcess;
    FPending:String;
    FLines:TStringList;
    procedure Drain;
  public
    constructor Create(const Group, Mode:String; const Secret:String = ''; PreemptDelay:LongInt = 2000);
    destructor Destroy; override;
    procedure Send(const Cmd:String);
    {$IFDEF PORTUGUES}
    //: Espera uma linha que comece com Prefix (bombeando CheckSynchronize); '' se nao veio.
    {$ELSE}
    //: Waits for a line starting with Prefix (pumping CheckSynchronize); '' if none came.
    {$ENDIF}
    function  WaitLine(const Prefix:String; Ms:LongInt = 5000):String;
    //: Sends Cmd and waits for the answer starting with Prefix.
    function  Ask(const Cmd, Prefix:String; Ms:LongInt = 5000):String;
    //: Ends the process at once, as a crash would (no cleanup of its own).
    procedure Kill;
    function  Running:Boolean;
  end;

implementation

uses
  Tag, PLCTagNumber, redundancytypes, testsupport.reddriver;

type

  { TLineReader }

  TLineReader = class(TThread)
  public
    Lock:TCriticalSection;
    Lines:TStringList;
    Eof:Boolean;
    constructor Create;
    destructor Destroy; override;
  protected
    procedure Execute; override;
  end;

constructor TLineReader.Create;
begin
  Lock:=TCriticalSection.Create;
  Lines:=TStringList.Create;
  inherited Create(false);
  FreeOnTerminate:=false;
end;

destructor TLineReader.Destroy;
begin
  Lines.Free;
  Lock.Free;
  inherited Destroy;
end;

procedure TLineReader.Execute;
var
  s:String;
begin
  while not System.Eof(Input) do begin
    ReadLn(Input, s);
    Lock.Enter;
    try
      Lines.Add(Trim(s));
    finally
      Lock.Leave;
    end;
  end;
  Lock.Enter;
  try
    Eof:=true;
  finally
    Lock.Leave;
  end;
end;

procedure Say(const S:String);
begin
  WriteLn(S);
  Flush(Output);
end;

function RunRedundancyPeerIfAsked:Boolean;
var
  drv:TRedDriver;
  tags:array[0..99] of TPLCTagNumber;
  reader:TLineReader;
  mode:TRedundancyMode;
  role, lastRole:TRedundancyRole;
  first:Boolean;
  cmd:TStringList;
  line:String;
  done, gotLine, eofIn:Boolean;
  a:LongInt;
  t0:QWord;
begin
  Result:=(ParamCount>=3) and (ParamStr(1)=RedundancyPeerSwitch);
  if not Result then exit;

  FillChar(tags, SizeOf(tags), 0);
  if not RedundancyModeFromString(ParamStr(3), mode) then mode:=rmAuto;
  drv:=TRedDriver.Create(nil);
  cmd:=TStringList.Create;
  cmd.Delimiter:=' ';
  cmd.StrictDelimiter:=true;
  reader:=TLineReader.Create;
  try
    drv.Redundancy.Group:=ParamStr(2);
    drv.Redundancy.RetryInterval:=20;
    drv.Redundancy.RequestTimeout:=2000;
    //prefixed: an empty argument would end the argv TProcess builds (StrNew('') is nil)
    for a:=4 to ParamCount do
      if Copy(ParamStr(a), 1, 7)='secret:' then
        drv.Redundancy.SharedSecret:=Copy(ParamStr(a), 8, MaxInt)
      else if Copy(ParamStr(a), 1, 8)='preempt:' then
        drv.Redundancy.PreemptDelay:=StrToIntDef(Copy(ParamStr(a), 9, MaxInt), 2000);
    drv.Redundancy.Mode:=mode;

    lastRole:=rrStandalone;
    first:=true;
    done:=false;
    repeat
      CheckSynchronize(5);
      role:=drv.RedundancyRole;
      if first or (role<>lastRole) then begin
        first:=false;
        lastRole:=role;
        Say('role '+RedundancyRoleName(role));
      end;

      reader.Lock.Enter;
      try
        gotLine:=reader.Lines.Count>0;
        if gotLine then begin
          line:=reader.Lines[0];
          reader.Lines.Delete(0);
        end;
        eofIn:=reader.Eof and not gotLine;
      finally
        reader.Lock.Leave;
      end;
      //the test process is gone: so is this one
      if eofIn then break;
      if not gotLine then continue;

      cmd.DelimitedText:=line;
      if cmd.Count=0 then continue;
      a:=0;
      if cmd.Count>1 then a:=StrToIntDef(cmd[1], 0);
      if (a<0) or (a>99) then a:=0;
      if cmd[0]='quit' then
        done:=true
      else if cmd[0]='set' then begin
        drv.Mem[a]:=StrToFloatDef(cmd[2], 0);
        Say('ok');
      end else if cmd[0]='tag' then begin
        if tags[a]=nil then begin
          tags[a]:=TPLCTagNumber.Create(nil);
          tags[a].MemAddress:=a;
          tags[a].UpdateTime:=50;
          tags[a].ProtocolDriver:=drv;
        end;
        Say('ok');
      end else if cmd[0]='value' then begin
        if tags[a]=nil then
          Say('value '+IntToStr(a)+' none')
        else
          Say(Format('value %d %s %d', [a, FloatToStr(tags[a].Value), Ord(tags[a].LastASyncReadStatus)]));
      end else if cmd[0]='writes' then
        Say(Format('writes %d %d %s', [drv.Writes, drv.LastWriteAddress, FloatToStr(drv.LastWriteValue)]))
      else if cmd[0]='role' then
        Say('role '+RedundancyRoleName(drv.RedundancyRole))
      else
        Say('error unknown command');
    until done;
  finally
    for a:=0 to 99 do
      FreeAndNil(tags[a]);
    drv.Free;
    cmd.Free;
    //the test closes our input after "quit": the reader sees the end and stops
    t0:=GetTickCount64;
    repeat
      reader.Lock.Enter;
      try
        eofIn:=reader.Eof;
      finally
        reader.Lock.Leave;
      end;
      if eofIn or (GetTickCount64-t0>2000) then break;
      Sleep(5);
    until false;
    if eofIn then begin
      reader.WaitFor;
      reader.Free;
    end;
    //else it is still blocked in ReadLn: the process ends with it
  end;
end;

{ TRedundancyPeer }

constructor TRedundancyPeer.Create(const Group, Mode:String; const Secret:String; PreemptDelay:LongInt);
begin
  FLines:=TStringList.Create;
  FProc:=TProcess.Create(nil);
  FProc.Executable:=ParamStr(0);
  FProc.Parameters.Add(RedundancyPeerSwitch);
  FProc.Parameters.Add(Group);
  FProc.Parameters.Add(Mode);
  //never empty: TProcess cuts the argv at an empty argument (StrNew('') is nil)
  FProc.Parameters.Add('secret:'+Secret);
  FProc.Parameters.Add('preempt:'+IntToStr(PreemptDelay));
  FProc.Options:=[poUsePipes, poNoConsole];
  FProc.Execute;
end;

destructor TRedundancyPeer.Destroy;
var
  t0:QWord;
begin
  if FProc.Running then begin
    try
      Send('quit');
      FProc.CloseInput;
    except
    end;
    t0:=GetTickCount64;
    while FProc.Running and (GetTickCount64-t0<3000) do begin
      CheckSynchronize(5);
      Drain;
    end;
    if FProc.Running then
      FProc.Terminate(1);
  end;
  FProc.WaitOnExit;
  FProc.Free;
  FLines.Free;
  inherited Destroy;
end;

procedure TRedundancyPeer.Drain;
var
  buf:array[0..4095] of Char;
  n, p:LongInt;
  chunk:String;
begin
  while (FProc.Output<>nil) and (FProc.Output.NumBytesAvailable>0) do begin
    n:=FProc.Output.Read(buf[0], SizeOf(buf));
    if n<=0 then break;
    SetString(chunk, PChar(@buf[0]), n);
    FPending:=FPending+chunk;
    repeat
      p:=Pos(#10, FPending);
      if p=0 then break;
      FLines.Add(Trim(Copy(FPending, 1, p-1)));
      Delete(FPending, 1, p);
    until false;
  end;
end;

procedure TRedundancyPeer.Send(const Cmd:String);
var
  s:String;
begin
  s:=Cmd+#10;
  FProc.Input.Write(s[1], Length(s));
end;

function TRedundancyPeer.WaitLine(const Prefix:String; Ms:LongInt):String;
var
  t0:QWord;
  i, found:LongInt;
begin
  t0:=GetTickCount64;
  repeat
    Drain;
    found:=-1;
    for i:=0 to FLines.Count-1 do
      if Copy(FLines[i], 1, Length(Prefix))=Prefix then begin
        found:=i;
        break;
      end;
    if found>=0 then begin
      Result:=FLines[found];
      //what came before it is consumed too: answers are read in order
      for i:=0 to found do
        FLines.Delete(0);
      exit;
    end;
    CheckSynchronize(5);
  until GetTickCount64-t0>=QWord(Ms);
  Result:='';
end;

function TRedundancyPeer.Ask(const Cmd, Prefix:String; Ms:LongInt):String;
begin
  Drain;
  FLines.Clear;
  Send(Cmd);
  Result:=WaitLine(Prefix, Ms);
end;

procedure TRedundancyPeer.Kill;
begin
  if FProc.Running then
    FProc.Terminate(9);
  FProc.WaitOnExit;
end;

function TRedundancyPeer.Running:Boolean;
begin
  Result:=FProc.Running;
end;

end.
