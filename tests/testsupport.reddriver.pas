{$i ../src/common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Driver de mentira para os testes da redundancia.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Um valor por endereco (0..99); conta varreduras, leituras e escritas. Fica
  numa unidade propria porque o processo "peer" dos testes entre processos
  usa a mesma classe (o mestre recusa seguidores de outra classe).
}
{$ELSE}
{:
  @abstract(Fake driver for the redundancy tests.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  One value per address (0..99); counts scans, reads and writes. It lives in a
  unit of its own because the "peer" process of the cross-process tests uses
  the same class (the master refuses followers of another class).
}
{$ENDIF}
unit testsupport.reddriver;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Tag, ProtocolTypes, ProtocolDriver;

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

implementation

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

end.
