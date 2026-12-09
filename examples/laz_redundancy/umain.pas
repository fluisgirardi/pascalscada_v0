unit umain;

{
  Driver redundancy demonstration. See docs/redundancy_en.md.

  Everything is set in the form (Object Inspector): ModBusTCPDriver1 has
  Redundancy.Mode = rmAuto and Redundancy.Group = 'laz_redundancy'.
  "Between machines" points Redundancy.Transport at RedundancyManager1, whose
  Hosts list has two machines (pc1, priority 2, TCP 5052 and pc2, priority 1,
  TCP 5053, both on 127.0.0.1). To try it on one computer start one instance
  with PASCALSCADA_REDUNDANCY_HOST=pc1 and another with
  PASCALSCADA_REDUNDANCY_HOST=pc2; on real machines put their addresses in
  Hosts and the same SharedSecret on every one.
}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, ExtCtrls,
  tcp_udpport, ModBusTCP, PLCTagNumber, redundancytypes, redundancynet;

type

  { TFormMain }

  TFormMain = class(TForm)
    ButtonWrite: TButton;
    CheckNetwork: TCheckBox;
    ComboMode: TComboBox;
    EditValue: TEdit;
    LabelHost: TLabel;
    LabelMode: TLabel;
    LabelPort: TLabel;
    LabelRole: TLabel;
    LabelValue: TLabel;
    MemoLog: TMemo;
    ModBusTCPDriver1: TModBusTCPDriver;
    RedundancyManager1: TRedundancyManager;
    HoldingRegister100: TPLCTagNumber;
    TCP_UDPPort1: TTCP_UDPPort;
    Timer1: TTimer;
    procedure ButtonWriteClick(Sender: TObject);
    procedure CheckNetworkChange(Sender: TObject);
    procedure ComboModeChange(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure ModBusTCPDriver1RedundancyRoleChange(Sender: TObject);
    procedure TCP_UDPPort1CommPortClosed(Sender: TObject);
    procedure TCP_UDPPort1CommPortDisconnected(Sender: TObject);
    procedure TCP_UDPPort1CommPortOpened(Sender: TObject);
    procedure Timer1Timer(Sender: TObject);
  private
    procedure Log(const Msg: String);
  end;

var
  FormMain: TFormMain;

implementation

{$R *.lfm}

const
  Modes: array[0..3] of TRedundancyMode = (rmAuto, rmPreferMaster, rmFollowerOnly, rmDisabled);

{ TFormMain }

procedure TFormMain.FormCreate(Sender: TObject);
var
  i: Integer;
begin
  for i := Low(Modes) to High(Modes) do
    if Modes[i] = ModBusTCPDriver1.Redundancy.Mode then
      ComboMode.ItemIndex := i;
  LabelHost.Caption := 'This machine: ' + RedundancyManager1.EffectiveHost;
  Log('started, role ' + RedundancyRoleName(ModBusTCPDriver1.RedundancyRole));
end;

procedure TFormMain.Log(const Msg: String);
begin
  MemoLog.Lines.Add(FormatDateTime('hh:nn:ss.zzz', Now) + '  ' + Msg);
end;

procedure TFormMain.ModBusTCPDriver1RedundancyRoleChange(Sender: TObject);
begin
  //main thread
  Log('role: ' + RedundancyRoleName(ModBusTCPDriver1.RedundancyRole));
end;

//on a follower the port stands by and these events mirror the master's connection
procedure TFormMain.TCP_UDPPort1CommPortOpened(Sender: TObject);
begin
  Log('port: the device is connected');
end;

procedure TFormMain.TCP_UDPPort1CommPortDisconnected(Sender: TObject);
begin
  Log('port: the device was disconnected');
end;

procedure TFormMain.TCP_UDPPort1CommPortClosed(Sender: TObject);
begin
  Log('port: closed');
end;

procedure TFormMain.ComboModeChange(Sender: TObject);
begin
  if ComboMode.ItemIndex >= 0 then
    ModBusTCPDriver1.Redundancy.Mode := Modes[ComboMode.ItemIndex];
end;

procedure TFormMain.CheckNetworkChange(Sender: TObject);
begin
  //the driver leaves its role and elects again on the other transport
  if CheckNetwork.Checked then
    ModBusTCPDriver1.Redundancy.Transport := RedundancyManager1
  else
    ModBusTCPDriver1.Redundancy.Transport := nil;
end;

procedure TFormMain.ButtonWriteClick(Sender: TObject);
begin
  //on a follower the master does the write
  HoldingRegister100.Value := StrToFloatDef(EditValue.Text, 0);
end;

procedure TFormMain.Timer1Timer(Sender: TObject);
var
  s: String;
begin
  LabelRole.Caption := 'Role: ' + RedundancyRoleName(ModBusTCPDriver1.RedundancyRole);
  if TCP_UDPPort1.RedundancyStandby then
    s := 'standing by (the master uses the device), '
  else
    s := '';
  if TCP_UDPPort1.ReallyActive then
    s := s + 'device connected'
  else
    s := s + 'device not connected';
  LabelPort.Caption := 'Port: ' + s;
  if CheckNetwork.Checked then
    LabelHost.Caption := 'This machine: ' + RedundancyManager1.EffectiveHost +
      ', master on: ' + RedundancyManager1.MasterHostOf(ModBusTCPDriver1.Redundancy.Group);
  LabelValue.Caption := Format('Holding register 100: %g', [HoldingRegister100.Value]);
end;

end.
