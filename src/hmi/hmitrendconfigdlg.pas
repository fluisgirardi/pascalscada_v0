{:
  @abstract(Runtime configuration dialog for THMITrendViewer.)

  Lets the user add/remove trend curves and edit every curve style property
  (caption, color, line style/width, markers, point color, right axis,
  visibility) in a window instead of writing code. Configurations can be saved
  to / loaded from an INI file, so the setup survives an application restart.

  Notes:
  - At runtime the TPLCNumber tags already created on the form are listed; several can be selected and added to the trend viewer at once.
  - Colors: dropdown with the standard system colors + TColorDialog for any custom color.
  - "Apply to all curves" copies the style of the current curve to every curve, so many curves need not be set one by one.
  - The bottom of the window sets the Y-axis range: auto-scale / fixed AxisMin~AxisMax, saved with the INI.
  - Once the INI is saved/loaded, code such as AddTag in FormCreate can be removed.
  - BuildUI creates the controls and InitViewer fills in the data, both called explicitly after FViewer is assigned,
    so that an early OnCreate from CreateNew cannot leave the lists empty.

  Testing complete (2026-12-07):
  this unit has been functionally verified (batch add, custom colors, style copy, Y-axis range/resolution,
  INI save/load) and is ready for production; see docs/trend_viewer_en.md.
}
unit hmitrendconfigdlg;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, Buttons, ExtCtrls,
  Dialogs, Graphics, ComCtrls, PLCNumber;

procedure ShowTrendConfigDialog(AViewer: TComponent);

implementation

uses
  hmitrendviewer, TATypes;

type

  { TfrmTrendConfig }
  TfrmTrendConfig = class(TForm)
  private
    FViewer: THMITrendViewer;
    FLoading: Boolean;
    lstAvailable: TListBox;
    lstCurves: TListBox;
    grpProps: TGroupBox;
    edCaption: TEdit;
    cbColor: TComboBox;
    pnlLineColor: TPanel;
    cbLineStyle: TComboBox;
    edLineWidth: TEdit;
    chkShowPoints: TCheckBox;
    cbPointStyle: TComboBox;
    edPointSize: TEdit;
    pnlPointColor: TPanel;
    chkUseRightAxis: TCheckBox;
    chkVisible: TCheckBox;
    grpAxis: TGroupBox;
    chkAutoAxis: TCheckBox;
    edAxisMin: TEdit;
    edAxisMax: TEdit;
    edAxisStep: TEdit;
    edAxisDecimals: TEdit;
    lblAxisNote: TLabel;
    grpHistory: TGroupBox;
    edHistStart: TEdit;
    edHistEnd: TEdit;
    lblHint: TLabel;
    lblInfo: TLabel;
    btnAdd: TButton;
    btnAddAll: TButton;
    btnRemove: TButton;
    btnRemoveAll: TButton;
    btnCustomColor: TButton;
    btnPointColor: TButton;
    btnPointFollow: TButton;
    btnApplyAll: TButton;
    btnSave: TButton;
    btnSaveAs: TButton;
    btnLoad: TButton;
    btnOpen: TButton;
    btnClose: TButton;
    procedure BuildUI;
    procedure InitViewer;
    procedure BtnAddClick(Sender: TObject);
    procedure BtnAddAllClick(Sender: TObject);
    procedure BtnRemoveClick(Sender: TObject);
    procedure BtnRemoveAllClick(Sender: TObject);
    procedure AvailableClick(Sender: TObject);
    procedure CurvesClick(Sender: TObject);
    procedure CaptionChange(Sender: TObject);
    procedure ColorChange(Sender: TObject);
    procedure BtnCustomColorClick(Sender: TObject);
    procedure LineStyleChange(Sender: TObject);
    procedure LineWidthChange(Sender: TObject);
    procedure ShowPointsChange(Sender: TObject);
    procedure PointStyleChange(Sender: TObject);
    procedure PointSizeChange(Sender: TObject);
    procedure BtnPointColorClick(Sender: TObject);
    procedure BtnPointFollowClick(Sender: TObject);
    procedure UseRightAxisChange(Sender: TObject);
    procedure VisibleChange(Sender: TObject);
    procedure AutoAxisChange(Sender: TObject);
    procedure AxisMinChange(Sender: TObject);
    procedure AxisMaxChange(Sender: TObject);
    procedure AxisStepChange(Sender: TObject);
    procedure AxisDecimalsChange(Sender: TObject);
    procedure ShowAxisProps;
    procedure BtnHistoryRecentClick(Sender: TObject);
    procedure BtnHistoryQueryClick(Sender: TObject);
    procedure BtnApplyAllClick(Sender: TObject);
    procedure BtnSaveClick(Sender: TObject);
    procedure BtnSaveAsClick(Sender: TObject);
    procedure BtnLoadClick(Sender: TObject);
    procedure BtnOpenClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
    procedure ScanTags(AList: TStrings);
    procedure RefreshCurves;
    procedure ShowCurveProps;
    procedure UpdateColorPreviews;
    procedure SetInfo(const AMsg: string);
    function SelectedCurve: THMITrendCurve;
    function FindTagByName(const AName: string): TPLCNumber;
    function AddOneTag(const AName: string): Boolean;
    function DefaultConfigFile: string;
  public
    constructor Create(AOwner: TComponent); override;
  end;

const
  ColorNames: array[0..15] of string = (
    'Blue', 'Red', 'Green', 'Yellow', 'Purple', 'Teal', 'Fuchsia', 'Lime',
    'Aqua', 'Navy', 'Olive', 'Maroon', 'Gray', 'Silver', 'White', 'Black');
  ColorValues: array[0..15] of TColor = (
    clBlue, clRed, clGreen, clYellow, clPurple, clTeal, clFuchsia, clLime,
    clAqua, clNavy, clOlive, clMaroon, clGray, clSilver, clWhite, clBlack);
  StyleNames: array[0..3] of string = ('Solid', 'Dash', 'Dot', 'Dash-dot');
  StyleValues: array[0..3] of TPenStyle = (psSolid, psDash, psDot, psDashDot);
  PointStyleNames: array[0..7] of string = (
    'Circle', 'Square', 'Diamond', 'Triangle', 'Cross', 'Diagonal cross', 'Star', 'Vertical bar');
  PointStyleValues: array[0..7] of TSeriesPointerStyle = (
    psCircle, psRectangle, psDiamond, psTriangle,
    psCross, psDiagCross, psStar, psVertBar);

constructor TfrmTrendConfig.Create(AOwner: TComponent);
begin
  inherited CreateNew(AOwner);
  Caption := 'Trend curve configuration - add curves / set colors and styles / save configuration';
  Width := 900;
  Height := 670;
  Position := poScreenCenter;
  BorderStyle := bsSizeable;
  // The UI is built by ShowTrendConfigDialog calling BuildUI explicitly: when OnCreate fires
  // cannot be controlled, it may come before FViewer is assigned, leaving the lists without data.
end;

procedure TfrmTrendConfig.BuildUI;

  function NewLabel(AParent: TWinControl; X, Y, W: Integer;
    const AText: string): TLabel;
  begin
    Result := TLabel.Create(Self);
    Result.Parent := AParent;
    Result.SetBounds(X, Y, W, 20);
    Result.Caption := AText;
  end;

  function NewButton(AParent: TWinControl; X, Y, W, H: Integer;
    const AText: string; AClick: TNotifyEvent): TButton;
  begin
    Result := TButton.Create(Self);
    Result.Parent := AParent;
    Result.SetBounds(X, Y, W, H);
    Result.Caption := AText;
    Result.OnClick := AClick;
  end;

var
  i: Integer;
  b: TButton;
begin
  NewLabel(Self, 16, 12, 270, '① Numeric tags on the form (Ctrl/Shift multi-select)');
  NewLabel(Self, 320, 12, 250, '② Curves added (select one to edit it on the right)');
  NewLabel(Self, 590, 12, 290, '③ Curve properties');

  lstAvailable := TListBox.Create(Self);
  lstAvailable.Parent := Self;
  lstAvailable.SetBounds(16, 36, 270, 330);
  lstAvailable.MultiSelect := True;
  lstAvailable.OnClick := @AvailableClick;

  lstCurves := TListBox.Create(Self);
  lstCurves.Parent := Self;
  lstCurves.SetBounds(320, 36, 250, 330);
  lstCurves.OnClick := @CurvesClick;

  btnAdd := NewButton(Self, 16, 376, 130, 28, 'Add selected >>', @BtnAddClick);
  btnAddAll := NewButton(Self, 156, 376, 130, 28, 'Add all >>', @BtnAddAllClick);
  btnRemove := NewButton(Self, 320, 376, 120, 28, '<< Remove', @BtnRemoveClick);
  btnRemoveAll := NewButton(Self, 450, 376, 120, 28, 'Remove all', @BtnRemoveAllClick);

  grpProps := TGroupBox.Create(Self);
  grpProps.Parent := Self;
  grpProps.SetBounds(590, 30, 290, 420);
  grpProps.Caption := 'Style of the selected curve';

  NewLabel(grpProps, 12, 22, 260, 'Curve name (shown in the legend)');
  edCaption := TEdit.Create(Self);
  edCaption.Parent := grpProps;
  edCaption.SetBounds(12, 42, 260, 24);
  edCaption.OnChange := @CaptionChange;

  NewLabel(grpProps, 12, 72, 200, 'Line color');
  cbColor := TComboBox.Create(Self);
  cbColor.Parent := grpProps;
  cbColor.SetBounds(12, 92, 128, 24);
  cbColor.Style := csDropDownList;
  for i := 0 to High(ColorNames) do
    cbColor.Items.Add(ColorNames[i]);
  cbColor.OnChange := @ColorChange;

  pnlLineColor := TPanel.Create(Self);
  pnlLineColor.Parent := grpProps;
  pnlLineColor.SetBounds(146, 92, 24, 24);
  pnlLineColor.BevelOuter := bvNone;
  pnlLineColor.Color := clBlue;
  pnlLineColor.Caption := '';

  btnCustomColor := NewButton(grpProps, 176, 91, 102, 26,
    'Custom color...', @BtnCustomColorClick);

  NewLabel(grpProps, 12, 124, 120, 'Line style');
  NewLabel(grpProps, 152, 124, 120, 'Line width (1-20)');
  cbLineStyle := TComboBox.Create(Self);
  cbLineStyle.Parent := grpProps;
  cbLineStyle.SetBounds(12, 144, 128, 24);
  cbLineStyle.Style := csDropDownList;
  for i := 0 to High(StyleNames) do
    cbLineStyle.Items.Add(StyleNames[i]);
  cbLineStyle.OnChange := @LineStyleChange;

  edLineWidth := TEdit.Create(Self);
  edLineWidth.Parent := grpProps;
  edLineWidth.SetBounds(152, 144, 126, 24);
  edLineWidth.Text := '2';
  edLineWidth.OnChange := @LineWidthChange;

  chkShowPoints := TCheckBox.Create(Self);
  chkShowPoints.Parent := grpProps;
  chkShowPoints.SetBounds(12, 176, 260, 22);
  chkShowPoints.Caption := 'Show data points (markers)';
  chkShowPoints.OnClick := @ShowPointsChange;

  NewLabel(grpProps, 12, 202, 120, 'Point shape');
  NewLabel(grpProps, 152, 202, 120, 'Point size (1-50)');
  cbPointStyle := TComboBox.Create(Self);
  cbPointStyle.Parent := grpProps;
  cbPointStyle.SetBounds(12, 222, 128, 24);
  cbPointStyle.Style := csDropDownList;
  for i := 0 to High(PointStyleNames) do
    cbPointStyle.Items.Add(PointStyleNames[i]);
  cbPointStyle.OnChange := @PointStyleChange;

  edPointSize := TEdit.Create(Self);
  edPointSize.Parent := grpProps;
  edPointSize.SetBounds(152, 222, 126, 24);
  edPointSize.Text := '4';
  edPointSize.OnChange := @PointSizeChange;

  NewLabel(grpProps, 12, 250, 200, 'Point color');
  btnPointColor := NewButton(grpProps, 12, 270, 100, 26,
    'Custom...', @BtnPointColorClick);
  btnPointFollow := NewButton(grpProps, 118, 270, 90, 26,
    'Follow curve', @BtnPointFollowClick);
  pnlPointColor := TPanel.Create(Self);
  pnlPointColor.Parent := grpProps;
  pnlPointColor.SetBounds(214, 270, 24, 26);
  pnlPointColor.BevelOuter := bvNone;
  pnlPointColor.Color := clBlue;
  pnlPointColor.Caption := '';

  chkUseRightAxis := TCheckBox.Create(Self);
  chkUseRightAxis.Parent := grpProps;
  chkUseRightAxis.SetBounds(12, 302, 130, 22);
  chkUseRightAxis.Caption := 'Use right axis';
  chkUseRightAxis.OnClick := @UseRightAxisChange;

  chkVisible := TCheckBox.Create(Self);
  chkVisible.Parent := grpProps;
  chkVisible.SetBounds(152, 302, 120, 22);
  chkVisible.Caption := 'Show this curve';
  chkVisible.OnClick := @VisibleChange;

  btnApplyAll := NewButton(grpProps, 12, 332, 266, 28,
    'Apply this style to all curves', @BtnApplyAllClick);

  lblHint := TLabel.Create(Self);
  lblHint.Parent := grpProps;
  lblHint.SetBounds(12, 366, 266, 46);
  lblHint.AutoSize := False;
  lblHint.WordWrap := True;
  lblHint.Caption := 'Tip: changes apply at once; "Apply this style to all curves" sets every curve in one go; once the configuration is saved no code is needed at the next start.';

  grpAxis := TGroupBox.Create(Self);
  grpAxis.Parent := Self;
  grpAxis.SetBounds(16, 412, 554, 168);
  grpAxis.Caption := '④ Y-axis value range and tick resolution (applies to all curves)';

  chkAutoAxis := TCheckBox.Create(Self);
  chkAutoAxis.Parent := grpAxis;
  chkAutoAxis.SetBounds(12, 22, 300, 22);
  chkAutoAxis.Caption := 'Auto-scale Y axis (follow the data, default)';
  chkAutoAxis.OnClick := @AutoAxisChange;

  NewLabel(grpAxis, 12, 48, 120, 'Minimum');
  edAxisMin := TEdit.Create(Self);
  edAxisMin.Parent := grpAxis;
  edAxisMin.SetBounds(12, 66, 120, 24);
  edAxisMin.OnChange := @AxisMinChange;

  NewLabel(grpAxis, 152, 48, 120, 'Maximum');
  edAxisMax := TEdit.Create(Self);
  edAxisMax.Parent := grpAxis;
  edAxisMax.SetBounds(152, 66, 120, 24);
  edAxisMax.OnChange := @AxisMaxChange;

  NewLabel(grpAxis, 12, 98, 120, 'Tick step (0=auto)');
  edAxisStep := TEdit.Create(Self);
  edAxisStep.Parent := grpAxis;
  edAxisStep.SetBounds(12, 116, 120, 24);
  edAxisStep.OnChange := @AxisStepChange;

  NewLabel(grpAxis, 152, 98, 120, 'Decimals (-1=auto)');
  edAxisDecimals := TEdit.Create(Self);
  edAxisDecimals.Parent := grpAxis;
  edAxisDecimals.SetBounds(152, 116, 120, 24);
  edAxisDecimals.OnChange := @AxisDecimalsChange;

  lblAxisNote := TLabel.Create(Self);
  lblAxisNote.Parent := grpAxis;
  lblAxisNote.SetBounds(290, 46, 250, 110);
  lblAxisNote.AutoSize := False;
  lblAxisNote.WordWrap := True;
  lblAxisNote.Caption := 'Range: unchecked = auto-scale; maximum must be greater than minimum.' + sLineBreak +
    'Tick step: value of each division, e.g. 10, 0.5, 0.1; 0=auto.' + sLineBreak +
    'Decimals: digits kept in the tick labels, e.g. 2 -> 12.34; -1=auto.' + sLineBreak +
    'Applies to both left and right Y axes; saved with the INI.';

  grpHistory := TGroupBox.Create(Self);
  grpHistory.Parent := Self;
  grpHistory.SetBounds(590, 456, 290, 104);
  grpHistory.Caption := '⑤ History query (archive time range)';

  NewLabel(grpHistory, 12, 12, 120, 'Start time');
  NewLabel(grpHistory, 152, 12, 120, 'End time');
  edHistStart := TEdit.Create(Self);
  edHistStart.Parent := grpHistory;
  edHistStart.SetBounds(12, 30, 128, 22);
  edHistEnd := TEdit.Create(Self);
  edHistEnd.Parent := grpHistory;
  edHistEnd.SetBounds(152, 30, 126, 22);
  b := NewButton(grpHistory, 12, 56, 86, 22, 'Last 5 min', @BtnHistoryRecentClick); b.Tag := 5;
  b := NewButton(grpHistory, 102, 56, 86, 22, 'Last 1 hour', @BtnHistoryRecentClick); b.Tag := 60;
  NewButton(grpHistory, 192, 56, 86, 22, 'Query >>', @BtnHistoryQueryClick);

  btnSave := NewButton(Self, 16, 570, 130, 30, 'Save config', @BtnSaveClick);
  btnSaveAs := NewButton(Self, 156, 570, 120, 30, 'Save as...', @BtnSaveAsClick);
  btnLoad := NewButton(Self, 286, 570, 130, 30, 'Load config', @BtnLoadClick);
  btnOpen := NewButton(Self, 426, 570, 110, 30, 'Open...', @BtnOpenClick);
  btnClose := NewButton(Self, 760, 570, 120, 30, 'Close', @BtnCloseClick);

  lblInfo := TLabel.Create(Self);
  lblInfo.Parent := Self;
  lblInfo.SetBounds(16, 610, 864, 24);
  lblInfo.Caption := '';
end;

procedure TfrmTrendConfig.InitViewer;
begin
  ScanTags(lstAvailable.Items);
  RefreshCurves;
  if lstCurves.Count > 0 then
  begin
    lstCurves.ItemIndex := 0;
    ShowCurveProps;
  end;
  ShowAxisProps;
  edHistStart.Text := FormatDateTime('yyyy-mm-dd hh:nn:ss', Now - 1 / 24);
  edHistEnd.Text := FormatDateTime('yyyy-mm-dd hh:nn:ss', Now);
  SetInfo('Default configuration file: ' + DefaultConfigFile + '; history queries need Active enabled on the archive component first.');
end;

function TfrmTrendConfig.DefaultConfigFile: string;
begin
  if (FViewer <> nil) and (FViewer.ConfigFile <> '') then
    Result := FViewer.ConfigFile
  else
    Result := ChangeFileExt(ParamStr(0), '.trend.ini');
end;

procedure TfrmTrendConfig.SetInfo(const AMsg: string);
begin
  lblInfo.Caption := AMsg;
end;

procedure TfrmTrendConfig.ScanTags(AList: TStrings);
var
  i: Integer;
  c: TComponent;
begin
  AList.Clear;
  if (FViewer = nil) or (FViewer.Owner = nil) then Exit;
  for i := 0 to FViewer.Owner.ComponentCount - 1 do
  begin
    c := FViewer.Owner.Components[i];
    if c is TPLCNumber then
      AList.Add(c.Name);
  end;
end;

function TfrmTrendConfig.FindTagByName(const AName: string): TPLCNumber;
var
  i: Integer;
  c: TComponent;
begin
  Result := nil;
  if (FViewer = nil) or (FViewer.Owner = nil) then Exit;
  for i := 0 to FViewer.Owner.ComponentCount - 1 do
  begin
    c := FViewer.Owner.Components[i];
    if SameText(c.Name, AName) and (c is TPLCNumber) then
      Exit(TPLCNumber(c));
  end;
end;

function TfrmTrendConfig.AddOneTag(const AName: string): Boolean;
var
  i: Integer;
  aTag: TPLCNumber;
  c: THMITrendCurve;
begin
  Result := False;
  if (FViewer = nil) or (AName = '') then Exit;
  // Do not add the same tag twice.
  for i := 0 to FViewer.Curves.Count - 1 do
    if SameText(FViewer.Curves.Items[i].TagName, AName) then Exit;
  aTag := FindTagByName(AName);
  if aTag = nil then Exit;
  c := FViewer.AddTag(aTag, AName);
  // Curves added from the dialog show their points by default, so they need not be ticked one by one.
  c.ShowPoints := True;
  c.PointSize := 4;
  Result := True;
end;

procedure TfrmTrendConfig.RefreshCurves;
var
  i, keep: Integer;
begin
  keep := lstCurves.ItemIndex;
  lstCurves.Clear;
  if FViewer = nil then Exit;
  for i := 0 to FViewer.Curves.Count - 1 do
    lstCurves.Items.Add(FViewer.Curves.Items[i].DisplayName);
  if (keep >= 0) and (keep < lstCurves.Count) then
    lstCurves.ItemIndex := keep
  else if lstCurves.Count > 0 then
    lstCurves.ItemIndex := 0;
end;

function TfrmTrendConfig.SelectedCurve: THMITrendCurve;
var
  idx: Integer;
begin
  Result := nil;
  if FViewer = nil then Exit;
  idx := lstCurves.ItemIndex;
  if (idx < 0) or (idx >= FViewer.Curves.Count) then Exit;
  Result := FViewer.Curves.Items[idx];
end;

procedure TfrmTrendConfig.UpdateColorPreviews;
var
  c: THMITrendCurve;
begin
  c := SelectedCurve;
  if c = nil then Exit;
  pnlLineColor.Color := c.Color;
  if c.PointColor = clDefault then
    pnlPointColor.Color := c.Color
  else
    pnlPointColor.Color := c.PointColor;
end;

procedure TfrmTrendConfig.ShowCurveProps;
var
  i: Integer;
  c: THMITrendCurve;
begin
  c := SelectedCurve;
  if c = nil then Exit;
  FLoading := True;
  try
    edCaption.Text := c.Caption;
    cbColor.ItemIndex := -1;
    for i := 0 to High(ColorValues) do
      if ColorValues[i] = c.Color then
      begin
        cbColor.ItemIndex := i;
        Break;
      end;
    cbLineStyle.ItemIndex := 0;
    for i := 0 to High(StyleValues) do
      if StyleValues[i] = c.LineStyle then
      begin
        cbLineStyle.ItemIndex := i;
        Break;
      end;
    edLineWidth.Text := IntToStr(c.LineWidth);
    chkShowPoints.Checked := c.ShowPoints;
    cbPointStyle.ItemIndex := 0;
    for i := 0 to High(PointStyleValues) do
      if PointStyleValues[i] = c.PointStyle then
      begin
        cbPointStyle.ItemIndex := i;
        Break;
      end;
    edPointSize.Text := IntToStr(c.PointSize);
    chkUseRightAxis.Checked := c.UseRightAxis;
    chkVisible.Checked := c.Visible;
    UpdateColorPreviews;
  finally
    FLoading := False;
  end;
end;

procedure TfrmTrendConfig.BtnAddClick(Sender: TObject);
var
  i, added: Integer;
begin
  added := 0;
  for i := 0 to lstAvailable.Count - 1 do
    if lstAvailable.Selected[i] then
      if AddOneTag(lstAvailable.Items[i]) then Inc(added);
  RefreshCurves;
  ShowCurveProps;
  if FViewer <> nil then FViewer.Invalidate;
  SetInfo(Format('%d curve(s) added.', [added]));
end;

procedure TfrmTrendConfig.BtnAddAllClick(Sender: TObject);
var
  i, added: Integer;
begin
  added := 0;
  for i := 0 to lstAvailable.Count - 1 do
    if AddOneTag(lstAvailable.Items[i]) then Inc(added);
  RefreshCurves;
  ShowCurveProps;
  if FViewer <> nil then FViewer.Invalidate;
  SetInfo(Format('%d curve(s) added (duplicate tags skipped).', [added]));
end;

procedure TfrmTrendConfig.BtnRemoveClick(Sender: TObject);
var
  idx: Integer;
begin
  idx := lstCurves.ItemIndex;
  if (idx < 0) or (FViewer = nil) then Exit;
  FViewer.RemoveTag(idx);
  RefreshCurves;
  ShowCurveProps;
  SetInfo('Selected curves removed.');
end;

procedure TfrmTrendConfig.BtnRemoveAllClick(Sender: TObject);
begin
  if FViewer = nil then Exit;
  if FViewer.Curves.Count = 0 then Exit;
  if MessageDlg('Remove all curves?', mtConfirmation, [mbYes, mbNo], 0) <> mrYes then Exit;
  FViewer.RemoveAllTags;
  RefreshCurves;
  SetInfo('All curves removed.');
end;

procedure TfrmTrendConfig.AvailableClick(Sender: TObject);
var
  i, idx: Integer;
  tagName: string;
begin
  if (FViewer = nil) or (lstAvailable.ItemIndex < 0) then Exit;
  tagName := lstAvailable.Items[lstAvailable.ItemIndex];
  idx := -1;
  for i := 0 to FViewer.Curves.Count - 1 do
    if SameText(FViewer.Curves.Items[i].TagName, tagName) then
    begin
      idx := i;
      Break;
    end;
  if idx < 0 then
  begin
    SetInfo('Tag ' + tagName + ' has no curve yet; click "Add selected >>" to add it.');
    Exit;
  end;
  if lstCurves.ItemIndex <> idx then
    lstCurves.ItemIndex := idx;
  ShowCurveProps;
  SetInfo('Linked selection: ' + FViewer.Curves.Items[idx].DisplayName);
end;

procedure TfrmTrendConfig.CurvesClick(Sender: TObject);
begin
  ShowCurveProps;
end;

procedure TfrmTrendConfig.CaptionChange(Sender: TObject);
var
  c: THMITrendCurve;
  idx: Integer;
begin
  if FLoading then Exit;
  c := SelectedCurve;
  if c = nil then Exit;
  c.Caption := edCaption.Text;
  idx := lstCurves.ItemIndex;
  lstCurves.Items[idx] := c.DisplayName;
  if FViewer <> nil then FViewer.Invalidate;
end;

procedure TfrmTrendConfig.ColorChange(Sender: TObject);
var
  c: THMITrendCurve;
begin
  if FLoading then Exit;
  c := SelectedCurve;
  if c = nil then Exit;
  if (cbColor.ItemIndex >= 0) and (cbColor.ItemIndex <= High(ColorValues)) then
  begin
    c.Color := ColorValues[cbColor.ItemIndex];
    UpdateColorPreviews;
    if FViewer <> nil then FViewer.Invalidate;
  end;
end;

procedure TfrmTrendConfig.BtnCustomColorClick(Sender: TObject);
var
  c: THMITrendCurve;
  dlg: TColorDialog;
begin
  c := SelectedCurve;
  if c = nil then Exit;
  dlg := TColorDialog.Create(Self);
  try
    dlg.Color := c.Color;
    if dlg.Execute then
    begin
      c.Color := dlg.Color;
      ShowCurveProps;
      if FViewer <> nil then FViewer.Invalidate;
      SetInfo('Custom color set; use "Apply this style to all curves" to copy it to every curve.');
    end;
  finally
    dlg.Free;
  end;
end;

procedure TfrmTrendConfig.LineStyleChange(Sender: TObject);
var
  c: THMITrendCurve;
begin
  if FLoading then Exit;
  c := SelectedCurve;
  if c = nil then Exit;
  if (cbLineStyle.ItemIndex >= 0) and
     (cbLineStyle.ItemIndex <= High(StyleValues)) then
    c.LineStyle := StyleValues[cbLineStyle.ItemIndex];
end;

procedure TfrmTrendConfig.LineWidthChange(Sender: TObject);
var
  c: THMITrendCurve;
  w: Integer;
begin
  if FLoading then Exit;
  c := SelectedCurve;
  if c = nil then Exit;
  w := StrToIntDef(edLineWidth.Text, 2);
  if w < 1 then w := 1;
  if w > 20 then w := 20;
  c.LineWidth := w;
end;

procedure TfrmTrendConfig.ShowPointsChange(Sender: TObject);
var
  c: THMITrendCurve;
begin
  if FLoading then Exit;
  c := SelectedCurve;
  if c = nil then Exit;
  c.ShowPoints := chkShowPoints.Checked;
end;

procedure TfrmTrendConfig.PointStyleChange(Sender: TObject);
var
  c: THMITrendCurve;
begin
  if FLoading then Exit;
  c := SelectedCurve;
  if c = nil then Exit;
  if (cbPointStyle.ItemIndex >= 0) and
     (cbPointStyle.ItemIndex <= High(PointStyleValues)) then
    c.PointStyle := PointStyleValues[cbPointStyle.ItemIndex];
end;

procedure TfrmTrendConfig.PointSizeChange(Sender: TObject);
var
  c: THMITrendCurve;
  n: Integer;
begin
  if FLoading then Exit;
  c := SelectedCurve;
  if c = nil then Exit;
  n := StrToIntDef(edPointSize.Text, 4);
  if n < 1 then n := 1;
  if n > 50 then n := 50;
  c.PointSize := n;
end;

procedure TfrmTrendConfig.BtnPointColorClick(Sender: TObject);
var
  c: THMITrendCurve;
  dlg: TColorDialog;
begin
  c := SelectedCurve;
  if c = nil then Exit;
  dlg := TColorDialog.Create(Self);
  try
    if c.PointColor = clDefault then dlg.Color := c.Color else dlg.Color := c.PointColor;
    if dlg.Execute then
    begin
      c.PointColor := dlg.Color;
      UpdateColorPreviews;
      if FViewer <> nil then FViewer.Invalidate;
    end;
  finally
    dlg.Free;
  end;
end;

procedure TfrmTrendConfig.BtnPointFollowClick(Sender: TObject);
var
  c: THMITrendCurve;
begin
  c := SelectedCurve;
  if c = nil then Exit;
  c.PointColor := clDefault;
  UpdateColorPreviews;
end;

procedure TfrmTrendConfig.UseRightAxisChange(Sender: TObject);
var
  c: THMITrendCurve;
begin
  if FLoading then Exit;
  c := SelectedCurve;
  if c = nil then Exit;
  c.UseRightAxis := chkUseRightAxis.Checked;
end;

procedure TfrmTrendConfig.VisibleChange(Sender: TObject);
var
  c: THMITrendCurve;
begin
  if FLoading then Exit;
  c := SelectedCurve;
  if c = nil then Exit;
  c.Visible := chkVisible.Checked;
  if FViewer <> nil then FViewer.Invalidate;
end;

procedure TfrmTrendConfig.ShowAxisProps;
begin
  if FViewer = nil then Exit;
  FLoading := True;
  try
    chkAutoAxis.Checked := FViewer.AutoAxis;
    edAxisMin.Text := FormatFloat('0.##', FViewer.AxisMin);
    edAxisMax.Text := FormatFloat('0.##', FViewer.AxisMax);
    edAxisStep.Text := FormatFloat('0.####', FViewer.AxisStep);
    edAxisDecimals.Text := IntToStr(FViewer.AxisDecimals);
    edAxisMin.Enabled := not FViewer.AutoAxis;
    edAxisMax.Enabled := not FViewer.AutoAxis;
  finally
    FLoading := False;
  end;
end;

procedure TfrmTrendConfig.AutoAxisChange(Sender: TObject);
begin
  if FLoading or (FViewer = nil) then Exit;
  FViewer.AutoAxis := chkAutoAxis.Checked;
  edAxisMin.Enabled := not chkAutoAxis.Checked;
  edAxisMax.Enabled := not chkAutoAxis.Checked;
  FViewer.Invalidate;
  if chkAutoAxis.Checked then
    SetInfo('Y axis back to auto-scale, following the actual range of the data.')
  else
    SetInfo('Y axis fixed to ' + edAxisMin.Text + ' ~ ' + edAxisMax.Text + ' (maximum must be greater than minimum).');
end;

procedure TfrmTrendConfig.AxisMinChange(Sender: TObject);
begin
  if FLoading or (FViewer = nil) then Exit;
  FViewer.AxisMin := StrToFloatDef(edAxisMin.Text, FViewer.AxisMin);
  FViewer.Invalidate;
  if FViewer.AxisMax <= FViewer.AxisMin then
    SetInfo('Maximum must be greater than minimum: Y axis reverted to auto-scale.');
end;

procedure TfrmTrendConfig.AxisMaxChange(Sender: TObject);
begin
  if FLoading or (FViewer = nil) then Exit;
  FViewer.AxisMax := StrToFloatDef(edAxisMax.Text, FViewer.AxisMax);
  FViewer.Invalidate;
  if FViewer.AxisMax <= FViewer.AxisMin then
    SetInfo('Maximum must be greater than minimum: Y axis reverted to auto-scale.');
end;

procedure TfrmTrendConfig.AxisStepChange(Sender: TObject);
begin
  if FLoading or (FViewer = nil) then Exit;
  FViewer.AxisStep := StrToFloatDef(edAxisStep.Text, FViewer.AxisStep);
  FViewer.Invalidate;
  if FViewer.AxisStep > 0 then
    SetInfo('Y-axis tick step = ' + FormatFloat('0.####', FViewer.AxisStep) + ' (0=auto).')
  else
    SetInfo('Y-axis tick step back to auto.');
end;

procedure TfrmTrendConfig.AxisDecimalsChange(Sender: TObject);
begin
  if FLoading or (FViewer = nil) then Exit;
  FViewer.AxisDecimals := StrToIntDef(edAxisDecimals.Text, FViewer.AxisDecimals);
  FViewer.Invalidate;
  if FViewer.AxisDecimals >= 0 then
    SetInfo('Y-axis tick labels keep ' + IntToStr(FViewer.AxisDecimals) + ' decimal(s) (-1=auto).')
  else
    SetInfo('Y-axis tick decimals back to auto.');
end;

procedure TfrmTrendConfig.BtnHistoryRecentClick(Sender: TObject);
var
  minutes: Integer;
begin
  minutes := TButton(Sender).Tag;
  edHistStart.Text := FormatDateTime('yyyy-mm-dd hh:nn:ss', Now - minutes / 1440);
  edHistEnd.Text := FormatDateTime('yyyy-mm-dd hh:nn:ss', Now);
end;

procedure TfrmTrendConfig.BtnHistoryQueryClick(Sender: TObject);
var
  t0, t1: TDateTime;
begin
  if FViewer = nil then Exit;
  t0 := StrToDateTimeDef(edHistStart.Text, Now - 1 / 24);
  t1 := StrToDateTimeDef(edHistEnd.Text, Now);
  if t1 <= t0 then
  begin
    SetInfo('History query failed: end time must be after start time.');
    Exit;
  end;
  FViewer.ZoomTo(t0, t1);
  SetInfo(Format('History queried: %s ~ %s (X axis auto-scaled to the recorded time span)',
    [FormatDateTime('mm-dd hh:nn:ss', t0), FormatDateTime('mm-dd hh:nn:ss', t1)]));
end;

procedure TfrmTrendConfig.BtnApplyAllClick(Sender: TObject);
var
  i: Integer;
  src, dst: THMITrendCurve;
begin
  if FViewer = nil then Exit;
  src := SelectedCurve;
  if src = nil then
  begin
    SetInfo('Select a curve to use as the style template first.');
    Exit;
  end;
  for i := 0 to FViewer.Curves.Count - 1 do
  begin
    dst := FViewer.Curves.Items[i];
    if dst = src then Continue;
    // Copy only the style: name, tag, visibility and axis binding stay unchanged.
    dst.Color := src.Color;
    dst.LineStyle := src.LineStyle;
    dst.LineWidth := src.LineWidth;
    dst.ShowPoints := src.ShowPoints;
    dst.PointStyle := src.PointStyle;
    dst.PointSize := src.PointSize;
    dst.PointColor := src.PointColor;
  end;
  FViewer.Invalidate;
  SetInfo(Format('Style of "%s" applied to all %d curves.',
    [src.DisplayName, FViewer.Curves.Count]));
end;

procedure TfrmTrendConfig.BtnSaveClick(Sender: TObject);
begin
  if FViewer = nil then Exit;
  try
    FViewer.SaveConfig(DefaultConfigFile);
    SetInfo('Curve configuration saved to: ' + DefaultConfigFile);
  except
    on E: Exception do SetInfo('Save failed: ' + E.Message + ' (try "Save as..." to another folder)');
  end;
end;

procedure TfrmTrendConfig.BtnSaveAsClick(Sender: TObject);
var
  dlg: TSaveDialog;
begin
  if FViewer = nil then Exit;
  dlg := TSaveDialog.Create(Self);
  try
    dlg.Filter := 'Trend configuration (*.ini)|*.ini|All files (*.*)|*.*';
    dlg.DefaultExt := 'ini';
    dlg.FileName := DefaultConfigFile;
    if dlg.Execute then
    begin
      try
        FViewer.SaveConfig(dlg.FileName);
        SetInfo('Saved as: ' + dlg.FileName);
      except
        on E: Exception do SetInfo('Save as failed: ' + E.Message);
      end;
    end;
  finally
    dlg.Free;
  end;
end;

procedure TfrmTrendConfig.BtnLoadClick(Sender: TObject);
begin
  if FViewer = nil then Exit;
  try
    FViewer.LoadConfig(DefaultConfigFile);
    ScanTags(lstAvailable.Items);
    RefreshCurves;
    ShowCurveProps;
    ShowAxisProps;
    FViewer.RefreshData;
    SetInfo('Curve configuration loaded from ' + DefaultConfigFile + '.');
  except
    on E: Exception do SetInfo('Load failed: ' + E.Message);
  end;
end;

procedure TfrmTrendConfig.BtnOpenClick(Sender: TObject);
var
  dlg: TOpenDialog;
begin
  if FViewer = nil then Exit;
  dlg := TOpenDialog.Create(Self);
  try
    dlg.Filter := 'Trend configuration (*.ini)|*.ini|All files (*.*)|*.*';
    dlg.FileName := DefaultConfigFile;
    if dlg.Execute then
    begin
      try
        FViewer.LoadConfig(dlg.FileName);
        ScanTags(lstAvailable.Items);
        RefreshCurves;
        ShowCurveProps;
        ShowAxisProps;
        FViewer.RefreshData;
        SetInfo('Curve configuration loaded from ' + dlg.FileName + '.');
      except
        on E: Exception do SetInfo('Load failed: ' + E.Message);
      end;
    end;
  finally
    dlg.Free;
  end;
end;

procedure TfrmTrendConfig.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

procedure ShowTrendConfigDialog(AViewer: TComponent);
var
  frm: TfrmTrendConfig;
begin
  if not (AViewer is THMITrendViewer) then Exit;
  frm := TfrmTrendConfig.Create(nil);
  try
    frm.BuildUI;
    frm.FViewer := THMITrendViewer(AViewer);
    frm.InitViewer;
    frm.ShowModal;
  finally
    frm.Free;
  end;
end;

end.
