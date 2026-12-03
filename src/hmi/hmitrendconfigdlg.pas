{:
  @abstract(Runtime configuration dialog for THMITrendViewer.)

  Lets the user add/remove trend curves and edit every curve style property
  (caption, color, line style/width, markers, point color, right axis,
  visibility) in a window instead of writing code. Configurations can be saved
  to / loaded from an INI file, so the setup survives an application restart.

  Chinese notes:
  - 运行时扫描窗体上已创建的 TPLCNumber 标签，可多选批量加入趋势控件。
  - 颜色支持系统标准色下拉 + TColorDialog 自定义任意颜色。
  - 「应用到全部曲线」把当前曲线的样式一次套到所有曲线，曲线多时不用逐条设。
  - 窗口底部可设置 Y 轴范围：自动缩放 / 固定 AxisMin~AxisMax，随 INI 一起保存。
  - 保存/加载 INI 后可删除 FormCreate 里 AddTag 之类的代码。
  - 界面由 BuildUI 建控件、InitViewer 填数据，均在 FViewer 赋值后显式调用，
    避免 CreateNew 的 OnCreate 触发过早导致列表为空。

  TEST STAGE / 测试阶段（2026-12-01）：
  本单元为实验性快照，仅用于功能测试，请勿用于生产环境。
  对应 git 标签 trendviewer-test-stage；详见《PascalSCADA 中文使用手册》第 33 章。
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
    '蓝', '红', '绿', '黄', '紫', '青', '品红', '亮绿',
    '天蓝', '深蓝', '橄榄', '栗色', '灰', '银灰', '白', '黑');
  ColorValues: array[0..15] of TColor = (
    clBlue, clRed, clGreen, clYellow, clPurple, clTeal, clFuchsia, clLime,
    clAqua, clNavy, clOlive, clMaroon, clGray, clSilver, clWhite, clBlack);
  StyleNames: array[0..3] of string = ('实线', '虚线', '点线', '点划线');
  StyleValues: array[0..3] of TPenStyle = (psSolid, psDash, psDot, psDashDot);
  PointStyleNames: array[0..7] of string = (
    '圆点', '方块', '菱形', '三角', '十字', '斜十字', '星形', '竖条');
  PointStyleValues: array[0..7] of TSeriesPointerStyle = (
    psCircle, psRectangle, psDiamond, psTriangle,
    psCross, psDiagCross, psStar, psVertBar);

constructor TfrmTrendConfig.Create(AOwner: TComponent);
begin
  inherited CreateNew(AOwner);
  Caption := '趋势曲线组态 — 添加曲线 / 设置颜色与样式 / 保存配置';
  Width := 900;
  Height := 670;
  Position := poScreenCenter;
  BorderStyle := bsSizeable;
  // 界面由 ShowTrendConfigDialog 显式调用 BuildUI 创建：OnCreate 的触发
  // 时机不可控，可能早于 FViewer 赋值，导致列表读不到数据。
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
  NewLabel(Self, 16, 12, 270, '① 窗体上可用的数值标签（可按 Ctrl/Shift 多选）');
  NewLabel(Self, 320, 12, 250, '② 已添加的曲线（点选后改右侧属性）');
  NewLabel(Self, 590, 12, 290, '③ 曲线属性');

  lstAvailable := TListBox.Create(Self);
  lstAvailable.Parent := Self;
  lstAvailable.SetBounds(16, 36, 270, 330);
  lstAvailable.MultiSelect := True;
  lstAvailable.OnClick := @AvailableClick;

  lstCurves := TListBox.Create(Self);
  lstCurves.Parent := Self;
  lstCurves.SetBounds(320, 36, 250, 330);
  lstCurves.OnClick := @CurvesClick;

  btnAdd := NewButton(Self, 16, 376, 130, 28, '添加选中 >>', @BtnAddClick);
  btnAddAll := NewButton(Self, 156, 376, 130, 28, '全部添加 >>', @BtnAddAllClick);
  btnRemove := NewButton(Self, 320, 376, 120, 28, '<< 删除', @BtnRemoveClick);
  btnRemoveAll := NewButton(Self, 450, 376, 120, 28, '清空曲线', @BtnRemoveAllClick);

  grpProps := TGroupBox.Create(Self);
  grpProps.Parent := Self;
  grpProps.SetBounds(590, 30, 290, 420);
  grpProps.Caption := '选中曲线的样式';

  NewLabel(grpProps, 12, 22, 260, '曲线名称（显示在图例上）');
  edCaption := TEdit.Create(Self);
  edCaption.Parent := grpProps;
  edCaption.SetBounds(12, 42, 260, 24);
  edCaption.OnChange := @CaptionChange;

  NewLabel(grpProps, 12, 72, 200, '线条颜色');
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
    '自定义颜色…', @BtnCustomColorClick);

  NewLabel(grpProps, 12, 124, 120, '线型');
  NewLabel(grpProps, 152, 124, 120, '线宽 (1-20)');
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
  chkShowPoints.Caption := '显示数据点（点标记）';
  chkShowPoints.OnClick := @ShowPointsChange;

  NewLabel(grpProps, 12, 202, 120, '点形状');
  NewLabel(grpProps, 152, 202, 120, '点大小 (1-50)');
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

  NewLabel(grpProps, 12, 250, 200, '点颜色');
  btnPointColor := NewButton(grpProps, 12, 270, 100, 26,
    '自定义…', @BtnPointColorClick);
  btnPointFollow := NewButton(grpProps, 118, 270, 90, 26,
    '跟随曲线', @BtnPointFollowClick);
  pnlPointColor := TPanel.Create(Self);
  pnlPointColor.Parent := grpProps;
  pnlPointColor.SetBounds(214, 270, 24, 26);
  pnlPointColor.BevelOuter := bvNone;
  pnlPointColor.Color := clBlue;
  pnlPointColor.Caption := '';

  chkUseRightAxis := TCheckBox.Create(Self);
  chkUseRightAxis.Parent := grpProps;
  chkUseRightAxis.SetBounds(12, 302, 130, 22);
  chkUseRightAxis.Caption := '使用右轴';
  chkUseRightAxis.OnClick := @UseRightAxisChange;

  chkVisible := TCheckBox.Create(Self);
  chkVisible.Parent := grpProps;
  chkVisible.SetBounds(152, 302, 120, 22);
  chkVisible.Caption := '显示该曲线';
  chkVisible.OnClick := @VisibleChange;

  btnApplyAll := NewButton(grpProps, 12, 332, 266, 28,
    '把此曲线的样式应用到全部曲线', @BtnApplyAllClick);

  lblHint := TLabel.Create(Self);
  lblHint.Parent := grpProps;
  lblHint.SetBounds(12, 366, 266, 46);
  lblHint.AutoSize := False;
  lblHint.WordWrap := True;
  lblHint.Caption := '提示：改动立即生效；「应用到全部曲线」可一次设置所有曲线；保存配置后下次启动无需再写代码。';

  grpAxis := TGroupBox.Create(Self);
  grpAxis.Parent := Self;
  grpAxis.SetBounds(16, 412, 554, 168);
  grpAxis.Caption := '④ Y 轴数值范围与刻度分辨率（对所有曲线生效）';

  chkAutoAxis := TCheckBox.Create(Self);
  chkAutoAxis.Parent := grpAxis;
  chkAutoAxis.SetBounds(12, 22, 300, 22);
  chkAutoAxis.Caption := '自动缩放 Y 轴（跟随数据，默认）';
  chkAutoAxis.OnClick := @AutoAxisChange;

  NewLabel(grpAxis, 12, 48, 120, '最小值');
  edAxisMin := TEdit.Create(Self);
  edAxisMin.Parent := grpAxis;
  edAxisMin.SetBounds(12, 66, 120, 24);
  edAxisMin.OnChange := @AxisMinChange;

  NewLabel(grpAxis, 152, 48, 120, '最大值');
  edAxisMax := TEdit.Create(Self);
  edAxisMax.Parent := grpAxis;
  edAxisMax.SetBounds(152, 66, 120, 24);
  edAxisMax.OnChange := @AxisMaxChange;

  NewLabel(grpAxis, 12, 98, 120, '刻度间隔（0=自动）');
  edAxisStep := TEdit.Create(Self);
  edAxisStep.Parent := grpAxis;
  edAxisStep.SetBounds(12, 116, 120, 24);
  edAxisStep.OnChange := @AxisStepChange;

  NewLabel(grpAxis, 152, 98, 120, '小数位数（-1=自动）');
  edAxisDecimals := TEdit.Create(Self);
  edAxisDecimals.Parent := grpAxis;
  edAxisDecimals.SetBounds(152, 116, 120, 24);
  edAxisDecimals.OnChange := @AxisDecimalsChange;

  lblAxisNote := TLabel.Create(Self);
  lblAxisNote.Parent := grpAxis;
  lblAxisNote.SetBounds(290, 46, 250, 110);
  lblAxisNote.AutoSize := False;
  lblAxisNote.WordWrap := True;
  lblAxisNote.Caption := '范围：不勾选则自动缩放；最大值须大于最小值。' + sLineBreak +
    '刻度间隔：每格代表的数值，如 10、0.5、0.1；0=自动。' + sLineBreak +
    '小数位：刻度标签保留位数，如 2→12.34；-1=自动。' + sLineBreak +
    '左右 Y 轴同时生效，随 INI 保存。';

  grpHistory := TGroupBox.Create(Self);
  grpHistory.Parent := Self;
  grpHistory.SetBounds(590, 456, 290, 104);
  grpHistory.Caption := '⑤ 历史查询（归档时间范围）';

  NewLabel(grpHistory, 12, 12, 120, '开始时间');
  NewLabel(grpHistory, 152, 12, 120, '结束时间');
  edHistStart := TEdit.Create(Self);
  edHistStart.Parent := grpHistory;
  edHistStart.SetBounds(12, 30, 128, 22);
  edHistEnd := TEdit.Create(Self);
  edHistEnd.Parent := grpHistory;
  edHistEnd.SetBounds(152, 30, 126, 22);
  b := NewButton(grpHistory, 12, 56, 86, 22, '最近5分钟', @BtnHistoryRecentClick); b.Tag := 5;
  b := NewButton(grpHistory, 102, 56, 86, 22, '最近1小时', @BtnHistoryRecentClick); b.Tag := 60;
  NewButton(grpHistory, 192, 56, 86, 22, '查询 >>', @BtnHistoryQueryClick);

  btnSave := NewButton(Self, 16, 570, 130, 30, '保存配置', @BtnSaveClick);
  btnSaveAs := NewButton(Self, 156, 570, 120, 30, '另存为…', @BtnSaveAsClick);
  btnLoad := NewButton(Self, 286, 570, 130, 30, '加载配置', @BtnLoadClick);
  btnOpen := NewButton(Self, 426, 570, 110, 30, '打开…', @BtnOpenClick);
  btnClose := NewButton(Self, 760, 570, 120, 30, '关闭', @BtnCloseClick);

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
  SetInfo('默认配置文件：' + DefaultConfigFile + '；历史查询需先在归档组件里启用 Active。');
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
  // 不重复添加同一个标签。
  for i := 0 to FViewer.Curves.Count - 1 do
    if SameText(FViewer.Curves.Items[i].TagName, AName) then Exit;
  aTag := FindTagByName(AName);
  if aTag = nil then Exit;
  c := FViewer.AddTag(aTag, AName);
  // 对话框里添加的曲线默认就把点画出来，省得每条再手工勾选。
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
  SetInfo(Format('已添加 %d 条曲线。', [added]));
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
  SetInfo(Format('已添加 %d 条曲线（重复标签自动跳过）。', [added]));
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
  SetInfo('已删除选中的曲线。');
end;

procedure TfrmTrendConfig.BtnRemoveAllClick(Sender: TObject);
begin
  if FViewer = nil then Exit;
  if FViewer.Curves.Count = 0 then Exit;
  if MessageDlg('确定清空所有曲线？', mtConfirmation, [mbYes, mbNo], 0) <> mrYes then Exit;
  FViewer.RemoveAllTags;
  RefreshCurves;
  SetInfo('已清空所有曲线。');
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
    SetInfo('标签 ' + tagName + ' 还没有曲线，点「添加选中 >>」加入。');
    Exit;
  end;
  if lstCurves.ItemIndex <> idx then
    lstCurves.ItemIndex := idx;
  ShowCurveProps;
  SetInfo('已联动选中：' + FViewer.Curves.Items[idx].DisplayName);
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
      SetInfo('已设置自定义颜色，可用「应用到全部曲线」批量套用。');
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
    SetInfo('Y 轴已恢复自动缩放，会跟随数据的实际范围。')
  else
    SetInfo('Y 轴固定为 ' + edAxisMin.Text + ' ~ ' + edAxisMax.Text + '（最大必须大于最小）。');
end;

procedure TfrmTrendConfig.AxisMinChange(Sender: TObject);
begin
  if FLoading or (FViewer = nil) then Exit;
  FViewer.AxisMin := StrToFloatDef(edAxisMin.Text, FViewer.AxisMin);
  FViewer.Invalidate;
  if FViewer.AxisMax <= FViewer.AxisMin then
    SetInfo('最大值必须大于最小值：当前已退回自动缩放 Y 轴。');
end;

procedure TfrmTrendConfig.AxisMaxChange(Sender: TObject);
begin
  if FLoading or (FViewer = nil) then Exit;
  FViewer.AxisMax := StrToFloatDef(edAxisMax.Text, FViewer.AxisMax);
  FViewer.Invalidate;
  if FViewer.AxisMax <= FViewer.AxisMin then
    SetInfo('最大值必须大于最小值：当前已退回自动缩放 Y 轴。');
end;

procedure TfrmTrendConfig.AxisStepChange(Sender: TObject);
begin
  if FLoading or (FViewer = nil) then Exit;
  FViewer.AxisStep := StrToFloatDef(edAxisStep.Text, FViewer.AxisStep);
  FViewer.Invalidate;
  if FViewer.AxisStep > 0 then
    SetInfo('Y 轴刻度间隔 = ' + FormatFloat('0.####', FViewer.AxisStep) + '（0=自动）。')
  else
    SetInfo('Y 轴刻度间隔已恢复自动。');
end;

procedure TfrmTrendConfig.AxisDecimalsChange(Sender: TObject);
begin
  if FLoading or (FViewer = nil) then Exit;
  FViewer.AxisDecimals := StrToIntDef(edAxisDecimals.Text, FViewer.AxisDecimals);
  FViewer.Invalidate;
  if FViewer.AxisDecimals >= 0 then
    SetInfo('Y 轴刻度标签保留 ' + IntToStr(FViewer.AxisDecimals) + ' 位小数（-1=自动）。')
  else
    SetInfo('Y 轴刻度小数位已恢复自动。');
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
    SetInfo('历史查询失败：结束时间必须大于开始时间。');
    Exit;
  end;
  FViewer.ZoomTo(t0, t1);
  SetInfo(Format('已查询历史：%s ~ %s（X 轴自动缩放到实际记录时间段）',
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
    SetInfo('请先选中一条曲线作为样式模板。');
    Exit;
  end;
  for i := 0 to FViewer.Curves.Count - 1 do
  begin
    dst := FViewer.Curves.Items[i];
    if dst = src then Continue;
    // 只套样式，不改名称、标签、显示状态和坐标轴绑定。
    dst.Color := src.Color;
    dst.LineStyle := src.LineStyle;
    dst.LineWidth := src.LineWidth;
    dst.ShowPoints := src.ShowPoints;
    dst.PointStyle := src.PointStyle;
    dst.PointSize := src.PointSize;
    dst.PointColor := src.PointColor;
  end;
  FViewer.Invalidate;
  SetInfo(Format('已把「%s」的样式应用到全部 %d 条曲线。',
    [src.DisplayName, FViewer.Curves.Count]));
end;

procedure TfrmTrendConfig.BtnSaveClick(Sender: TObject);
begin
  if FViewer = nil then Exit;
  try
    FViewer.SaveConfig(DefaultConfigFile);
    SetInfo('已保存曲线配置到：' + DefaultConfigFile);
  except
    on E: Exception do SetInfo('保存失败：' + E.Message + '（可试试「另存为…」到别的目录）');
  end;
end;

procedure TfrmTrendConfig.BtnSaveAsClick(Sender: TObject);
var
  dlg: TSaveDialog;
begin
  if FViewer = nil then Exit;
  dlg := TSaveDialog.Create(Self);
  try
    dlg.Filter := '趋势配置 (*.ini)|*.ini|所有文件 (*.*)|*.*';
    dlg.DefaultExt := 'ini';
    dlg.FileName := DefaultConfigFile;
    if dlg.Execute then
    begin
      try
        FViewer.SaveConfig(dlg.FileName);
        SetInfo('已另存为：' + dlg.FileName);
      except
        on E: Exception do SetInfo('另存失败：' + E.Message);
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
    SetInfo('已从 ' + DefaultConfigFile + ' 加载曲线配置。');
  except
    on E: Exception do SetInfo('加载失败：' + E.Message);
  end;
end;

procedure TfrmTrendConfig.BtnOpenClick(Sender: TObject);
var
  dlg: TOpenDialog;
begin
  if FViewer = nil then Exit;
  dlg := TOpenDialog.Create(Self);
  try
    dlg.Filter := '趋势配置 (*.ini)|*.ini|所有文件 (*.*)|*.*';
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
        SetInfo('已从 ' + dlg.FileName + ' 加载曲线配置。');
      except
        on E: Exception do SetInfo('加载失败：' + E.Message);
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
