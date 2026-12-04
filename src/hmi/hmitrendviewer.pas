{:
  @abstract(WinCC-like trend curve viewer for PascalSCADA.)

  THMITrendViewer embeds a TAChart TChart and drives it from a per-curve
  point collection: every sample appends (Now, Value) to TListChartSource,
  and the bottom axis marks are bound to that same source, so each time
  label corresponds to a real sample. Curves are configured either at
  design time via the published Curves collection, at runtime via the
  configuration dialog, or in code with AddTag.

  SampleInterval (ms) controls acquisition; TimeRange (ms) controls how
  often the chart is redrawn and the collection is read; MaxPoints caps
  the collection with FIFO overwrite. Per-curve appearance is controlled by
  Color, LineStyle, LineWidth, ShowPoints, PointStyle, PointSize,
  PointColor, UseRightAxis and Visible. Configurations are saved to INI and
  can be restored at startup with AutoLoadConfig.

  Chinese notes:
  - 类似 WinCC 在线趋势控件的曲线查看器，采用「集合驱动」而非时间窗口刻度。
  - SampleInterval=采集周期(ms)，TimeRange=图表刷新周期(ms)，MaxPoints=集合点数上限。
  - X 轴刻度直接绑定曲线集合，每个标签对应一个真实采集点。
  - 曲线可在设计期 Curves 集合、运行时「组态」窗口或代码里配置。
  - 历史数据来自 THMITagArchive（SQLite 归档），支持导出 CSV、保存/重载 INI。

  TEST STAGE / 测试阶段（2026-12-01）：
  本单元为实验性快照，仅用于功能测试，请勿用于生产环境。
  对应 git 标签 trendviewer-test-stage；详见《PascalSCADA 中文使用手册》第 33 章。
}
unit hmitrendviewer;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, ExtCtrls, ComCtrls, StdCtrls, Buttons,
  Dialogs, Graphics, IniFiles, Math, DateUtils, DateTimePicker, ImgList, Types,
  TAGraph, TASeries, TASources, TAChartUtils, TACustomSource, TATextElements,
  TAChartAxis, TAChartAxisUtils, TATools, TATypes, PLCNumber, hmitagarchive;

type

  THMITrendMode = (tmLive, tmHistory);

  { THMITrendCurve - one curve in the viewer. }
  THMITrendCurve = class(TCollectionItem)
  private
    FTag: TPLCNumber;
    FTagName: string;
    FCaption: string;
    FColor: TColor;
    FLineStyle: TPenStyle;
    FLineWidth: Integer;
    FShowPoints: Boolean;
    FPointStyle: TSeriesPointerStyle;
    FPointSize: Integer;
    FPointColor: TColor;
    FUseRightAxis: Boolean;
    FVisible: Boolean;
    FSource: TListChartSource;
    FSeries: TLineSeries;
    procedure ApplyPointStyle;
    procedure SetCaption(const AValue: string);
    procedure SetColor(AValue: TColor);
    procedure SetLineStyle(AValue: TPenStyle);
    procedure SetLineWidth(AValue: Integer);
    procedure SetShowPoints(AValue: Boolean);
    procedure SetPointStyle(AValue: TSeriesPointerStyle);
    procedure SetPointSize(AValue: Integer);
    procedure SetPointColor(AValue: TColor);
    procedure SetUseRightAxis(AValue: Boolean);
    procedure SetVisible(AValue: Boolean);
    procedure SetTag(ATag: TPLCNumber);
  protected
    function GetDisplayName: string; override;
  public
    constructor Create(ACollection: TCollection); override;
    destructor Destroy; override;
    procedure Assign(ASource: TPersistent); override;
    procedure ClearPoints;
    procedure AddPoint(ATime: TDateTime; AValue: Double);
    property Source: TListChartSource read FSource;
    property Series: TLineSeries read FSeries;
  published
    property Tag: TPLCNumber read FTag write SetTag;
    property TagName: string read FTagName write FTagName;
    property Caption: string read FCaption write SetCaption;
    property Color: TColor read FColor write SetColor default clBlue;
    property LineStyle: TPenStyle read FLineStyle write SetLineStyle default psSolid;
    property LineWidth: Integer read FLineWidth write SetLineWidth default 2;
    property ShowPoints: Boolean read FShowPoints write SetShowPoints default False;
    property PointStyle: TSeriesPointerStyle read FPointStyle
      write SetPointStyle default psCircle;
    property PointSize: Integer read FPointSize
      write SetPointSize default 5;
    // clDefault = 跟随曲线颜色；指定其它颜色则点用独立颜色。
    property PointColor: TColor read FPointColor write SetPointColor;
    property UseRightAxis: Boolean read FUseRightAxis write SetUseRightAxis default False;
    // 只控制曲线是否显示，不影响数据继续采集。
    property Visible: Boolean read FVisible write SetVisible default True;
  end;

  { THMITrendCurves }
  THMITrendCurves = class(TCollection)
  private
    function GetItem(AIndex: Integer): THMITrendCurve;
    procedure SetItem(AIndex: Integer; AValue: THMITrendCurve);
  public
    constructor Create;
    function Add: THMITrendCurve;
    property Items[AIndex: Integer]: THMITrendCurve read GetItem write SetItem; default;
  end;

  { THMITrendViewer }
  THMITrendViewer = class(TCustomPanel)
  private
    FChart: TChart;
    // 历史模式交互工具集：滚轮缩放 / 左键框选放大 / 右键拖拽平移。
    // 工具由 FChart 拥有（Owner），析构时随图表一起释放。
    FChartTools: TChartToolset;
    FZoomDrag: TZoomDragTool;
    FZoomWheel: TZoomMouseWheelTool;
    FPanDrag: TPanDragTool;
    // 一次历史查询后的完整可视范围，供「还原整段」使用。
    FHistoryFullExtent: TDoubleRect;
    FToolbar: TToolBar;
    FToolImages: TImageList;  // 工具栏 16x16 图标（代码中绘制，无外部图片依赖）
    // 工具栏同一行右侧平铺的历史查询区：开始/结束时间 + 快捷区间 + 查询。
    // 放在主界面上，无需打开组态窗口即可查历史曲线。
    FHistoryBar: TPanel;
    FHistoryControls: TPanel;
    FHistoryStartPicker: TDateTimePicker;
    FHistoryEndPicker: TDateTimePicker;
    FShowHistoryBar: Boolean;
    FCurves: THMITrendCurves;
    FArchive: THMITagArchive;
    FMode: THMITrendMode;
    // TimeRange = 图表刷新周期（毫秒）：数据按 SampleInterval 采集入集合，
    // 图表每隔这么久才重绘一次并读取集合。
    FTimeRange: Integer;
    // 刷新判断按"采集点数"计数，而不是按"下次时刻"比较：
    // TTimer 的实际触发间隔有抖动，用绝对时刻比较偶尔会漏掉一次刷新，
    // 表现出来就是"隔一会儿左边空一档"。按点数计数与定时器抖动无关。
    FRefreshTicks: Integer;
    FTickCount: Integer;
    FMaxPoints: Integer;
    FHistoryStart: TDateTime;
    FHistoryEnd: TDateTime;
    FSampleInterval: LongWord;
    FShowToolbar: Boolean;
    FShowLegend: Boolean;
    FTimeFormat: string;
    FUpdateTimer: TTimer;
    FStatusLabel: TLabel;
    FConfigFile: string;
    FAutoLoadConfig: Boolean;
    FAxisMin: Double;
    FAxisMax: Double;
    FAutoAxis: Boolean;
    FAxisStep: Double;        // Y 轴刻度间隔，0=交给 TAChart 自动
    FAxisDecimals: Integer;   // Y 轴刻度标签小数位数，-1=自动
    FYMarkSource: TListChartSource;  // 固定步长时刻度点的来源
    procedure SetArchive(AValue: THMITagArchive);
    procedure ApplyTimeAxis;
    procedure BindTimeMarkSource;
    procedure TrimCurveToMaxPoints(ACurve: THMITrendCurve; AMaxPoints: Integer);
    procedure ApplyLiveRange(ANow: TDateTime);
    procedure UpdateRefreshTicks;
    procedure SetMode(AValue: THMITrendMode);
    procedure SetTimeRange(AValue: Integer);
    procedure SetMaxPoints(AValue: Integer);
    procedure SetSampleInterval(AValue: LongWord);
    procedure SetShowToolbar(AValue: Boolean);
    procedure SetShowLegend(AValue: Boolean);
    procedure SetTimeFormat(const AValue: string);
    procedure SetCurves(AValue: THMITrendCurves);
    procedure SetAxisMin(AValue: Double);
    procedure SetAxisMax(AValue: Double);
    procedure SetAutoAxis(AValue: Boolean);
    procedure SetAxisStep(AValue: Double);
    procedure SetAxisDecimals(AValue: Integer);
    procedure ApplyYAxisResolution;
    procedure TimerElapsed(Sender: TObject);
    procedure BuildToolImages;
    procedure BuildToolbar;
    procedure UpdateLive;
    procedure UpdateHistory;
    procedure RebuildSeries;
    procedure ApplyAxis;
    procedure ApplyCurveStyle(ACurve: THMITrendCurve);
    procedure ToolbarClick(Sender: TObject);
    procedure BuildHistoryBar;
    procedure HistoryRecentClick(Sender: TObject);
    procedure HistoryQueryClick(Sender: TObject);
    procedure SetShowHistoryBar(AValue: Boolean);
    procedure ChartMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    procedure ChartDblClick(Sender: TObject);
    procedure BuildChartTools;
    procedure ApplyInteractionMode;
    procedure ResetHistoryView;
    procedure GetMarkText(Sender: TObject; var AText: String; AMark: Double);
    function CurveByTagName(const AName: string): THMITrendCurve;
  protected
    procedure Loaded; override;
    procedure Resize; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    function AddTag(ATag: TPLCNumber; const ACaption: string = ''): THMITrendCurve;
    function AddTagByName(const ATagName, ACaption: string): THMITrendCurve;
    procedure RemoveTag(AIndex: Integer);
    procedure RemoveAllTags;
    procedure RefreshData;
    procedure ShowConfigDialog;
    procedure SaveConfig(const AFileName: string = '');
    procedure LoadConfig(const AFileName: string = '');
    procedure ExportCSV(const AFileName: string = '');
    procedure SetCurveColor(AIndex: Integer; AColor: TColor);
    procedure SetCurveVisible(AIndex: Integer; AVisible: Boolean);
    procedure ZoomTo(AStartTime, AEndTime: TDateTime);
    property Chart: TChart read FChart;
  published
    // 发布到对象检查器后，设计期可直接用 IDE 的集合编辑器增删曲线、
    // 逐条设置 Tag/颜色/点样式等，无需写任何代码，配置随窗体保存到 lfm。
    property Curves: THMITrendCurves read FCurves write SetCurves;
    property Archive: THMITagArchive read FArchive write SetArchive;
    property Mode: THMITrendMode read FMode write SetMode default tmLive;
    // 在线模式下图表的重绘周期（毫秒）：采集照常按 SampleInterval 进行，
    // 但图表每隔 TimeRange 毫秒才刷新一次并读取集合里的数据。
    // 例：SampleInterval=200、TimeRange=1000 → 每采 5 个点刷新一次。
    property TimeRange: Integer read FTimeRange write SetTimeRange default 5000;
    // 每条曲线的数据集合最多保留多少条记录，超出时丢弃最早的（循环覆盖）。
    property MaxPoints: Integer read FMaxPoints write SetMaxPoints default 3000;
    property HistoryStart: TDateTime read FHistoryStart write FHistoryStart;
    property HistoryEnd: TDateTime read FHistoryEnd write FHistoryEnd;
    property SampleInterval: LongWord read FSampleInterval write SetSampleInterval default 1000;
    property ShowToolbar: Boolean read FShowToolbar write SetShowToolbar default True;
    // 是否在工具栏同一行显示历史查询区（开始/结束时间 + 最近5分钟/1小时 + 查询）。
    property ShowHistoryBar: Boolean read FShowHistoryBar
      write SetShowHistoryBar default True;
    property ShowLegend: Boolean read FShowLegend write SetShowLegend default True;
    property TimeFormat: string read FTimeFormat write SetTimeFormat;
    property ConfigFile: string read FConfigFile write FConfigFile;
    // 勾上后窗体加载时自动从 INI 读取曲线配置（组态窗口里「保存配置」写的那份）。
    // 这样运行时连一行 AddTag 代码都不用写；INI 不存在时保持 lfm 里的曲线。
    property AutoLoadConfig: Boolean read FAutoLoadConfig
      write FAutoLoadConfig default False;
    // Y 轴数值范围。AutoAxis=True（默认）时 TAChart 自动跟随数据；
    // 设为 False 后才用 AxisMin(0)/AxisMax(100) 固定范围。
    // 上下限非法（Max <= Min）时自动退回自适应，避免 TAChart 把退化范围
    // 展开成 -1..1 卡死曲线。运行时也可以在「组态」窗口里改这三项。
    property AxisMin: Double read FAxisMin write SetAxisMin;
    property AxisMax: Double read FAxisMax write SetAxisMax;
    property AutoAxis: Boolean read FAutoAxis write SetAutoAxis default True;
    // Y 轴刻度「分辨率」：
    //  AxisStep    = 每格代表的数值（如 10、0.5、0.1）；0 表示交给 TAChart 自动取整齐步长。
    //  AxisDecimals= 刻度标签保留几位小数（如 2 → 12.34）；-1 表示自动。
    // 两者对所有左/右数值轴生效，运行时也可在「组态」窗口里改。
    property AxisStep: Double read FAxisStep write SetAxisStep;
    property AxisDecimals: Integer read FAxisDecimals write SetAxisDecimals default -1;
    property Align;
    property Anchors;
    property Color;
    property ParentColor;
    property Visible;
    property OnClick;
    property OnDblClick;
  end;

procedure Register;

implementation

uses
  hmitrendconfigdlg;

const
  { 工具栏图标：图形按 16x16 基准坐标描述，再统一缩放到实际边长。
    放大时重绘而不是拉伸位图，线条才不会发虚。 }
  TOOL_ICON_BASE = 16;
  TOOL_ICON_SIZE = 24;
  { 顶栏统一高度。工具栏图标、日期框、快捷按钮全部按此高度垂直居中，
    避免"图标偏上、输入框偏下"的错位。 }
  TOPBAR_HEIGHT = 38;

procedure Register;
begin
  RegisterComponents('PascalSCADA', [THMITrendViewer]);
end;

{ THMITrendCurve }

constructor THMITrendCurve.Create(ACollection: TCollection);
begin
  inherited Create(ACollection);
  FColor := clBlue;
  FLineStyle := psSolid;
  FLineWidth := 2;
  FShowPoints := False;
  FPointStyle := psCircle;
  FPointSize := 5;
  FPointColor := clDefault;
  FUseRightAxis := False;
  FVisible := True;
  FSource := TListChartSource.Create(nil);
  FSeries := nil;
end;

destructor THMITrendCurve.Destroy;
begin
  FreeAndNil(FSeries);
  FreeAndNil(FSource);
  inherited Destroy;
end;

procedure THMITrendCurve.Assign(ASource: TPersistent);
begin
  if ASource is THMITrendCurve then
  begin
    FTag := THMITrendCurve(ASource).FTag;
    FTagName := THMITrendCurve(ASource).FTagName;
    FCaption := THMITrendCurve(ASource).FCaption;
    FColor := THMITrendCurve(ASource).FColor;
    FLineStyle := THMITrendCurve(ASource).FLineStyle;
    FLineWidth := THMITrendCurve(ASource).FLineWidth;
    FShowPoints := THMITrendCurve(ASource).FShowPoints;
    FPointStyle := THMITrendCurve(ASource).FPointStyle;
    FPointSize := THMITrendCurve(ASource).FPointSize;
    FPointColor := THMITrendCurve(ASource).FPointColor;
    FUseRightAxis := THMITrendCurve(ASource).FUseRightAxis;
    FVisible := THMITrendCurve(ASource).FVisible;
  end
  else
    inherited Assign(ASource);
end;

function THMITrendCurve.GetDisplayName: string;
begin
  if FCaption <> '' then Result := FCaption
  else if FTagName <> '' then Result := FTagName
  else Result := inherited GetDisplayName;
end;

procedure THMITrendCurve.ClearPoints;
begin
  if Assigned(FSource) then FSource.Clear;
end;

procedure THMITrendCurve.AddPoint(ATime: TDateTime; AValue: Double);
begin
  if Assigned(FSource) then FSource.Add(ATime, AValue);
end;

procedure THMITrendCurve.SetCaption(const AValue: string);
begin
  if FCaption = AValue then Exit;
  FCaption := AValue;
  if Assigned(FSeries) then FSeries.Title := FCaption;
  Changed(False);
end;

procedure THMITrendCurve.SetColor(AValue: TColor);
begin
  if FColor = AValue then Exit;
  FColor := AValue;
  if Assigned(FSeries) then
  begin
    FSeries.SeriesColor := FColor;
    // 点默认跟随曲线色，改曲线色时同步刷新点标记。
    ApplyPointStyle;
  end;
  Changed(False);
end;

procedure THMITrendCurve.SetLineStyle(AValue: TPenStyle);
begin
  if FLineStyle = AValue then Exit;
  FLineStyle := AValue;
  if Assigned(FSeries) then FSeries.LinePen.Style := FLineStyle;
  Changed(False);
end;

procedure THMITrendCurve.SetLineWidth(AValue: Integer);
begin
  if FLineWidth = AValue then Exit;
  FLineWidth := AValue;
  if Assigned(FSeries) then FSeries.LinePen.Width := FLineWidth;
  Changed(False);
end;

procedure THMITrendCurve.SetShowPoints(AValue: Boolean);
begin
  if FShowPoints = AValue then Exit;
  FShowPoints := AValue;
  if Assigned(FSeries) then
  begin
    FSeries.ShowPoints := FShowPoints;
    // 首次打开点标记时也要把形状/大小/颜色应用上去，
    // 否则 TAChart 默认的 4px 小方块几乎看不见。
    ApplyPointStyle;
  end;
  Changed(False);
end;

procedure THMITrendCurve.SetPointStyle(AValue: TSeriesPointerStyle);
begin
  if FPointStyle = AValue then Exit;
  FPointStyle := AValue;
  ApplyPointStyle;
  Changed(False);
end;

procedure THMITrendCurve.SetPointSize(AValue: Integer);
begin
  if AValue < 1 then AValue := 1;
  if AValue > 50 then AValue := 50;
  if FPointSize = AValue then Exit;
  FPointSize := AValue;
  ApplyPointStyle;
  Changed(False);
end;

procedure THMITrendCurve.SetPointColor(AValue: TColor);
begin
  if FPointColor = AValue then Exit;
  FPointColor := AValue;
  ApplyPointStyle;
  Changed(False);
end;

procedure THMITrendCurve.ApplyPointStyle;
var
  p: TSeriesPointer;
begin
  if not Assigned(FSeries) then Exit;
  p := FSeries.Pointer;
  p.Style := FPointStyle;
  // HorizSize/VertSize 是半径，5 表示直径约 10px 的点。
  p.HorizSize := FPointSize;
  p.VertSize := FPointSize;
  p.Brush.Style := bsSolid;
  p.Pen.Width := 1;
  if FPointColor = clDefault then
  begin
    // 跟随曲线颜色：ocBrush/ocPen 让 TAChart 用 series color 覆盖画刷
    // 和画笔，圆点带同色边框，不会被 2px 连线盖住。
    p.OverrideColor := [ocBrush, ocPen];
    p.Brush.Color := FColor;
    p.Pen.Color := FColor;
  end
  else
  begin
    p.OverrideColor := [];
    p.Brush.Color := FPointColor;
    p.Pen.Color := FPointColor;
  end;
end;

procedure THMITrendCurve.SetVisible(AValue: Boolean);
begin
  if FVisible = AValue then Exit;
  FVisible := AValue;
  if Assigned(FSeries) then FSeries.Active := FVisible;
  Changed(False);
end;

procedure THMITrendCurve.SetUseRightAxis(AValue: Boolean);
begin
  if FUseRightAxis = AValue then Exit;
  FUseRightAxis := AValue;
  if Assigned(FSeries) then
    if FUseRightAxis then FSeries.AxisIndexY := 1 else FSeries.AxisIndexY := 0;
  Changed(False);
end;

procedure THMITrendCurve.SetTag(ATag: TPLCNumber);
begin
  if FTag = ATag then Exit;
  FTag := ATag;
  if Assigned(FTag) and (FTagName = '') then FTagName := FTag.Name;
  Changed(False);
end;

{ THMITrendCurves }

constructor THMITrendCurves.Create;
begin
  inherited Create(THMITrendCurve);
end;

function THMITrendCurves.Add: THMITrendCurve;
begin
  Result := THMITrendCurve(inherited Add);
end;

function THMITrendCurves.GetItem(AIndex: Integer): THMITrendCurve;
begin
  Result := THMITrendCurve(inherited Items[AIndex]);
end;

procedure THMITrendCurves.SetItem(AIndex: Integer; AValue: THMITrendCurve);
begin
  inherited Items[AIndex] := AValue;
end;

{ THMITrendViewer }

constructor THMITrendViewer.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  Width := 640;
  Height := 360;
  Caption := '';
  BevelOuter := bvNone;

  FCurves := THMITrendCurves.Create;
  FMode := tmLive;
  FTimeRange := 5000;       // 图表刷新周期：默认 5000 毫秒（5 秒）重绘一次
  FMaxPoints := 3000;       // 每条曲线集合最多保留 3000 条记录
  FSampleInterval := 1000;
  UpdateRefreshTicks;       // 刷新周期换算成"每采集几个点刷新一次"
  FTickCount := 0;
  FShowToolbar := True;
  FShowLegend := True;
  FTimeFormat := 'hh:nn:ss';
  FAutoAxis := True;
  // 固定 Y 轴时使用的默认上下限。必须给一个合法区间：若两个字段都留 0，
  // 用户只把 AutoAxis 设为 False 而不填上下限，TAChart 会把 Min=Max=0 的
  // 退化范围按 DEFAULT_WIDTH=2 展开成 -1..1（见 tagraph.pas GetFullExtent），
  // 看起来就像"最大只能到 ±1"。
  FAxisMin := 0;
  FAxisMax := 100;
  FAxisStep := 0;        // 0 = 自动刻度
  FAxisDecimals := -1;   // -1 = TAChart 自动小数位
  // 历史查询区间与刷新周期无关，默认最近 1 小时。
  FHistoryStart := Now - 1 / 24;
  FHistoryEnd := Now;

  FChart := TChart.Create(Self);
  FChart.Parent := Self;
  FChart.Align := alClient;
  FChart.Legend.Visible := FShowLegend;
  // X 轴就一条规则：刻度直接来自曲线的数据集合。集合里每条记录是
  // (采集时刻, 数值)，BottomAxis.Marks.Source 绑定到该集合后（见
  // BindTimeMarkSource），每个时间标签都精确对应一个真实采集点，
  // 不需要任何刻度数量/间距设置。
  FChart.BottomAxis.Marks.Style := smsValue;
  // TAChart 的 Marks.Format 用的是 Format() 占位符语法，不是日期格式串。
  // 时间在 OnGetMarkText 里用 FormatDateTime 处理，这里保持默认占位符即可。
  FChart.BottomAxis.OnGetMarkText := @GetMarkText;
  FChart.BottomAxis.Title.Caption := '时间';
  FChart.LeftAxis.Title.Caption := '数值';
  FYMarkSource := TListChartSource.Create(Self);
  FChart.OnMouseMove := @ChartMouseMove;
  FChart.OnDblClick := @ChartDblClick;
  BuildChartTools;
  ApplyTimeAxis;

  FShowHistoryBar := True;
  FHistoryBar := TPanel.Create(Self);
  FHistoryBar.Parent := Self;
  FHistoryBar.Align := alTop;
  FHistoryBar.Height := TOPBAR_HEIGHT;
  FHistoryBar.BevelOuter := bvNone;
  // 顶栏容器：左边是原有的在线/历史/组态/导出/保存/重载工具栏，
  // 右边紧挨着平铺历史查询控件（见 BuildHistoryBar）。
  // 整条顶栏用统一中心线：工具栏按钮、标签、日期框、快捷按钮都按
  // (TOPBAR_HEIGHT - 控件高度) / 2 计算 Top，图标与时间框才严格居中对齐。
  FHistoryControls := TPanel.Create(Self);
  FHistoryControls.Parent := FHistoryBar;
  FHistoryControls.Align := alClient;
  FHistoryControls.BevelOuter := bvNone;

  FToolImages := TImageList.Create(Self);
  FToolImages.Width := TOOL_ICON_SIZE;
  FToolImages.Height := TOOL_ICON_SIZE;
  BuildToolImages;

  FToolbar := TToolBar.Create(Self);
  FToolbar.Parent := FHistoryBar;
  FToolbar.Align := alLeft;
  // 图标按钮：只显示图标、不显示文字，靠 Hint 悬停提示说明功能。
  // TToolBar 统一用 ButtonWidth 控制按钮宽度，单个 TToolButton.Width 会被覆盖。
  FToolbar.Images := FToolImages;
  FToolbar.ButtonWidth := 34;
  FToolbar.Width := 6 * 34 + 4;
  FToolbar.Height := TOPBAR_HEIGHT;
  FToolbar.ShowCaptions := False;
  // 关键：默认 EdgeBorders=[ebTop]、ButtonHeight=22，按钮会贴着顶栏上沿排，
  // 图标中心明显高于右侧日期框。去掉上边框、让按钮占满整行，
  // 图标在按钮内垂直居中，中心就落在整条顶栏的中心线上。
  FToolbar.EdgeBorders := [];
  FToolbar.AutoSize := False;
  FToolbar.ButtonHeight := TOPBAR_HEIGHT;
  // LCL 的 ShowHint 会被 ParentShowHint 覆盖：显式关掉继承，提示才真正生效。
  FToolbar.ParentShowHint := False;
  FToolbar.ShowHint := True;
  // 注意：TToolButton 是 TGraphicControl，点击时只触发按钮自己的 OnClick
  // （Sender = 按钮），不会触发 TToolBar.OnClick。事件必须逐个绑到按钮上，
  // 否则所有工具栏按钮（在线/历史/组态/导出/保存/重载）点击都没有反应。

  FStatusLabel := TLabel.Create(Self);
  FStatusLabel.Parent := Self;
  FStatusLabel.Align := alBottom;
  FStatusLabel.Height := 20;
  FStatusLabel.Caption := '';

  FUpdateTimer := TTimer.Create(Self);
  FUpdateTimer.Interval := FSampleInterval;
  FUpdateTimer.Enabled := False;
  FUpdateTimer.OnTimer := @TimerElapsed;

  BuildToolbar;
  BuildHistoryBar;
end;

destructor THMITrendViewer.Destroy;
begin
  FUpdateTimer.Enabled := False;
  // Marks.Source 指向曲线自己的数据集合，先断开引用再释放曲线，
  // 避免 FChart 析构时访问已释放的对象。
  if Assigned(FChart) then
    FChart.BottomAxis.Marks.Source := nil;
  FreeAndNil(FCurves);
  FreeAndNil(FToolImages);
  inherited Destroy;
end;

procedure THMITrendViewer.BuildToolImages;
var
  bmp: TBitmap;
  i, ix, iy: Integer;
  ang: Double;

  { 图形仍按 16x16 基准坐标书写，统一缩放到 TOOL_ICON_SIZE。
    放大时重绘而不是拉伸位图，边缘才不会发虚。 }
  function Sc(V: Integer): Integer;
  begin
    Result := V * TOOL_ICON_SIZE div TOOL_ICON_BASE;
  end;

  procedure Prepare;
  begin
    bmp := TBitmap.Create;
    bmp.Width := TOOL_ICON_SIZE;
    bmp.Height := TOOL_ICON_SIZE;
    bmp.Canvas.Brush.Style := bsSolid;
    // 洋红作透明底色（下面图标都不用洋红），AddMasked 后只留下图形。
    bmp.Canvas.Brush.Color := clFuchsia;
    bmp.Canvas.FillRect(Rect(0, 0, TOOL_ICON_SIZE, TOOL_ICON_SIZE));
    bmp.Canvas.Pen.Width := 2;
  end;

  procedure Finish;
  begin
    FToolImages.AddMasked(bmp, clFuchsia);
    bmp.Free;
  end;

begin
  FToolImages.Clear;
  // 0 在线：绿色圆 + 白色播放三角
  Prepare;
  bmp.Canvas.Brush.Color := clLime;
  bmp.Canvas.Pen.Color := clGreen;
  bmp.Canvas.Ellipse(Sc(1), Sc(1), Sc(15), Sc(15));
  bmp.Canvas.Brush.Color := clWhite;
  bmp.Canvas.Pen.Color := clWhite;
  bmp.Canvas.Polygon([Point(Sc(6), Sc(4)), Point(Sc(6), Sc(12)),
                      Point(Sc(12), Sc(8))]);
  Finish;
  // 1 历史：时钟
  Prepare;
  bmp.Canvas.Brush.Color := clWhite;
  bmp.Canvas.Pen.Color := clNavy;
  bmp.Canvas.Ellipse(Sc(1), Sc(1), Sc(15), Sc(15));
  bmp.Canvas.MoveTo(Sc(8), Sc(8));
  bmp.Canvas.LineTo(Sc(8), Sc(4));
  bmp.Canvas.MoveTo(Sc(8), Sc(8));
  bmp.Canvas.LineTo(Sc(11), Sc(10));
  Finish;
  // 2 组态：齿轮
  Prepare;
  bmp.Canvas.Brush.Color := clSilver;
  bmp.Canvas.Pen.Color := clGray;
  for i := 0 to 7 do
  begin
    ang := i * Pi / 4;
    ix := Sc(8) + Round(Sc(6) * Cos(ang));
    iy := Sc(8) + Round(Sc(6) * Sin(ang));
    bmp.Canvas.FillRect(Rect(ix - 2, iy - 2, ix + 2, iy + 2));
  end;
  bmp.Canvas.Ellipse(Sc(3), Sc(3), Sc(13), Sc(13));
  bmp.Canvas.Brush.Color := clFuchsia;
  bmp.Canvas.Pen.Color := clGray;
  bmp.Canvas.Ellipse(Sc(6), Sc(6), Sc(10), Sc(10));
  Finish;
  // 3 导出：表格 + 向下箭头
  Prepare;
  bmp.Canvas.Brush.Color := clWhite;
  bmp.Canvas.Pen.Color := clGray;
  bmp.Canvas.Rectangle(Sc(1), Sc(2), Sc(10), Sc(13));
  bmp.Canvas.MoveTo(Sc(1), Sc(5));
  bmp.Canvas.LineTo(Sc(10), Sc(5));
  bmp.Canvas.MoveTo(Sc(5), Sc(5));
  bmp.Canvas.LineTo(Sc(5), Sc(13));
  bmp.Canvas.Brush.Color := clLime;
  bmp.Canvas.Pen.Color := clGreen;
  bmp.Canvas.Rectangle(Sc(11), Sc(3), Sc(13), Sc(9));
  bmp.Canvas.Polygon([Point(Sc(9), Sc(8)), Point(Sc(15), Sc(8)),
                      Point(Sc(12), Sc(14))]);
  Finish;
  // 4 保存：软盘
  Prepare;
  bmp.Canvas.Brush.Color := clNavy;
  bmp.Canvas.Pen.Color := clNavy;
  bmp.Canvas.Rectangle(Sc(2), Sc(2), Sc(14), Sc(14));
  bmp.Canvas.Brush.Color := clWhite;
  bmp.Canvas.FillRect(Rect(Sc(5), Sc(3), Sc(11), Sc(8)));
  bmp.Canvas.Brush.Color := clSilver;
  bmp.Canvas.FillRect(Rect(Sc(5), Sc(9), Sc(11), Sc(14)));
  Finish;
  // 5 重载：循环箭头
  Prepare;
  bmp.Canvas.Brush.Style := bsClear;
  bmp.Canvas.Pen.Color := clBlue;
  bmp.Canvas.Pen.Width := 3;
  bmp.Canvas.Arc(Sc(2), Sc(2), Sc(14), Sc(14), 45 * 16, 330 * 16);
  bmp.Canvas.Brush.Style := bsSolid;
  bmp.Canvas.Brush.Color := clBlue;
  bmp.Canvas.Pen.Color := clBlue;
  bmp.Canvas.Polygon([Point(Sc(2), Sc(4)), Point(Sc(2), Sc(10)),
                      Point(Sc(7), Sc(7))]);
  Finish;
end;

procedure THMITrendViewer.BuildToolbar;

  function AddButton(const AHint: string; AImageIndex, ATag: Integer): TToolButton;
  begin
    Result := TToolButton.Create(FToolbar);
    Result.Parent := FToolbar;
    Result.Caption := '';          // 纯图标按钮，文字改到 Hint 里
    Result.Hint := AHint;
    Result.ParentShowHint := False;
    Result.ShowHint := True;
    Result.ImageIndex := AImageIndex;
    Result.Tag := ATag;
    Result.OnClick := @ToolbarClick;
  end;

begin
  while FToolbar.ButtonCount > 0 do
    FToolbar.Buttons[0].Free;
  AddButton('在线：切换到实时模式', 0, 0);
  AddButton('历史：切换到历史查询', 1, 1);
  AddButton('组态：添加/删除曲线、设置颜色与点样式', 2, 2);
  AddButton('导出：把曲线数据存成 CSV', 3, 3);
  AddButton('保存：把曲线配置写入 INI', 4, 5);
  AddButton('重载：从 INI 读取曲线配置', 5, 4);
end;

procedure THMITrendViewer.ToolbarClick(Sender: TObject);
var
  btn: TToolButton;
begin
  if not (Sender is TToolButton) then Exit;
  btn := TToolButton(Sender);
  case btn.Tag of
    0: Mode := tmLive;
    1: Mode := tmHistory;
    2: ShowConfigDialog;
    3: ExportCSV;
    4: LoadConfig;
    5: SaveConfig;
  end;
end;

procedure THMITrendViewer.BuildHistoryBar;
const
  { 右侧控件统一高度与统一的垂直中心：所有控件的中心都落在
    TOPBAR_HEIGHT/2 上，与左侧图标按钮的中心严格一致。 }
  CTRL_H = 26;
  CTRL_TOP = (TOPBAR_HEIGHT - CTRL_H) div 2;
var
  xHistory: Integer;

  function AddLabel(const ACaption: string): TLabel;
  begin
    Result := TLabel.Create(FHistoryControls);
    Result.Parent := FHistoryControls;
    Result.Caption := ACaption;
    Result.Left := xHistory;
    Result.Top := CTRL_TOP;
    Result.Width := 54;
    Result.Height := CTRL_H;
    Result.AutoSize := False;
    Result.Layout := tlCenter;   // 文字在标签框内垂直居中
    Inc(xHistory, 56);
  end;

  function AddPicker(ADateTime: TDateTime): TDateTimePicker;
  begin
    // DateTimeCtrls 包的日期时间选择器：点右侧箭头弹日历，不用手工输入。
    Result := TDateTimePicker.Create(FHistoryControls);
    Result.Parent := FHistoryControls;
    Result.Kind := dtkDateTime;
    Result.TimeFormat := tf24;
    Result.TimeDisplay := tdHMS;   // 保留秒，和归档记录精度一致
    Result.Left := xHistory;
    Result.Top := CTRL_TOP;
    Result.Width := 165;
    Result.Height := CTRL_H;
    Result.DateTime := ADateTime;
    Inc(xHistory, 170);
  end;

  function AddButton(const ACaption: string; AWidth, ATag: Integer;
    AOnClick: TNotifyEvent): TButton;
  begin
    Result := TButton.Create(FHistoryControls);
    Result.Parent := FHistoryControls;
    Result.Caption := ACaption;
    Result.Left := xHistory;
    Result.Top := CTRL_TOP;
    Result.Width := AWidth;
    Result.Height := CTRL_H;
    Result.Tag := ATag;
    Result.OnClick := AOnClick;
    Inc(xHistory, AWidth + 8);
  end;

begin
  // 坐标相对 FHistoryControls（它占满工具栏右侧剩余空间）。
  xHistory := 8;
  AddLabel('开始时间');
  FHistoryStartPicker := AddPicker(FHistoryStart);
  AddLabel('结束时间');
  FHistoryEndPicker := AddPicker(FHistoryEnd);
  AddButton('最近5分钟', 78, 5, @HistoryRecentClick);
  AddButton('最近1小时', 78, 60, @HistoryRecentClick);
  AddButton('查询 >>', 70, 0, @HistoryQueryClick);
end;

procedure THMITrendViewer.HistoryRecentClick(Sender: TObject);
var
  minutes: Integer;
begin
  if not (Sender is TButton) then Exit;
  minutes := TButton(Sender).Tag;
  FHistoryStartPicker.DateTime := Now - minutes / 1440;
  FHistoryEndPicker.DateTime := Now;
end;

procedure THMITrendViewer.HistoryQueryClick(Sender: TObject);
var
  t0, t1: TDateTime;
begin
  t0 := FHistoryStartPicker.DateTime;
  t1 := FHistoryEndPicker.DateTime;
  if t1 <= t0 then
  begin
    FStatusLabel.Caption := '历史查询失败：结束时间必须大于开始时间。';
    Exit;
  end;
  ZoomTo(t0, t1);
end;

procedure THMITrendViewer.SetShowHistoryBar(AValue: Boolean);
begin
  if FShowHistoryBar = AValue then Exit;
  FShowHistoryBar := AValue;
  // 只隐藏查询控件，工具栏按钮仍然保留。
  if Assigned(FHistoryControls) then FHistoryControls.Visible := AValue;
end;

procedure THMITrendViewer.Loaded;
begin
  inherited Loaded;
  FUpdateTimer.Interval := FSampleInterval;
  UpdateRefreshTicks;
  FTickCount := FRefreshTicks;
  FChart.BottomAxis.OnGetMarkText := @GetMarkText;
  ApplyTimeAxis;
  // 流式读取 lfm 属性时 setter 可能早于 FChart 建好，这里再统一套一次 Y 轴
  // 范围（幂等），保证 AutoAxis/AxisMin/AxisMax 在启动时一定生效。
  ApplyAxis;
  FChart.Legend.Visible := FShowLegend;
  FToolbar.Visible := FShowToolbar;
  // 历史查询区在 Loaded 时跟属性最终值对齐（lfm 流式赋值可能晚于 Create）。
  FHistoryControls.Visible := FShowHistoryBar;
  FHistoryStartPicker.DateTime := FHistoryStart;
  FHistoryEndPicker.DateTime := FHistoryEnd;
  // 设计期勾了 AutoLoadConfig 时，这里把 INI 里的曲线配置读进来，
  // 省掉 FormCreate 里逐条 AddTag 的代码。LoadConfig 内部会自行重建曲线。
  if FAutoLoadConfig then LoadConfig;
  RebuildSeries;
  if FMode = tmLive then
  begin
    FUpdateTimer.Enabled := True;
    UpdateLive;
  end
  else
    UpdateHistory;
end;

procedure THMITrendViewer.Resize;
begin
  inherited Resize;
end;

procedure THMITrendViewer.SetArchive(AValue: THMITagArchive);
begin
  if FArchive = AValue then Exit;
  FArchive := AValue;
end;

procedure THMITrendViewer.SetMode(AValue: THMITrendMode);
begin
  if FMode = AValue then Exit;
  FMode := AValue;
  if FMode = tmLive then
  begin
    FTickCount := FRefreshTicks;   // 切回在线模式立即刷新一次
    FUpdateTimer.Enabled := True;
    UpdateLive;
  end
  else
  begin
    FUpdateTimer.Enabled := False;
    UpdateHistory;
  end;
end;

procedure THMITrendViewer.SetTimeRange(AValue: Integer);
begin
  if AValue < 0 then AValue := 0;
  if FTimeRange = AValue then Exit;
  FTimeRange := AValue;
  // 刷新周期变了：重新换算点数，并让下一次 tick 立刻刷新一次。
  UpdateRefreshTicks;
  FTickCount := FRefreshTicks;
  if FMode = tmHistory then UpdateHistory;
end;

procedure THMITrendViewer.SetMaxPoints(AValue: Integer);
var
  i: Integer;
begin
  if AValue < 1 then AValue := 1;
  if FMaxPoints = AValue then Exit;
  FMaxPoints := AValue;
  // 调小上限时立即裁剪已有数据，避免旧数据滞留在集合里。
  if Assigned(FCurves) then
    for i := 0 to FCurves.Count - 1 do
      TrimCurveToMaxPoints(FCurves.Items[i], FMaxPoints);
  if Assigned(FChart) then FChart.Invalidate;
end;

procedure THMITrendViewer.SetSampleInterval(AValue: LongWord);
begin
  if AValue = 0 then AValue := 1;
  if FSampleInterval = AValue then Exit;
  FSampleInterval := AValue;
  FUpdateTimer.Interval := FSampleInterval;
  // 采集周期变了，达到同一刷新周期所需的点数也跟着变。
  UpdateRefreshTicks;
  FTickCount := 0;
end;

procedure THMITrendViewer.UpdateRefreshTicks;
var
  n: Integer;
begin
  // 把"刷新周期（毫秒）"换算成"每采集多少个点刷新一次"。
  // 按点数计数与 TTimer 的实际抖动无关：设 1000 毫秒刷新 + 1000 毫秒采集时
  // 就是每 1 个点刷新一次，不会因为某次 timer 早到而漏掉刷新。
  if FTimeRange <= 0 then
    n := 1
  else
  begin
    n := Round(FTimeRange / FSampleInterval);
    if n < 1 then n := 1;
  end;
  FRefreshTicks := n;
end;

procedure THMITrendViewer.SetShowToolbar(AValue: Boolean);
begin
  if FShowToolbar = AValue then Exit;
  FShowToolbar := AValue;
  FToolbar.Visible := FShowToolbar;
end;

procedure THMITrendViewer.SetShowLegend(AValue: Boolean);
begin
  if FShowLegend = AValue then Exit;
  FShowLegend := AValue;
  FChart.Legend.Visible := FShowLegend;
end;

procedure THMITrendViewer.SetTimeFormat(const AValue: string);
begin
  if FTimeFormat = AValue then Exit;
  FTimeFormat := AValue;
  // 标签文字在 OnGetMarkText 里按 FTimeFormat 生成，这里只需重画。
  FChart.Invalidate;
end;

procedure THMITrendViewer.SetCurves(AValue: THMITrendCurves);
begin
  FCurves.Assign(AValue);
  RebuildSeries;
end;

procedure THMITrendViewer.SetAxisMin(AValue: Double);
begin
  if FAxisMin = AValue then Exit;
  FAxisMin := AValue;
  ApplyAxis;
end;

procedure THMITrendViewer.SetAxisMax(AValue: Double);
begin
  if FAxisMax = AValue then Exit;
  FAxisMax := AValue;
  ApplyAxis;
end;

procedure THMITrendViewer.SetAutoAxis(AValue: Boolean);
begin
  if FAutoAxis = AValue then Exit;
  FAutoAxis := AValue;
  ApplyAxis;
end;

procedure THMITrendViewer.SetAxisStep(AValue: Double);
begin
  if FAxisStep = AValue then Exit;
  if AValue < 0 then AValue := 0;
  FAxisStep := AValue;
  ApplyAxis;
end;

procedure THMITrendViewer.SetAxisDecimals(AValue: Integer);
begin
  if FAxisDecimals = AValue then Exit;
  if AValue < -1 then AValue := -1;
  if AValue > 6 then AValue := 6;
  FAxisDecimals := AValue;
  ApplyAxis;
end;

procedure THMITrendViewer.TrimCurveToMaxPoints(ACurve: THMITrendCurve;
  AMaxPoints: Integer);
var
  n, i: Integer;
begin
  if (AMaxPoints <= 0) or (not Assigned(ACurve.Source)) then Exit;
  // 集合里的记录按时间递增追加。它既是曲线数据又是 X 轴刻度源，若只增不减，
  // 长时间运行会累积几十万条，既占内存又拖慢每次重绘。
  // 超出 MaxPoints 时从头部（最早的记录）开始丢弃，即循环覆盖。
  n := ACurve.Source.Count - AMaxPoints;
  if n <= 0 then Exit;
  ACurve.Source.BeginUpdate;
  try
    for i := 1 to n do
      ACurve.Source.Delete(0);
  finally
    ACurve.Source.EndUpdate;
  end;
end;

procedure THMITrendViewer.ApplyLiveRange(ANow: TDateTime);
var
  i: Integer;
  src: TListChartSource;
  t0, t1: TDateTime;
begin
  // 在线模式的 X 轴范围 = 集合里实际数据的最早~最晚时刻，
  // 这样刷新时画出来的就是集合里的全部记录，与刻度天然对齐。
  src := nil;
  for i := 0 to FCurves.Count - 1 do
    if Assigned(FCurves.Items[i].Source) and (FCurves.Items[i].Source.Count > 0) then
    begin
      src := FCurves.Items[i].Source;
      Break;
    end;

  FChart.BottomAxis.Range.UseMin := True;
  FChart.BottomAxis.Range.UseMax := True;

  if src = nil then
  begin
    // 还没有任何数据：先给一段空白时间轴，避免 Range 退化。
    FChart.BottomAxis.Range.Min := ANow - 60 / 86400;
    FChart.BottomAxis.Range.Max := ANow;
    Exit;
  end;

  t0 := src.Item[0]^.X;
  t1 := src.Item[src.Count - 1]^.X;
  if t1 - t0 < 1 / 86400 then
  begin
    // 只有一个点（或跨度不足 1 秒）：以该点为中心撑开一段可视范围。
    FChart.BottomAxis.Range.Min := t0 - 30 / 86400;
    FChart.BottomAxis.Range.Max := t0 + 30 / 86400;
  end
  else
  begin
    FChart.BottomAxis.Range.Min := t0;
    FChart.BottomAxis.Range.Max := t1;
  end;
end;

procedure THMITrendViewer.ApplyTimeAxis;
var
  ip: TChartAxisIntervalParams;
begin
  // X 轴刻度完全由曲线的数据集合驱动（见 BindTimeMarkSource），不再用
  // Intervals 自算 nice steps，也不需要任何"标签个数/间距"设置。
  // 只保留两道自动防重叠：
  // 1) aipUseMinLength：TAChart 遍历集合生成刻度时，按像素间距跳过
  //    挨得太近的记录（ValuesInRange 里的 IsTooClose）；
  // 2) opHideNeighbour：绘制时再隐藏仍会重叠的相邻时间文字。
  ip := FChart.BottomAxis.Intervals;
  ip.Options := [aipUseMinLength];
  // hh:nn:ss 文字约 55~60px，相邻刻度的像素间距下限取 65px。
  ip.MinLength := 65;
  FChart.BottomAxis.Marks.OverlapPolicy := opHideNeighbour;
end;

procedure THMITrendViewer.BindTimeMarkSource;
var
  i: Integer;
  src: TListChartSource;
begin
  if not Assigned(FChart) then Exit;
  // 曲线和 X 轴刻度读同一个集合：集合里每条记录是 (采集时刻, 数值)，
  // TAChart 把记录的 X 值当作刻度值，OnGetMarkText 再格式化成时间文字，
  // 因此每个时间标签都精确对应一个真实采集点，无需任何配置。
  // 所有曲线在同一个 timer tick 里采样，时间戳一致，任意取一条即可。
  // 优先取已有数据的曲线，避免第一条曲线没绑 Tag（永远空）时没刻度。
  src := nil;
  for i := 0 to FCurves.Count - 1 do
    if Assigned(FCurves.Items[i].Source) and (FCurves.Items[i].Source.Count > 0) then
    begin
      src := FCurves.Items[i].Source;
      Break;
    end;
  if src = nil then
    for i := 0 to FCurves.Count - 1 do
      if Assigned(FCurves.Items[i].Source) then
      begin
        src := FCurves.Items[i].Source;
        Break;
      end;
  if FChart.BottomAxis.Marks.Source <> src then
    FChart.BottomAxis.Marks.Source := src;
end;

procedure THMITrendViewer.RebuildSeries;
var
  i: Integer;
  c: THMITrendCurve;
begin
  // 先断开旧绑定：RemoveTag / RemoveAllTags / SetCurves 可能释放掉
  // Marks.Source 当前指向的那条曲线的数据集合。
  if Assigned(FChart) then
    FChart.BottomAxis.Marks.Source := nil;
  for i := 0 to FCurves.Count - 1 do
  begin
    c := FCurves.Items[i];
    if not Assigned(c.Series) then
    begin
      c.FSeries := TLineSeries.Create(FChart);
      FChart.AddSeries(c.FSeries);
      c.FSeries.Source := c.Source;
    end;
    ApplyCurveStyle(c);
  end;
  // 曲线增删后重新把 X 轴刻度绑到当前第一条曲线的数据集合。
  BindTimeMarkSource;
end;

procedure THMITrendViewer.ApplyCurveStyle(ACurve: THMITrendCurve);
begin
  if not Assigned(ACurve.Series) then Exit;
  ACurve.Series.Title := ACurve.DisplayName;
  ACurve.Series.SeriesColor := ACurve.Color;
  ACurve.Series.LinePen.Style := ACurve.LineStyle;
  ACurve.Series.LinePen.Width := ACurve.LineWidth;
  ACurve.Series.ShowPoints := ACurve.ShowPoints;
  ACurve.Series.Active := ACurve.Visible;
  ACurve.ApplyPointStyle;
  if ACurve.UseRightAxis then ACurve.Series.AxisIndexY := 1
  else ACurve.Series.AxisIndexY := 0;
end;

procedure THMITrendViewer.ApplyAxis;
var
  i: Integer;
  ax: TChartAxis;
  fixed: Boolean;
begin
  // 只有"关闭自动缩放"且上下限合法时才固定 Y 轴范围。
  // 若用户仅把 AutoAxis 设成 False 却没填 AxisMin/AxisMax（两者相等或
  // 最大值更小），TAChart 会把退化范围展开成 -1..1，把曲线死死卡在 ±1。
  // 这种情况直接退回自动缩放，避免锁死一个无意义的范围。
  fixed := (not FAutoAxis) and (FAxisMax > FAxisMin);
  // 对已存在的左/右数值轴都生效（曲线勾了 UseRightAxis 时用右轴）。
  // 只遍历实际存在的轴，不主动创建 RightAxis，避免引用不存在的轴。
  for i := 0 to FChart.AxisList.Count - 1 do
  begin
    ax := FChart.AxisList[i];
    if not (ax.Alignment in [calLeft, calRight]) then Continue;
    ax.Range.UseMin := fixed;
    ax.Range.UseMax := fixed;
    if fixed then
    begin
      ax.Range.Min := FAxisMin;
      ax.Range.Max := FAxisMax;
    end;
  end;
  // Y 轴刻度分辨率（间隔 / 小数位）跟随范围一起套用。
  ApplyYAxisResolution;
end;

procedure THMITrendViewer.ApplyYAxisResolution;
var
  i, n: Integer;
  ax: TChartAxis;
  lo, hi, v, step: Double;
  fmt: string;
begin
  if not Assigned(FChart) then Exit;
  // 每次重算都从空集合重建，避免多次刷新后刻度点重复。
  FYMarkSource.Clear;
  step := FAxisStep;
  if (step > 0) and (step < 1e-12) then step := 1e-12;

  if FAxisDecimals >= 0 then
    fmt := '%.' + IntToStr(FAxisDecimals) + 'f'
  else
    fmt := '';

  for i := 0 to FChart.AxisList.Count - 1 do
  begin
    ax := FChart.AxisList[i];
    if not (ax.Alignment in [calLeft, calRight]) then Continue;

    // 小数位：TAChart 的 Marks.Format 走 Format()，第一个参数是数值本身。
    // 对垂直轴取的是刻度值（见 tacustomsource.pas 的 ValuesInRange.Put），
    // 因此 %.Nf 正好控制 Y 轴标签的小数位数；空串恢复默认自动格式。
    ax.Marks.Format := fmt;

    if step > 0 then
    begin
      // 固定刻度间隔：按当前轴的实际显示范围，从 lo 起每隔 step 放一个刻度。
      lo := ax.Range.Min;
      hi := ax.Range.Max;
      if hi <= lo then
      begin
        lo := FAxisMin;
        hi := FAxisMax;
      end;
      if hi <= lo then
      begin
        lo := 0;
        hi := 100;
      end;
      // 最多 500 个刻度，防止 step 过小导致集合爆炸。
      n := 0;
      v := Math.Ceil(lo / step) * step;
      while (v <= hi + step * 1e-6) and (n < 500) do
      begin
        // ListChartSource 对垂直轴取 Y 值作刻度值，X 只作占位。
        FYMarkSource.Add(0, v);
        Inc(n);
        v := v + step;
      end;
      ax.Marks.Source := FYMarkSource;
    end
    else
      ax.Marks.Source := nil;  // 0 = 交回 TAChart 自动 nice steps
  end;
end;

procedure THMITrendViewer.TimerElapsed(Sender: TObject);
begin
  if FMode = tmLive then UpdateLive;
end;

procedure THMITrendViewer.UpdateLive;
var
  i, n: Integer;
  c: THMITrendCurve;
  t: TDateTime;
  v: Double;
begin
  // 1) 采集：每个 tick 都读一次 tag，把 (当前时间, 数值) 追加到集合。
  //    这里**不做 MaxPoints 裁剪**。X 轴 Range 只在刷新时刻更新，
  //    如果每个 tick 就按 MaxPoints 淘汰最旧的点，两次刷新之间集合左端
  //    会不断前移、而 Range.Min 还停在旧位置，图表左边就会出现一段
  //    没有数据的空档（空档随时间变宽，刷新时才跳回去）。
  //    裁剪统一放到刷新时刻做，保证 Range.Min 对应的点始终留在集合里。
  t := Now;
  for i := 0 to FCurves.Count - 1 do
  begin
    c := FCurves.Items[i];
    if not Assigned(c.Tag) then Continue;
    v := c.Tag.Value;
    if IsNan(v) then Continue;
    c.AddPoint(t, v);
  end;

  // 2) 刷新：按"采集点数"判断是否到达刷新周期（每 FRefreshTicks 个点刷新
  //    一次），而不是用绝对时刻比较——TTimer 偶尔早到几毫秒会让
  //    "t < 下次刷新时刻"成立，那一次刷新就被跳过，两次采集之间的旧点
  //    被淘汰后左边就出现一个空档。点数计数不受定时器抖动影响。
  Inc(FTickCount);
  if FTickCount < FRefreshTicks then
    Exit;
  FTickCount := 0;

  // 在线模式：恢复 X 轴 Range 驱动，并清掉历史模式可能留下的缩放。
  ApplyInteractionMode;

  // 先按 MaxPoints 裁掉最旧的记录，再取裁剪后的首尾当 X 轴范围，
  // 这样刷新后的曲线正好铺满绘图区，左右都不会留空。
  for i := 0 to FCurves.Count - 1 do
    TrimCurveToMaxPoints(FCurves.Items[i], FMaxPoints);

  ApplyLiveRange(t);
  ApplyAxis;
  // 刻度源就是曲线集合本身，刷新后重新绑定一次（幂等），
  // 保证曲线增删后仍指向有数据的那一条。
  BindTimeMarkSource;
  FChart.Invalidate;
  // 顺带显示当前集合点数：集满 MaxPoints 后就不再增长（最旧的被顶掉），
  // 方便直接看出循环覆盖是否生效。
  n := 0;
  for i := 0 to FCurves.Count - 1 do
    if Assigned(FCurves.Items[i].Source) and (FCurves.Items[i].Source.Count > 0) then
    begin
      n := FCurves.Items[i].Source.Count;
      Break;
    end;
  FStatusLabel.Caption := Format('在线 · %d 条曲线 · 每 %d 毫秒采集 · 每 %d 毫秒刷新 · %d/%d 点',
    [FCurves.Count, FSampleInterval, FTimeRange, n, FMaxPoints]);
end;

procedure THMITrendViewer.UpdateHistory;
var
  i, j: Integer;
  c: THMITrendCurve;
  times, values: TDoubleArray;
  minT, maxT: Double;
  hasData: Boolean;
  ext: TDoubleRect;
begin
  // 模式相关的工具开关与 X 轴范围策略在这里统一处理（幂等），
  // 这样 SetMode / ZoomTo / Loaded 各条路径进入历史模式都一致。
  ApplyInteractionMode;
  if not Assigned(FArchive) then
  begin
    FStatusLabel.Caption := '历史模式：未连接归档组件';
    Exit;
  end;
  hasData := False;
  minT := 0;
  maxT := 0;
  for i := 0 to FCurves.Count - 1 do
  begin
    c := FCurves.Items[i];
    c.ClearPoints;
    if FArchive.QueryRaw(c.TagName, FHistoryStart, FHistoryEnd, times, values) then
      for j := 0 to High(times) do
      begin
        c.AddPoint(times[j], values[j]);
        if (not hasData) or (times[j] < minT) then minT := times[j];
        if (not hasData) or (times[j] > maxT) then maxT := times[j];
        hasData := True;
      end;
  end;

  // 历史曲线的 X 轴按"实际查到的记录"缩放，而不是强用查询区间：
  // 否则查 1 小时却只有十几秒数据时，所有点会挤在中间一个像素上，
  // 看起来像是没有历史数据。只有一条记录时左右各留 30 秒，便于观察。
  // 这里改用 LogicalExtent 而不是固定 Axis.Range：固定 Range 会把
  // ChartTools 的缩放/平移裁掉，历史模式必须让可视范围可写。
  if not hasData then
  begin
    minT := FHistoryStart;
    maxT := FHistoryEnd;
  end
  else if maxT - minT < 1 / 86400 then
  begin
    minT := minT - 30 / 86400;
    maxT := maxT + 30 / 86400;
  end;
  ApplyAxis;
  BindTimeMarkSource;
  // 先清掉上一次查询留下的缩放，让 TAChart 按当前数据 / Y 轴设置算出
  // 完整逻辑范围，再把 X 覆盖成实际记录时间段，作为「还原整段」的基准。
  FChart.ZoomFull(True);
  ext := FChart.LogicalExtent;
  ext.a.X := minT;
  ext.b.X := maxT;
  FHistoryFullExtent := ext;
  FChart.LogicalExtent := ext;
  FChart.Invalidate;
  if hasData then
    FStatusLabel.Caption := Format('历史 · %s ~ %s · %d 条曲线 · 数据 %s ~ %s',
      [FormatDateTime('yyyy-mm-dd hh:nn:ss', FHistoryStart),
       FormatDateTime('hh:nn:ss', FHistoryEnd), FCurves.Count,
       FormatDateTime('hh:nn:ss', minT), FormatDateTime('hh:nn:ss', maxT)])
      + ' · 滚轮缩放/左键框选/右键拖拽/双击还原'
  else
    FStatusLabel.Caption := Format('历史 · %s ~ %s · %d 条曲线 · 无记录（检查归档 Active / TagName / 时间范围）',
      [FormatDateTime('yyyy-mm-dd hh:nn:ss', FHistoryStart),
       FormatDateTime('hh:nn:ss', FHistoryEnd), FCurves.Count])
      + ' · 滚轮缩放/左键框选/右键拖拽/双击还原';
end;

procedure THMITrendViewer.RefreshData;
begin
  if FMode = tmLive then
  begin
    FTickCount := FRefreshTicks;   // 强制立即刷新，不等刷新周期
    UpdateLive;
  end
  else
    UpdateHistory;
end;

function THMITrendViewer.CurveByTagName(const AName: string): THMITrendCurve;
var
  i: Integer;
begin
  Result := nil;
  for i := 0 to FCurves.Count - 1 do
    if SameText(FCurves.Items[i].TagName, AName) then
      Exit(FCurves.Items[i]);
end;

function THMITrendViewer.AddTag(ATag: TPLCNumber; const ACaption: string): THMITrendCurve;
const
  Palette: array[0..7] of TColor = (
    clBlue, clRed, clGreen, clPurple, clOlive, clTeal, clMaroon, clNavy);
begin
  Result := FCurves.Add;
  Result.Tag := ATag;
  if ATag <> nil then Result.TagName := ATag.Name;
  if ACaption <> '' then Result.Caption := ACaption
  else Result.Caption := Result.TagName;
  // mod 优先级高于减号，必须加括号，否则第 9 条曲线起会数组越界。
  Result.Color := Palette[(FCurves.Count - 1) mod Length(Palette)];
  RebuildSeries;
  // 运行时用代码创建控件时 Loaded 不会触发，timer 不会启动。
  // 这里在添加曲线后确保在线模式的采样 timer 已打开。
  if (FMode = tmLive) and not FUpdateTimer.Enabled then
    FUpdateTimer.Enabled := True;
end;

function THMITrendViewer.AddTagByName(const ATagName, ACaption: string): THMITrendCurve;
begin
  Result := AddTag(nil, ACaption);
  Result.TagName := ATagName;
  Result.Caption := ACaption;
  if Result.Caption = '' then Result.Caption := ATagName;
end;

procedure THMITrendViewer.RemoveTag(AIndex: Integer);
begin
  if (AIndex < 0) or (AIndex >= FCurves.Count) then Exit;
  FCurves.Delete(AIndex);
  RebuildSeries;
end;

procedure THMITrendViewer.RemoveAllTags;
begin
  FCurves.Clear;
  RebuildSeries;
end;

procedure THMITrendViewer.SetCurveColor(AIndex: Integer; AColor: TColor);
begin
  if (AIndex < 0) or (AIndex >= FCurves.Count) then Exit;
  FCurves.Items[AIndex].Color := AColor;
end;

procedure THMITrendViewer.SetCurveVisible(AIndex: Integer; AVisible: Boolean);
begin
  if (AIndex < 0) or (AIndex >= FCurves.Count) then Exit;
  FCurves.Items[AIndex].Visible := AVisible;
end;

procedure THMITrendViewer.BuildChartTools;
begin
  // 只有历史模式需要交互：滚轮以指针为中心缩放、左键框选放大、
  // 右键拖拽平移。在线模式每个刷新周期都会重设范围，工具必须禁用，
  // 否则用户的缩放会被下一次采集冲掉（切换见 ApplyInteractionMode）。
  FChartTools := TChartToolset.Create(FChart);
  FChart.Toolset := FChartTools;

  FZoomWheel := TZoomMouseWheelTool.Create(FChart);
  FZoomWheel.Toolset := FChartTools;
  FZoomWheel.Shift := [];
  // TAChart 默认 ZoomFactor=1.0 等于不缩放，必须显式给步长。
  // 其 MouseWheelUp 用 1/ZoomFactor、MouseWheelDown 用 ZoomFactor，
  // 取 <1 才能让「向上滚 = 放大」符合通常习惯。
  FZoomWheel.ZoomFactor := 1 / 1.2;
  // Y 方向的因子 = ZoomFactor*ZoomRatio（向上时再除以 ZoomRatio），
  // 令其恒等于 1，滚轮就只缩放时间轴，Y 轴刻度不会被连带放大/挤乱。
  FZoomWheel.ZoomRatio := 1 / FZoomWheel.ZoomFactor;
  FZoomWheel.FixedPoint := True;   // 以鼠标所在位置为缩放中心
  FZoomWheel.Enabled := False;

  FZoomDrag := TZoomDragTool.Create(FChart);
  FZoomDrag.Toolset := FChartTools;
  FZoomDrag.Shift := [ssLeft];
  // 框选只放大时间轴：Y 固定为完整数据范围，避免纵向被一起拉伸。
  FZoomDrag.RatioLimit := zrlFixedY;
  // 默认 RestoreExtentOn 含 zreClick（左键单击即还原），容易误触；
  // 还原统一交给双击，这里全部关掉。
  FZoomDrag.RestoreExtentOn := [];
  FZoomDrag.Enabled := False;

  FPanDrag := TPanDragTool.Create(FChart);
  FPanDrag.Toolset := FChartTools;
  FPanDrag.Shift := [ssRight];
  FPanDrag.Directions := [pdLeft, pdRight];  // 只沿时间轴左右平移
  FPanDrag.Enabled := False;
end;

procedure THMITrendViewer.ApplyInteractionMode;
var
  inHistory: Boolean;
begin
  if not Assigned(FChartTools) then Exit;
  inHistory := (FMode = tmHistory);
  FZoomDrag.Enabled := inHistory;
  FZoomWheel.Enabled := inHistory;
  FPanDrag.Enabled := inHistory;
  if inHistory then
  begin
    // 固定 Axis.Range 会把 ChartTools 改动的可视范围裁掉，历史模式
    // 必须关掉 X 轴 Range，改由 LogicalExtent 控制（见 UpdateHistory）。
    FChart.BottomAxis.Range.UseMin := False;
    FChart.BottomAxis.Range.UseMax := False;
  end
  else
  begin
    // 回到在线：恢复 Range 驱动的滚动窗口，并清掉历史模式留下的缩放。
    FChart.BottomAxis.Range.UseMin := True;
    FChart.BottomAxis.Range.UseMax := True;
    FChart.ZoomFull(True);
  end;
end;

procedure THMITrendViewer.ResetHistoryView;
begin
  if not Assigned(FChart) then Exit;
  FChart.LogicalExtent := FHistoryFullExtent;
  FStatusLabel.Caption := '历史 · 已还原整段 · 滚轮缩放 / 左键框选 / 右键拖拽平移 / 双击还原';
end;

procedure THMITrendViewer.ChartDblClick(Sender: TObject);
begin
  if FMode = tmHistory then ResetHistoryView;
end;

procedure THMITrendViewer.ZoomTo(AStartTime, AEndTime: TDateTime);
begin
  FHistoryStart := AStartTime;
  FHistoryEnd := AEndTime;
  // 组态窗口 / 代码调用 ZoomTo 时，同步主界面工具栏上的查询框。
  if Assigned(FHistoryStartPicker) then
  begin
    FHistoryStartPicker.DateTime := AStartTime;
    FHistoryEndPicker.DateTime := AEndTime;
  end;
  FMode := tmHistory;
  FUpdateTimer.Enabled := False;
  UpdateHistory;
end;

procedure THMITrendViewer.ChartMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
var
  v: Double;
begin
  if FMode <> tmLive then Exit;
  v := FChart.LeftAxis.Range.Min +
       (FChart.LeftAxis.Range.Max - FChart.LeftAxis.Range.Min) *
       (1 - Y / Max(1, FChart.ClientHeight));
  FStatusLabel.Caption := Format('在线 · %d 条曲线 · 指针值 %.3f', [FCurves.Count, v]);
end;

procedure THMITrendViewer.GetMarkText(Sender: TObject; var AText: String;
  AMark: Double);
begin
  // X 轴刻度值是 TDateTime 浮点，用日期格式串转成时间文字。
  // 只处理时间轴（Sender 为 BottomAxis），其它轴沿用默认。
  if Sender = FChart.BottomAxis then
    AText := FormatDateTime(FTimeFormat, AMark);
end;

procedure THMITrendViewer.ShowConfigDialog;
begin
  ShowTrendConfigDialog(Self);
end;

procedure THMITrendViewer.SaveConfig(const AFileName: string);
var
  ini: TIniFile;
  fn: string;
  i: Integer;
  c: THMITrendCurve;
begin
  fn := AFileName;
  if fn = '' then fn := FConfigFile;
  if fn = '' then fn := ChangeFileExt(ParamStr(0), '.trend.ini');
  ini := TIniFile.Create(fn);
  try
    ini.WriteInteger('General', 'Mode', Ord(FMode));
    ini.WriteInteger('General', 'TimeRangeMs', FTimeRange);
    ini.WriteInteger('General', 'MaxPoints', FMaxPoints);
    ini.WriteBool('General', 'AutoAxis', FAutoAxis);
    ini.WriteFloat('General', 'AxisMin', FAxisMin);
    ini.WriteFloat('General', 'AxisMax', FAxisMax);
    ini.WriteFloat('General', 'AxisStep', FAxisStep);
    ini.WriteInteger('General', 'AxisDecimals', FAxisDecimals);
    ini.WriteInteger('General', 'Count', FCurves.Count);
    for i := 0 to FCurves.Count - 1 do
    begin
      c := FCurves.Items[i];
      ini.WriteString('Curve' + IntToStr(i), 'TagName', c.TagName);
      ini.WriteString('Curve' + IntToStr(i), 'Caption', c.Caption);
      ini.WriteInteger('Curve' + IntToStr(i), 'Color', ColorToRGB(c.Color));
      ini.WriteInteger('Curve' + IntToStr(i), 'LineStyle', Ord(c.LineStyle));
      ini.WriteInteger('Curve' + IntToStr(i), 'LineWidth', c.LineWidth);
      ini.WriteBool('Curve' + IntToStr(i), 'ShowPoints', c.ShowPoints);
      ini.WriteInteger('Curve' + IntToStr(i), 'PointStyle', Ord(c.PointStyle));
      ini.WriteInteger('Curve' + IntToStr(i), 'PointSize', c.PointSize);
      ini.WriteInteger('Curve' + IntToStr(i), 'PointColor', Integer(c.PointColor));
      ini.WriteBool('Curve' + IntToStr(i), 'UseRightAxis', c.UseRightAxis);
      ini.WriteBool('Curve' + IntToStr(i), 'Visible', c.Visible);
    end;
  finally
    ini.Free;
  end;
end;

procedure THMITrendViewer.LoadConfig(const AFileName: string);
var
  ini: TIniFile;
  fn: string;
  i, n: Integer;
  c: THMITrendCurve;
  comp: TComponent;
  s: string;
begin
  fn := AFileName;
  if fn = '' then fn := FConfigFile;
  if fn = '' then fn := ChangeFileExt(ParamStr(0), '.trend.ini');
  if not FileExists(fn) then Exit;
  ini := TIniFile.Create(fn);
  try
    FMode := THMITrendMode(ini.ReadInteger('General', 'Mode', Ord(FMode)));
    // TimeRange 的单位已由秒改为毫秒，键名加 Ms 区分。
    // 老配置只有 'TimeRange'（秒），读到时乘 1000 迁移过来。
    if ini.ValueExists('General', 'TimeRangeMs') then
      FTimeRange := ini.ReadInteger('General', 'TimeRangeMs', FTimeRange)
    else if ini.ValueExists('General', 'TimeRange') then
      FTimeRange := Round(ini.ReadFloat('General', 'TimeRange', FTimeRange / 1000) * 1000);
    if FTimeRange < 0 then FTimeRange := 0;
    FMaxPoints := ini.ReadInteger('General', 'MaxPoints', FMaxPoints);
    if FMaxPoints < 1 then FMaxPoints := 1;
    // Y 轴范围：直接赋字段（不走 setter），最后统一 ApplyAxis 一次即可。
    FAutoAxis := ini.ReadBool('General', 'AutoAxis', FAutoAxis);
    FAxisMin := ini.ReadFloat('General', 'AxisMin', FAxisMin);
    FAxisMax := ini.ReadFloat('General', 'AxisMax', FAxisMax);
    FAxisStep := ini.ReadFloat('General', 'AxisStep', FAxisStep);
    if FAxisStep < 0 then FAxisStep := 0;
    FAxisDecimals := ini.ReadInteger('General', 'AxisDecimals', FAxisDecimals);
    if (FAxisDecimals < -1) or (FAxisDecimals > 6) then FAxisDecimals := -1;
    // 配置里的 TimeRange 是直接赋给字段的（不走 setter），这里补一次换算。
    UpdateRefreshTicks;
    FTickCount := 0;
    n := ini.ReadInteger('General', 'Count', 0);
    RemoveAllTags;
    for i := 0 to n - 1 do
    begin
      s := 'Curve' + IntToStr(i);
      c := FCurves.Add;
      c.TagName := ini.ReadString(s, 'TagName', '');
      c.Caption := ini.ReadString(s, 'Caption', '');
      c.Color := TColor(ini.ReadInteger(s, 'Color', ColorToRGB(clBlue)));
      c.LineStyle := TPenStyle(ini.ReadInteger(s, 'LineStyle', Ord(psSolid)));
      c.LineWidth := ini.ReadInteger(s, 'LineWidth', 2);
      c.ShowPoints := ini.ReadBool(s, 'ShowPoints', False);
      c.PointStyle := TSeriesPointerStyle(
        ini.ReadInteger(s, 'PointStyle', Ord(psCircle)));
      c.PointSize := ini.ReadInteger(s, 'PointSize', 5);
      c.PointColor := TColor(ini.ReadInteger(s, 'PointColor', Integer(clDefault)));
      c.UseRightAxis := ini.ReadBool(s, 'UseRightAxis', False);
      c.Visible := ini.ReadBool(s, 'Visible', True);
      // INI 里存的是标签名而不是组件引用。重新按名字把窗体上的
      // TPLCNumber 绑回曲线，否则「重载」后曲线没有数据源、不会再采样。
      if (c.TagName <> '') and (Owner <> nil) then
      begin
        comp := Owner.FindComponent(c.TagName);
        if comp is TPLCNumber then c.Tag := TPLCNumber(comp);
      end;
    end;
    RebuildSeries;
    ApplyAxis;
    RefreshData;
  finally
    ini.Free;
  end;
end;

procedure THMITrendViewer.ExportCSV(const AFileName: string);
var
  fn: string;
  f: TStringList;
  i, j: Integer;
  c: THMITrendCurve;
  times, values: TDoubleArray;
  line: string;
begin
  fn := AFileName;
  if fn = '' then
    fn := ChangeFileExt(ParamStr(0), '.trend.csv');
  f := TStringList.Create;
  try
    line := 'timestamp';
    for i := 0 to FCurves.Count - 1 do
      line := line + ',' + FCurves.Items[i].DisplayName;
    f.Add(line);

    for i := 0 to FCurves.Count - 1 do
    begin
      c := FCurves.Items[i];
      if FMode = tmHistory then
      begin
        if not Assigned(FArchive) then Continue;
        if not FArchive.QueryRaw(c.TagName, FHistoryStart, FHistoryEnd, times, values) then Continue;
        for j := 0 to High(times) do
          f.Add(FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', times[j]) + ',' + FloatToStr(values[j]));
      end;
    end;
    f.SaveToFile(fn);
  finally
    f.Free;
  end;
end;

end.
