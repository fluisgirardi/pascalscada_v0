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

  Notes:
  - Curve viewer similar to the WinCC online trend control, "collection driven" rather than ticking on a time window.
  - SampleInterval = acquisition period (ms), TimeRange = chart refresh period (ms), MaxPoints = collection size limit.
  - The X-axis marks are bound directly to the curve collection: each label is a real acquired sample.
  - Curves can be configured in the design-time Curves collection, in the runtime configuration window or in code.
  - History comes from THMITagArchive (SQLite archive); CSV export and INI save/reload are supported.

  Testing complete (2026-12-07):
  this unit has been functionally verified (seamless live/history switching, history query range, date row on the time axis,
  decimation of long queries so they do not freeze, CSV/PDF export, archive retention, ...) and is ready for production.
  Early snapshots: git tag trendviewer-test-stage; see docs/trend_viewer_en.md.
}
unit hmitrendviewer;

{$mode objfpc}{$H+}

interface

{ zstream must come before Graphics: it exports cldefault, the same name as Graphics.clDefault;
  FPC resolves to the unit listed last in uses, so putting it last would hide the LCL color constant. }
uses
  zstream,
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
    // Live acquisition collection: the timer appends to it on every tick; it keeps growing in history mode too.
    FSource: TListChartSource;
    // History/frozen display collection: entering history mode first copies the current chart as a snapshot,
    // which "Query >>" then replaces with archive data. It is fully independent from the live collection,
    // so switching to history never clears the live data, and switching back to live continues at once.
    FHistSource: TListChartSource;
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
    // The displayed collection depends on the mode: live uses the acquisition collection, history the snapshot/query one.
    procedure SetDisplayMode(AHistory: Boolean);
    // Copy the current content of the acquisition collection into the history one (the "frozen frame" when entering history mode).
    procedure SnapshotLiveToHist;
    procedure ClearHistPoints;
    procedure AddHistPoint(ATime: TDateTime; AValue: Double);
    // While filling the history collection in bulk, suppress the Notify of each Add to avoid a repaint per point.
    procedure BeginHistUpdate;
    procedure EndHistUpdate;
    function DisplaySource: TListChartSource;
    property Source: TListChartSource read FSource;
    property HistSource: TListChartSource read FHistSource;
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
    // clDefault = follow the curve color; any other color gives the points their own color.
    property PointColor: TColor read FPointColor write SetPointColor;
    property UseRightAxis: Boolean read FUseRightAxis write SetUseRightAxis default False;
    // Only controls whether the curve is shown; acquisition keeps going.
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
    // History-mode interaction tools: wheel zoom / left-drag zoom box / right-drag pan.
    // The tools are owned by FChart (Owner) and freed with the chart.
    FChartTools: TChartToolset;
    FZoomDrag: TZoomDragTool;
    FZoomWheel: TZoomMouseWheelTool;
    FPanDrag: TPanDragTool;
    // The full visible extent after a history query, used by "restore full range".
    FHistoryFullExtent: TDoubleRect;
    FToolbar: TToolBar;
    FToolImages: TImageList;  // 16x16 toolbar icons (drawn in code, no external image files)
    // History query area laid out on the same row, right of the toolbar: start/end time + quick ranges + query.
    // It sits on the main view, so history curves can be queried without opening the configuration window.
    FHistoryBar: TPanel;
    FHistoryControls: TPanel;
    FHistoryStartPicker: TDateTimePicker;
    FHistoryEndPicker: TDateTimePicker;
    FShowHistoryBar: Boolean;
    FCurves: THMITrendCurves;
    FArchive: THMITagArchive;
    FMode: THMITrendMode;
    // TimeRange = chart refresh period (milliseconds): data is acquired into the collection every SampleInterval,
    // but the chart only repaints and reads the collection this often.
    FTimeRange: Integer;
    // Refresh is decided by counting acquired samples, not by comparing with the "next time":
    // the real TTimer period jitters, and an absolute-time comparison sometimes skips a refresh,
    // which shows up as "an empty slot on the left every now and then". Counting samples is immune to timer jitter.
    FRefreshTicks: Integer;
    FTickCount: Integer;
    FMaxPoints: Integer;
    FMaxHistoryPoints: Integer;  // Maximum points drawn for a history query (0 = no limit), keeps long ranges from freezing
    FHistoryStart: TDateTime;
    FHistoryEnd: TDateTime;
    FSampleInterval: LongWord;
    FShowToolbar: Boolean;
    FShowLegend: Boolean;
    FTimeFormat: string;
    FShowDateMark: Boolean;   // Whether a year-month-day row is shown below the time marks
    FDateMarkFormat: string;  // FormatDateTime format of the date row
    FUpdateTimer: TTimer;
    FStatusLabel: TLabel;
    FConfigFile: string;
    FAutoLoadConfig: Boolean;
    FAxisMin: Double;
    FAxisMax: Double;
    FAutoAxis: Boolean;
    FAxisStep: Double;        // Y-axis tick step, 0 = left to TAChart
    FAxisDecimals: Integer;   // Decimals of the Y-axis tick labels, -1 = auto
    FYMarkSource: TListChartSource;  // Source of the tick values when the step is fixed
    procedure SetArchive(AValue: THMITagArchive);
    procedure ApplyTimeAxis;
    procedure BindTimeMarkSource;
    procedure TrimCurveToMaxPoints(ACurve: THMITrendCurve; AMaxPoints: Integer);
    procedure ApplyLiveRange(ANow: TDateTime);
    procedure UpdateRefreshTicks;
    procedure SetMode(AValue: THMITrendMode);
    procedure SetTimeRange(AValue: Integer);
    procedure SetMaxPoints(AValue: Integer);
    procedure SetMaxHistoryPoints(AValue: Integer);
    procedure SetSampleInterval(AValue: LongWord);
    procedure SetShowToolbar(AValue: Boolean);
    procedure SetShowLegend(AValue: Boolean);
    procedure SetTimeFormat(const AValue: string);
    procedure SetShowDateMark(AValue: Boolean);
    procedure SetDateMarkFormat(const AValue: string);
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
    procedure DecimateHistory(const ATimes, AValues: TDoubleArray;
      AMaxPoints: Integer; out AOutTimes, AOutValues: TDoubleArray);
    // Non-solid pens (dash/dot...) cost Windows GDI much more as the segment count grows;
    // thousands of dashed segments make the main thread unresponsive for a long time. Gives a safe point limit per pen style.
    function EffectiveHistoryPoints(ACurve: THMITrendCurve): Integer;
    procedure UpdateLive;
    procedure CollectLivePoints;
    procedure TrimLiveCollections;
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
    function ResolveConfigFile(const AFileName: string): string;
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
    procedure ExportPDF(const AFileName: string = '');
    procedure SetCurveColor(AIndex: Integer; AColor: TColor);
    procedure SetCurveVisible(AIndex: Integer; AVisible: Boolean);
    procedure ZoomTo(AStartTime, AEndTime: TDateTime);
    property Chart: TChart read FChart;
  published
    // Published to the object inspector: at design time the IDE collection editor adds/removes curves
    // and sets Tag/color/point style... per curve without any code; the setup is saved to the lfm with the form.
    property Curves: THMITrendCurves read FCurves write SetCurves;
    property Archive: THMITagArchive read FArchive write SetArchive;
    property Mode: THMITrendMode read FMode write SetMode default tmLive;
    // Chart repaint period in live mode (milliseconds): acquisition still runs every SampleInterval,
    // but the chart refreshes and reads the collection only every TimeRange milliseconds.
    // E.g. SampleInterval=200, TimeRange=1000 -> one refresh every 5 samples.
    property TimeRange: Integer read FTimeRange write SetTimeRange default 5000;
    // Maximum number of records kept in each curve collection; beyond it the oldest are dropped (circular overwrite).
    property MaxPoints: Integer read FMaxPoints write SetMaxPoints default 3000;
    // Point limit of a history query: a query of several days may return tens of thousands of rows, which would freeze the drawing.
    // Default 3000; beyond it each bucket keeps its extremes (peaks and valleys are kept); 0 = no limit.
    property MaxHistoryPoints: Integer read FMaxHistoryPoints
      write SetMaxHistoryPoints default 3000;
    property HistoryStart: TDateTime read FHistoryStart write FHistoryStart;
    property HistoryEnd: TDateTime read FHistoryEnd write FHistoryEnd;
    property SampleInterval: LongWord read FSampleInterval write SetSampleInterval default 1000;
    property ShowToolbar: Boolean read FShowToolbar write SetShowToolbar default True;
    // Whether the history query area (start/end time + last 5 min/1 hour + query) is shown on the toolbar row.
    property ShowHistoryBar: Boolean read FShowHistoryBar
      write SetShowHistoryBar default True;
    property ShowLegend: Boolean read FShowLegend write SetShowLegend default True;
    property TimeFormat: string read FTimeFormat write SetTimeFormat;
    // Shows a year + month-day row below the time marks, so you do not have to guess the day when viewing across days.
    // TAChart label drawing already supports line breaks: first line the time, second the date,
    // both on the same tick position; the label height is computed by TAChart.
    property ShowDateMark: Boolean read FShowDateMark write SetShowDateMark default True;
    property DateMarkFormat: string read FDateMarkFormat write SetDateMarkFormat;
    property ConfigFile: string read FConfigFile write FConfigFile;
    // When checked, the curve configuration is read from the INI when the form loads (the file "Save config" writes in the configuration window).
    // So not even one line of AddTag is needed at runtime; without the INI the curves of the lfm are kept.
    property AutoLoadConfig: Boolean read FAutoLoadConfig
      write FAutoLoadConfig default False;
    // Y-axis value range. With AutoAxis=True (default) TAChart follows the data;
    // only when set to False are AxisMin(0)/AxisMax(100) used as a fixed range.
    // An invalid range (Max <= Min) falls back to auto-scale, so TAChart does not expand the degenerate range
    // to -1..1 and lock the curves. These three can also be changed at runtime in the configuration window.
    property AxisMin: Double read FAxisMin write SetAxisMin;
    property AxisMax: Double read FAxisMax write SetAxisMax;
    property AutoAxis: Boolean read FAutoAxis write SetAutoAxis default True;
    // Y-axis tick "resolution":
    //  AxisStep    = value of each division (e.g. 10, 0.5, 0.1); 0 lets TAChart pick a nice step.
    //  AxisDecimals= decimals kept in the tick labels (e.g. 2 -> 12.34); -1 = auto.
    // Both apply to all left/right value axes and can also be changed at runtime in the configuration window.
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
  { Toolbar icons: the shapes are described on a 16x16 base grid, then scaled to the real size.
    Redrawing instead of stretching a bitmap keeps the lines sharp when enlarged. }
  TOOL_ICON_BASE = 16;
  TOOL_ICON_SIZE = 24;
  { Common top bar height. Toolbar icons, date pickers and quick buttons are all centered vertically on it,
    avoiding "icons too high, edit boxes too low". }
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
  FHistSource := TListChartSource.Create(nil);
  FSeries := nil;
end;

destructor THMITrendCurve.Destroy;
begin
  FreeAndNil(FSeries);
  FreeAndNil(FSource);
  FreeAndNil(FHistSource);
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

procedure THMITrendCurve.ClearHistPoints;
begin
  if Assigned(FHistSource) then FHistSource.Clear;
end;

procedure THMITrendCurve.AddHistPoint(ATime: TDateTime; AValue: Double);
begin
  if Assigned(FHistSource) then FHistSource.Add(ATime, AValue);
end;

procedure THMITrendCurve.BeginHistUpdate;
begin
  if Assigned(FHistSource) then FHistSource.BeginUpdate;
end;

procedure THMITrendCurve.EndHistUpdate;
begin
  if Assigned(FHistSource) then FHistSource.EndUpdate;
end;

procedure THMITrendCurve.SnapshotLiveToHist;
var
  i: Integer;
begin
  if (not Assigned(FSource)) or (not Assigned(FHistSource)) then Exit;
  FHistSource.BeginUpdate;
  try
    FHistSource.Clear;
    for i := 0 to FSource.Count - 1 do
      FHistSource.Add(FSource.Item[i]^.X, FSource.Item[i]^.Y);
  finally
    FHistSource.EndUpdate;
  end;
end;

{ Switches the data source a curve is actually bound to. The TLineSeries is not rebuilt and the acquisition
  collection is untouched, so going back and forth between history and live loses no data and costs no rebuild. }
procedure THMITrendCurve.SetDisplayMode(AHistory: Boolean);
var
  target: TListChartSource;
begin
  if AHistory then target := FHistSource else target := FSource;
  if not Assigned(FSeries) then Exit;
  if FSeries.Source = target then Exit;
  FSeries.Source := target;
end;

function THMITrendCurve.DisplaySource: TListChartSource;
begin
  if Assigned(FSeries) and (FSeries.Source is TListChartSource) then
    Result := TListChartSource(FSeries.Source)
  else
    Result := FSource;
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
    // Points follow the curve color by default; refresh the point markers when the curve color changes.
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
    // When point markers are turned on for the first time, apply shape/size/color too,
    // otherwise TAChart's default 4px square is barely visible.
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
  // HorizSize/VertSize are radii: 5 means a point about 10px across.
  p.HorizSize := FPointSize;
  p.VertSize := FPointSize;
  p.Brush.Style := bsSolid;
  p.Pen.Width := 1;
  if FPointColor = clDefault then
  begin
    // Follow the curve color: ocBrush/ocPen make TAChart use the series color for brush
    // and pen, so the dot has a border of the same color and is not hidden by a 2px line.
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
  FTimeRange := 5000;       // Chart refresh period: by default repaint every 5000 milliseconds (5 seconds)
  FMaxPoints := 3000;       // Each curve collection keeps at most 3000 records
  FMaxHistoryPoints := 3000; // Drawing limit of a history query, keeps long ranges from freezing
  FSampleInterval := 1000;
  UpdateRefreshTicks;       // Converts the refresh period into "refresh every N samples"
  FTickCount := 0;
  FShowToolbar := True;
  FShowLegend := True;
  FTimeFormat := 'hh:nn:ss';
  FShowDateMark := True;
  FDateMarkFormat := 'yyyy-mm-dd';
  FAutoAxis := True;
  // Default limits used when the Y axis is fixed. They must form a valid range: if both were left at 0
  // and the user only set AutoAxis to False without limits, TAChart would expand the degenerate
  // Min=Max=0 range by DEFAULT_WIDTH=2 to -1..1 (see GetFullExtent in tagraph.pas),
  // which looks like "the maximum is stuck at +/-1".
  FAxisMin := 0;
  FAxisMax := 100;
  FAxisStep := 0;        // 0 = automatic ticks
  FAxisDecimals := -1;   // -1 = TAChart picks the decimals
  // The history query range has nothing to do with the refresh period; default is the last hour.
  FHistoryStart := Now - 1 / 24;
  FHistoryEnd := Now;

  FChart := TChart.Create(Self);
  FChart.Parent := Self;
  FChart.Align := alClient;
  FChart.Legend.Visible := FShowLegend;
  // The X axis has a single rule: the marks come straight from the curve collection. Each record is
  // (acquisition time, value); once BottomAxis.Marks.Source is bound to that collection (see
  // BindTimeMarkSource), each time label matches a real acquired sample exactly,
  // and no mark count/spacing setting is needed.
  FChart.BottomAxis.Marks.Style := smsValue;
  // TAChart Marks.Format uses Format() placeholders, not a date format string.
  // Times are formatted with FormatDateTime in OnGetMarkText, so the default placeholder stays here.
  FChart.BottomAxis.OnGetMarkText := @GetMarkText;
  FChart.BottomAxis.Title.Caption := 'Time';
  FChart.LeftAxis.Title.Caption := 'Value';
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
  // Top bar container: on the left the live/history/configuration/export/PDF icon toolbar,
  // right next to it the history query controls (see BuildHistoryBar).
  // The whole top bar shares one center line: toolbar buttons, labels, date pickers and quick buttons all
  // compute Top as (TOPBAR_HEIGHT - control height) / 2, so icons and time pickers are exactly aligned.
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
  // Icon buttons: icon only, no text; the Hint explains the function on hover.
  // TToolBar sets the button width through ButtonWidth; the Width of a single TToolButton is overridden.
  FToolbar.Images := FToolImages;
  FToolbar.ButtonWidth := 34;
  FToolbar.Width := 5 * 34 + 4;
  FToolbar.Height := TOPBAR_HEIGHT;
  FToolbar.ShowCaptions := False;
  // Important: by default EdgeBorders=[ebTop] and ButtonHeight=22 put the buttons against the top edge,
  // with the icon centers clearly above the date pickers on the right. Removing the top border and letting the
  // buttons fill the row centers the icons in the buttons, right on the center line of the top bar.
  FToolbar.EdgeBorders := [];
  FToolbar.AutoSize := False;
  FToolbar.ButtonHeight := TOPBAR_HEIGHT;
  // LCL ShowHint is overridden by ParentShowHint: turn inheritance off explicitly so the hints work.
  FToolbar.ParentShowHint := False;
  FToolbar.ShowHint := True;
  // Note: TToolButton is a TGraphicControl; a click fires only the button's own OnClick
  // (Sender = the button), never TToolBar.OnClick. The event must be bound to each button,
  // otherwise none of the toolbar buttons (live/history/configuration/export/PDF) react to clicks.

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
  // Marks.Source points to the curve's own data collection: drop the reference before freeing the curves,
  // so FChart does not touch a freed object while being destroyed.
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

  { Shapes are still written on the 16x16 base grid and scaled to TOOL_ICON_SIZE.
    Redrawing instead of stretching a bitmap keeps the edges sharp when enlarged. }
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
    // Magenta is the transparent background (no icon below uses magenta); after AddMasked only the shape remains.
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
  // 0 live: green circle + white play triangle
  Prepare;
  bmp.Canvas.Brush.Color := clLime;
  bmp.Canvas.Pen.Color := clGreen;
  bmp.Canvas.Ellipse(Sc(1), Sc(1), Sc(15), Sc(15));
  bmp.Canvas.Brush.Color := clWhite;
  bmp.Canvas.Pen.Color := clWhite;
  bmp.Canvas.Polygon([Point(Sc(6), Sc(4)), Point(Sc(6), Sc(12)),
                      Point(Sc(12), Sc(8))]);
  Finish;
  // 1 history: clock
  Prepare;
  bmp.Canvas.Brush.Color := clWhite;
  bmp.Canvas.Pen.Color := clNavy;
  bmp.Canvas.Ellipse(Sc(1), Sc(1), Sc(15), Sc(15));
  bmp.Canvas.MoveTo(Sc(8), Sc(8));
  bmp.Canvas.LineTo(Sc(8), Sc(4));
  bmp.Canvas.MoveTo(Sc(8), Sc(8));
  bmp.Canvas.LineTo(Sc(11), Sc(10));
  Finish;
  // 2 configuration: gear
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
  // 3 export: table + down arrow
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
  // 4 PDF: white text on red, distinct from the green arrow (CSV)
  Prepare;
  bmp.Canvas.Brush.Color := clRed;
  bmp.Canvas.Pen.Color := clMaroon;
  bmp.Canvas.Rectangle(Sc(2), Sc(1), Sc(14), Sc(15));
  bmp.Canvas.Brush.Style := bsClear;
  bmp.Canvas.Font.Color := clWhite;
  bmp.Canvas.Font.Size := 7;
  bmp.Canvas.Font.Style := [fsBold];
  bmp.Canvas.TextOut(Sc(2), Sc(5), 'PDF');
  Finish;
end;

procedure THMITrendViewer.BuildToolbar;

  function AddButton(const AHint: string; AImageIndex, ATag: Integer): TToolButton;
  begin
    Result := TToolButton.Create(FToolbar);
    Result.Parent := FToolbar;
    Result.Caption := '';          // Icon-only button, the text goes to the Hint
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
  AddButton('Live: switch to real-time mode', 0, 0);
  AddButton('History: switch to history query', 1, 1);
  AddButton('Configuration: add/remove curves, set colors and point styles', 2, 2);
  AddButton('Export: save the curve data as CSV', 3, 3);
  AddButton('PDF: save the chart as displayed to a PDF', 4, 4);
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
    2: ShowConfigDialog;   // Save / save as / load / open configuration are all in that window
    3: ExportCSV;   // Includes the save dialog, the status bar and the result message
    4: ExportPDF;   // Includes the save dialog, the status bar and the result message
  end;
end;

procedure THMITrendViewer.BuildHistoryBar;
const
  { The controls on the right share one height and one vertical center: every control is centered on
    TOPBAR_HEIGHT/2, exactly like the icon buttons on the left. }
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
    Result.Layout := tlCenter;   // Text centered vertically in the label box
    Inc(xHistory, 56);
  end;

  function AddPicker(ADateTime: TDateTime): TDateTimePicker;
  begin
    // Date/time picker from the DateTimeCtrls package: the arrow on the right opens a calendar, no typing needed.
    Result := TDateTimePicker.Create(FHistoryControls);
    Result.Parent := FHistoryControls;
    Result.Kind := dtkDateTime;
    Result.TimeFormat := tf24;
    Result.TimeDisplay := tdHMS;   // Keep seconds, the same precision as the archive records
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
  // Coordinates are relative to FHistoryControls (which fills the rest of the toolbar on the right).
  xHistory := 8;
  AddLabel('Start');
  FHistoryStartPicker := AddPicker(FHistoryStart);
  AddLabel('End');
  FHistoryEndPicker := AddPicker(FHistoryEnd);
  AddButton('Last 5 min', 78, 5, @HistoryRecentClick);
  AddButton('Last 1 hour', 78, 60, @HistoryRecentClick);
  AddButton('Query >>', 70, 0, @HistoryQueryClick);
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
    FStatusLabel.Caption := 'History query failed: end time must be after start time.';
    Exit;
  end;
  ZoomTo(t0, t1);
end;

procedure THMITrendViewer.SetShowHistoryBar(AValue: Boolean);
begin
  if FShowHistoryBar = AValue then Exit;
  FShowHistoryBar := AValue;
  // Hide only the query controls; the toolbar buttons stay.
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
  // While the lfm properties are streamed the setters may run before FChart exists; apply the Y-axis
  // range once more here (idempotent) so AutoAxis/AxisMin/AxisMax always take effect at startup.
  ApplyAxis;
  FChart.Legend.Visible := FShowLegend;
  FToolbar.Visible := FShowToolbar;
  // Align the history query area with the final property values in Loaded (lfm streaming may come after Create).
  FHistoryControls.Visible := FShowHistoryBar;
  FHistoryStartPicker.DateTime := FHistoryStart;
  FHistoryEndPicker.DateTime := FHistoryEnd;
  // With AutoLoadConfig checked at design time, the curve configuration is read from the INI here,
  // replacing the AddTag calls in FormCreate. LoadConfig rebuilds the curves itself.
  if FAutoLoadConfig then LoadConfig;
  RebuildSeries;
  // The acquisition timer runs in both modes: in history mode it only accumulates data without repainting,
  // so no data from the time away is lost when switching back from history to live (no gap).
  FUpdateTimer.Enabled := True;
  if FMode = tmLive then
    UpdateLive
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
var
  i: Integer;
  ext: TDoubleRect;
  keepMin, keepMax: Double;
  hasData: Boolean;
begin
  if FMode = AValue then Exit;
  FMode := AValue;
  if FMode = tmLive then
  begin
    // Back to live: the display source goes back to the acquisition collection (it kept growing in history mode, nothing missing),
    // restore the Range-driven scrolling window and refresh once right away.
    for i := 0 to FCurves.Count - 1 do
      FCurves.Items[i].SetDisplayMode(False);
    FTickCount := FRefreshTicks;
    FUpdateTimer.Enabled := True;
    UpdateLive;
  end
  else
  begin
    // To history: first copy the current chart as a snapshot and switch the display source to the snapshot collection.
    // The acquisition collection is left alone and keeps accumulating, so nothing is cleared and there is no gap.
    // Record the current visible range before turning off the X-axis Range and restore it after switching,
    // so the chart stays as it was "the moment history was clicked" instead of jumping to the full range.
    keepMin := FChart.BottomAxis.Range.Min;
    keepMax := FChart.BottomAxis.Range.Max;
    hasData := keepMax > keepMin;
    for i := 0 to FCurves.Count - 1 do
    begin
      FCurves.Items[i].SnapshotLiveToHist;
      FCurves.Items[i].SetDisplayMode(True);
    end;
    ApplyInteractionMode;   // Turns off the Range driver; LogicalExtent takes over
    BindTimeMarkSource;
    FChart.ZoomFull(True);
    ext := FChart.LogicalExtent;
    if hasData then
    begin
      ext.a.X := keepMin;
      ext.b.X := keepMax;
    end;
    FHistoryFullExtent := ext;
    FChart.LogicalExtent := ext;
    FChart.Invalidate;
    FStatusLabel.Caption := Format(
      'History - current frame frozen (still sampling every %d ms in the background) - set start/end and click "Query >>" to see archive data',
      [FSampleInterval]);
  end;
end;

procedure THMITrendViewer.SetTimeRange(AValue: Integer);
begin
  if AValue < 0 then AValue := 0;
  if FTimeRange = AValue then Exit;
  FTimeRange := AValue;
  // The refresh period changed: recompute the sample count and refresh on the next tick right away.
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
  // When the limit is lowered, trim the existing data at once so old data does not linger in the collection.
  if Assigned(FCurves) then
    for i := 0 to FCurves.Count - 1 do
      TrimCurveToMaxPoints(FCurves.Items[i], FMaxPoints);
  if Assigned(FChart) then FChart.Invalidate;
end;

procedure THMITrendViewer.SetMaxHistoryPoints(AValue: Integer);
begin
  if AValue < 0 then AValue := 0;
  if FMaxHistoryPoints = AValue then Exit;
  FMaxHistoryPoints := AValue;
  // If history is being viewed, query again with the new limit so the effect is seen at once.
  if (FMode = tmHistory) and Assigned(FArchive) then UpdateHistory;
end;

procedure THMITrendViewer.SetSampleInterval(AValue: LongWord);
begin
  if AValue = 0 then AValue := 1;
  if FSampleInterval = AValue then Exit;
  FSampleInterval := AValue;
  FUpdateTimer.Interval := FSampleInterval;
  // The acquisition period changed, so the sample count for the same refresh period changes too.
  UpdateRefreshTicks;
  FTickCount := 0;
end;

procedure THMITrendViewer.UpdateRefreshTicks;
var
  n: Integer;
begin
  // Converts the "refresh period (milliseconds)" into "refresh every N acquired samples".
  // Counting samples is immune to the real TTimer jitter: with a 1000 ms refresh and 1000 ms acquisition
  // it refreshes on every sample, and a timer firing a little early never skips a refresh.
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
  // The label text is built from FTimeFormat in OnGetMarkText; only a repaint is needed here.
  FChart.Invalidate;
end;

procedure THMITrendViewer.SetShowDateMark(AValue: Boolean);
begin
  if FShowDateMark = AValue then Exit;
  FShowDateMark := AValue;
  FChart.Invalidate;
end;

procedure THMITrendViewer.SetDateMarkFormat(const AValue: string);
begin
  if FDateMarkFormat = AValue then Exit;
  FDateMarkFormat := AValue;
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
  // Records are appended to the collection in increasing time. It is both the curve data and the X-axis mark source; if it only grew,
  // a long run would pile up hundreds of thousands of records, using memory and slowing down every repaint.
  // Beyond MaxPoints the oldest records at the head are dropped, i.e. circular overwrite.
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
  // In live mode the X-axis range = earliest..latest time actually in the collection,
  // so each refresh draws every record of the collection, naturally aligned with the marks.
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
    // No data yet: show an empty stretch of time axis first, so the Range does not degenerate.
    FChart.BottomAxis.Range.Min := ANow - 60 / 86400;
    FChart.BottomAxis.Range.Max := ANow;
    Exit;
  end;

  t0 := src.Item[0]^.X;
  t1 := src.Item[src.Count - 1]^.X;
  if t1 - t0 < 1 / 86400 then
  begin
    // Only one point (or a span under 1 second): open a visible range centered on it.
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
  // The X-axis marks are driven entirely by the curve collection (see BindTimeMarkSource); Intervals
  // no longer computes nice steps, and no "label count/spacing" setting is needed.
  // Only two automatic anti-overlap guards are kept:
  // 1) aipUseMinLength: while TAChart walks the collection to make the marks it skips records
  //    that are too close in pixels (IsTooClose in ValuesInRange);
  // 2) opHideNeighbour: at drawing time, neighbouring time texts that would still overlap are hidden.
  ip := FChart.BottomAxis.Intervals;
  ip.Options := [aipUseMinLength];
  // An hh:nn:ss text is about 55~60px wide; the minimum pixel distance between marks is 65px.
  ip.MinLength := 65;
  FChart.BottomAxis.Marks.OverlapPolicy := opHideNeighbour;
end;

procedure THMITrendViewer.BindTimeMarkSource;
var
  i: Integer;
  src: TListChartSource;
begin
  if not Assigned(FChart) then Exit;
  // The curve and the X-axis marks read the same collection: each record is (acquisition time, value);
  // TAChart uses the record X as the mark value and OnGetMarkText formats it as time text,
  // so every time label matches a real acquired sample exactly, with no configuration.
  // All curves are sampled in the same timer tick with the same timestamp, so any one of them will do.
  // Note: it must be the collection **currently displayed**: the history/frozen one in history mode,
  // the acquisition one in live mode, otherwise marks and curves would not match.
  src := nil;
  for i := 0 to FCurves.Count - 1 do
    if Assigned(FCurves.Items[i].DisplaySource) and
       (FCurves.Items[i].DisplaySource.Count > 0) then
    begin
      src := FCurves.Items[i].DisplaySource;
      Break;
    end;
  if src = nil then
    for i := 0 to FCurves.Count - 1 do
      if Assigned(FCurves.Items[i].DisplaySource) then
      begin
        src := FCurves.Items[i].DisplaySource;
        Break;
      end;
  if FChart.BottomAxis.Marks.Source <> src then
    FChart.BottomAxis.Marks.Source := src;
end;

procedure THMITrendViewer.RebuildSeries;
var
  i: Integer;
  c: THMITrendCurve;
  inHist: Boolean;
begin
  // Drop the old binding first: RemoveTag / RemoveAllTags / SetCurves may free
  // the data collection of the curve Marks.Source currently points to.
  if Assigned(FChart) then
    FChart.BottomAxis.Marks.Source := nil;
  inHist := (FMode = tmHistory);
  for i := 0 to FCurves.Count - 1 do
  begin
    c := FCurves.Items[i];
    if not Assigned(c.Series) then
    begin
      c.FSeries := TLineSeries.Create(FChart);
      FChart.AddSeries(c.FSeries);
    end
    else
      c.Series.Source := nil;   // The old Source may have been freed with a previous curve; drop it first
    // After rebuilding, set the data source for the current mode, so new curves are not bound to the acquisition collection in history mode.
    c.SetDisplayMode(inHist);
    ApplyCurveStyle(c);
  end;
  // After curves are added or removed, bind the X-axis marks again to the data collection of the current first curve.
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
  // The Y-axis range is fixed only when auto-scale is off and the limits are valid.
  // If the user only set AutoAxis to False without filling AxisMin/AxisMax (both equal, or
  // the maximum smaller), TAChart expands the degenerate range to -1..1 and pins the curves to +/-1.
  // In that case fall back to auto-scale instead of locking a meaningless range.
  fixed := (not FAutoAxis) and (FAxisMax > FAxisMin);
  // Applies to the existing left/right value axes (curves with UseRightAxis checked use the right axis).
  // Only axes that exist are visited; RightAxis is never created here, so no missing axis is referenced.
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
  // The Y-axis tick resolution (step / decimals) is applied together with the range.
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
  // Rebuild from an empty collection every time, so repeated refreshes do not duplicate the tick values.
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

    // Decimals: TAChart Marks.Format goes through Format(), whose first argument is the value itself.
    // For a vertical axis it is the tick value (see ValuesInRange.Put in tacustomsource.pas),
    // so %.Nf sets the decimals of the Y-axis labels exactly; an empty string restores the automatic format.
    ax.Marks.Format := fmt;

    if step > 0 then
    begin
      // Fixed tick step: from lo, one tick every step over the axis range actually displayed.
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
      // At most 500 ticks, so a tiny step cannot blow up the collection.
      n := 0;
      v := Math.Ceil(lo / step) * step;
      while (v <= hi + step * 1e-6) and (n < 500) do
      begin
        // For a vertical axis ListChartSource uses Y as the tick value; X is only a placeholder.
        FYMarkSource.Add(0, v);
        Inc(n);
        v := v + step;
      end;
      ax.Marks.Source := FYMarkSource;
    end
    else
      ax.Marks.Source := nil;  // 0 = back to TAChart automatic nice steps
  end;
end;

procedure THMITrendViewer.TimerElapsed(Sender: TObject);
begin
  { The acquisition timer does **not stop** in history mode: every tick still reads the tags and appends to the acquisition collection,
    it just does not repaint the chart (the history view stays frozen on the snapshot). So when switching back to live
    the collection already holds everything from the time away, and the curve has no gap. }
  if FMode = tmLive then
    UpdateLive
  else
  begin
    CollectLivePoints;      // Keep acquiring in the background, so switching back to live is seamless
    TrimLiveCollections;    // Enforce MaxPoints, so a long stay in history mode does not grow without bound
  end;
end;

{ Acquire without refreshing: read every tag once and append to the acquisition collection.
  Called on every tick in history mode, so the background data stays continuous.
  Note: **no trimming** here: in live mode the X-axis Range is only updated at refresh time;
  dropping the oldest point on every tick would open an empty slot on the left between two refreshes
  (see the explanation in UpdateLive). Each mode trims at its own refresh point.

  De-duplication: SetMode refreshes at once when switching back to live; if the timer fires right then,
  two points with almost the same time would be inserted within a few dozen milliseconds. A point closer than 1/4
  of the sample period to the previous one is skipped, so no overlapping points appear on the chart. }
procedure THMITrendViewer.CollectLivePoints;
var
  i: Integer;
  c: THMITrendCurve;
  t: TDateTime;
  v: Double;
  minGap: Double;
begin
  t := Now;
  minGap := FSampleInterval / 4 / 86400000;   // milliseconds -> TDateTime (days)
  for i := 0 to FCurves.Count - 1 do
  begin
    c := FCurves.Items[i];
    if not Assigned(c.Tag) then Continue;
    if Assigned(c.Source) and (c.Source.Count > 0) and
       (Abs(t - c.Source.Item[c.Source.Count - 1]^.X) < minGap) then
      Continue;
    v := c.Tag.Value;
    if IsNan(v) then Continue;
    c.AddPoint(t, v);
  end;
end;

procedure THMITrendViewer.UpdateLive;
var
  i, n: Integer;
  t: TDateTime;
begin
  // 1) Acquire: every tick reads the tags and appends (current time, value) to the acquisition collection.
  //    **No MaxPoints trimming** here. The X-axis Range is only updated at refresh time;
  //    if every tick dropped the oldest points by MaxPoints, the left end of the collection would keep
  //    moving forward between two refreshes while Range.Min stays at the old position, and the chart would show
  //    an empty stretch on the left (getting wider over time, jumping back at the refresh).
  //    Trimming happens only at refresh time, so the point at Range.Min always stays in the collection.
  CollectLivePoints;
  t := Now;

  // 2) Refresh: decide whether the refresh period was reached by counting samples (refresh every
  //    FRefreshTicks samples), not by comparing absolute times -- a TTimer firing a few ms early makes
  //    "t < next refresh time" true, that refresh is skipped, and once the old point between two samples
  //    is dropped an empty slot appears on the left. Counting samples is not affected by timer jitter.
  Inc(FTickCount);
  if FTickCount < FRefreshTicks then
    Exit;
  FTickCount := 0;

  // Live mode: restore the Range-driven X axis and clear any zoom left over from history mode.
  ApplyInteractionMode;

  // First trim the oldest records by MaxPoints, then use the first/last of what is left as the X-axis range,
  // so the refreshed curve fills the plot area exactly, with no empty space on either side.
  for i := 0 to FCurves.Count - 1 do
    TrimCurveToMaxPoints(FCurves.Items[i], FMaxPoints);

  ApplyLiveRange(t);
  ApplyAxis;
  // The mark source is the curve collection itself; bind it again after the refresh (idempotent),
  // so it still points to a curve with data after curves are added or removed.
  BindTimeMarkSource;
  FChart.Invalidate;
  // Also show the current number of points: once the collection reaches MaxPoints it stops growing (the oldest are pushed out),
  // which shows directly whether the circular overwrite works.
  n := 0;
  for i := 0 to FCurves.Count - 1 do
    if Assigned(FCurves.Items[i].Source) and (FCurves.Items[i].Source.Count > 0) then
    begin
      n := FCurves.Items[i].Source.Count;
      Break;
    end;
  FStatusLabel.Caption := Format('Live - %d curve(s) - sampling every %d ms - refresh every %d ms - %d/%d points',
    [FCurves.Count, FSampleInterval, FTimeRange, n, FMaxPoints]);
end;

{ Decimates the huge number of points of a long query down to the limit.
  The time span is split into equal buckets and each bucket keeps only its minimum and maximum: peaks and valleys are kept,
  the curve has the same shape as the raw trend, and tens of thousands of points become a few thousand, so drawing no longer freezes.
  The input is in ascending time order (ORDER BY ts in QueryRaw), so the output is ascending too. }
function THMITrendViewer.EffectiveHistoryPoints(ACurve: THMITrendCurve): Integer;
const
  // Windows GDI draws dashed segments in super-linear time: 2500 psDash segments were measured to freeze the main thread for tens of seconds,
  // while a solid line of 3000 points is instant. Non-solid pens are all limited to 500 points.
  DASHED_SAFE_POINTS = 500;
begin
  Result := FMaxHistoryPoints;
  if (Result <= 0) then Exit;  // The user explicitly asked for no limit
  if ACurve.LineStyle <> psSolid then
    Result := Min(Result, DASHED_SAFE_POINTS);
end;

procedure THMITrendViewer.DecimateHistory(const ATimes, AValues: TDoubleArray;
  AMaxPoints: Integer; out AOutTimes, AOutValues: TDoubleArray);
var
  n, maxPts, buckets, b, i, first, last, imin, imax, k: Integer;
begin
  n := Length(ATimes);
  maxPts := AMaxPoints;
  if (maxPts <= 0) or (n <= maxPts) then
  begin
    AOutTimes := ATimes;
    AOutValues := AValues;
    Exit;
  end;
  buckets := maxPts div 2;
  if buckets < 1 then buckets := 1;
  SetLength(AOutTimes, maxPts);
  SetLength(AOutValues, maxPts);
  k := 0;
  for b := 0 to buckets - 1 do
  begin
    first := (b * n) div buckets;
    last := ((b + 1) * n) div buckets - 1;
    if last >= n then last := n - 1;
    if first > last then Continue;
    imin := first;
    imax := first;
    for i := first + 1 to last do
    begin
      if AValues[i] < AValues[imin] then imin := i;
      if AValues[i] > AValues[imax] then imax := i;
    end;
    // Emit the extreme points in their original time order, so X stays monotonic.
    if imin <= imax then
    begin
      if (k < maxPts) and (imin <> imax) then
      begin
        AOutTimes[k] := ATimes[imin]; AOutValues[k] := AValues[imin]; Inc(k);
      end;
      if k < maxPts then
      begin
        AOutTimes[k] := ATimes[imax]; AOutValues[k] := AValues[imax]; Inc(k);
      end;
    end
    else
    begin
      if k < maxPts then
      begin
        AOutTimes[k] := ATimes[imax]; AOutValues[k] := AValues[imax]; Inc(k);
      end;
      if (k < maxPts) and (imin <> imax) then
      begin
        AOutTimes[k] := ATimes[imin]; AOutValues[k] := AValues[imin]; Inc(k);
      end;
    end;
  end;
  SetLength(AOutTimes, k);
  SetLength(AOutValues, k);
end;

procedure THMITrendViewer.UpdateHistory;
var
  i, j: Integer;
  c: THMITrendCurve;
  times, values, drawTimes, drawValues: TDoubleArray;
  minT, maxT: Double;
  hasData: Boolean;
  ext: TDoubleRect;
begin
  // The mode-dependent tool switches and X-axis range policy are handled here in one place (idempotent),
  // so SetMode / ZoomTo / Loaded all enter history mode the same way.
  ApplyInteractionMode;
  if not Assigned(FArchive) then
  begin
    FStatusLabel.Caption := 'History mode: no archive component connected';
    Exit;
  end;
  hasData := False;
  minT := 0;
  maxT := 0;
  for i := 0 to FCurves.Count - 1 do
  begin
    c := FCurves.Items[i];
    // Only the history collection is touched: the acquisition collection (live data) is unaffected and usable at once when switching back to live.
    c.ClearHistPoints;
    c.SetDisplayMode(True);
    if FArchive.QueryRaw(c.TagName, FHistoryStart, FHistoryEnd, times, values) then
    begin
      // A long range may return tens of thousands of rows: decimate to the limit before drawing, and fill in bulk to avoid a Notify per row.
      DecimateHistory(times, values, EffectiveHistoryPoints(c), drawTimes, drawValues);
      c.BeginHistUpdate;
      try
        for j := 0 to High(drawTimes) do
        begin
          c.AddHistPoint(drawTimes[j], drawValues[j]);
          if (not hasData) or (drawTimes[j] < minT) then minT := drawTimes[j];
          if (not hasData) or (drawTimes[j] > maxT) then maxT := drawTimes[j];
          hasData := True;
        end;
      finally
        c.EndHistUpdate;
      end;
    end;
  end;

  // The X axis of history curves is scaled to the records actually found, not forced to the query range:
  // otherwise a 1-hour query with only a dozen seconds of data would squeeze every point into one pixel in the middle,
  // looking like there is no history at all. With a single record keep 30 seconds on each side, so it can be seen.
  // LogicalExtent is used here instead of a fixed Axis.Range: a fixed Range would clip
  // the ChartTools zoom/pan, and history mode needs a writable visible extent.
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
  // First clear the zoom left by the previous query, so TAChart computes the full logical extent from the current
  // data / Y-axis settings, then override X with the actual record time span, the baseline for "restore full range".
  FChart.ZoomFull(True);
  ext := FChart.LogicalExtent;
  ext.a.X := minT;
  ext.b.X := maxT;
  FHistoryFullExtent := ext;
  FChart.LogicalExtent := ext;
  FChart.Invalidate;
  if hasData then
    FStatusLabel.Caption := Format('History - %s ~ %s - %d curve(s) - data %s ~ %s',
      [FormatDateTime('yyyy-mm-dd hh:nn:ss', FHistoryStart),
       FormatDateTime('hh:nn:ss', FHistoryEnd), FCurves.Count,
       FormatDateTime('hh:nn:ss', minT), FormatDateTime('hh:nn:ss', maxT)])
      + ' - wheel: zoom / left-drag: zoom box / right-drag: pan / double-click: restore'
  else
    FStatusLabel.Caption := Format('History - %s ~ %s - %d curve(s) - no records (check the archive Active / TagName / time range)',
      [FormatDateTime('yyyy-mm-dd hh:nn:ss', FHistoryStart),
       FormatDateTime('hh:nn:ss', FHistoryEnd), FCurves.Count])
      + ' - wheel: zoom / left-drag: zoom box / right-drag: pan / double-click: restore';
end;

procedure THMITrendViewer.RefreshData;
begin
  if FMode = tmLive then
  begin
    FTickCount := FRefreshTicks;   // Force an immediate refresh, without waiting for the refresh period
    UpdateLive;
  end
  else
    UpdateHistory;
end;

{ Periodically trims the acquisition collection in history mode: it keeps growing during a long stay in history,
  so circular overwrite by MaxPoints is enough, keeping the most recent data for when live mode returns. }
procedure THMITrendViewer.TrimLiveCollections;
var
  i: Integer;
begin
  for i := 0 to FCurves.Count - 1 do
    TrimCurveToMaxPoints(FCurves.Items[i], FMaxPoints);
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
  // mod binds tighter than minus, so the parentheses are required, otherwise the 9th curve onward is out of the array bounds.
  Result.Color := Palette[(FCurves.Count - 1) mod Length(Palette)];
  RebuildSeries;
  // When the control is created in code at runtime Loaded never fires, so the timer would not start.
  // Make sure the live-mode sampling timer is on after a curve is added.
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
  // Only history mode needs interaction: the wheel zooms around the pointer, left-drag zooms a box,
  // right-drag pans. Live mode resets the range on every refresh, so the tools must be disabled there,
  // otherwise the user's zoom would be wiped out by the next acquisition (switched in ApplyInteractionMode).
  FChartTools := TChartToolset.Create(FChart);
  FChart.Toolset := FChartTools;

  FZoomWheel := TZoomMouseWheelTool.Create(FChart);
  FZoomWheel.Toolset := FChartTools;
  FZoomWheel.Shift := [];
  // The TAChart default ZoomFactor=1.0 means no zoom; a step must be given explicitly.
  // Its MouseWheelUp uses 1/ZoomFactor and MouseWheelDown uses ZoomFactor,
  // so a value < 1 is needed for the usual "scroll up = zoom in".
  FZoomWheel.ZoomFactor := 1 / 1.2;
  // The Y factor = ZoomFactor*ZoomRatio (divided by ZoomRatio when scrolling up);
  // keeping it at exactly 1 makes the wheel zoom only the time axis, leaving the Y-axis ticks alone.
  FZoomWheel.ZoomRatio := 1 / FZoomWheel.ZoomFactor;
  FZoomWheel.FixedPoint := True;   // Zoom around the mouse position
  FZoomWheel.Enabled := False;

  FZoomDrag := TZoomDragTool.Create(FChart);
  FZoomDrag.Toolset := FChartTools;
  FZoomDrag.Shift := [ssLeft];
  // The zoom box zooms only the time axis: Y stays at the full data range, so it is not stretched vertically.
  FZoomDrag.RatioLimit := zrlFixedY;
  // The default RestoreExtentOn includes zreClick (a single left click restores), which is easy to hit by accident;
  // restoring is left to the double-click, so all of these are turned off here.
  FZoomDrag.RestoreExtentOn := [];
  FZoomDrag.Enabled := False;

  FPanDrag := TPanDragTool.Create(FChart);
  FPanDrag.Toolset := FChartTools;
  FPanDrag.Shift := [ssRight];
  FPanDrag.Directions := [pdLeft, pdRight];  // Pan left/right along the time axis only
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
    // A fixed Axis.Range would clip the visible range changed by ChartTools, so history mode
    // must turn off the X-axis Range and let LogicalExtent drive it (see UpdateHistory).
    FChart.BottomAxis.Range.UseMin := False;
    FChart.BottomAxis.Range.UseMax := False;
  end
  else
  begin
    // Back to live: restore the Range-driven scrolling window and clear the zoom left by history mode.
    FChart.BottomAxis.Range.UseMin := True;
    FChart.BottomAxis.Range.UseMax := True;
    FChart.ZoomFull(True);
  end;
end;

procedure THMITrendViewer.ResetHistoryView;
begin
  if not Assigned(FChart) then Exit;
  FChart.LogicalExtent := FHistoryFullExtent;
  FStatusLabel.Caption := 'History - full range restored - wheel: zoom / left-drag: zoom box / right-drag: pan / double-click: restore';
end;

procedure THMITrendViewer.ChartDblClick(Sender: TObject);
begin
  if FMode = tmHistory then ResetHistoryView;
end;

procedure THMITrendViewer.ZoomTo(AStartTime, AEndTime: TDateTime);
begin
  FHistoryStart := AStartTime;
  FHistoryEnd := AEndTime;
  // When the configuration window or code calls ZoomTo, keep the query pickers on the main toolbar in sync.
  if Assigned(FHistoryStartPicker) then
  begin
    FHistoryStartPicker.DateTime := AStartTime;
    FHistoryEndPicker.DateTime := AEndTime;
  end;
  // Go through SetMode instead of writing FMode directly: SetMode switches the display source to the history collection;
  // a plain assignment would leave the chart bound to the acquisition collection and the query result would not show.
  if FMode <> tmHistory then
    Mode := tmHistory;
  // The acquisition timer keeps running in history mode (accumulating without repainting), so live mode picks up where it left.
  FUpdateTimer.Enabled := True;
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
  FStatusLabel.Caption := Format('Live - %d curve(s) - value at pointer %.3f', [FCurves.Count, v]);
end;

procedure THMITrendViewer.GetMarkText(Sender: TObject; var AText: String;
  AMark: Double);
begin
  // The X-axis mark values are TDateTime floats, turned into time text with a date format string.
  // Only the time axis is handled (Sender is BottomAxis); other axes keep the default.
  if Sender <> FChart.BottomAxis then Exit;
  AText := FormatDateTime(FTimeFormat, AMark);
  // A year + month-day row below the time marks. TAChart label drawing supports line breaks natively:
  // TextExtent includes the height of every line, and the lines are drawn in order, the first on top and the second below,
  // so putting the time on the first line and the date on the second is enough, with no custom drawing or extra component.
  if FShowDateMark then
    AText := AText + LineEnding + FormatDateTime(FDateMarkFormat, AMark);
end;

procedure THMITrendViewer.ShowConfigDialog;
begin
  ShowTrendConfigDialog(Self);
end;

function THMITrendViewer.ResolveConfigFile(const AFileName: string): string;
begin
  Result := AFileName;
  if Result = '' then Result := FConfigFile;
  if Result = '' then Result := ChangeFileExt(ParamStr(0), '.trend.ini');
end;

procedure THMITrendViewer.SaveConfig(const AFileName: string);
var
  ini: TIniFile;
  fn: string;
  i: Integer;
  c: THMITrendCurve;
begin
  fn := ResolveConfigFile(AFileName);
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
  if Assigned(FStatusLabel) then
    FStatusLabel.Caption := 'Curve configuration saved to: ' + fn;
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
  fn := ResolveConfigFile(AFileName);
  if not FileExists(fn) then
  begin
    if Assigned(FStatusLabel) then
      FStatusLabel.Caption := 'Configuration file not found: ' + fn;
    Exit;
  end;
  ini := TIniFile.Create(fn);
  try
    FMode := THMITrendMode(ini.ReadInteger('General', 'Mode', Ord(FMode)));
    // The TimeRange unit changed from seconds to milliseconds; the key name got an Ms suffix to tell them apart.
    // Old configurations only have 'TimeRange' (seconds), which is migrated by multiplying by 1000.
    if ini.ValueExists('General', 'TimeRangeMs') then
      FTimeRange := ini.ReadInteger('General', 'TimeRangeMs', FTimeRange)
    else if ini.ValueExists('General', 'TimeRange') then
      FTimeRange := Round(ini.ReadFloat('General', 'TimeRange', FTimeRange / 1000) * 1000);
    if FTimeRange < 0 then FTimeRange := 0;
    FMaxPoints := ini.ReadInteger('General', 'MaxPoints', FMaxPoints);
    if FMaxPoints < 1 then FMaxPoints := 1;
    // Y-axis range: assigned to the fields directly (not through the setters); a single ApplyAxis at the end is enough.
    FAutoAxis := ini.ReadBool('General', 'AutoAxis', FAutoAxis);
    FAxisMin := ini.ReadFloat('General', 'AxisMin', FAxisMin);
    FAxisMax := ini.ReadFloat('General', 'AxisMax', FAxisMax);
    FAxisStep := ini.ReadFloat('General', 'AxisStep', FAxisStep);
    if FAxisStep < 0 then FAxisStep := 0;
    FAxisDecimals := ini.ReadInteger('General', 'AxisDecimals', FAxisDecimals);
    if (FAxisDecimals < -1) or (FAxisDecimals > 6) then FAxisDecimals := -1;
    // The TimeRange from the configuration was assigned to the field directly (no setter), so convert it here.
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
      // The INI stores tag names, not component references. Bind the TPLCNumber tags of the form
      // back to the curves by name, otherwise after a reload the curves have no data source and stop sampling.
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
  if Assigned(FStatusLabel) then
    FStatusLabel.Caption := 'Curve configuration reloaded from INI: ' + fn;
end;

procedure THMITrendViewer.ExportCSV(const AFileName: string);
type
  TDoubleDyn = array of Double;
  TDoubleDynArray = array of TDoubleDyn;
var
  fn, line, s, msg: string;
  dlg: TSaveDialog;
  f: TStringList;
  fs: TFileStream;
  bom: AnsiString;
  i, j, k, total, rows: Integer;
  c: THMITrendCurve;
  src: TListChartSource;
  curveTimes, curveVals: TDoubleDynArray;
  allTimes, uniqTimes: TDoubleDyn;
  t, tol: Double;
  interactive: Boolean;

  procedure SortDoubles(var A: TDoubleDyn; L, R: Integer);
  var
    ii, jj: Integer;
    p, tmp: Double;
  begin
    ii := L;
    jj := R;
    p := A[(L + R) div 2];
    repeat
      while A[ii] < p do Inc(ii);
      while A[jj] > p do Dec(jj);
      if ii <= jj then
      begin
        tmp := A[ii]; A[ii] := A[jj]; A[jj] := tmp;
        Inc(ii); Dec(jj);
      end;
    until ii > jj;
    if L < jj then SortDoubles(A, L, jj);
    if ii < R then SortDoubles(A, ii, R);
  end;

  { CSV numbers always use a decimal point: in some locales DecimalSeparator is a comma,
    and FloatToStr would split one number into two columns. }
  function CsvFloat(V: Double): string;
  begin
    Result := StringReplace(FloatToStr(V),
      DefaultFormatSettings.DecimalSeparator, '.', [rfReplaceAll]);
  end;

  { Curve titles may contain commas/quotes/line breaks; quote them following the CSV rules. }
  function CsvQuote(const S: string): string;
  begin
    if (Pos(',', S) > 0) or (Pos('"', S) > 0) or
       (Pos(#10, S) > 0) or (Pos(#13, S) > 0) then
      Result := '"' + StringReplace(S, '"', '""', [rfReplaceAll]) + '"'
    else
      Result := S;
  end;

begin
  curveTimes := nil;
  curveVals := nil;
  allTimes := nil;
  uniqTimes := nil;
  { Called from the toolbar button it goes through the save dialog and shows the result; called from code with a file name
    it stays silent and only updates the status bar, for automation/batch use. }
  interactive := (AFileName = '');
  fn := AFileName;
  if interactive then
  begin
    dlg := TSaveDialog.Create(Self);
    try
      dlg.Filter := 'CSV data (*.csv)|*.csv|All files (*.*)|*.*';
      dlg.DefaultExt := 'csv';
      dlg.FileName := ChangeFileExt(ParamStr(0), '.trend.csv');
      dlg.Options := dlg.Options + [ofOverwritePrompt];
      if not dlg.Execute then Exit;
      fn := dlg.FileName;
    finally
      dlg.Free;
    end;
  end;

  { Both live and history modes read from the curve's own TListChartSource:
    the acquisition collection in live mode, the rows filled by the last query in history mode. So the export is
    "the data currently on the chart", and it no longer depends on the Active state of the archive component. }
  SetLength(curveTimes, FCurves.Count);
  SetLength(curveVals, FCurves.Count);
  total := 0;
  for i := 0 to FCurves.Count - 1 do
  begin
    c := FCurves.Items[i];
    // Export the data "currently on the chart": the acquisition collection in live mode, the snapshot/query collection in history mode.
    src := c.DisplaySource;
    if not Assigned(src) then Continue;
    SetLength(curveTimes[i], src.Count);
    SetLength(curveVals[i], src.Count);
    for j := 0 to src.Count - 1 do
    begin
      curveTimes[i][j] := src.Item[j]^.X;
      curveVals[i][j] := src.Item[j]^.Y;
    end;
    Inc(total, src.Count);
  end;
  if total = 0 then
  begin
    if Assigned(FStatusLabel) then
      FStatusLabel.Caption := 'Export: no data to export';
    if interactive then
      ShowMessage('There is no data to export.' + LineEnding +
        'In live mode let the acquisition run first; in history mode query some records first.');
    Exit;
  end;

  { Merge the time points of all curves into one column: in live mode the timestamps of one tick are identical,
    so after de-duplication with a 1.5 ms tolerance every row has a value for every curve; in history mode, if the
    sampling times of different tags differ, the missing column is left empty, still a standard wide table. }
  SetLength(allTimes, total);
  k := 0;
  for i := 0 to FCurves.Count - 1 do
    for j := 0 to High(curveTimes[i]) do
    begin
      allTimes[k] := curveTimes[i][j];
      Inc(k);
    end;
  SortDoubles(allTimes, 0, High(allTimes));
  tol := 1.5 / 86400000;   // 1.5 milliseconds; TDateTime is in days
  SetLength(uniqTimes, total);
  rows := 0;
  for j := 0 to High(allTimes) do
    if (rows = 0) or (allTimes[j] - uniqTimes[rows - 1] > tol) then
    begin
      uniqTimes[rows] := allTimes[j];
      Inc(rows);
    end;

  f := TStringList.Create;
  try
    line := 'timestamp';
    for i := 0 to FCurves.Count - 1 do
      line := line + ',' + CsvQuote(FCurves.Items[i].DisplayName);
    f.Add(line);

    for j := 0 to rows - 1 do
    begin
      t := uniqTimes[j];
      line := FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', t);
      for i := 0 to FCurves.Count - 1 do
      begin
        s := '';
        { If several records fall within the same time tolerance (e.g. a point already sampled when the control started),
          take the last one, i.e. the newest value, so an old value is not picked. }
        for k := 0 to High(curveTimes[i]) do
          if Abs(curveTimes[i][k] - t) <= tol then
            s := CsvFloat(curveVals[i][k]);
        line := line + ',' + s;
      end;
      f.Add(line);
    end;

    try
      fs := TFileStream.Create(fn, fmCreate);
      try
        { UTF-8 BOM, so Excel shows non-ASCII curve titles correctly }
        bom := #$EF#$BB#$BF;
        fs.WriteBuffer(bom[1], 3);
        s := f.Text;
        if s <> '' then fs.WriteBuffer(s[1], Length(s));
      finally
        fs.Free;
      end;
    except
      on E: Exception do
      begin
        if Assigned(FStatusLabel) then
          FStatusLabel.Caption := 'Export failed: ' + E.Message;
        if interactive then
          ShowMessage('Export failed: ' + E.Message + ' (try again in a writable folder)');
        Exit;
      end;
    end;

    msg := Format('Exported %d row(s) / %d curve(s) to: %s',
      [rows, FCurves.Count, fn]);
    if Assigned(FStatusLabel) then FStatusLabel.Caption := msg;
    if interactive then ShowMessage(msg);
  finally
    f.Free;
  end;
end;

{ Parentheses and backslashes in PDF text must be escaped; the title is ASCII only, so Helvetica shows it directly. }
function PdfEscapeText(const S: string): string;
begin
  Result := StringReplace(S, '\', '\\', [rfReplaceAll]);
  Result := StringReplace(Result, '(', '\(', [rfReplaceAll]);
  Result := StringReplace(Result, ')', '\)', [rfReplaceAll]);
end;

{ Writes a 24-bit bitmap as a single-page PDF: the bitmap is embedded losslessly with zlib (FlateDecode), the page is
  96 dpi (0.75 pt/px) filled by the image, with one line of Helvetica caption above. No PDF component
  package is needed, and any reader can open the PDF. }
procedure WriteChartPDF(const AFileName: string; ABmp: TBitmap;
  const ATitle: string);
var
  fs: TFileStream;
  rgb: TBytes;
  comp, bmpStream: TMemoryStream;
  cs: TCompressionStream;
  offsets: array[1..6] of Int64;
  w, h, x, y, k, i: Integer;
  bmpH, rowBytes, bytesPerPixel, compression, srcRow: Integer;
  offBits: LongWord;
  hdr, src: PByte;
  dispW, dispH, pw, ph: Double;
  xrefPos: Int64;
  content: AnsiString;

  procedure Put(const AText: AnsiString);
  begin
    if AText <> '' then fs.WriteBuffer(AText[1], Length(AText));
  end;

  procedure Obj(ANum: Integer; const ABody: AnsiString);
  begin
    offsets[ANum] := fs.Position;
    Put(AnsiString(IntToStr(ANum)) + ' 0 obj'#10);
    Put(ABody);
    Put('endobj'#10);
  end;

  function Num(V: Double): AnsiString;
  begin
    Result := AnsiString(StringReplace(FormatFloat('0.###', V),
      DefaultFormatSettings.DecimalSeparator, '.', []));
  end;

  function Pad10(V: Int64): AnsiString;
  begin
    Result := AnsiString(IntToStr(V));
    while Length(Result) < 10 do Result := '0' + Result;
  end;

begin
  rgb := nil;
  bmpStream := TMemoryStream.Create;
  comp := TMemoryStream.Create;
  try
    { Do not read ScanLine directly: after PixelFormat is changed on an LCL TBitmap, ScanLine reads
      all zeros. Instead the bitmap is written as a standard BMP stream and its DIB pixels are parsed here, the safest way. }
    ABmp.SaveToStream(bmpStream);
    hdr := PByte(bmpStream.Memory);
    if (bmpStream.Size < 54) or (PByte(hdr)^ <> Ord('B')) or
       (PByte(hdr + 1)^ <> Ord('M')) then
      raise Exception.Create('Chart bitmap format not supported (not a BMP)');
    offBits := PLongWord(hdr + 10)^;
    w := PInteger(hdr + 18)^;
    bmpH := PInteger(hdr + 22)^;
    h := Abs(bmpH);
    bytesPerPixel := PWord(hdr + 28)^ div 8;
    compression := PInteger(hdr + 30)^;
    if (w <= 0) or (h <= 0) or (bytesPerPixel < 3) or (compression <> 0) then
      raise Exception.Create('Chart bitmap format not supported (an uncompressed 24/32-bit BMP is needed)');
    rowBytes := ((w * bytesPerPixel * 8 + 31) div 32) * 4;
    if offBits + LongWord(rowBytes) * LongWord(h) > LongWord(bmpStream.Size) then
      raise Exception.Create('Chart bitmap data is incomplete');

    { BMP is bottom-up and BGR by default; the first row of a PDF image is the top one, in RGB. }
    SetLength(rgb, w * h * 3);
    k := 0;
    for y := 0 to h - 1 do
    begin
      if bmpH > 0 then srcRow := h - 1 - y else srcRow := y;
      src := hdr + Integer(offBits) + srcRow * rowBytes;
      for x := 0 to w - 1 do
      begin
        rgb[k] := src[x * bytesPerPixel + 2]; Inc(k);   // R
        rgb[k] := src[x * bytesPerPixel + 1]; Inc(k);   // G
        rgb[k] := src[x * bytesPerPixel];     Inc(k);   // B
      end;
    end;

    cs := TCompressionStream.Create(zstream.cldefault, comp);
    try
      cs.Write(rgb[0], Length(rgb));
    finally
      cs.Free;   // Destroying it flushes the zlib buffer to comp
    end;

    dispW := w * 0.75;
    dispH := h * 0.75;
    pw := dispW + 40;
    ph := dispH + 20 + 28;
    content :=
      'q'#10 +
      Num(dispW) + ' 0 0 ' + Num(dispH) + ' 20 20 cm'#10 +
      '/Im0 Do'#10 +
      'Q'#10 +
      'BT /F1 9 Tf 1 0 0 1 20 ' + Num(20 + dispH + 8) + ' Tm (' +
      AnsiString(PdfEscapeText(ATitle)) + ') Tj ET'#10;

    fs := TFileStream.Create(AFileName, fmCreate);
    try
      Put('%PDF-1.4'#10'%'#$E2#$E3#$CF#$D3#10);
      Obj(1, '<< /Type /Catalog /Pages 2 0 R >>'#10);
      Obj(2, '<< /Type /Pages /Kids [3 0 R] /Count 1 >>'#10);
      Obj(3, '<< /Type /Page /Parent 2 0 R /MediaBox [0 0 ' +
        Num(pw) + ' ' + Num(ph) + ']'#10 +
        '  /Resources << /XObject << /Im0 4 0 R >> /Font << /F1 6 0 R >> >>'#10 +
        '  /Contents 5 0 R >>'#10);
      offsets[4] := fs.Position;
      Put('4 0 obj'#10);
      Put('<< /Type /XObject /Subtype /Image /Width ' +
        AnsiString(IntToStr(w)) + ' /Height ' + AnsiString(IntToStr(h)) +
        ' /ColorSpace /DeviceRGB /BitsPerComponent 8'#10 +
        '   /Filter /FlateDecode /Length ' +
        AnsiString(IntToStr(comp.Size)) + ' >>'#10);
      Put('stream'#10);
      if comp.Size > 0 then fs.WriteBuffer(comp.Memory^, comp.Size);
      Put(#10'endstream'#10'endobj'#10);
      Obj(5, '<< /Length ' + AnsiString(IntToStr(Length(content))) +
        ' >>'#10'stream'#10 + content + 'endstream'#10);
      Obj(6, '<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>'#10);
      xrefPos := fs.Position;
      Put('xref'#10'0 7'#10'0000000000 65535 f '#10);
      for i := 1 to 6 do
        Put(Pad10(offsets[i]) + ' 00000 n '#10);
      Put('trailer'#10'<< /Size 7 /Root 1 0 R >>'#10'startxref'#10 +
        AnsiString(IntToStr(xrefPos)) + #10'%%EOF'#10);
    finally
      fs.Free;
    end;
  finally
    comp.Free;
    bmpStream.Free;
  end;
end;

procedure THMITrendViewer.ExportPDF(const AFileName: string);
var
  fn, title, msg: string;
  dlg: TSaveDialog;
  bmp: TRasterImage;
  interactive: Boolean;
begin
  interactive := (AFileName = '');
  fn := AFileName;
  if interactive then
  begin
    dlg := TSaveDialog.Create(Self);
    try
      dlg.Filter := 'PDF document (*.pdf)|*.pdf|All files (*.*)|*.*';
      dlg.DefaultExt := 'pdf';
      dlg.FileName := ChangeFileExt(ParamStr(0), '.trend.pdf');
      dlg.Options := dlg.Options + [ofOverwritePrompt];
      if not dlg.Execute then Exit;
      fn := dlg.FileName;
    finally
      dlg.Free;
    end;
  end;

  { SaveToImage paints the chart with its current visible range (axes, legend, curves) into the bitmap;
    in history mode that is the current zoomed view. }
  bmp := FChart.SaveToImage(TBitmap);
  try
    if FMode = tmLive then
      title := 'THMITrendViewer  Live  '
    else
      title := 'THMITrendViewer  History  ';
    title := title + FormatDateTime('yyyy-mm-dd hh:nn:ss', Now) +
      '  Curves: ' + IntToStr(FCurves.Count);
    try
      WriteChartPDF(fn, TBitmap(bmp), title);
    except
      on E: Exception do
      begin
        if Assigned(FStatusLabel) then
          FStatusLabel.Caption := 'PDF export failed: ' + E.Message;
        if interactive then
          ShowMessage('PDF export failed: ' + E.Message + ' (try again in a writable folder)');
        Exit;
      end;
    end;
    msg := Format('Current chart saved as PDF: %s', [fn]);
    if Assigned(FStatusLabel) then FStatusLabel.Caption := msg;
    if interactive then ShowMessage(msg);
  finally
    bmp.Free;
  end;
end;

end.
