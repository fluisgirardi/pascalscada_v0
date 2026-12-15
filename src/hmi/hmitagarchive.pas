{:
  @abstract(Trend / history support for PascalSCADA: periodic process-value
  archiver backed by a SQLite database.)

  THMITagArchive is a non-visual component that samples a list of already
  created TPLCTag / TPLCNumber tags at a configurable interval and stores
  (timestamp, value) samples into a SQLite database file. The stored history
  can be queried by tag name and time range and is used by THMITrendViewer
  to display historical curves.

  Database table layout (created automatically):
    CREATE TABLE tag_samples (
      tagname TEXT NOT NULL,
      ts      REAL NOT NULL,     -- TDateTime as float
      value   REAL NOT NULL
    );
    CREATE INDEX tag_samples_idx ON tag_samples(tagname, ts);

  Notes:
  - This component samples the existing tags periodically into SQLite, as the history data source of the trend viewer.
  - Timestamps are stored as TDateTime floats in REAL columns; queries use a Between range.
  - Archive items reference the real tag component through the Tag property; FreeNotification tracks tags being freed.
  - By default rows are only INSERTed, never deleted, so the data keeps growing. To "keep only the last N days" set
    RetentionDays to N and the component periodically DELETEs expired rows; set MaxRowsPerTag
    to N to also keep only the newest N rows per tag. Both can be active at once; 0 = no limit.
    PurgeNow cleans up immediately (PurgeNow(True) also runs VACUUM to return the disk space).

  Testing complete (2026-12-07):
  this unit, the history data source of the trend viewer, has been functionally verified (periodic sampling, time-range queries,
  retention and VACUUM) and is ready for production; see docs/trend_viewer_en.md.
}
unit hmitagarchive;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, ExtCtrls, DB, sqldb, sqlite3conn, PLCNumber, PLCTag;

type

  TDoubleArray = array of Double;

  { THMITagArchiveItem - one archived tag. }
  THMITagArchiveItem = class(TCollectionItem)
  private
    FTag: TPLCNumber;
    FTagName: string;
    FEnabled: Boolean;
    procedure SetTag(ATag: TPLCNumber);
    procedure SetTagName(const AValue: string);
    procedure SetEnabled(AValue: Boolean);
  protected
    function GetDisplayName: string; override;
  public
    constructor Create(ACollection: TCollection); override;
    procedure Assign(ASource: TPersistent); override;
  published
    property Tag: TPLCNumber read FTag write SetTag;
    property TagName: string read FTagName write SetTagName;
    property Enabled: Boolean read FEnabled write SetEnabled default True;
  end;

  { THMITagArchiveItems }
  THMITagArchiveItems = class(TCollection)
  private
    function GetItem(AIndex: Integer): THMITagArchiveItem;
    procedure SetItem(AIndex: Integer; AValue: THMITagArchiveItem);
  public
    constructor Create(AOwner: TComponent);
    function Add: THMITagArchiveItem;
    function GetItemByName(const AName: string): THMITagArchiveItem;
    property Items[AIndex: Integer]: THMITagArchiveItem read GetItem write SetItem; default;
  end;

  { THMITagArchive - periodic sampler writing to SQLite. }
  THMITagArchive = class(TComponent)
  private
    FItems: THMITagArchiveItems;
    FDatabasePath: string;
    FSampleInterval: LongWord;
    FEnabled: Boolean;
    FActive: Boolean;
    FRetentionDays: Integer;
    FMaxRowsPerTag: Integer;
    FLastPurge: TDateTime;
    FLastPurgeInfo: string;
    FTimer: TTimer;
    FConn: TSQLite3Connection;
    FTransaction: TSQLTransaction;
    FQuery: TSQLQuery;
    FLastError: string;
    procedure SetDatabasePath(const AValue: string);
    procedure SetSampleInterval(AValue: LongWord);
    procedure SetEnabled(AValue: Boolean);
    procedure SetActive(AValue: Boolean);
    procedure SetItems(AValue: THMITagArchiveItems);
    procedure TimerElapsed(Sender: TObject);
    procedure RegisterTagNotifications;
    procedure OpenDatabase;
    procedure CloseDatabase;
    procedure EnsureSchema;
    function ResolveTagName(AItem: THMITagArchiveItem): string;
  protected
    procedure Loaded; override;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure SampleNow;
    function QueryRaw(const ATagName: string; AStartTime, AEndTime: TDateTime;
                      out ATimes, AValues: TDoubleArray): Boolean;
    function TagNames(AList: TStrings): Integer;
    procedure DeleteBefore(ACutoffTime: TDateTime);
    procedure PurgeNow(AVacuum: Boolean = False);
    property LastError: string read FLastError;
    property LastPurgeInfo: string read FLastPurgeInfo;
  published
    property Items: THMITagArchiveItems read FItems write SetItems;
    property DatabasePath: string read FDatabasePath write SetDatabasePath;
    property SampleInterval: LongWord read FSampleInterval write SetSampleInterval default 1000;
    property Enabled: Boolean read FEnabled write SetEnabled default True;
    property Active: Boolean read FActive write SetActive default False;
    property RetentionDays: Integer read FRetentionDays write FRetentionDays default 0;
    property MaxRowsPerTag: Integer read FMaxRowsPerTag write FMaxRowsPerTag default 0;
  end;

procedure Register;

implementation

uses
  Math, DateUtils;

const
  { Shortest interval (minutes) between automatic purge checks. When both limits are 0 nothing is checked,
    so with the default settings the component behaves exactly as before. }
  PURGE_CHECK_MINUTES = 60;

procedure Register;
begin
  RegisterComponents('PascalSCADA', [THMITagArchive]);
end;

{ THMITagArchiveItem }

constructor THMITagArchiveItem.Create(ACollection: TCollection);
begin
  inherited Create(ACollection);
  FEnabled := True;
end;

procedure THMITagArchiveItem.Assign(ASource: TPersistent);
begin
  if ASource is THMITagArchiveItem then
  begin
    FTag := THMITagArchiveItem(ASource).FTag;
    FTagName := THMITagArchiveItem(ASource).FTagName;
    FEnabled := THMITagArchiveItem(ASource).FEnabled;
  end
  else
    inherited Assign(ASource);
end;

function THMITagArchiveItem.GetDisplayName: string;
begin
  if FTagName <> '' then
    Result := FTagName
  else if Assigned(FTag) then
    Result := FTag.Name
  else
    Result := inherited GetDisplayName;
end;

procedure THMITagArchiveItem.SetEnabled(AValue: Boolean);
begin
  if FEnabled = AValue then Exit;
  FEnabled := AValue;
  Changed(False);
end;

procedure THMITagArchiveItem.SetTag(ATag: TPLCNumber);
begin
  if FTag = ATag then Exit;
  FTag := ATag;
  if Assigned(FTag) and (FTagName = '') then
    FTagName := FTag.Name;
  Changed(False);
end;

procedure THMITagArchiveItem.SetTagName(const AValue: string);
begin
  if FTagName = AValue then Exit;
  FTagName := AValue;
  Changed(False);
end;

{ THMITagArchiveItems }

constructor THMITagArchiveItems.Create(AOwner: TComponent);
begin
  inherited Create(THMITagArchiveItem);
end;

function THMITagArchiveItems.Add: THMITagArchiveItem;
begin
  Result := THMITagArchiveItem(inherited Add);
end;

function THMITagArchiveItems.GetItem(AIndex: Integer): THMITagArchiveItem;
begin
  Result := THMITagArchiveItem(inherited Items[AIndex]);
end;

function THMITagArchiveItems.GetItemByName(const AName: string): THMITagArchiveItem;
var
  i: Integer;
begin
  Result := nil;
  for i := 0 to Count - 1 do
    if SameText(Items[i].TagName, AName) then
      Exit(Items[i]);
end;

procedure THMITagArchiveItems.SetItem(AIndex: Integer; AValue: THMITagArchiveItem);
begin
  inherited Items[AIndex] := AValue;
end;

{ THMITagArchive }

constructor THMITagArchive.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FItems := THMITagArchiveItems.Create(Self);
  FSampleInterval := 1000;
  FEnabled := True;
  FActive := False;
  FRetentionDays := 0;
  FMaxRowsPerTag := 0;
  FLastPurge := 0;
  FLastPurgeInfo := 'Not purged yet';
  FDatabasePath := '';
  FConn := nil;
  FTransaction := nil;
  FQuery := nil;
  FTimer := TTimer.Create(Self);
  FTimer.Enabled := False;
  FTimer.Interval := FSampleInterval;
  FTimer.OnTimer := @TimerElapsed;
end;

destructor THMITagArchive.Destroy;
begin
  FActive := False;
  FTimer.Enabled := False;
  CloseDatabase;
  FreeAndNil(FQuery);
  FreeAndNil(FTransaction);
  FreeAndNil(FConn);
  FreeAndNil(FTimer);
  FreeAndNil(FItems);
  inherited Destroy;
end;

procedure THMITagArchive.Loaded;
begin
  inherited Loaded;
  FTimer.Interval := FSampleInterval;
  if FActive then
  begin
    FActive := False;
    SetActive(True);
  end;
end;

procedure THMITagArchive.Notification(AComponent: TComponent;
  Operation: TOperation);
var
  i: Integer;
begin
  inherited Notification(AComponent, Operation);
  if Operation = opRemove then
    for i := 0 to FItems.Count - 1 do
      if FItems.Items[i].Tag = AComponent then
        FItems.Items[i].Tag := nil;
end;

procedure THMITagArchive.SetItems(AValue: THMITagArchiveItems);
begin
  FItems.Assign(AValue);
end;

procedure THMITagArchive.SetDatabasePath(const AValue: string);
begin
  if FDatabasePath = AValue then Exit;
  if FActive then
  begin
    CloseDatabase;
    FDatabasePath := AValue;
    OpenDatabase;
  end
  else
    FDatabasePath := AValue;
end;

procedure THMITagArchive.SetSampleInterval(AValue: LongWord);
begin
  if FSampleInterval = AValue then Exit;
  FSampleInterval := AValue;
  FTimer.Interval := FSampleInterval;
end;

procedure THMITagArchive.SetEnabled(AValue: Boolean);
begin
  if FEnabled = AValue then Exit;
  FEnabled := AValue;
  FTimer.Enabled := FActive and FEnabled;
end;

procedure THMITagArchive.SetActive(AValue: Boolean);
begin
  if FActive = AValue then Exit;
  FActive := AValue;
  if FActive then
  begin
    if FDatabasePath = '' then
      FDatabasePath := ChangeFileExt(ParamStr(0), '.archive.db3');
    try
      RegisterTagNotifications;
      OpenDatabase;
      FTimer.Enabled := FEnabled;
    except
      on E: Exception do
      begin
        FLastError := E.Message;
        FActive := False;
        FTimer.Enabled := False;
      end;
    end;
  end
  else
  begin
    FTimer.Enabled := False;
    CloseDatabase;
  end;
end;

procedure THMITagArchive.OpenDatabase;
begin
  if Assigned(FConn) then Exit;
  FConn := TSQLite3Connection.Create(nil);
  FConn.DatabaseName := FDatabasePath;
  FTransaction := TSQLTransaction.Create(nil);
  FTransaction.DataBase := FConn;
  FConn.Transaction := FTransaction;
  FQuery := TSQLQuery.Create(nil);
  FQuery.DataBase := FConn;
  FQuery.Transaction := FTransaction;
  FConn.Open;
  FTransaction.StartTransaction;
  EnsureSchema;
  FTransaction.Commit;
end;

procedure THMITagArchive.CloseDatabase;
begin
  if Assigned(FTransaction) and FTransaction.Active then
    FTransaction.Commit;
  FreeAndNil(FQuery);
  FreeAndNil(FTransaction);
  FreeAndNil(FConn);
end;

procedure THMITagArchive.EnsureSchema;
begin
  FQuery.SQL.Text :=
    'CREATE TABLE IF NOT EXISTS tag_samples (' +
    'tagname TEXT NOT NULL, ' +
    'ts REAL NOT NULL, ' +
    'value REAL NOT NULL)';
  FQuery.ExecSQL;
  FQuery.SQL.Text :=
    'CREATE INDEX IF NOT EXISTS tag_samples_idx ON tag_samples(tagname, ts)';
  FQuery.ExecSQL;
end;

function THMITagArchive.ResolveTagName(AItem: THMITagArchiveItem): string;
begin
  if AItem.TagName <> '' then
    Result := AItem.TagName
  else if Assigned(AItem.Tag) then
    Result := AItem.Tag.Name
  else
    Result := '';
end;

procedure THMITagArchive.RegisterTagNotifications;
var
  i: Integer;
begin
  for i := 0 to FItems.Count - 1 do
    if Assigned(FItems.Items[i].Tag) then
      FItems.Items[i].Tag.FreeNotification(Self);
end;

procedure THMITagArchive.TimerElapsed(Sender: TObject);
begin
  if FEnabled then SampleNow;
end;

procedure THMITagArchive.SampleNow;
var
  i: Integer;
  tagname: string;
  v: Double;
  ts: TDateTime;
  item: THMITagArchiveItem;
begin
  if not FActive then Exit;
  if not Assigned(FConn) then Exit;

  ts := Now;
  try
    if FTransaction.Active then FTransaction.Commit;
    FTransaction.StartTransaction;
    for i := 0 to FItems.Count - 1 do
    begin
      item := FItems.Items[i];
      if not item.Enabled then Continue;
      tagname := ResolveTagName(item);
      if tagname = '' then Continue;
      if not Assigned(item.Tag) then Continue;
      v := item.Tag.Value;
      if IsNan(v) then Continue;

      FQuery.SQL.Text :=
        'INSERT INTO tag_samples (tagname, ts, value) VALUES (:tn, :ts, :v)';
      FQuery.ParamByName('tn').AsString := tagname;
      FQuery.ParamByName('ts').AsFloat := ts;
      FQuery.ParamByName('v').AsFloat := v;
      FQuery.ExecSQL;
    end;
    FTransaction.Commit;
    FLastError := '';
  except
    on E: Exception do
    begin
      FLastError := E.Message;
      if FTransaction.Active then
        try FTransaction.Rollback; except end;
    end;
  end;

  { Automatic retention: when both limits are 0 the database is never touched (old behaviour);
    otherwise check at most once every PURGE_CHECK_MINUTES minutes, and purge right at the first sample,
    so expired rows left over from the previous run are removed as soon as the program starts. }
  if (FRetentionDays > 0) or (FMaxRowsPerTag > 0) then
    if (FLastPurge = 0) or
       (Now - FLastPurge >= PURGE_CHECK_MINUTES / 1440) then
      PurgeNow;
end;

function THMITagArchive.QueryRaw(const ATagName: string;
  AStartTime, AEndTime: TDateTime; out ATimes, AValues: TDoubleArray): Boolean;
var
  n: Integer;
begin
  Result := False;
  SetLength(ATimes, 0);
  SetLength(AValues, 0);
  if (ATagName = '') or (not FActive) or (not Assigned(FConn)) then Exit;

  try
    FQuery.SQL.Text :=
      'SELECT ts, value FROM tag_samples ' +
      'WHERE tagname = :tn AND ts >= :t0 AND ts <= :t1 ORDER BY ts';
    FQuery.ParamByName('tn').AsString := ATagName;
    FQuery.ParamByName('t0').AsFloat := AStartTime;
    FQuery.ParamByName('t1').AsFloat := AEndTime;
    // TSQLQuery defaults to PacketRecords=10, so right after Open RecordCount only reports
    // the 10 rows of the current packet. Pre-sizing the array with it and looping up to Length
    // would return only the first 10 rows of the range -- seen as "query results do not match the selected time range".
    // Fetch all rows at once here, and still grow the array dynamically below instead of relying on RecordCount.
    FQuery.PacketRecords := -1;
    FQuery.Open;
    try
      n := 0;
      SetLength(ATimes, 64);
      SetLength(AValues, 64);
      while not FQuery.EOF do
      begin
        if n >= Length(ATimes) then
        begin
          SetLength(ATimes, Length(ATimes) * 2);
          SetLength(AValues, Length(AValues) * 2);
        end;
        ATimes[n] := FQuery.FieldByName('ts').AsFloat;
        AValues[n] := FQuery.FieldByName('value').AsFloat;
        Inc(n);
        FQuery.Next;
      end;
      SetLength(ATimes, n);
      SetLength(AValues, n);
      Result := True;
    finally
      FQuery.Close;
    end;
  except
    on E: Exception do
      FLastError := E.Message;
  end;
end;

function THMITagArchive.TagNames(AList: TStrings): Integer;
var
  i: Integer;
begin
  Result := 0;
  if not Assigned(AList) then Exit;
  AList.Clear;
  for i := 0 to FItems.Count - 1 do
    if FItems.Items[i].TagName <> '' then
    begin
      AList.Add(FItems.Items[i].TagName);
      Inc(Result);
    end;
end;

procedure THMITagArchive.DeleteBefore(ACutoffTime: TDateTime);
begin
  if (not FActive) or (not Assigned(FConn)) then Exit;
  try
    if FTransaction.Active then FTransaction.Commit;
    FQuery.SQL.Text := 'DELETE FROM tag_samples WHERE ts < :cut';
    FQuery.ParamByName('cut').AsFloat := ACutoffTime;
    FQuery.ExecSQL;
    if FTransaction.Active then FTransaction.Commit;
    FLastError := '';
  except
    on E: Exception do
      FLastError := E.Message;
  end;
end;

procedure THMITagArchive.PurgeNow(AVacuum: Boolean);
var
  names: TStringList;
  i: Integer;
  savedOpts: TSQLTransactionOptions;
begin
  if (not FActive) or (not Assigned(FConn)) then Exit;
  FLastPurge := Now;
  names := TStringList.Create;
  try
    try
      if FTransaction.Active then FTransaction.Commit;

      { First collect every tag name present in the database, so the purge does not reuse the same FQuery while iterating }
      FQuery.SQL.Text := 'SELECT DISTINCT tagname FROM tag_samples';
      FQuery.Open;
      try
        while not FQuery.EOF do
        begin
          names.Add(FQuery.FieldByName('tagname').AsString);
          FQuery.Next;
        end;
      finally
        FQuery.Close;
      end;
      if FTransaction.Active then FTransaction.Commit;

      { 1) Delete rows older than cut (all tags) according to RetentionDays }
      if FRetentionDays > 0 then
      begin
        FQuery.SQL.Text := 'DELETE FROM tag_samples WHERE ts < :cut';
        FQuery.ParamByName('cut').AsFloat := Now - FRetentionDays;
        FQuery.ExecSQL;
        if FTransaction.Active then FTransaction.Commit;
      end;

      { 2) Delete the oldest rows of each tag beyond the per-tag row limit.
        LIMIT -1 OFFSET N = skip the newest N rows and take all the rest, then delete them by rowid. }
      if FMaxRowsPerTag > 0 then
      begin
        for i := 0 to names.Count - 1 do
        begin
          FQuery.SQL.Text :=
            'DELETE FROM tag_samples WHERE rowid IN (' +
            'SELECT rowid FROM tag_samples WHERE tagname = :tn ' +
            'ORDER BY ts DESC LIMIT -1 OFFSET :maxrows)';
          FQuery.ParamByName('tn').AsString := names[i];
          FQuery.ParamByName('maxrows').AsInteger := FMaxRowsPerTag;
          FQuery.ExecSQL;
        end;
        if FTransaction.Active then FTransaction.Commit;
      end;

      { VACUUM can only run while SQLite is in autocommit mode. sqldb issues a BEGIN automatically
        before ExecSQL, so temporarily switch the transaction to implicit mode (no BEGIN sent). }
      if AVacuum then
      begin
        if FTransaction.Active then FTransaction.Commit;
        savedOpts := FTransaction.Options;
        try
          FTransaction.Options := savedOpts + [stoUseImplicit];
          FQuery.SQL.Text := 'VACUUM';
          FQuery.ExecSQL;
          if FTransaction.Active then FTransaction.Commit;
        finally
          FTransaction.Options := savedOpts;
        end;
      end;

      FLastPurgeInfo := Format('Last purge %s (RetentionDays=%d, MaxRowsPerTag=%d)',
        [FormatDateTime('yyyy-mm-dd hh:nn:ss', FLastPurge),
         FRetentionDays, FMaxRowsPerTag]);
      FLastError := '';
    except
      on E: Exception do
      begin
        FLastError := 'Purge failed: ' + E.Message;
        FLastPurgeInfo := FLastError;
      end;
    end;
  finally
    names.Free;
  end;
end;

end.
