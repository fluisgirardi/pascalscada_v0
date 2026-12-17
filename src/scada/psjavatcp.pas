{ Android-only TCP via java.net.Socket (JNI). Used by TTCP_UDPPort when ANDROID.
  Uses DeathStroke DSFindClass so app classes resolve on worker threads.

  Send uses CallBooleanMethodA (same path as connect — CallIntMethodA was
  returning 0 → written=0 → socket closed → recv precheck). Recv uses
  CallObjectMethodA + Base64 status string.

  IMPORTANT: DeathStroke.Android.JNIBridge defines JObject/JString as interfaces.
  FPC is case-insensitive — use JNIObject/JNIString/JNIClass/JNIMethodID only. }
unit psjavatcp;

{$mode objfpc}{$H+}

interface

{$IFDEF ANDROID}
uses
  SysUtils, Classes, SyncObjs;

type
  TPsJavaTcp = class
  private
    FObj: Pointer;
    FCls: Pointer;
    FMidSend: Pointer;
    FMidRecv: Pointer;
    FMidHasData: Pointer;
    FMidConn: Pointer;
    FMidClose: Pointer;
    FMidGetErr: Pointer;
    FLastError: AnsiString;
    FLastSendError: AnsiString;
    FLock: TRTLCriticalSection;
    procedure Log(const Msg: AnsiString);
    procedure ClearMethodCache;
    procedure CloseUnlocked;
    function EnvReady(out Env: Pointer): Boolean;
    function BytesToB64(Buf: PByte; Len: Integer): AnsiString;
    function B64ToBytes(const B64: AnsiString; Buf: PByte; BufLen: Integer): Integer;
    function PullJavaLastError(Env: Pointer): AnsiString;
  public
    constructor Create;
    destructor Destroy; override;
    function Connect(const Host: AnsiString; Port, TimeoutMs: Integer): Boolean;
    function Send(Buf: PByte; Len: Integer): Integer;
    function Recv(Buf: PByte; Len, TimeoutMs: Integer): Integer;
    function Available: Integer;
    function Connected: Boolean;
    procedure Close;
    function LastError: AnsiString;
  end;
{$ENDIF}

implementation

{$IFDEF ANDROID}
uses
  jni,
  base64,
  customdrawnint,
  DeathStroke.Android.JNIBridge,
  DeathStroke.Android.Log;

const
  cClassPath = 'com/gp2e/plcds/PsJavaTcp';
  cLogTag = 'PLC_DS/PsJavaTcp';

procedure TPsJavaTcp.Log(const Msg: AnsiString);
begin
  DeathStrokeLogInfo(cLogTag + ': ' + Msg);
end;

procedure TPsJavaTcp.ClearMethodCache;
begin
  FCls := nil;
  FMidSend := nil;
  FMidRecv := nil;
  FMidHasData := nil;
  FMidConn := nil;
  FMidClose := nil;
  FMidGetErr := nil;
end;

function TPsJavaTcp.EnvReady(out Env: Pointer): Boolean;
var
  E: PJNIEnv;
begin
  Result := False;
  Env := nil;
  E := nil;
  try
    E := DeathStrokeJNIEnv;
  except
    on Ex: Exception do
    begin
      FLastError := 'JNI env: ' + Ex.Message;
      Log(FLastError);
      Exit;
    end;
  end;
  Env := E;
  Result := Env <> nil;
  if not Result then
  begin
    FLastError := 'JNI env nil';
    Log(FLastError);
  end;
end;

function TPsJavaTcp.BytesToB64(Buf: PByte; Len: Integer): AnsiString;
var
  Raw: RawByteString;
begin
  Result := '';
  if (Buf = nil) or (Len <= 0) then
    Exit;
  SetString(Raw, PAnsiChar(Buf), Len);
  Result := EncodeStringBase64(Raw);
end;

function TPsJavaTcp.B64ToBytes(const B64: AnsiString; Buf: PByte; BufLen: Integer): Integer;
var
  Raw: RawByteString;
  N: Integer;
begin
  Result := -1;
  if (Buf = nil) or (BufLen <= 0) or (B64 = '') then
    Exit;
  Raw := DecodeStringBase64(B64);
  N := Length(Raw);
  if N <= 0 then
  begin
    Result := 0;
    Exit;
  end;
  if N > BufLen then
    N := BufLen;
  Move(Raw[1], Buf^, N);
  Result := N;
end;

function TPsJavaTcp.PullJavaLastError(Env: Pointer): AnsiString;
var
  E: PJNIEnv;
  JRes: JNIString;
begin
  Result := '';
  if (Env = nil) or (FObj = nil) or (FMidGetErr = nil) then
    Exit;
  E := PJNIEnv(Env);
  JRes := E^^.CallObjectMethodA(E, JNIObject(FObj), JNIMethodID(FMidGetErr), nil);
  if E^^.ExceptionCheck(E) <> 0 then
  begin
    E^^.ExceptionClear(E);
    Exit;
  end;
  if JRes = nil then
    Exit;
  Result := DSJStringToString(E, JRes);
  E^^.DeleteLocalRef(E, JRes);
end;

function TPsJavaTcp.LastError: AnsiString;
begin
  EnterCriticalSection(FLock);
  try
    if FLastSendError <> '' then
      Result := FLastSendError
    else
      Result := FLastError;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

constructor TPsJavaTcp.Create;
begin
  inherited Create;
  InitCriticalSection(FLock);
  FObj := nil;
  ClearMethodCache;
end;

destructor TPsJavaTcp.Destroy;
begin
  Close;
  DoneCriticalSection(FLock);
  inherited Destroy;
end;

procedure TPsJavaTcp.CloseUnlocked;
var
  EnvPtr: Pointer;
  Env: PJNIEnv;
  Obj: JNIObject;
  Cls: JNIClass;
  Mid: JNIMethodID;
begin
  if FObj = nil then
  begin
    ClearMethodCache;
    Exit;
  end;
  { Drop FObj first so other threads see nil before DeleteGlobalRef. }
  Obj := JNIObject(FObj);
  Cls := JNIClass(FCls);
  Mid := JNIMethodID(FMidClose);
  FObj := nil;
  ClearMethodCache;
  if EnvReady(EnvPtr) then
  begin
    Env := PJNIEnv(EnvPtr);
    try
      if (Mid = nil) and (Cls <> nil) then
        Mid := Env^^.GetMethodID(Env, Cls, 'close', '()V');
      if Mid <> nil then
        Env^^.CallVoidMethodA(Env, Obj, Mid, nil);
      if Env^^.ExceptionCheck(Env) <> 0 then
        Env^^.ExceptionClear(Env);
      Env^^.DeleteGlobalRef(Env, Obj);
    except
    end;
  end;
  Log('close');
end;

procedure TPsJavaTcp.Close;
begin
  EnterCriticalSection(FLock);
  try
    CloseUnlocked;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

function TPsJavaTcp.Connect(const Host: AnsiString; Port, TimeoutMs: Integer): Boolean;
var
  EnvPtr: Pointer;
  Env: PJNIEnv;
  Cls: JNIClass;
  Mid: JNIMethodID;
  Obj, Local: JNIObject;
  JHost: JNIString;
  Args: array[0..2] of jvalue;
  Ok: jboolean;
  Err, ErrCls: String;
begin
  Result := False;
  EnterCriticalSection(FLock);
  try
  FLastError := '';
  FLastSendError := '';
  CloseUnlocked;
  Log(Format('connect begin %s:%d timeout=%d', [Host, Port, TimeoutMs]));

  if not EnvReady(EnvPtr) then
    Exit;
  Env := PJNIEnv(EnvPtr);

  try
    Cls := DSFindClass(cClassPath);
  except
    on E: Exception do
    begin
      FLastError := 'FindClass: ' + E.Message;
      Log(FLastError);
      Exit;
    end;
  end;
  FCls := Pointer(Cls);

  try
    Mid := Env^^.GetMethodID(Env, Cls, '<init>', '()V');
    if Mid = nil then
    begin
      if Env^^.ExceptionCheck(Env) <> 0 then
        Env^^.ExceptionClear(Env);
      FLastError := 'missing <init>';
      Log(FLastError);
      Exit;
    end;
    Local := Env^^.NewObjectA(Env, Cls, Mid, nil);
    if DSCheckJavaException(Env, Err, ErrCls) or (Local = nil) then
    begin
      FLastError := 'NewObject: ' + Err;
      Log(FLastError);
      Exit;
    end;
    Obj := Env^^.NewGlobalRef(Env, Local);
    Env^^.DeleteLocalRef(Env, Local);
    if Obj = nil then
    begin
      FLastError := 'NewGlobalRef failed';
      Log(FLastError);
      Exit;
    end;

    { Boolean send — matches working CallBooleanMethodA path used by connect(). }
    FMidSend := Env^^.GetMethodID(Env, Cls, 'sendB64', '(Ljava/lang/String;)Z');
    FMidRecv := Env^^.GetMethodID(Env, Cls, 'recvB64', '(II)Ljava/lang/String;');
    FMidHasData := Env^^.GetMethodID(Env, Cls, 'hasData', '()Z');
    FMidConn := Env^^.GetMethodID(Env, Cls, 'isConnected', '()Z');
    FMidClose := Env^^.GetMethodID(Env, Cls, 'close', '()V');
    FMidGetErr := Env^^.GetMethodID(Env, Cls, 'getLastError', '()Ljava/lang/String;');
    if Env^^.ExceptionCheck(Env) <> 0 then
      Env^^.ExceptionClear(Env);
    if (FMidSend = nil) or (FMidRecv = nil) then
    begin
      Env^^.DeleteGlobalRef(Env, Obj);
      FLastError := 'missing sendB64/recvB64 (rebuild Java into APK)';
      Log(FLastError);
      Exit;
    end;

    Mid := Env^^.GetMethodID(Env, Cls, 'connect', '(Ljava/lang/String;II)Z');
    if Mid = nil then
    begin
      Env^^.DeleteGlobalRef(Env, Obj);
      FLastError := 'missing connect()';
      Log(FLastError);
      Exit;
    end;
    JHost := DSNewString(Env, Host);
    FillChar(Args, SizeOf(Args), 0);
    Args[0].l := JHost;
    Args[1].i := Port;
    Args[2].i := TimeoutMs;
    Ok := Env^^.CallBooleanMethodA(Env, Obj, Mid, @Args[0]);
    if JHost <> nil then
      Env^^.DeleteLocalRef(Env, JHost);
    if DSCheckJavaException(Env, Err, ErrCls) or (Ok = JNI_FALSE) then
    begin
      Env^^.DeleteGlobalRef(Env, Obj);
      if Err <> '' then
        FLastError := 'connect(): ' + Err
      else
        FLastError := Format('connect() returned false (%s:%d)', [Host, Port]);
      Log(FLastError);
      Exit;
    end;
    FObj := Pointer(Obj);
    Result := True;
    Log('connect OK');
  except
    on E: Exception do
    begin
      FLastError := E.Message;
      Log('connect exception: ' + FLastError);
      Result := False;
    end;
  end;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

function TPsJavaTcp.Send(Buf: PByte; Len: Integer): Integer;
var
  EnvPtr: Pointer;
  Env: PJNIEnv;
  Args: array[0..0] of jvalue;
  JPayload: JNIString;
  B64: AnsiString;
  Ok: jboolean;
  Err, ErrCls: String;
  JErr: AnsiString;
  Obj: JNIObject;
begin
  Result := -1;
  EnterCriticalSection(FLock);
  try
  FLastError := '';
  FLastSendError := '';
  Obj := JNIObject(FObj);
  if (Obj = nil) or (Buf = nil) or (Len <= 0) then
  begin
    FLastSendError := Format('send precheck fail obj=%d len=%d', [Ord(Obj <> nil), Len]);
    FLastError := FLastSendError;
    Log(FLastSendError);
    Exit;
  end;
  if not EnvReady(EnvPtr) then
  begin
    FLastSendError := FLastError;
    Exit;
  end;
  Env := PJNIEnv(EnvPtr);
  if FMidSend = nil then
  begin
    FLastSendError := 'sendB64 MethodID nil';
    FLastError := FLastSendError;
    Log(FLastSendError);
    Exit;
  end;

  B64 := BytesToB64(Buf, Len);
  if B64 = '' then
  begin
    FLastSendError := 'send B64 encode empty';
    FLastError := FLastSendError;
    Log(FLastSendError);
    Exit;
  end;

  JPayload := DSNewString(Env, B64);
  if JPayload = nil then
  begin
    FLastSendError := 'send DSNewString nil';
    FLastError := FLastSendError;
    Log(FLastSendError);
    Exit;
  end;
  FillChar(Args, SizeOf(Args), 0);
  Args[0].l := JPayload;
  Ok := Env^^.CallBooleanMethodA(Env, Obj, JNIMethodID(FMidSend), @Args[0]);
  Env^^.DeleteLocalRef(Env, JPayload);
  if DSCheckJavaException(Env, Err, ErrCls) then
  begin
    FLastSendError := 'sendB64 ex: ' + Err;
    FLastError := FLastSendError;
    Log(FLastSendError);
    Exit;
  end;
  if Ok = JNI_FALSE then
  begin
    JErr := PullJavaLastError(EnvPtr);
    if JErr <> '' then
      FLastSendError := 'sendB64 false: ' + JErr
    else
      FLastSendError := Format('sendB64 returned false (want %d bytes)', [Len]);
    FLastError := FLastSendError;
    Log(FLastSendError);
    Exit;
  end;
  Result := Len;
  Log(Format('send %d -> OK', [Len]));
  finally
    LeaveCriticalSection(FLock);
  end;
end;

function TPsJavaTcp.Recv(Buf: PByte; Len, TimeoutMs: Integer): Integer;
var
  EnvPtr: Pointer;
  Env: PJNIEnv;
  Args: array[0..1] of jvalue;
  JRes: JNIString;
  Mid: JNIMethodID;
  Err, ErrCls: String;
  S: String;
  N: Integer;
  Obj: JNIObject;
begin
  Result := -1;
  EnterCriticalSection(FLock);
  try
  { Do not clear FLastSendError — Write failure must remain visible. }
  Obj := JNIObject(FObj);
  if (Obj = nil) or (Buf = nil) or (Len <= 0) then
  begin
    if FLastSendError = '' then
      FLastError := 'recv precheck fail (obj/buf/len)'
    else
      FLastError := FLastSendError;
    Exit;
  end;
  if not EnvReady(EnvPtr) then
    Exit;
  Env := PJNIEnv(EnvPtr);
  Mid := JNIMethodID(FMidRecv);
  if Mid = nil then
  begin
    FLastError := 'recvB64 MethodID nil';
    Log(FLastError);
    Exit;
  end;

  FillChar(Args, SizeOf(Args), 0);
  Args[0].i := Len;
  Args[1].i := TimeoutMs;
  JRes := Env^^.CallObjectMethodA(Env, Obj, Mid, @Args[0]);
  if DSCheckJavaException(Env, Err, ErrCls) then
  begin
    if JRes <> nil then
      Env^^.DeleteLocalRef(Env, JRes);
    FLastError := 'recvB64: ' + Err;
    Log(FLastError);
    Exit;
  end;
  if JRes = nil then
  begin
    FLastError := 'recvB64 returned null';
    Log(FLastError);
    Exit;
  end;

  S := DSJStringToString(Env, JRes);
  Env^^.DeleteLocalRef(Env, JRes);

  if S = '' then
  begin
    Result := -2;
    Exit;
  end;
  case S[1] of
    'T':
      begin
        Result := -2;
        Log(Format('recv timeout want=%d', [Len]));
      end;
    'Z':
      begin
        Result := 0;
        Log('recv EOF');
      end;
    'E':
      begin
        FLastError := 'recvB64 E: ' + PullJavaLastError(EnvPtr);
        Log(FLastError);
        Result := -1;
      end;
    'D':
      begin
        N := B64ToBytes(Copy(S, 2, MaxInt), Buf, Len);
        if N < 0 then
        begin
          FLastError := 'recv B64 decode fail';
          Log(FLastError);
          Result := -1;
        end
        else
        begin
          Result := N;
          Log(Format('recv want=%d timeout=%d -> %d', [Len, TimeoutMs, N]));
        end;
      end;
  else
    begin
      FLastError := 'recvB64 bad prefix: ' + S[1];
      Log(FLastError);
      Result := -1;
    end;
  end;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

function TPsJavaTcp.Available: Integer;
var
  EnvPtr: Pointer;
  Env: PJNIEnv;
  Obj: JNIObject;
begin
  Result := 0;
  EnterCriticalSection(FLock);
  try
    Obj := JNIObject(FObj);
    if Obj = nil then
      Exit;
    if not EnvReady(EnvPtr) then
      Exit;
    Env := PJNIEnv(EnvPtr);
    if FMidHasData = nil then
      Exit;
    if Env^^.CallBooleanMethodA(Env, Obj, JNIMethodID(FMidHasData), nil) <> JNI_FALSE then
      Result := 1;
    if Env^^.ExceptionCheck(Env) <> 0 then
    begin
      Env^^.ExceptionClear(Env);
      Result := 0;
    end;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

function TPsJavaTcp.Connected: Boolean;
var
  EnvPtr: Pointer;
  Env: PJNIEnv;
  Obj: JNIObject;
begin
  Result := False;
  EnterCriticalSection(FLock);
  try
    Obj := JNIObject(FObj);
    if Obj = nil then
      Exit;
    if not EnvReady(EnvPtr) then
      Exit;
    Env := PJNIEnv(EnvPtr);
    if FMidConn = nil then
      Exit;
    Result := Env^^.CallBooleanMethodA(Env, Obj, JNIMethodID(FMidConn), nil) <> JNI_FALSE;
    if Env^^.ExceptionCheck(Env) <> 0 then
    begin
      Env^^.ExceptionClear(Env);
      Result := False;
    end;
  finally
    LeaveCriticalSection(FLock);
  end;
end;
{$ENDIF}

end.
