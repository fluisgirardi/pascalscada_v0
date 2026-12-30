unit CustomizedUserManagement;

{$mode objfpc}{$H+}

interface

uses
  Classes, BasicUserManagement;

type
  TCheckUserAndPasswordEvent = procedure(user, pass:UTF8String; out aUID:Integer; var ValidUser:Boolean; LoginAction:Boolean) of object;
  TCheckUserChipCard         = procedure(aChipCardCode: UTF8String; var  userlogin: UTF8String; var UserID: Integer; var ValidChipCard:Boolean; LoginAction: Boolean) of object;
  //: Validates a login without password (LoginTrusted): the login must exist, be active and own aUID; check aSource too.
  TCheckTrustedUserEvent     = procedure(const aUserLogin:UTF8String; aUID:Integer; const aSource:UTF8String; var ValidUser:Boolean) of object;
  TUserStillLoggedEvent      = procedure(var StillLogged:Boolean) of object;
  TGetUserNameAndLogin       = procedure(var UserInfo:UTF8String) of object;
  TManageUsersAndGroupsEvent = TNotifyEvent;
  TValidadeSecurityCode      = procedure(const securityCode:UTF8String) of object;
  TRegisterSecurityCode      = procedure(const securityCode:UTF8String) of object;
  TLogoutEvent               = TNotifyEvent;
  TCanAccessEvent            = procedure(securityCode:UTF8String; var CanAccess:Boolean) of object;
  TUIDCanAccessEvent         = procedure(aUID:Integer; securityCode:UTF8String; var CanAccess:Boolean) of object;
  TUserLoginCanAccessEvent   = procedure(aUserLogin, securityCode:UTF8String; var CanAccess:Boolean) of object;

  { TCustomizedUserManagement }

  TCustomizedUserManagement = class(TBasicUserManagement)
  private
    FCheckUserAndPasswordEvent:TCheckUserAndPasswordEvent;
    FCheckUserChipCardEvent   :TCheckUserChipCard;
    FCheckTrustedUserEvent    :TCheckTrustedUserEvent;
    FGetUserName              :TGetUserNameAndLogin;
    FGetUserLogin             :TGetUserNameAndLogin;
    FManageUsersAndGroupsEvent:TManageUsersAndGroupsEvent;
    FRegisterSecurityCode     :TRegisterSecurityCode;
    FUIDCanAccessEvent        :TUIDCanAccessEvent;
    FUserLoginCanAccessEvent  :TUserLoginCanAccessEvent;
    FValidadeSecurityCode     :TValidadeSecurityCode;
    FCanAccessEvent           :TCanAccessEvent;
    FLogoutEvent              :TLogoutEvent;
  protected
    function CheckUserAndPassword(User, Pass:UTF8String; out UserID:Integer; LoginAction:Boolean):Boolean; override;
    function CheckUserChipCard(aChipCardCode: UTF8String; var userlogin: UTF8String; var UserID: Integer; LoginAction: Boolean): Boolean; override;
    function CheckTrustedUser(const aUserLogin:UTF8String; aUID:Integer; const aSource:UTF8String):Boolean; override;

    function GetCurrentUserName:UTF8String; override;
    function GetCurrentUserLogin:UTF8String; override;
    function CanAccess(sc: UTF8String; aUID: Integer): Boolean; override; overload;
  public
    procedure Logout; override;
    procedure Manage; override;

    //Security codes management
    procedure ValidateSecurityCode(sc:UTF8String); override;
    procedure RegisterSecurityCode(sc: UTF8String); override;

    function  CanAccess(sc:UTF8String):Boolean; override;
    function  UserLoginCanAccess(aUserLogin, sc:UTF8String):Boolean; override;
  published
    property UID;
    property ChipCardReader;
    property CurrentUserName;
    property CurrentUserLogin;
    property LoggedSince;

    property LoginRetries;
    property LoginFrozenTime;

    property SuccessfulLogin;
    property FailureLogin;
    property UserChanged;

  published
    property OnCheckUserAndPass    :TCheckUserAndPasswordEvent read FCheckUserAndPasswordEvent write FCheckUserAndPasswordEvent;
    property OnCheckUserChipCard   :TCheckUserChipCard         read FCheckUserChipCardEvent    write FCheckUserChipCardEvent;
    //: Without it LoginTrusted always refuses.
    property OnCheckTrustedUser    :TCheckTrustedUserEvent     read FCheckTrustedUserEvent     write FCheckTrustedUserEvent;
    property OnGetUserName         :TGetUserNameAndLogin       read FGetUserName               write FGetUserName;
    property OnGetUserLogin        :TGetUserNameAndLogin       read FGetUserLogin              write FGetUserLogin;
    property OnManageUsersAndGroups:TManageUsersAndGroupsEvent read FManageUsersAndGroupsEvent write FManageUsersAndGroupsEvent;
    property OnValidadeSecurityCode:TValidadeSecurityCode      read FValidadeSecurityCode      write FValidadeSecurityCode;
    property OnRegisterSecurityCode:TRegisterSecurityCode      read FRegisterSecurityCode      write FRegisterSecurityCode;
    property OnCanAccess           :TCanAccessEvent            read FCanAccessEvent            write FCanAccessEvent;
    property OnUIDCanAccess        :TUIDCanAccessEvent         read FUIDCanAccessEvent         write FUIDCanAccessEvent;
    property OnUserLoginCanAccess  :TUserLoginCanAccessEvent   read FUserLoginCanAccessEvent   write FUserLoginCanAccessEvent;
    property OnLogout              :TLogoutEvent               read FLogoutEvent               write FLogoutEvent;
  end;

implementation

uses sysutils;

function TCustomizedUserManagement.CheckUserAndPassword(User, Pass: UTF8String;
  out UserID: Integer; LoginAction: Boolean): Boolean;
begin
  Result:=false;
  try
    if Assigned(FCheckUserAndPasswordEvent) then
      FCheckUserAndPasswordEvent(user,Pass,UserID,Result,LoginAction);
  except
    Result:=false;
  end;
end;

function TCustomizedUserManagement.CheckUserChipCard(aChipCardCode: UTF8String;
  var userlogin: UTF8String; var UserID: Integer; LoginAction: Boolean): Boolean;
begin
  Result:=false;
  try
    if Assigned(FCheckUserChipCardEvent) then
      FCheckUserChipCardEvent(aChipCardCode,
                              userlogin,
                              UserID,
                              Result,
                              LoginAction);
  except
    Result:=false;
  end;
end;

function TCustomizedUserManagement.CheckTrustedUser(const aUserLogin: UTF8String;
  aUID: Integer; const aSource: UTF8String): Boolean;
begin
  Result:=false;
  try
    if Assigned(FCheckTrustedUserEvent) then
      FCheckTrustedUserEvent(aUserLogin, aUID, aSource, Result);
  except
    Result:=false;
  end;
end;

function TCustomizedUserManagement.GetCurrentUserName: UTF8String;
begin
  Result:='';
  if FLoggedUser then
    try
      if Assigned(FGetUserName) then
        FGetUserName(Result);
    except
      Result:='';
    end;
end;

function TCustomizedUserManagement.GetCurrentUserLogin: UTF8String;
begin
  Result:='';
  if FLoggedUser then begin
    //o Login da classe base ja guardou o login; o evento e um refinamento,
    //nao a unica fonte
    Result:=FCurrentUserLogin;
    try
      if Assigned(FGetUserLogin) then
        FGetUserLogin(Result);
    except
      Result:=FCurrentUserLogin;
    end;
  end;
end;

function TCustomizedUserManagement.CanAccess(sc: UTF8String; aUID: Integer
  ): Boolean;
begin
  Result:=(Trim(sc)='');
  if aUID>=0 then
    try
      if Assigned(FUIDCanAccessEvent) then
        FUIDCanAccessEvent(aUID,sc,Result);
    except
      Result:=(Trim(sc)='');
    end;
end;

procedure TCustomizedUserManagement.Logout;
begin
  inherited Logout;
  if Assigned(FLogoutEvent) then
    try
      FLogoutEvent(self);
    except
    end;
end;

procedure TCustomizedUserManagement.Manage;
begin
  if Assigned(FManageUsersAndGroupsEvent) then
    FManageUsersAndGroupsEvent(Self);
end;

procedure TCustomizedUserManagement.ValidateSecurityCode(sc: UTF8String);
begin
  if Assigned(FValidadeSecurityCode) then
    FValidadeSecurityCode(sc);
end;

procedure TCustomizedUserManagement.RegisterSecurityCode(sc: UTF8String);
begin
  Inherited RegisterSecurityCode(sc);
  if Assigned(FRegisterSecurityCode) then
    FRegisterSecurityCode(sc);
end;

function TCustomizedUserManagement.CanAccess(sc: UTF8String): Boolean;
begin
  Result:=(Trim(sc)='');
  if FLoggedUser then
    try
      if Assigned(FCanAccessEvent) then
        FCanAccessEvent(sc,Result);
    except
      Result:=(Trim(sc)='');
    end;
end;

//mesma regra do CanAccess por UID: codigo vazio passa, login vazio e'
//"nenhum usuario" e o evento nem e' consultado.
//same rule as CanAccess by UID: an empty code passes, an empty login is
//"no user" and the event is not even asked.
function TCustomizedUserManagement.UserLoginCanAccess(aUserLogin,
  sc: UTF8String): Boolean;
begin
  Result:=(Trim(sc)='');
  if Trim(aUserLogin)<>'' then
    try
      if Assigned(FUserLoginCanAccessEvent) then
        FUserLoginCanAccessEvent(aUserLogin,sc,Result);
    except
      Result:=(Trim(sc)='');
    end;
end;

end.
