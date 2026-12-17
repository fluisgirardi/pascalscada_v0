unit HMIBandeja;

{$mode ObjFPC}

interface

uses
  Classes, SysUtils, LResources, Forms, Controls, Graphics, Dialogs, ExtCtrls,
  PLCNumber, plcstructstring;

type
  TOnConvertDintToColor = function(Sender:TObject; const aColorDint:LongInt; out Lum:LongInt):TColor of object;

  { THMIBandeja }

  THMIBandeja = class(TCustomPanel)
  private
    fOnConvertDintToColor: TOnConvertDintToColor;
    //BandejaTextPLCTag, the former name of TextPLCTag, in a form saved before the rename:
    //the name of the tag is kept until Loaded, when the form's components all exist
    FStreamedTextPLCTag: String;
    procedure TagBackgroundColorChanged(Sender: TObject);
    procedure TagTextChanged(Sender: TObject);
    procedure TagBorderColorChanged(Sender: TObject);
    procedure ReadBandejaTextPLCTag(Reader: TReader);
  protected
    FBackgroundColorPLCTag: TPLCNumber;
    FTextPLCTag: TPLCStructString;
    FBorderColorPLCTag: TPLCNumber;
    function DIntToColor(aDInt: LongInt; out Lumin: LongInt): TColor;
    procedure SetBackgroundColorPLCTag(AValue: TPLCNumber); virtual;
    procedure SetTextPLCTag(AValue: TPLCStructString); virtual;
    procedure SetBorderColorPLCTag(AValue: TPLCNumber); virtual;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    procedure DefineProperties(Filer: TFiler); override;
    procedure Loaded; override;
  public
    destructor Destroy; override;
  published
    property BorderColorPLCTag:TPLCNumber read FBorderColorPLCTag Write SetBorderColorPLCTag;
    property BackgroundColorPLCTag:TPLCNumber read FBackgroundColorPLCTag Write SetBackgroundColorPLCTag;
    property TextPLCTag:TPLCStructString read FTextPLCTag write SetTextPLCTag;
    property OnConvertDintToColor:TOnConvertDintToColor read fOnConvertDintToColor write FOnConvertDintToColor;
  published
    property Align;
    property Alignment;
    property Anchors;
    property AutoSize;
    property BorderSpacing;
    //property BevelColor;
    property BevelInner;
    property BevelOuter;
    property BevelWidth;
    property BidiMode;
    property BorderWidth;
    property BorderStyle;
    //property Caption;
    property ChildSizing;
    property ClientHeight;
    property ClientWidth;
    //property Color;
    property Constraints;
    property DockSite;
    property DoubleBuffered;
    property DragCursor;
    property DragKind;
    property DragMode;
    property Enabled;
    property Font;
    property FullRepaint;
    property ParentBackground;
    property ParentBidiMode;
    property ParentColor;
    property ParentDoubleBuffered;
    property ParentFont;
    property ParentShowHint;
    property PopupMenu;
    //property ShowAccelChar;
    property ShowHint;
    property TabOrder;
    property TabStop;
    property UseDockManager default True;
    //property VerticalAlignment;
    property Visible;
    property Wordwrap;
    property OnChangeBounds;
    property OnClick;
    property OnContextPopup;
    property OnDockDrop;
    property OnDockOver;
    property OnDblClick;
    property OnDragDrop;
    property OnDragOver;
    property OnEndDock;
    property OnEndDrag;
    property OnEnter;
    property OnExit;
    property OnGetSiteInfo;
    property OnGetDockCaption;
    property OnMouseDown;
    property OnMouseEnter;
    property OnMouseLeave;
    property OnMouseMove;
    property OnMouseUp;
    property OnMouseWheel;
    property OnMouseWheelDown;
    property OnMouseWheelUp;
    property OnMouseWheelHorz;
    property OnMouseWheelLeft;
    property OnMouseWheelRight;
    property OnPaint;
    property OnResize;
    property OnStartDock;
    property OnStartDrag;
    property OnUnDock;
  end;

implementation

{ THMIBandeja }

procedure THMIBandeja.SetBorderColorPLCTag(AValue: TPLCNumber);
begin
  if FBorderColorPLCTag=AValue then Exit;

  if Assigned(FBorderColorPLCTag) then begin
    FBorderColorPLCTag.RemoveAllHandlersFromObject(Self);
    FBorderColorPLCTag.RemoveFreeNotification(Self);
  end;

  if Assigned(AValue) then begin
    AValue.AddTagChangeHandler(@TagBorderColorChanged);
    AValue.FreeNotification(Self);
  end;

  FBorderColorPLCTag:=AValue;
end;

procedure THMIBandeja.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  if Operation=opRemove then begin
    if AComponent=FBorderColorPLCTag then begin
      FBorderColorPLCTag:=nil;
    end;

    if AComponent=FBackgroundColorPLCTag then begin
      FBackgroundColorPLCTag:=nil;
    end;

    if AComponent=FTextPLCTag then begin
      FTextPLCTag:=nil;
    end;
  end;
end;

procedure THMIBandeja.DefineProperties(Filer: TFiler);
begin
  inherited DefineProperties(Filer);
  Filer.DefineProperty('BandejaTextPLCTag', @ReadBandejaTextPLCTag, nil, false);
end;

procedure THMIBandeja.ReadBandejaTextPLCTag(Reader: TReader);
begin
  FStreamedTextPLCTag:=Reader.ReadIdent;
end;

procedure THMIBandeja.Loaded;
var
  aRoot, aTag: TComponent;
  p: Integer;
begin
  inherited Loaded;
  if FStreamedTextPLCTag='' then exit;

  //"Tag" is a component of the same owner, "Form2.Tag" one of another form
  aTag:=nil;
  p:=Pos('.', FStreamedTextPLCTag);
  if p>0 then begin
    aRoot:=FindGlobalComponent(Copy(FStreamedTextPLCTag, 1, p-1));
    if Assigned(aRoot) then
      aTag:=aRoot.FindComponent(Copy(FStreamedTextPLCTag, p+1, MaxInt));
  end else if Assigned(Owner) then
    aTag:=Owner.FindComponent(FStreamedTextPLCTag);
  FStreamedTextPLCTag:='';

  if aTag is TPLCStructString then
    SetTextPLCTag(TPLCStructString(aTag));
end;

destructor THMIBandeja.Destroy;
begin
  SetBorderColorPLCTag(nil);
  SetBackgroundColorPLCTag(nil);
  SetTextPLCTag(nil);
  inherited Destroy;
end;

procedure THMIBandeja.TagBackgroundColorChanged(Sender: TObject);
var
  lum: LongInt;
begin
  if Assigned(FBackgroundColorPLCTag) then begin
    if Assigned(fOnConvertDintToColor) then
      Color:=fOnConvertDintToColor(Self, Trunc(FBackgroundColorPLCTag.Value), lum)
    else
      Color:=DIntToColor(Trunc(FBackgroundColorPLCTag.Value), lum);

    Visible:= not (Color = 0);

    if lum>127 then
      Font.Color:=clBlack
    else
      Font.Color:=clWhite;
  end;
end;

procedure THMIBandeja.TagTextChanged(Sender: TObject);
begin
  if Assigned(FTextPLCTag) then
    Caption:=FTextPLCTag.Value;
end;

procedure THMIBandeja.TagBorderColorChanged(Sender: TObject);
var
  aux: LongInt;
begin
  if Assigned(FBorderColorPLCTag) then begin
    //BevelColor nos dois ramos: com a conversao propria da aplicacao - o
    //caminho de quem tem tabela de cores da planta - a cor da borda ia parar no
    //fundo, e a borda ficava sem pintura nenhuma.
    //BevelColor on both branches: with the application's own conversion - the
    //path taken by whoever has the plant's colour table - the border colour
    //ended up on the background, and the border was left unpainted.
    if Assigned(fOnConvertDintToColor) then
      BevelColor:=fOnConvertDintToColor(Self, Trunc(FBorderColorPLCTag.Value), aux)
    else
      BevelColor:=DIntToColor(Trunc(FBorderColorPLCTag.Value), aux);
  end;
end;

function THMIBandeja.DIntToColor(aDInt: LongInt; out Lumin:LongInt): TColor;
var
  R, G, B: LongInt;
begin
  R:=(aDint and $00ff0000) div $10000;
  G:=(aDint and $0000ff00) div $100;
  B:=(aDint and $000000ff);
  Lumin:=trunc((R*0.3) + (G*0.59) + (B*0.11));
  Result:=RGBToColor(R,G,B);
end;

procedure THMIBandeja.SetBackgroundColorPLCTag(AValue: TPLCNumber);
begin
  if FBackgroundColorPLCTag=AValue then Exit;

  if Assigned(FBackgroundColorPLCTag) then begin
    FBackgroundColorPLCTag.RemoveAllHandlersFromObject(Self);
    FBackgroundColorPLCTag.RemoveFreeNotification(Self);
  end;

  if Assigned(AValue) then begin
    AValue.AddTagChangeHandler(@TagBackgroundColorChanged);
    AValue.FreeNotification(Self);
  end;

  FBackgroundColorPLCTag:=AValue;
end;

procedure THMIBandeja.SetTextPLCTag(AValue: TPLCStructString);
begin
  if FTextPLCTag=AValue then Exit;

  if Assigned(FTextPLCTag) then begin
    FTextPLCTag.RemoveAllHandlersFromObject(Self);
    FTextPLCTag.RemoveFreeNotification(Self);
  end;

  if Assigned(AValue) then begin
    AValue.AddTagChangeHandler(@TagTextChanged);
    AValue.FreeNotification(Self);
  end;

  FTextPLCTag:=AValue;
end;

end.
