{$i ../common/language.inc}
{$I ../common/delphiver.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Unit de registro de componentes do PascalSCADA. Para Lazarus e Delphi.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)
}
{$ELSE}
{:
  @abstract(Unit of register of PascalSCADA components. For Lazarus and Delphi.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)
}
{$ENDIF}
unit hmiregister;

interface

uses hmifaceplatecontainer, HMIEventLogger, HMIAlarmLogger, HMIS7PlusAlarmLogger,
     hmilogmemo;

procedure Register;

implementation

uses
  Classes, hsstrings, HMIEdit, HMILabel, HMICheckBox, HMIRadioButton,
  HMITrackBar, HMIProgressBar, HMIRadioGroup, HMIUpDown, HMIScrollBar,
  HMIAnimation, HMIText, HMIZones, hmipropeditor, HMIControlDislocatorAnimation,
  ControlSecurityManager, ActnList, CustomizedUserManagement, Controls,
  scadapropeditor, HMIFlowImage, hmifaceplatedsgn,
  {$IF defined(WINDOWS) or defined(WIN32) or defined(WIN64)}
  WinCCUserManagement,
  {$IFEND}

  {$IF defined(FPC) AND (not defined(DELPHI4_UP))}
  hmibooleanpropertyconnector, HMIComboBox, HMIKeyboardManager,
  hmi_draw_elevador, hmi_draw_fita, hmi_draw_redler, hmi_draw_rosca,
  hmi_polyline, hmicolorpropertyconnector, HMITransparentButton, HMIButton,
  HMI_Draw_Valves, HMIBasicEletricMotor, hmi_draw_flow_valve,
  hmi_draw_flow_pump, hmi_draw_basic_vector_control, HMIBandeja,
  CentralUserManagement, TagLinkedSeriesSource, HMIRecipe, HMIRecipeButton, HMIRecipeActions,
  hmitagarchive, hmitrendviewer,
  {$IFEND}

  {$IFDEF FPC}
    LResources, PropEdits, ComponentEditors, ProjectIntf, FormEditingIntf;
  {$ELSE}
    {$IFDEF DELPHI2009_UP}
      //demais versoes do delphi
      //others versions of delphi.
      Types, DesignIntf, DesignEditors
      {$IFDEF DELPHI_XE5_UP}
      , System.Actions
      {$ENDIF};
    {$ELSE}
      {$IFDEF PORTUGUES}
        {$MESSAGE ERROR 'Somente versões posteriores ao Delphi 2009 são suportadas!'}
      {$ELSE}
        {$MESSAGE ERROR 'Only Delphi 2009 or later are supported!'}
      {$ENDIF}
    {$ENDIF}
  {$ENDIF}

procedure Register;
begin
  //////////////////////////////////////////////////////////////////////////////
  //Components
  //////////////////////////////////////////////////////////////////////////////
  RegisterComponents(strControlsPallete,  [THMIEdit]);
  RegisterComponents(strControlsPallete,  [THMILabel]);
  RegisterComponents(strControlsPallete,  [THMICheckBox]);
  RegisterComponents(strControlsPallete,  [THMIRadioButton]);
  RegisterComponents(strControlsPallete,  [THMITrackBar]);
  RegisterComponents(strControlsPallete,  [THMIProgressBar]);
  RegisterComponents(strControlsPallete,  [THMIRadioGroup]);
  RegisterComponents(strControlsPallete,  [THMIUpDown]);
  RegisterComponents(strControlsPallete,  [THMIScrollBar]);
  RegisterComponents(strControlsPallete,  [THMIAnimation]);
  RegisterComponents(strControlsPallete,  [THMIText]);
  RegisterComponents(strControlsPallete,  [THMIControlDislocatorAnimation,
                                           THMIControlDislocatorAnimation2]);
  RegisterComponents(strControlsPallete,  [THMIBooleanPropertyConnector]);
  RegisterComponents(strControlsPallete,  [THMIColorPropertyConnector]);
  RegisterComponents(strControlsPallete,  [THMITransparentButton]);
  //o botao de dois estados com imagens (GlyphUp/GlyphDown/GlyphGrayed) e
  //retroalimentacao (FeedbackTag)
  //the two-state button with images and feedback
  RegisterComponents(strControlsPallete,  [THMIButton]);
  //os botoes de comando da biblioteca de receitas (nova, apagar, salvar,
  //enviar e receber)
  //the recipe library command buttons (add, delete, save, download, upload)
  RegisterComponents(strControlsPallete,  [THMIRecipeButton]);
  {$IFDEF FPC}
  //a tabela de receitas (biblioteca em disco + download/upload para o CLP)
  //the recipe table (library on disk + download/upload to the PLC)
  RegisterComponents(strControlsPallete,  [THMIRecipeGrid]);
  {$ENDIF}
  {$IF defined(FPC) AND (not defined(DELPHI4_UP))}
  RegisterComponents(strControlsPallete,  [THMIComboBox]);
  RegisterComponents(strControlsPallete,  [THMIKeyboardManager]);
  RegisterComponents(strControlsPallete,  [THMIFitaBasica,
                                           THMIElevadorBasico,
                                           THMIRedlerBasico,
                                           THMIRoscaBasica,
                                           THMIPolyline,
                                           THMIBasicValve,
                                           THMIBasicEletricMotor,
                                           THMIFlowPolyline,
                                           THMILinkedFlowValve,
                                           THMILinkedFlowPump,
                                           THMILinkedFlowElevator,
                                           THMIBasicVectorControl,
                                           THMIFlowVectorControl,
                                           THMIForkedFlowValve,
                                           THMIThreeWayFlowValve,
                                           THMIFlowImage,
                                           THMIBandeja,
                                           THMIEventLogger,
                                           THMIAlarmLogger,
                                           THMIS7PlusAlarmLogger,
                                           TTagLinkedSeriesSource,
                                           THMITagArchive,
                                           THMITrendViewer]);
  {$IFEND}
  //RegisterComponents(strControlsPallete,  [THMIButton]);

  {$IF defined(WINDOWS) or defined(WIN32) or defined(WIN64)}
  RegisterComponents(strUserManagement,   [TWinCCUserManagement]);
  {$IFEND}
  //destino de tela do TpSCADALogger (registrado no pacote dsng)
  //screen target of TpSCADALogger (registered by the dsng package)
  RegisterComponents(strUtilsPallete,     [TpSCADALogMemo]);

  RegisterComponents(strUserManagement,   [TCustomizedUserManagement,
                                           TCentralUserManagement
                                          ]);

  //////////////////////////////////////////////////////////////////////////////
  //Property editors
  //////////////////////////////////////////////////////////////////////////////
  RegisterPropertyEditor(TypeInfo(AnsiString), TGraphicZone,                             'FileName' ,                     TZoneFileNamePropertyEditor);
  RegisterPropertyEditor(TypeInfo(LongInt),    TZone,                                    'BlinkWith',                     TZoneBlinkWithPropertyEditor);

  {$IFDEF FPC}
  RegisterPropertyEditor(TypeInfo(LongInt),    TGraphicZone,                             'ImageIndex',                    TGraphiZoneImageIndexPropertyEditor);
  RegisterPropertyEditor(TypeInfo(LongInt),    TPascalSCADALogin_LogoutAction,           'WithUserLoggedInImageIndex',    TPascalSCADALoginLogoutImageIndexPropertyEditor);
  RegisterPropertyEditor(TypeInfo(LongInt),    TPascalSCADALogin_LogoutAction,           'WithoutUserLoggedInImageIndex', TPascalSCADALoginLogoutImageIndexPropertyEditor);
  {$IFEND}
  RegisterPropertyEditor(TypeInfo(TCaption),   TTextZone,                                'Text',                          TStringMultilinePropertyEditor);
  RegisterPropertyEditor(TypeInfo(AnsiString), TObjectWithBooleanPropetiesColletionItem, 'TargetObjectProperty',          TSelectOnlyBooleanPropPropertyEditor);
  RegisterPropertyEditor(TypeInfo(AnsiString), TObjectWithColorPropetiesColletionItem,   'TargetObjectProperty',          TSelectOnlyTColorPropPropertyEditor);

  RegisterPropertyEditor(TypeInfo(Ansistring), THMIControlDislocatorAnimation,           'Gets_P0_Position',              TPositionPropertyEditor);
  RegisterPropertyEditor(TypeInfo(Ansistring), THMIControlDislocatorAnimation,           'Gets_P1_Position',              TPositionPropertyEditor);
  RegisterPropertyEditor(TypeInfo(Ansistring), THMIControlDislocatorAnimation,           'GoTo_P0_Position',              TPositionPropertyEditor);

  RegisterPropertyEditor(TypeInfo(UTF8String), THMIEdit,                                 'SecurityCode',                  TSecurityCodePropertyEditor);
  RegisterPropertyEditor(TypeInfo(UTF8String), THMILabel,                                'SecurityCode',                  TSecurityCodePropertyEditor);
  RegisterPropertyEditor(TypeInfo(UTF8String), THMICheckBox,                             'SecurityCode',                  TSecurityCodePropertyEditor);
  RegisterPropertyEditor(TypeInfo(UTF8String), THMIRadioButton,                          'SecurityCode',                  TSecurityCodePropertyEditor);
  RegisterPropertyEditor(TypeInfo(UTF8String), THMITrackBar,                             'SecurityCode',                  TSecurityCodePropertyEditor);
  RegisterPropertyEditor(TypeInfo(UTF8String), THMIProgressBar,                          'SecurityCode',                  TSecurityCodePropertyEditor);
  RegisterPropertyEditor(TypeInfo(UTF8String), THMIRadioGroup,                           'SecurityCode',                  TSecurityCodePropertyEditor);
  RegisterPropertyEditor(TypeInfo(UTF8String), THMIUpDown,                               'SecurityCode',                  TSecurityCodePropertyEditor);
  RegisterPropertyEditor(TypeInfo(UTF8String), THMIScrollBar,                            'SecurityCode',                  TSecurityCodePropertyEditor);
  RegisterPropertyEditor(TypeInfo(UTF8String), THMIAnimation,                            'SecurityCode',                  TSecurityCodePropertyEditor);
  RegisterPropertyEditor(TypeInfo(UTF8String), THMIText,                                 'SecurityCode',                  TSecurityCodePropertyEditor);
  RegisterPropertyEditor(TypeInfo(UTF8String), THMIButton,                               'SecurityCode',                  TSecurityCodePropertyEditor);
  RegisterPropertyEditor(TypeInfo(AnsiString), THMIButton,                               'GlyphUpFile',                   TImageFileNamePropertyEditor);
  RegisterPropertyEditor(TypeInfo(AnsiString), THMIButton,                               'GlyphDownFile',                 TImageFileNamePropertyEditor);
  RegisterPropertyEditor(TypeInfo(AnsiString), THMIButton,                               'GlyphGrayedFile',               TImageFileNamePropertyEditor);
  RegisterPropertyEditor(TypeInfo(UTF8String), TPascalSCADASecureAction,                 'SecurityCode',                  TSecurityCodePropertyEditor);
  RegisterPropertyEditor(TypeInfo(UTF8String), TPascalSCADACheckSpecialTokenAction,      'SecurityCode',                  TSecurityCodePropertyEditor);

  {$IF defined(FPC) AND (not defined(DELPHI4_UP))}
  RegisterPropertyEditor(TypeInfo(TStrings),   THMICustomVectorControl,                  'SVGContents',                   TSVGContentsPropertyEditor);
  RegisterPropertyEditor(TypeInfo(TStrings),   THMIBasicVectorControl,                   'SVGContents',                   TSVGContentsPropertyEditor);
  RegisterPropertyEditor(TypeInfo(TStrings),   THMIFlowVectorControl,                    'SVGContents',                   TSVGContentsPropertyEditor);
  {$IFEND}

  RegisterPropertyEditor(TypeInfo(Integer),    TControl,                                 'Width',                         TControlPosSizePropertyEditor);
  RegisterPropertyEditor(TypeInfo(Integer),    TControl,                                 'Height',                        TControlPosSizePropertyEditor);
  RegisterPropertyEditor(TypeInfo(Integer),    TControl,                                 'Left',                          TControlPosSizePropertyEditor);
  RegisterPropertyEditor(TypeInfo(Integer),    TControl,                                 'top',                           TControlPosSizePropertyEditor);
  RegisterPropertyEditor(TypeInfo(PtrInt),     TComponent,                               'tag',                           TControlPosSizePropertyEditor);

  //////////////////////////////////////////////////////////////////////////////
  //Actions
  //////////////////////////////////////////////////////////////////////////////
  RegisterActions(strUserManagement,[TPascalSCADACheckSpecialTokenAction,
                                     TPascalSCADALoginAction,
                                     TPascalSCADALogoutAction,
                                     TPascalSCADALogin_LogoutAction,
                                     TPascalSCADAManageUsersAction,
                                     TPascalSCADASecureAction],nil);
  {$IFDEF FPC}
  //os comandos da biblioteca de receitas (os mesmos do THMIRecipeButton)
  //the recipe library commands (the same ones as THMIRecipeButton)
  RegisterActions(strRecipeActions, [TPascalSCADAAddRecipeAction,
                                     TPascalSCADADeleteRecipeAction,
                                     TPascalSCADASaveRecipeLibraryAction,
                                     TPascalSCADADownloadRecipeAction,
                                     TPascalSCADAUploadRecipeAction],nil);
  {$ENDIF}

  //////////////////////////////////////////////////////////////////////////////
  //Component editors
  //////////////////////////////////////////////////////////////////////////////
  RegisterComponentEditor(THMIPolyline, THMIPolylineComponentEditor);

  //////////////////////////////////////////////////////////////////////////////
  //Project descriptors
  //////////////////////////////////////////////////////////////////////////////
  RegisterProjectFileDescriptor(TFaceplateFrameFileDescriptor.Create,FileDescGroupName);

  //////////////////////////////////////////////////////////////////////////////
  //Form designers
  //////////////////////////////////////////////////////////////////////////////
  FormEditingHook.RegisterDesignerBaseClass(TFaceplateFrame);
end;

end.

