program laz_redundancy;

{
  Driver redundancy demonstration. See docs/redundancy_en.md.

  Run this program twice: the first one becomes the master and is the only
  one that connects to the Modbus TCP server (127.0.0.1:1502); the second one
  follows it, shows the same values, writes through it and takes over when
  the master is closed.

  The mode can also come from the environment, which wins over the form:
    PASCALSCADA_REDUNDANCY=auto | master | follower
}

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, // this includes the LCL widgetset
  Forms, umain;

{$R *.res}

begin
  //lazWebDesktop: a /tela/<class> child is a session of a user and dies with
  //it, so it must never be the master. With the webdesktop units in the uses:
  //
  //  if WDIsSessionProcess then
  //    RedundancyModeOverride:=rmFollowerOnly;   //unit redundancytypes
  //
  //before any form (and its drivers) is created.

  RequireDerivedFormResource:=True;
  Application.Scaled:=True;
  Application.Initialize;
  Application.CreateForm(TFormMain, FormMain);
  Application.Run;
end.
