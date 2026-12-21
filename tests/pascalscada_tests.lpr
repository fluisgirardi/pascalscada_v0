program pascalscada_tests;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils, consoletestrunner,
  //apoio aos testes / test support
  testsupport.bytes,
  testsupport.protocol,
  testsupport.fakeport,
  testsupport.faketag,
  testsupport.streaming,
  testsupport.fakedriver,
  testsupport.fakeserver,
  testsupport.fakeserial,
  testsupport.opcuaserver,
  testsupport.logcollector,
  testsupport.reddriver,
  testsupport.redundancypeer,
  //casos de teste / test cases
  ut.crc16utils,
  ut.hsutils,
  ut.propvalueparsing,
  ut.plcmemorymanager,
  ut.modbusrtu,
  ut.modbustcp,
  ut.s7plusvlq,
  ut.s7pluscodec,
  ut.s7plusconnection,
  ut.s7plusonchange,
  ut.s7plustagplan,
  ut.s7plusbasket,
  ut.s7plusblockhash,
  ut.s7plusalarms, ut.s7plusalarmtracker,
  ut.s7pluscertificate,
  ut.s7plusclientcert,
  ut.s7plusharpoplcsim,
  ut.s7plusnetwork,
  ut.s7plustypeinfo,
  ut.s7family,
  ut.protocoldriver,
  ut.redundancy,
  ut.redundancylocal,
  ut.redundancyport,
  ut.redundancynet,
  ut.plcstring,
  ut.messagespool,
  ut.plcmemorymanager2,
  ut.crossevent,
  ut.commtypes,
  ut.lgxdriver,
  ut.tcp_udpport,
  ut.westasciidriver,
  ut.melsectcp,
  ut.iboxdriver,
  ut.s7familyresposta,
  ut.melsecresposta,
  ut.tagbit,
  ut.commport,
  ut.tag,
  ut.valueprocessor,
  ut.crossthreads,
  ut.serialport,
  ut.plcblock,
  ut.plctagnumber,
  ut.numexprtag,
  ut.escalas,
  ut.protscanupdate,
  ut.plcstruct,
  ut.nanvalues,
  ut.mutex,
  ut.tagcollection,
  ut.isotcp,
  ut.scanthread,
  ut.socketserver,
  ut.mtpcpu,
  ut.opcuadriver,
  ut.pscadalog,
  ut.commportlog,
  ut.scanlog,
  ut.opcuaserver;

type
  TPascalSCADATestRunner = class(TTestRunner)
  end;

var
  App: TPascalSCADATestRunner;

begin
  //os testes conferem texto formatado (FormatFloat, FloatToStr) contra valores
  //escritos com ponto. No Windows o FPC le a configuracao regional da maquina,
  //entao numa maquina configurada em pt-BR o mesmo teste que passa no CI - que
  //roda en-US - falharia so' pela virgula. O separador fica fixo aqui.
  //the tests check formatted text (FormatFloat, FloatToStr) against values
  //written with a dot. On Windows FPC reads the machine's regional settings, so
  //on a machine set to pt-BR the very test that passes on CI - which runs en-US
  //- would fail over the comma alone. The separator is pinned here.
  DefaultFormatSettings.DecimalSeparator:='.';
  DefaultFormatSettings.ThousandSeparator:=',';

  //started by a redundancy test as the other process: no test runner then
  if RunRedundancyPeerIfAsked then Halt(0);

  App := TPascalSCADATestRunner.Create(nil);
  App.Initialize;
  App.Title := 'PascalSCADA 0.x - testes automatizados';
  App.Run;
  App.Free;
end.
