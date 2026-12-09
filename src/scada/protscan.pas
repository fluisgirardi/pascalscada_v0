{$i ../common/language.inc}
{$IFDEF PORTUGUES}
{:
@abstract(Processa os pedidos de leitura e escrita por scan.)
@author(Fabio Luis Girardi fabio@pascalscada.com)
}
{$ELSE}
{:
@abstract(Process request of read and write by scan (asynchronous).)
@author(Fabio Luis Girardi fabio@pascalscada.com)
}
{$ENDIF}
unit protscan;

{$IFDEF FPC}
{$IFDEF DEBUG}
  {$DEFINE FDEBUG}
{$ENDIF}
{$ENDIF}

interface

uses
  Classes, SysUtils, CrossEvent, protscanupdate, MessageSpool, syncobjs,
  crossthreads, ProtocolTypes{$IFNDEF FPC}, Windows{$ENDIF};

type

  {$IFDEF PORTUGUES}
  {:
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)
  Classe de thread reponsável processar as escritas por scan e por manter os
  tags com seus valores atualizados o mais rápido possível. Usado por
  TProtocolDriver.
  @seealso(TProtocolDriver)
  }
  {$ELSE}
  {:
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)
  Thread class that processes the requests the reads and writes by scan (asynchronous)
  and keep the tag values updated. Used by the class TProtocolDriver.
  @seealso(TProtocolDriver)
  }
  {$ENDIF}
  TScanThread = class(TpSCADACoreAffinityThreadWithLoop)
  private
    FDoSingleScanRead: TSingleScanReadProc;
    FWaitToWrite:TCrossEvent;

    FDoScanRead:TScanReadProc;
    FDoScanWrite:TScanWriteProc;
    FDoScanMultiWrite:TScanMultiWriteProc;

    FMinScan:Cardinal;
    FSpool:TMessageSpool;
    PScanUpdater:TScanUpdate;

    procedure SyncException;
  protected
    {$IFDEF PORTUGUES}
    //:Ordena a thread verificar se há comandos de escrita pendentes.
    {$ELSE}
    //: Verifies if the thread has write requests on queue.
    {$ENDIF}
    procedure CheckScanWriteCmd;

    //: @exclude
    procedure Loop; override;
  public
    //: @exclude
    constructor Create(StartSuspended:Boolean; ScanUpdater:TScanUpdate);
    //: @exclude
    destructor Destroy; override;

    {$IFDEF PORTUGUES}
    //: Sinaliza para thread Terminar.
    {$ELSE}
    //: Requests the thread finalization.
    {$ENDIF}
    procedure Terminate; override;

    {$IFDEF PORTUGUES}
    {:
    Solicita uma escrita de valores por scan para a thread do driver de protocolo.

    @param(SWPkg PScanReadRec. Ponteiro para estrutura com as informações
           da escrita por scan do tag.)
    @raises(Exception caso a thread esteja suspensa ou não sinalize a sua
            inicialização em 5 segundos.)
    }
    {$ELSE}
    {:
    Put a values write request to be processed by the scan (queue) of protocol.

    @param(SWPkg PScanReadRec. Points to a structure with informations about
           the write command.)
    @raises(Exception if the thread didn't responds.)
    }
    {$ENDIF}
    procedure ScanWrite(SWPkg:PScanReqRec);

    {$IFDEF PORTUGUES}
    {:
    Solicita um lote de escritas por scan para a thread do driver de protocolo: o lote e'
    atendido de uma vez (OnDoScanMultiWrite) e depois cada pedido segue como uma escrita
    por scan comum. A thread passa a ser a dona de SWPkg e dos pedidos que ele contem.
    }
    {$ELSE}
    {:
    Put a batch of scan writes to be processed by the protocol driver thread: the batch is
    served at once (OnDoScanMultiWrite) and then each request goes on as an ordinary scan
    write. The thread becomes the owner of SWPkg and of the requests it holds.
    }
    {$ENDIF}
    procedure ScanMultiWrite(SWPkg:PScanMultiReqRec);

    {$IFDEF PORTUGUES}
    {:
    Solicita uma leitura de valores por scan para a thread do driver de protocolo.

    @param(SWPkg PScanReadRec. Ponteiro para estrutura com as informações
           da escrita por scan do tag.)
    @raises(Exception caso a thread esteja suspensa ou não sinalize a sua
            inicialização em 5 segundos.)
    }
    {$ELSE}
    {:
    Put a read request to be processed by the scan (queue) of protocol.

    @param(SWPkg PScanReadRec. Points to a structure with informations about
           the write command.)
    @raises(Exception if the thread didn't responds.)
    }
    {$ENDIF}
    procedure SingleScanRead(SRPkg:PScanReqRec);
  published
    {$IFDEF PORTUGUES}
    {:
    Diz quantos milisegundos o driver esperar caso não seja feita nenhuma
    operação de scan, a fim de evitar alto consumo de processador inutilmente.
    }
    {$ELSE}
    {:
    How many milliseconds the thread will sleep if it didn't nothing, to avoid
    the high CPU usage.
    }
    {$ENDIF}
    property MinTimeOfScan:Cardinal read FMinScan write FMinScan nodefault;

    {$IFDEF PORTUGUES}
    //: Evento chamado para realizar a atualização do valores dos tags.
    {$ELSE}
    //: Event called to execute a scan read command.
    {$ENDIF}
    property OnDoScanRead:TScanReadProc read FDoScanRead write FDoScanRead;

    {$IFDEF PORTUGUES}
    {:
    Evento chamado para executar uma escrita por scan.
    @seealso(TScanWriteProc)
    }
    {$ELSE}
    {:
    Event called to execute a scan write command.
    @seealso(TScanWriteProc)
    }
    {$ENDIF}
    property OnDoScanWrite:TScanWriteProc read FDoScanWrite write FDoScanWrite;

    {$IFDEF PORTUGUES}
    {:
    Evento chamado para executar um lote de escritas por scan.
    @seealso(TScanMultiWriteProc)
    }
    {$ELSE}
    {:
    Event called to execute a batch of scan writes.
    @seealso(TScanMultiWriteProc)
    }
    {$ENDIF}
    property OnDoScanMultiWrite:TScanMultiWriteProc read FDoScanMultiWrite write FDoScanMultiWrite;

    {$IFDEF PORTUGUES}
    //: Evento chamado para realizar a leitura de valoes de um tag.
    {$ELSE}
    //: Event called to execute a single scan read.
    {$ENDIF}
    property OnDoSingleScanRead:TSingleScanReadProc read FDoSingleScanRead write FDoSingleScanRead;

  end;

implementation

uses pascalScadaMTPCPU, pscadalog{$IFDEF FDEBUG}, LCLProc{$ENDIF};

////////////////////////////////////////////////////////////////////////////////
//                   inicio das declarações da TScanThread
//                    implementation of TScanThread Class
////////////////////////////////////////////////////////////////////////////////

constructor TScanThread.Create(StartSuspended:Boolean; ScanUpdater:TScanUpdate);
begin
  inherited Create(StartSuspended);
  Priority := tpHighest;
  FSpool := TMessageSpool.Create;
  PScanUpdater := ScanUpdater;
  FWaitToWrite := TCrossEvent.Create(true, false);
  FMinScan := 0;
end;

destructor TScanThread.Destroy;
var
  PMsg:TMSMsg;
  multi:PScanMultiReqRec;
  i:LongInt;
begin
  Terminate;
  FreeAndNil(FWaitToWrite);
  //requests still queued (posted while the driver was going away) die with the thread
  if FSpool<>nil then
    while FSpool.PeekMessage(PMsg, PSM_TAGSCANWRITE, PSM_TAGSCANMULTIWRITE, true) do
      case PMsg.MsgID of
        PSM_TAGSCANWRITE, PSM_SINGLESCANREAD:
          Dispose(PScanReqRec(PMsg.wParam));
        PSM_TAGSCANMULTIWRITE: begin
          multi:=PScanMultiReqRec(PMsg.wParam);
          for i:=0 to High(multi^.Requests) do
            Dispose(multi^.Requests[i]);
          Dispose(multi);
        end;
      end;
  FreeAndNil(FSpool);
  inherited Destroy;
end;

procedure TScanThread.Loop;
var
  NeedSleep:LongInt;
begin
  CheckScanWriteCmd;
  if Assigned(FDoScanRead) then begin
    try
      NeedSleep:=0;
      FDoScanRead(Self, NeedSleep);
      if NeedSleep>0 then
        Sleep(NeedSleep);
      if NeedSleep<0 then
        CrossThreadSwitch;
    except
      //the scan goes on as before, but the failure is no longer silent
      on E: Exception do
        Log(lcScan, llError, Format('scan read raised %s: %s', [E.ClassName, E.Message]));
      //on E: Exception do begin
      //  {$IFDEF FDEBUG}
      //  DebugLn('TScanThread.Execute::' + e.Message);
      //  DumpStack;
      //  {$ENDIF}
      //  erro := E;
      //  Synchronize(@SyncException);
      //end;
    end;
  end;

  if FMinScan>0 then
    Sleep(FMinScan);
end;

procedure TScanThread.CheckScanWriteCmd;
var
  PMsg:TMSMsg;
  pkg:PScanReqRec;
  multi:PScanMultiReqRec;
  i:LongInt;
begin
  while (not Terminated) and FSpool.PeekMessage(PMsg,PSM_TAGSCANWRITE,PSM_TAGSCANMULTIWRITE,true) do begin
    case PMsg.MsgID of
      PSM_TAGSCANMULTIWRITE: begin
        multi := PScanMultiReqRec(PMsg.wParam);
        if Assigned(FDoScanMultiWrite) then begin
          FWaitToWrite.WaitFor(1);
          FWaitToWrite.ResetEvent;
          try
            FDoScanMultiWrite(multi^.Requests);
          except
            //whoever asked still has to be answered (each request carries its own result)
            on E: Exception do
              Log(lcScan, llError, Format('multiple write raised %s: %s', [E.ClassName, E.Message]));
          end;
        end;
        //each request now goes on exactly like a single scan write: with an updater it takes
        //the record and releases it, with none it is released here
        for i:=0 to High(multi^.Requests) do
          if Assigned(FDoScanMultiWrite) and (PScanUpdater<>nil) then
            PScanUpdater.ScanRequestCallBack(multi^.Requests[i])
          else
            Dispose(multi^.Requests[i]);
        SetLength(multi^.Requests, 0);
        Dispose(multi);
      end;

      PSM_SINGLESCANREAD: begin
        if Assigned(FDoSingleScanRead) then begin
          FWaitToWrite.WaitFor(1); //TODO -oFabio: Why we should wait 1ms?
          FWaitToWrite.ResetEvent;

          pkg := PScanReqRec(PMsg.wParam);

          pkg^.RequestResult := FDoSingleScanRead(pkg^.Tag, pkg^.Values);

          //o registro e' de quem pediu e passa a ser da thread: se ha' um
          //atualizador, ele o leva e o libera; se nao ha', libera-se aqui -
          //senao cada pedido atendido ficava para tras.
          //the record is the requester's and becomes the thread's: with an
          //updater, it takes it and releases it; with none, it is released
          //here - or every served request was left behind.
          if PScanUpdater<>nil then
            PScanUpdater.ScanRequestCallBack(pkg, false)
          else
            Dispose(pkg);
        end else                            
          Dispose(PScanReqRec(PMsg.wParam));
      end;

      PSM_TAGSCANWRITE: begin
        if Assigned(FDoScanWrite) then begin
          FWaitToWrite.WaitFor(1); //TODO -oFabio: Why we should wait 1ms?
          FWaitToWrite.ResetEvent;

          pkg := PScanReqRec(PMsg.wParam);

          pkg^.RequestResult := FDoScanWrite(pkg^.Tag,pkg^.Values);

          if PScanUpdater<>nil then
            PScanUpdater.ScanRequestCallBack(pkg)
          else
            Dispose(pkg);
        end else
          Dispose(PScanReqRec(PMsg.wParam));
      end;
    end;
  end;
end;

procedure TScanThread.SyncException;
begin
  //try
  //  Application.ShowException(erro);
  //except
  //end;
end;

procedure TScanThread.ScanWrite(SWPkg: PScanReqRec);
begin
  WaitLoopStarts;

  //envia a mensagem
  //sends the message.
  FSpool.PostMessage(PSM_TAGSCANWRITE,SWPkg,nil,true);
  FWaitToWrite.SetEvent;
end;

procedure TScanThread.ScanMultiWrite(SWPkg: PScanMultiReqRec);
begin
  WaitLoopStarts;

  FSpool.PostMessage(PSM_TAGSCANMULTIWRITE,SWPkg,nil,true);
  FWaitToWrite.SetEvent;
end;

procedure TScanThread.SingleScanRead(SRPkg: PScanReqRec);
begin
  WaitLoopStarts;

  //envia a mensagem
  //sends the message.
  FSpool.PostMessage(PSM_SINGLESCANREAD, SRPkg, nil,true);
  FWaitToWrite.SetEvent;
end;

procedure TScanThread.Terminate;
begin
  inherited Terminate;
  repeat
     CheckSynchronize(1);
  until WaitEnd(1)=wrSignaled;
end;

end.

