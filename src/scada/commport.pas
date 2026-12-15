{$i ../common/language.inc}
{$IFDEF PORTUGUES}
{:
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)
  @abstract(Unit que implementa as bases de um driver de porta de comunicação)
}
{$ELSE}
{:
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)
  @abstract(Unit that implements the basis of a communication port driver)
}
{$ENDIF}
unit CommPort;

{$IFDEF FPC}
{$IFDEF DEBUG}
  {$DEFINE FDEBUG}
{$ENDIF}
{$ENDIF}

interface

uses
  Commtypes, Classes, MessageSpool, CrossEvent, SyncObjs, crossthreads, fgl, pscadalog
  {$IFNDEF FPC}, Windows{$ENDIF}
  {$IF defined(WIN32) or defined(WIN64)}, windows{$IFEND};

type

  {$IFDEF PORTUGUES}
  {:
  Contexto de um evento de porta (erro de comunicação ou abertura/fechamento)
  pendente de execução na thread principal. Cada mensagem drenada da fila vira
  um destes, permitindo que vários sejam entregues em um único Synchronize.
  }
  {$ELSE}
  {:
  Context of one port event (comm error or open/close) pending execution on
  the main thread. Each message drained from the queue becomes one of these,
  allowing several to be delivered in a single Synchronize call.
  }
  {$ENDIF}
  TCommEventKind = (cekCommError, cekPortEvent);

  TCommEventContext = class
  public
    Kind:TCommEventKind;
    ErrorEvent:TCommPortErrorEvent;
    Error:TIOResult;
    PortEvent:TNotifyEvent;
    Owner:TObject;
    procedure RunOnMainThread;
  end;

  TCommEventContextList = specialize TFPGObjectList<TCommEventContext>;
  {$IF defined(WIN32) or defined(WIN64)}
  TPortUniqueID = WINDOWS.LONGLONG;
  {$ELSE}
  TPortUniqueID = QWord;
  {$IFEND}


  {$IFDEF PORTUGUES}
  {:
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)
  @name é responsável por notificar a aplicação e os drivers sobre erros de
  comunicação, abertura, fechamento e desconecção de uma porta de comunicação.
  É usado internamente por TCommPortDriver.
  }
  {$ELSE}
  {:
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)
  @name notifies the application and protocol drivers when the following events
  occurs on port driver: communication error and when it was open, closed or disconnected.
  This class is used internaly by the TCommPortDriver.
  }
  {$ENDIF}
  TEventNotificationThread = class(TpSCADACoreAffinityThreadWithLoop)
  private
    PMsg:TMSMsg;
    FOwner:TComponent;
    FDoSomethingEvent:TCrossEvent;
    FSpool:TMessageSpool;
    FPendingEvents:TCommEventContextList;
    procedure DoSomething;
    procedure WaitToDoSomething;

    procedure FlushPendingEvents;
  protected
    procedure Loop; override;
  public
    constructor Create(CreateSuspended: Boolean; AOwner:TComponent);
    destructor  Destroy; override;
    procedure   Terminate; override;
    {$IFDEF PORTUGUES}
    //: Envia uma mensagem de erro de comunicação para a aplicação;
    {$ELSE}
    //: Sends a communication error message to application;
    {$ENDIF}
    procedure DoCommErrorEvent(Event:TCommPortErrorEvent; Error:TIOResult; MainThread:Boolean);
    {$IFDEF PORTUGUES}
    //: Envia uma mensagem de evento porta aberta, fechada e disconectada para aplicação;
    {$ELSE}
    //: Sends a port event message (port open, closed or diconnected) to application;
    {$ENDIF}
    procedure DoCommPortEvent(Event:TNotifyEvent; MainThread:Boolean);
  end;

  {$IFDEF PORTUGUES}
  {:
  @abstract(Classe base de drivers de portas de comunicação)

  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Esta classe foi criada com o intuito de diminuir os esforços na criação de
  drivers de portas de comunicações tanto no modo mono-tarefa (single thread) quanto
  no modo multi-tarefa (threads).

  As poucas partes a serem escritas é sobreescrever de cinco métodos virtuais que
  fazem todo o trabalho (e é lógico as rotinas das propriedades e demais funções
  de comunicação da sua porta). São eles:

  @code(function  ComSettingsOK:Boolean; virtual;)
  Sobrescreva a função para verificar se todas as propriedades de sua porta
  de comunicação estão certas. Retorne @true caso estejam.

  @code(procedure PortStart(var Ok:Boolean); virtual;)
  Abra a porta e retorne @true caso consiga abrir a porta de comunicação.

  @code(procedure PortStop(var Ok:Boolean); virtual;)
  Feche a porta e retorne @true caso consiga fechar a porta de comunicação.

  @code(procedure Read(Packet:PIOPacket); virtual; abstract;)
  Sobrescreva este método para poder executar as funções de leitura de sua porta de comunicação.

  @code(procedure Write(Packet:PIOPacket); virtual; abstract;)
  Sobrescreva este método para poder escrever dados na sua porta de comunicação.

  Feito isso, sua porta já é thread-safe!
  }
  {$ELSE}
  {:
  @abstract(The base class of an communication port driver.)

  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  This class was created to reduce the efforts to create new communication port
  drivers, both on single-thread and multi-threads environments.

  To make a minimal usable communication port driver, you must overwrite only
  five virtual methods that do all work (don't forget of the
  properties/procedures/functions particular of your communication port). The
  methods that you must overwrite are this:

  @code(function  ComSettingsOK:Boolean; virtual;)
  Overwrite this function to check if the setting of your communication port are
  rigth.

  @code(procedure PortStart(var Ok:Boolean); virtual;)
  Opens the communication port. If it was open successfully, return true on OK variable.

  @code(procedure PortStop(var Ok:Boolean); virtual;)
  Closes the communication port. If it was closed successfully, return true on OK variable.

  @code(procedure Read(Packet:PIOPacket); virtual; abstract;)
  Overwrite this method to read data of your communication port.

  @code(procedure Write(Packet:PIOPacket); virtual; abstract;)
  Overwrite this method to write data on your communication port.

  After do this, your communication port already is thread-safe!
  }
  {$ENDIF}

  { TCommPortDriver }

  TCommPortDriver = class(TComponent)
  private
    FLogActions,
    FReadedLogActions:Boolean;
    FLogFile:AnsiString;
    FLogFileStream:TFileStream;
    FReadRetries: Cardinal;
    FWriteRetries: Cardinal;

    FTraffic_receiver :AnsiString;
    FTraffic_send :AnsiString;

    { @exclude }
    PLockedBy:Cardinal;
    {: @exclude }
    PPacketID:Cardinal;
    {: @exclude }
    FReadActive:Boolean;
    {: @exclude }
    PEventUpdater:TEventNotificationThread;
    {: @exclude }
    PIOCmdCS, PLockCS:SyncObjs.TCriticalSection;
    {: @exclude }
    PLockEvent:TCrossEvent;
    {: @exclude }
    PUnlocked:LongInt;
    {: @exclude }
    FLastOSErrorNumber:LongInt;
    {: @exclude }
    FLastOSErrorMessage:AnsiString;
    {: @exclude }
    FLastPkgId:Cardinal;
    {: @exclude }
    FCommandsSecond:LongInt;

    {$IFDEF PORTUGUES}
    //: Estatisticas de comunicação (total de bytes enviados/recebitos e bytes enviados/recebidos por segundo).
    {$ELSE}
    //: Communication statistics (bytes sent/received and bytes sent/received per second).
    {$ENDIF}
    FTXBytes,
    FRXBytes,
    FTXBytesLast,
    FRXBytesLast,
    FTXBytesSecond,
    FRXBytesSecond:Int64;

    FOwnerThread:TPSThreadID;

    {$IFDEF PORTUGUES}
    //: Abertura forcada da porta em edicao
    {$ELSE}
    //: Opens the communication port in design time
    {$ENDIF}
    //FOpenInEditMode:Boolean;

    //: @exclude
    FOnCommErrorReading:TCommPortErrorEvent;
    //: @exclude
    FOnCommErrorWriting:TCommPortErrorEvent;
    //: @exclude
    FOnCommPortOpened,
    FOnCommPortOpenError:TNotifyEvent;
    //: @exclude
    FOnCommPortClosed,
    FOnCommPortCloseError:TNotifyEvent;
    //: @exclude
    FOnCommPortDisconnected:TNotifyEvent;

    procedure OpenInEditMode(v:Boolean);
    procedure SetReadRetries(AValue: Cardinal);
    procedure SetWriteRetries(AValue: Cardinal);

    {$IFDEF PORTUGUES}
    //: Atualiza as estatisticas de comunicação.
    {$ELSE}
    //: Updates the communication statistics.
    {$ENDIF}
    procedure TimerStatistics(Sender:TObject);
    {: @exclude }
    function GetLocked:Boolean;

    {$IFDEF PORTUGUES}
    //: Executa um comandos de IO (thread-safe).
    {$ELSE}
    //: Executes IO commands (thread-safe).
    {$ENDIF}
    procedure InternalIOCommand(cmd:TIOCommand; Packet:PIOPacket);

    {$IFDEF PORTUGUES}
    //: Abre a porta de comunicação (thread-safe).
    {$ELSE}
    //: Opens the communication port (thread-safe).
    {$ENDIF}
    procedure InternalPortStart(var Ok:Boolean);

    {$IFDEF PORTUGUES}
    //: Fecha a porta de comunicação (thread-safe).
    {$ELSE}
    //: Closes the communication port (thread-safe).
    {$ENDIF}
    procedure InternalPortStop(var Ok:Boolean);
    {$IFDEF PORTUGUES}
    {:
    @name é o metodo chamado para realizar as leituras/escritas do driver.

    @param(cmd TIOCommand. Informa os comandos de Leitura/escrita e sua ordem)
    @param(Packet PIOPacket. Aponta para uma estrutura TIOPacket que contem os valores a
           a serem escritos e os valores lidos.)
    @return(Retorna em Packet os valores lidos.)
    }
    {$ELSE}
    {:
    @name is called to do the I/O tasks of the communication port driver.

    @param(cmd TIOCommand. Contains the I/O commands and the sequence of your execution.)
    @param(Packet PIOPacket. Record that contains the information about what
           must be readed and/or write.)
    @return(Returns on variable Packet the result of the I/O's actions.)
    }
    {$ENDIF}
    procedure IOCommand(cmd:TIOCommand; Packet:PIOPacket);

    //: @seealso(TCommPortDriver.LogIOActions)
    procedure  SetLogActions(Log:Boolean);

    //: @seealso(TCommPortDriver.LogFile)
    procedure  SetLogFile(nFile:AnsiString);

    {$IFDEF PORTUGUES}
    //: Registra uma ação de IO no log de comunicações.
    {$ELSE}
    //: Register an IO action on communications log.
    {$ENDIF}
    procedure  LogAction(cmd:TIOCommand; Packet:TIOPacket);
  protected
    FDelayBetweenCmds:Cardinal;

    {$IFDEF PORTUGUES}
    //: Armazena se a porta é de uso exclusivo (como a porta serial)
    {$ELSE}
    //: Stores if the communication port is exclusive (like serial port)
    {$ENDIF}
    FExclusiveDevice:Boolean;

    // recolhe trafego de dados
    procedure  Traffic(cmd:TIOCommand; Packet:TIOPacket);

    ////////////////////////////////////////////////////////////////////////////
    ////////////////////////////////////////////////////////////////////////////
    ////////////////////////////////////////////////////////////////////////////
    {$IFDEF PORTUGUES}
    //: Caso v = @true, abre a porta, caso contrario fecha.
    {$ELSE}
    //: If v = @true, opens the communication port, else closes.
    {$ENDIF}
    procedure SetActive(v:Boolean); virtual;

    {$IFDEF PORTUGUES}
    //: Envia uma mensagem de erro de comunicação de uma thread para a aplicação
    {$ELSE}
    //: Send a communication error message from the thread to the application.
    {$ENDIF}
    procedure CommError(WriteCmd:Boolean; Error:TIOResult);

    {$IFDEF PORTUGUES}
    //: Envia uma mensagem de porta aberta para a aplicação/thread de protocolo.
    {$ELSE}
    //: Sends a message to the application/protocol thread when the communication port was open.
    {$ENDIF}
    procedure CommPortOpened;

    {$IFDEF PORTUGUES}
    //: Envia uma mensagem de falha na abertura da porta para a aplicação/thread de protocolo.
    {$ELSE}
    //: Sends a message to the application/protocol thread, if communication port can't be open.
    {$ENDIF}
    procedure CommPortOpenError;

    {$IFDEF PORTUGUES}
    //: Envia uma mensagem informando que a porta foi fechada para a aplicação/thread de protocolo.
    {$ELSE}
    //: Sends a message to the application/protocol thread when the communication port was close.
    {$ENDIF}
    procedure CommPortClose;

    {$IFDEF PORTUGUES}
    //: Envia uma mensagem informando falha fechando a porta de comunicação para a aplicação/thread de protocolo.
    {$ELSE}
    //: Sends a message to the application/protocol thread, if the communication port can't be closed.
    {$ENDIF}
    procedure CommPortCloseError;

    {$IFDEF PORTUGUES}
    //: Envia uma mensagem de porta desconectada para o aplicação/ thread de protocolo (TCP/IP).
    {$ELSE}
    //: Sends a message to the application/protocol thread, if the communication port was disconnected (TCP/IP).
    {$ENDIF}
    procedure CommPortDisconected;

    ////////////////////////////////////////////////////////////////////////////
    ////////////////////////////////////////////////////////////////////////////
    ////////////////////////////////////////////////////////////////////////////

    {$IFDEF PORTUGUES}
    //: Notifica o evento do usuário a respeito de um erro de leitura
    {$ELSE}
    //: Notifies the OnCommErrorReading event about an read error.
    {$ENDIF}
    procedure DoReadError(Error:TIOResult); virtual;

    {$IFDEF PORTUGUES}
    //: Notifica o evento do usuário a respeito de um erro de escrita
    {$ELSE}
    //: Notifies the OnCommErrorWriting event about an write error.
    {$ENDIF}
    procedure DoWriteError(Error:TIOResult); virtual;

    {$IFDEF PORTUGUES}
    //: Notifica o evento do usuário quando a porta é aberta com sucesso.
    {$ELSE}
    //: Notifies the OnCommPortOpened when the communication port opens.
    {$ENDIF}
    procedure DoPortOpened(sender:TObject); virtual;

    {$IFDEF PORTUGUES}
    //: Notifica o evento do usuário a respeito de uma falha abrindo a porta
    {$ELSE}
    //: Notifies the OnCommPortOpenError event if a error occurs when opening communication port.
    {$ENDIF}
    procedure DoPortOpenError(sender:TObject); virtual;

    {$IFDEF PORTUGUES}
    //: Notifica o evento do usuário quando a porta é fechada com sucesso.
    {$ELSE}
    //: Notifies the OnCommPortClosed event when the communication port was closed.
    {$ENDIF}
    procedure DoPortClose(sender:TObject); virtual;

    {$IFDEF PORTUGUES}
    //: Notifica o evento do usuário a respeito de uma falha fechando a porta.
    {$ELSE}
    //: Notifies the OnCommPortCloseError event if a error occurs when closing communication port.
    {$ENDIF}
    procedure DoPortCloseError(sender:TObject); virtual;

    {$IFDEF PORTUGUES}
    //: Notifica o evento do usuário a respeito de uma perca de conexão.
    {$ELSE}
    //: Notifies the OnCommPortDisconnected event when a connection is lost (usefull in TCP/IP)
    {$ENDIF}
    procedure DoPortDisconnected(sender:TObject); virtual;
  private
    //redundancy: the port is closed while none of its drivers may use the device
    FStandby:Boolean;
    FStandbyCS:SyncObjs.TCriticalSection;   //serializes SetActive and UpdateDeviceUse
    FProtocolsCS:SyncObjs.TCriticalSection; //guards FDrivers (read off the main thread)
    FDrivers:array of TComponent;           //the protocol drivers linked, whichever list holds them
    function  DriversNeedTheDevice:Boolean;
    function  MasterReachesTheDevice:Boolean;
  private
    //what the events told of the master's connection while standing by (0/1)
    FMirrorShown:LongInt;
    procedure ShowMirror(Closing:Boolean);
    procedure MirrorDisconnected;
    procedure DoSetActive(v:Boolean);
  protected
    {$IFDEF PORTUGUES}
    //: Variável responsável por armazenar o estado atual do driver
    {$ELSE}
    //: Stores the actual state of the communication port driver (Open or closed);
    {$ENDIF}
    PActive:Boolean;

    {$IFDEF PORTUGUES}
    {: Variável responsável por armazenar se devem ser feitas limpezas após algum erro de comunicação }
    {$ELSE}
    //: Stores if the buffers must be cleared after some communication error.
    {$ENDIF}
    PClearBufOnErr:Boolean;

    {$IFDEF PORTUGUES}
    {:
    Array que armazena os drivers de protocolo dependentes.
    @seealso(TProtocolDriver)
    }
    {$ELSE}
    {:
    Array that stores what's protocols uses this communication port driver.
    @seealso(TProtocolDriver)
    }
    {$ENDIF}
    Protocols:array of TComponent;

    {$IFDEF PORTUGUES}
    {:
    Array que armazena as notificações que deve fornecer aos protocolos.
    @seealso(TProtocolDriver)
    }
    {$ELSE}
    {:
    Array que armazena os drivers de protocolo dependentes.
    @seealso(TProtocolDriver)
    }
    {$ENDIF}
    EventInterfaces:IPortDriverEventNotificationArray;

    {$IFDEF PORTUGUES}
    {:
    Método chamado quando é necessário ler dados da porta. É necessário
    sobrescrever este método para criar novos drivers de porta.
    @param(Packet PIOPacket. Contem as informações necessárias para executar
           a leitura).
    @seealso(TIOPacket)
    }
    {$ELSE}
    {:
    Procedure called when is needed to read something on communication port.
    To create a new communication port, you must overwritten this procedure.
    @param(Packet PIOPacket. Record with informations to execute the read
           command.).
    @seealso(TIOPacket)
    }
    {$ENDIF}
    procedure Read(Packet:PIOPacket); virtual; abstract;

    {$IFDEF PORTUGUES}
    {:
    Método chamado quando é necessário escrever dados na porta. É necessário
    sobrescrever este método para criar novos drivers de porta.
    @param(Packet PIOPacket. Contem as informações necessárias para executar
           a escrita).
    @seealso(TIOPacket)
    }
    {$ELSE}
    {:
    Procedure called when is needed to write something on communication port.
    To create a new communication port, you must overwritten this procedure.
    @param(Packet PIOPacket. Record with informations to execute the write
           command.).
    @seealso(TIOPacket)
    }
    {$ENDIF}
    procedure Write(Packet:PIOPacket); virtual; abstract;

    {$IFDEF PORTUGUES}
    {:
    @name deve ser sobrescrito em portas que desejam oferecer uma espera entre
    os comandos de leitura e escrita.
    }
    {$ELSE}
    {:
    @name must be overwritten on communication ports that want's a delay between
    the read and write commands.
    }
    {$ENDIF}
    procedure NeedSleepBetweenRW; virtual; abstract;

    {$IFDEF PORTUGUES}
    {:
    @name é o metodo chamado para realizar a abertura da porta.
    Para a criação de novos drivers, esse método precisa ser sobrescrito.

    @return(Retorne @true em Ok caso a porta tenha sido aberta com sucesso. @false caso contrário)
    @seealso(TDriverCommand)
    }
    {$ELSE}
    {:
    @name is called to opens the communication port. To create a new communication
    port driver, this procedure must be overwritten.

    @return(Returns @true in Ok param if the communication port was opened sucessfull.)
    @seealso(TDriverCommand)
    }
    {$ENDIF}
    procedure PortStart(var Ok:Boolean); virtual; abstract;

    {$IFDEF PORTUGUES}
    {:
    @name é o metodo chamado para fechar uma porta.
    Para a criação de novos drivers, esse método precisa ser sobrescrito.

    @return(Retorne @true em Ok caso a porta tenha sido fechada com sucesso. @false caso contrário)
    @seealso(TDriverCaller)
    }
    {$ELSE}
    {:
    @name is called to closes the communication port. To create a new communication
    port driver, this procedure must be overwritten.

    @return(Returns @true in Ok param if the communication port was closed sucessfull.)
    @seealso(TDriverCommand)
    }
    {$ENDIF}
    procedure PortStop(var Ok:Boolean); virtual; abstract;

    {$IFDEF PORTUGUES}
    {:
    @name é o metodo chamado para validar o conjunto de configurações de uma porta.
    Para a criação de novos drivers, se essa função não for sobrescrita, todas
    as combinações de configurações serão inválidas e a porta não será aberta.

    @return(Retorne @true caso as configurações da porta estejam Ok. @false caso contrário)
    @seealso(TDriverCaller)
    }
    {$ELSE}
    {:
    @name is called to check if the communication port settings are right. To
    create a new communication port driver, if this function was not overwritten,
    all combinations of settings will be invalidated and the communication port
    will not open.

    @return(Returns @true if the communication port settings are right. @false if not.)
    @seealso(TDriverCaller)
    }
    {$ENDIF}
    function  ComSettingsOK:Boolean; virtual;

    {$IFDEF PORTUGUES}
    {:
    @name é o método responsável por fazer a limpeza dos buffers de leitura/escrita
    da porta.
    É altamente recomendável você escrever esse método caso esteja criando um novo
    driver de porta.
    }
    {$ELSE}
    {:
    @name is called when is needed clear the input/output buffers of the
    communication port.

    Is recommended overwriten this procedure on your communication port driver.
    }
    {$ENDIF}
    procedure ClearALLBuffers; virtual; abstract;
    {: @exclude }
    procedure Loaded; override;
    {: @exclude }
    procedure InternalClearALLBuffers;

    {$IFDEF PORTUGUES}
    {: @name gera uma exceção caso a porta esteja ativa. Use este método para
       evitar a mudança de valores de certas propriedade que não podem ser
       alterados com a porta ativa.
    }
    {$ELSE}
    {: @name raises an exception if the communication port is active. Call this
       procedure to avoid changes in properties that cannot be changed with the
       communication port activated.
    }
    {$ENDIF}
    procedure DoExceptionInActive;

    {$IFDEF PORTUGUES}
    {:
      @name atualiza as propriedades LastOSErrorNumber e LastOSErrorMessage com
      o último erro registrado pelo sistema operacional.
    }
    {$ELSE}
    {:
      @name refresh the properties LastOSErrorNumber and LastOSErrorMessage with
      the last OS error.
    }
    {$ENDIF}
    procedure RefreshLastOSError;

    {$IFDEF PORTUGUES}
    {:
    Descricao curta da porta nas mensagens de log (ex.: '192.168.0.1:502 TCP',
    'COM1 19200 8N1'). Vazio na classe base.
    }
    {$ELSE}
    {:
    Short description of the port in the log messages (e.g. '192.168.0.1:502
    TCP', 'COM1 19200 8N1'). Empty in the base class.
    }
    {$ENDIF}
    function LogDescription:String; virtual;

    //: Posts the bytes of an I/O command to the log (lcComm, llTrace).
    procedure LogIOTraffic(cmd:TIOCommand; const Packet:TIOPacket);

    //: Posts a connection message (lcConnection) with the port description.
    procedure LogConnection(Level:TpSCADALogLevel; const Msg:String; WithOSError:Boolean = false);

    {$IFDEF PORTUGUES}
    //: Evento chamado quando uma falha de leitura ocorre na porta de comunicação.
    {$ELSE}
    //: Event called when a read error occurs on communication port.
    {$ENDIF}
    property OnCommErrorReading:TCommPortErrorEvent read FOnCommErrorReading write FOnCommErrorReading;

    {$IFDEF PORTUGUES}
    //: Evento chamado quando uma falha de escrita ocorre na porta de comunicação.
    {$ELSE}
    //: Event called when a write error occurs on communication port.
    {$ENDIF}
    property OnCommErrorWriting:TCommPortErrorEvent read FOnCommErrorWriting write FOnCommErrorWriting;

    {$IFDEF PORTUGUES}
    //: Evento chamado quando a porta é aberta
    {$ELSE}
    //: Event called when the communication port was open.
    {$ENDIF}
    property OnCommPortOpened:TNotifyEvent read FOnCommPortOpened write FOnCommPortOpened;

    {$IFDEF PORTUGUES}
    //: Evento chamado quando ocorre uma falha na abetura da porta.
    {$ELSE}
    //: Event called when the communication was not open successfully.
    {$ENDIF}
    property OnCommPortOpenError:TNotifyEvent read FOnCommPortOpenError write FOnCommPortOpenError;

    {$IFDEF PORTUGUES}
    //: Evento chamado quando a porta é fechada.
    {$ELSE}
    //: Event called when the communication port was closed.
    {$ENDIF}
    property OnCommPortClosed:TNotifyEvent read FOnCommPortClosed write FOnCommPortClosed;

    {$IFDEF PORTUGUES}
    //: Evento chamado quando ocorre uma falha na fechando a porta.
    {$ELSE}
    //: Event called when the communication was not closed successfully.
    {$ENDIF}
    property OnCommPortCloseError:TNotifyEvent read FOnCommPortCloseError write FOnCommPortCloseError;

    {$IFDEF PORTUGUES}
    //: Evento chamado quando a porta é desconectada devido a algum erro.
    {$ELSE}
    //: Event called when the communication port has been disconected.
    {$ENDIF}
    property OnCommPortDisconnected:TNotifyEvent read FOnCommPortDisconnected write FOnCommPortDisconnected;

    {$IFDEF PORTUGUES}
    //: Numero de tentativas de leitura.
    {$ELSE}
    //: Number of read retries.
    {$ENDIF}
    property ReadRetries:Cardinal read FReadRetries write SetReadRetries default 3;

    {$IFDEF PORTUGUES}
    //: Numero de tentativas de escrita.
    {$ELSE}
    //: Number of write retries.
    {$ENDIF}
    property WriteRetries:Cardinal read FWriteRetries write SetWriteRetries default 3;
  public

    {$IFDEF PORTUGUES}
    {:
    Cria o driver de porta, inicializando todas as threads e variaveis internas.
    }
    {$ELSE}
    {:
    Creates the communication port, initializing threads and internal variables.
    }
    {$ENDIF}
    constructor Create(AOwner:TComponent); override;

    {$IFDEF PORTUGUES}
    {:
    Destroi o driver de porta, fechando e informando a todos os drivers de
    protocolo dependentes sobre a destruição, consequentemente a eliminação da
    referência com este driver de porta.
    @seealso(TProtocolDriver)
    @seealso(AddProtocol)
    @seealso(DelProtocol)
    }
    {$ELSE}
    {:
    Destroys the communication port, closing and removing all references of protocols to it.
    @seealso(TProtocolDriver)
    @seealso(AddProtocol)
    @seealso(DelProtocol)
    }
    {$ENDIF}
    destructor Destroy; override;

    {$IFDEF PORTUGUES}
    {:
    Adiciona um driver de protocolo a lista de dependentes
    @param(Prot TProtocolDriver. Driver de protocolo a ser adicionado como dependente)
    @raises(Exception caso Prot não seja descendente de TProtocolDriver)
    @seealso(TProtocolDriver)
    }
    {$ELSE}
    {:
    Adds a protocol driver as a dependent of the communicaton port.
    @param(Prot TProtocolDriver. Protocol driver to be added as a dependent.)
    @raises(Exception if the Prot is not a TProtocolDriver.)
    @seealso(TProtocolDriver)
    }
    {$ENDIF}
    procedure AddProtocol(Prot:TComponent);

    {$IFDEF PORTUGUES}
    {:
    Remove um driver de protocolo a lista de dependentes
    @param(Prot TProtocolDriver. Driver de protocolo a ser removido da lista de
           dependentes.)
    @seealso(TProtocolDriver)
    }
    {$ELSE}
    {:
    Removes a protocol driver of the list of dependents.
    @param(Prot TProtocolDriver. Protocol driver to be removed of the dependents
           list.)
    @seealso(TProtocolDriver)
    }
    {$ENDIF}
    procedure DelProtocol(Prot:TComponent);

    {$IFDEF PORTUGUES}
    {:
    Faz um pedido de leitura/escrita sincrono para o driver (sua aplicação espera
    todo o comando terminar para continuar).
    @param(Cmd TIOCommand. Informa a combinação de comandos de leitura/escrita a
           executar)
    @param(ToWrite BYTES. Conteudo que deseja escrever)
    @param(BytesToRead Cardinal. Informa o número de @noAutoLink(bytes) que deverão ser lidos)
    @param(BytesToWrite Cardinal. Informa o número de @noAutoLink(bytes) a serem escritos)
    @param(DriverID Cardinal. Identifica o driver de protocolo que está chamando a função.)
    @param(DelayBetweenCmds Cardinal. Tempo em milisegundos entre comandos de
           leitura e escrita)
    @param(CallBack TDriverCallBack. Procedimento que será chamado para retorno
           dos dados lidos/escritos)
    @param(Res1 TObject. Objeto que será passado como parametro ao callback.)
    @param(Res2 Pointer. Pointeiro que será passado como parametro ao callback.)
    @param(OnBegin TNotifyEvent. Procedimento chamado pelo driver de porta antes de iniciar
           suas operações. Pode ser usado como inicio de cronometro ou para liberar o
           mutex de um driver de protocolo para melhorar as atualizações de tags.)
    @param(OnEnd TNotifyEvent. Procedimento chamado pelo driver de porta após finalizar
           suas operações. Pode ser usado como finalização de cronometro ou para pegar
           novamente o mutex de um driver de protocolo, liberado anteriormente com o OnBegin.)

    @return(Retorna o ID do pacote caso tenha exito. Retorna 0 (zero) caso o
            componente esteja sendo destruido ou a porta não esteja aberta.)
    @seealso(TIOCommand)
    @seealso(BYTES)
    @seealso(TDriverCallBack)
    @seealso(IOCommandASync)
    }
    {$ELSE}
    {:
    Do a synchronous I/O request to the communication port (blocks your
    application until this action is done).
    @param(Cmd TIOCommand. The sequence of I/O to be executed.)
    @param(ToWrite BYTES. Data to be written on the communication port)
    @param(BytesToRead Cardinal. Number of @noAutoLink(bytes) to be read on communication port.)
    @param(BytesToWrite Cardinal. Number of @noAutoLink(bytes) to be written on communication port.)
    @param(DriverID Cardinal. Identifies the protocol that is calling the function.)
    @param(DelayBetweenCmds Cardinal. Delay in milliseconds between the commands of read and write.)
    @param(CallBack TDriverCallBack. Procedure called to return the data of the
           I/O command (with the write result and the bytes received).)
    @param(Res1 TObject. Object to be passed to callback.)
    @param(Res2 Pointer. Pointer to be passed to callback.)
    @param(OnBegin TNotifyEvent. Procedure called by the communication port before
           start the communication operation. It can be used to start a timer or
           to release a mutex of a the protocol driver to improve the tag update rates.)
    @param(OnEnd TNotifyEvent. Procedure called after finish the communication operation.
           Can be used to finish the cronometer or to get again the mutex of the
           protocol driver, freed previously by the OnBegin.)
    @return(Returns the I/O command ID. Returns 0 if the communication port has
            been destroied or if the communication port is closed.)
    @seealso(TIOCommand)
    @seealso(BYTES)
    @seealso(TDriverCallBack)
    @seealso(IOCommandASync)
    }
    {$ENDIF}
    function IOCommandSync(Cmd:TIOCommand; ToWrite:BYTES; BytesToRead,
                           BytesToWrite, DriverID, DelayBetweenCmds:Cardinal;
                           CallBack:TDriverCallBack;
                           Res1:TObject; Res2:Pointer;
                           OnBegin:TNotifyEvent = nil;
                           OnEnd:TNotifyEvent = nil):Cardinal; overload; deprecated;

    {$IFDEF PORTUGUES}
    {:
    Faz um pedido de leitura/escrita sincrono para o driver (sua aplicação espera
    todo o comando terminar para continuar).
    @param(Cmd TIOCommand. Informa a combinação de comandos de leitura/escrita a
           executar)
    @param(BytesToWrite Cardinal. Informa o número de @noAutoLink(bytes) a serem escritos)
    @param(ToWrite BYTES. Conteudo que deseja escrever)
    @param(BytesToRead Cardinal. Informa o número de @noAutoLink(bytes) que deverão ser lidos)
    @param(DriverID Cardinal. Identifica o driver de protocolo que está chamando a função.)
    @param(DelayBetweenCmds Cardinal. Tempo em milisegundos entre comandos de
           leitura e escrita)
    @param(pkt PIOPacket. Estrutura que irá retornar as informações da execução do
           comando. Se @code(Nil) não será possível checar o resultado da ação.)
    @param(OnBegin TNotifyEvent. Procedimento chamado pelo driver de porta antes de iniciar
           suas operações. Pode ser usado como inicio de cronometro ou para liberar o
           mutex de um driver de protocolo para melhorar as atualizações de tags.)
    @param(OnEnd TNotifyEvent. Procedimento chamado pelo driver de porta após finalizar
           suas operações. Pode ser usado como finalização de cronometro ou para pegar
           novamente o mutex de um driver de protocolo, liberado anteriormente com o OnBegin.)

    @return(Retorna o ID do pacote caso tenha exito. Retorna 0 (zero) caso o
            componente esteja sendo destruido ou a porta não esteja aberta.)
    @seealso(TIOCommand)
    @seealso(BYTES)
    @seealso(TDriverCallBack)
    @seealso(IOCommandASync)
    }
    {$ELSE}
    {:
    Do a synchronous I/O request to the communication port (blocks your
    application until this action is done).
    @param(Cmd TIOCommand. The sequence of I/O to be executed.)
    @param(BytesToWrite Cardinal. Number of @noAutoLink(bytes) to be written on communication port.)
    @param(ToWrite BYTES. Data to be written on the communication port)
    @param(BytesToRead Cardinal. Number of @noAutoLink(bytes) to be read on communication port.)
    @param(DriverID Cardinal. Identifies the protocol that is calling the function.)
    @param(DelayBetweenCmds Cardinal. Delay in milliseconds between the commands of read and write.)
    @param(pkt PIOPacket. Structure that will return informations about the command execution.
           If @code(Nil) you will not able to check result of the command.)
    @param(OnBegin TNotifyEvent. Procedure called by the communication port before
           start the communication operation. It can be used to start a timer or
           to release a mutex of a the protocol driver to improve the tag update rates.)
    @param(OnEnd TNotifyEvent. Procedure called after finish the communication operation.
           Can be used to a timer or to get again the mutex of the
           protocol driver, freed previously by the OnBegin.)
    @return(Returns the I/O command ID. Returns 0 if the communication port has
            been destroied or if the communication port is closed.)
    @seealso(TIOCommand)
    @seealso(BYTES)
    @seealso(TDriverCallBack)
    @seealso(IOCommandASync)
    }
    {$ENDIF}
    function IOCommandSync(Cmd:TIOCommand; BytesToWrite:Cardinal; ToWrite:BYTES;
                           BytesToRead, DriverID, DelayBetweenCmds:Cardinal;
                           pkt:PIOPacket;
                           OnBegin:TNotifyEvent = nil;
                           OnEnd:TNotifyEvent = nil):Cardinal; overload;


    {$IFDEF PORTUGUES}
    {:
    Trava a porta para uso exclusivo
    @param(DriverID Cardinal. Identifica quem deseja obter uso exclusivo.)
    @returns(@true caso o função trave o driver para uso exclusivo, @false para o contrário)
    }
    {$ELSE}
    {:
    Locks the communication port for exclusive use.
    @param(DriverID Cardinal. Identifies who wants exclusive access.)
    @returns(@true if the communicaton port was locked, @false if not.)
    }
    {$ENDIF}
    function Lock(DriverID:Cardinal):Boolean;
    

    {$IFDEF PORTUGUES}
    {:
    Remove a exclusividade de uso do driver de porta, deixando a porta para ser usada
    livremente por todos.
    @param(DriverID Cardinal. Identifica quem tem exclusividade sobre o driver.)
    @returns(@true caso consiga remover o uso exclusivo do driver.)
    }
    {$ELSE}
    {:
    Remove the exclusive access on communication port.
    @param(DriverID Cardinal. Identifies who has the exclusive access on communication port.)
    @returns(@true if the communication port was released to be used on non-exclusive access.)
    }
    {$ENDIF}
    function Unlock(DriverID:Cardinal):Boolean;

    {$IFDEF PORTUGUES}
    {:
    Retorna verdadeiro se a porta está realmente aberta.
    }
    {$ELSE}
    {:
    Return true if the communication port is open really.
    }
    {$ENDIF}
    function ReallyActive:Boolean; virtual;

    {$IFDEF PORTUGUES}
    {:
    Se a porta deste processo esta' de fato aberta (o que decide se ha' I/O).
    Difere de ReallyActive so' em espera (redundancia): aqui e' falso, la' e' o
    estado da conexao do mestre. Uma porta concreta sobrescreve este, nao
    ReallyActive.
    }
    {$ELSE}
    {:
    Whether the port of this process is really open (what decides whether there
    is I/O). It differs from ReallyActive only in standby (redundancy): false
    here, the state of the master's connection there. A concrete port overrides
    this one, not ReallyActive.
    }
    {$ENDIF}
    function LocalReallyActive:Boolean; virtual;

    {$IFDEF PORTUGUES}
    {:
    Espera ate @code(TimeoutMs) milisegundos por dados para ler, SEM consumi-los e SEM
    contar como erro de comunicacao se nada chegar. Permite a um driver que recebe
    mensagens espontaneas do equipamento (ex.: notificacoes do S7CommPlus) verificar se
    ha algo antes de iniciar uma leitura bloqueante. Retorna verdadeiro se ha dados
    disponiveis. A implementacao padrao retorna sempre verdadeiro (sem como saber, deixa
    a leitura normal decidir).
    }
    {$ELSE}
    {:
    Waits up to @code(TimeoutMs) milliseconds for data to read, WITHOUT consuming it
    and WITHOUT counting as a communication error if nothing arrives. Lets a driver
    that receives unsolicited messages from the device (e.g. S7CommPlus notifications)
    check whether there is anything before starting a blocking read. Returns true if
    data is available. The default implementation always returns true (no way to know,
    so the normal read decides).
    }
    {$ENDIF}
    function WaitForData(TimeoutMs:LongInt):Boolean; virtual;

    {$IFDEF PORTUGUES}
    {:
    Encerra o handle da porta aberta e abre um novo handle.
    }
    {$ELSE}
    {:
    Closes the current port handle and opens a new one.
    } 
    {$ENDIF}
    procedure RenewHandle; virtual;

    {$IFDEF PORTUGUES}
    {:
    Retorna um identificador da conexão
    }
    {$ELSE}
    {:
    Returns a connection identifier.
    } 
    {$ENDIF}
    function getPortId:TPortUniqueID; virtual;
  published

    {$IFDEF PORTUGUES}
    //: Abre (caso @true) ou fecha (caso @false) a porta de comunicação.
    {$ELSE}
    //: Opens (@true) or close (@false) the communication port.
    {$ENDIF}
    property Active:Boolean read PActive write SetActive stored true default false;

    {$IFDEF PORTUGUES}
    //:Caso @true, limpa os buffers de leitura e escrita quando houver erros de comunicação.
    {$ELSE}
    //:If @true, clears the input/output buffers of communication port if an I/O error has been found.
    {$ENDIF}
    property ClearBuffersOnCommErrors:Boolean read PClearBufOnErr write PClearBufOnErr default true;

    {$IFDEF PORTUGUES}
    //:Informa o ID (número único) de quem travou para uso exclusivo o driver de porta.
    {$ELSE}
    //:Identification of who have exclusive access on communication port.
    {$ENDIF}
    property LockedBy:Cardinal read PLockedBy;

    {$IFDEF PORTUGUES}
    //:Caso @true, informa que o driver está sendo usado exclusivamente por alguem.
    {$ELSE}
    //:Returns @true if the communication port was locked for exclusive access.
    {$ENDIF}
    property Locked:Boolean read GetLocked;

    {$IFDEF PORTUGUES}
     //: Informa o codigo do último erro registrado pelo sistema operacional.
    {$ELSE}
    //: The last error code registered by the OS.
    {$ENDIF}
    property LastOSErrorNumber:LongInt read FLastOSErrorNumber;

    {$IFDEF PORTUGUES}
    //: Informa a mensagem do último erro registrado pelo sistema operacional.
    {$ELSE}
    //: The last error message registered by the OS.
    {$ENDIF}
    property LastOSErrorMessage:AnsiString read FLastOSErrorMessage;

    {$IFDEF PORTUGUES}
    //: Informa quantos comandos são processados por segundos. Atualizado a cada 1 segundo.
    {$ELSE}
    //: How many I/O commands are processed by second. Updated every 1 second.
    {$ENDIF}
    property CommandsPerSecond:LongInt read FCommandsSecond;

    {$IFDEF PORTUGUES}
    //: Total de @noAutoLink(bytes) transmitidos.
    {$ELSE}
    //: Total of @noAutoLink(bytes) sent (written).
    {$ENDIF}
    property TXBytes:Int64 read FTXBytes;

    {$IFDEF PORTUGUES}
    //: Total de @noAutoLink(bytes) transmitidos no último segundo.
    {$ELSE}
    //: Total of @noAutoLink(bytes) sent on the last second.
    {$ENDIF}
    property TXBytesSecond:Int64 read FTXBytesSecond;

    {$IFDEF PORTUGUES}
    //: Total de @noAutoLink(bytes) recebidos.
    {$ELSE}
    //: Total of @noAutoLink(bytes) received (received).
    {$ENDIF}
    property RXBytes:Int64 read FRXBytes;

    {$IFDEF PORTUGUES}
    //: Total de @noAutoLink(bytes) recebidos no último segundo.
    {$ELSE}
    //: Total of @noAutoLink(bytes) received on the last second.
    {$ENDIF}
    property RXBytesSecond:Int64 read FRXBytesSecond;

    {$IFDEF PORTUGUES}
    //: Habilita/desabilita o log de ações de leitura e escrita do driver
    {$ELSE}
    //: Enable/disables the log of I/O actions of the communication port.
    {$ENDIF}
    property LogIOActions:Boolean read FLogActions write SetLogActions default false;

    {$IFDEF PORTUGUES}
    //: Arquivo onde serão armazenados os logs do driver.
    {$ELSE}
    //: File to store the log of I/O actions of the communication port.
    {$ENDIF}
    property LogFile:AnsiString read FLogFile write SetLogFile;

    // variavel onde vai ser armazenado do bytes de recebimento e envio para amostra
    property Traffic_receiver:AnsiString read FTraffic_receiver;
    property Traffic_send:AnsiString read FTraffic_send;

    {$IFDEF PORTUGUES}
    {:
    Redundancia: confere de novo se algum driver ligado a esta porta pode usar o
    equipamento (ver TProtocolDriver.DeviceAccessAllowed). Se nenhum pode, a
    porta fecha a conexao e fica em espera (RedundancyStandby), sem mudar Active;
    quando um deles pode de novo, a porta reabre se Active for verdadeiro. Os
    drivers chamam isto quando o papel deles muda; nao chame segurando as travas
    de um driver.
    }
    {$ELSE}
    {:
    Redundancy: checks again whether any driver linked to this port may use the
    device (see TProtocolDriver.DeviceAccessAllowed). If none may, the port
    closes its connection and stands by (RedundancyStandby), Active unchanged;
    when one of them may again, the port reopens if Active is true. Drivers call
    this when their role changes; do not call it holding the locks of a driver.
    }
    {$ENDIF}
    procedure UpdateDeviceUse;

    {$IFDEF PORTUGUES}
    {:
    Redundancia: o estado da conexao do mestre mudou (chamado pelos drivers).
    Numa porta em espera os eventos seguem ReallyActive: OnCommPortOpened quando
    o mestre alcanca o equipamento, OnCommPortDisconnected quando o perde (ou
    some), OnCommPortClosed quando Active vira falso.
    }
    {$ELSE}
    {:
    Redundancy: the state of the master's connection changed (called by the
    drivers). On a port that stands by the events follow ReallyActive:
    OnCommPortOpened when the master reaches the device,
    OnCommPortDisconnected when it loses it (or goes away), OnCommPortClosed
    when Active turns false.
    }
    {$ENDIF}
    procedure MasterDeviceStateChanged;

    {$IFDEF PORTUGUES}
    {:
    Verdadeiro enquanto todos os drivers desta porta seguem outro processo
    (redundancia): a porta fica fechada mesmo com Active verdadeiro e
    ReallyActive retorna falso.
    }
    {$ELSE}
    {:
    True while every driver of this port follows another process (redundancy):
    the port stays closed even with Active true and ReallyActive returns false.
    }
    {$ENDIF}
    property RedundancyStandby:Boolean read FStandby;
  end;

{$IFNDEF FPC}
const
  LineEnding = #13#10;
{$ENDIF}

implementation

uses SysUtils, ProtocolDriver, hsstrings, pascalScadaMTPCPU;

function IOResultName(res:TIOResult):String;
begin
  case res of
    iorOK:        Result := 'iorOK';
    iorTimeOut:   Result := 'iorTimeOut';
    iorNotReady:  Result := 'iorNotReady';
    iorNone:      Result := 'iorNone';
    iorPortError: Result := 'iorPortError';
  else
    Result := 'iorUnknown';
  end;
end;

////////////////////////////////////////////////////////////////////////////////
////////////////////////////////////////////////////////////////////////////////
//  THREAD DE NOTIFICAÇÃO DE EVENTOS DE COMUNICAÇÃO.
//  THREAD OF NOTIFICATION OF COMMUNICATION EVENTS.
////////////////////////////////////////////////////////////////////////////////
////////////////////////////////////////////////////////////////////////////////

constructor TEventNotificationThread.Create(CreateSuspended: Boolean; AOwner:TComponent);
begin
  inherited Create(CreateSuspended);
  FOwner:=AOwner;
  FSpool:=TMessageSpool.Create;
  FDoSomethingEvent:=TCrossEvent.Create(true, false);
  FPendingEvents:=TCommEventContextList.Create(true);
end;

destructor TEventNotificationThread.Destroy;
begin
  inherited Destroy;
  FreeAndNil(FDoSomethingEvent);
  FreeAndNil(FSpool);
  FreeAndNil(FPendingEvents);
end;

procedure TEventNotificationThread.DoSomething;
begin
  FDoSomethingEvent.SetEvent;
end;

procedure TEventNotificationThread.WaitToDoSomething;
begin
  FDoSomethingEvent.WaitFor(1);
  FDoSomethingEvent.ResetEvent;
end;

procedure TEventNotificationThread.Terminate;
begin
  inherited Terminate;
  DoSomething;
end;

procedure TEventNotificationThread.Loop;
var
  AtMainThread:Boolean;
  evt:TNotifyEvent;
  Ctx:TCommEventContext;
begin
  //try
    WaitToDoSomething;
    while FSpool.PeekMessage(PMsg,PSM_COMMERROR,PSM_PORT_EVENT,true) do begin
      case PMsg.MsgID of
        PSM_COMMERROR:
        begin
          Ctx:=TCommEventContext.Create;
          Ctx.Kind:=cekCommError;
          Ctx.ErrorEvent:=PCommPortErrorEvent(PMsg.wParam)^;
          Ctx.Error:=TIOResult(PtrUint(PMsg.lParam));
          FPendingEvents.Add(Ctx);
          Dispose(PCommPortErrorEvent(PMsg.wParam));
        end;
        PSM_PORT_EVENT:begin
          AtMainThread:=PMsg.lParam<>nil;
          if AtMainThread then begin
            Ctx:=TCommEventContext.Create;
            Ctx.Kind:=cekPortEvent;
            Ctx.PortEvent:=PNotifyEvent(PMsg.wParam)^;
            Ctx.Owner:=FOwner;
            FPendingEvents.Add(Ctx);
          end else begin
            evt:=PNotifyEvent(PMsg.wParam)^;
            if Assigned(evt) then
              evt(nil);
          end;
          Dispose(PNotifyEvent(PMsg.wParam));
        end;
      end;
    end;

    //entrega todos os eventos pendentes em uma unica ida a thread principal,
    //em vez de uma chamada Synchronize bloqueante por mensagem.
    //delivers all pending events in a single trip to the main thread,
    //instead of one blocking Synchronize call per message.
    if FPendingEvents.Count>0 then
      Synchronize(@FlushPendingEvents);
  //except
  //  on e:Exception do begin
  //    {$IFDEF FDEBUG}
  //    DebugLn('Exception in UpdateThread: '+ E.Message);
  //    DumpStack;
  //    {$ENDIF}
  //  end;
  //end;
end;

procedure TEventNotificationThread.DoCommErrorEvent(Event:TCommPortErrorEvent; Error:TIOResult; MainThread:Boolean);
var
  p:PCommPortErrorEvent;
begin
  new(p);
  p^:=Event;
  FSpool.PostMessage(PSM_COMMERROR, p, Pointer(PtrUInt(Error)),false);
  DoSomething;
end;

procedure TEventNotificationThread.DoCommPortEvent(Event:TNotifyEvent; MainThread:Boolean);
var
  p:PNotifyEvent;
  pb:Pointer;
begin
  new(p);
  p^:=Event;

  pb:=nil;
  if MainThread then pb:=Pointer(1);

  FSpool.PostMessage(PSM_PORT_EVENT, p, pb, false);
  DoSomething;
end;

procedure TEventNotificationThread.FlushPendingEvents;
var
  i:LongInt;
begin
  try
    if Terminated then exit;
    for i:=0 to FPendingEvents.Count-1 do
      FPendingEvents[i].RunOnMainThread;
  finally
    FPendingEvents.Clear;
  end;
end;

procedure TCommEventContext.RunOnMainThread;
begin
  case Kind of
    cekCommError: if Assigned(ErrorEvent) then ErrorEvent(Error);
    cekPortEvent: if Assigned(PortEvent) then PortEvent(Owner);
  end;
end;


////////////////////////////////////////////////////////////////////////////////
////////////////////////////////////////////////////////////////////////////////
//  DECLARAÇÃO DO COMPONENTE PORTA DE COMUNICAÇÃO
//  CODE OF THE BASE OF COMMUNICATION PORT DRIVER CLASS.
////////////////////////////////////////////////////////////////////////////////
////////////////////////////////////////////////////////////////////////////////

constructor TCommPortDriver.Create(AOwner:TComponent);
begin
  inherited Create(AOwner);
  FOwnerThread:=GetCurrentThreadId;
  FExclusiveDevice:=false;
  FLastOSErrorMessage:='';
  FLastOSErrorNumber:=0;
  FReadRetries:=3;
  FWriteRetries:=3;
  PIOCmdCS := SyncObjs.TCriticalSection.Create;
  PLockCS  := SyncObjs.TCriticalSection.Create;
  FStandbyCS := SyncObjs.TCriticalSection.Create;
  FProtocolsCS := SyncObjs.TCriticalSection.Create;
  PLockEvent := TCrossEvent.Create(True, True);
  PUnlocked:=0;
  PClearBufOnErr := true;

  PEventUpdater:=TEventNotificationThread.Create(true, Self);
  PEventUpdater.WakeUp;
  PEventUpdater.WaitLoopStarts;
end;

destructor TCommPortDriver.Destroy;
var
  c:LongInt;
  protocolosACopia:array of TComponent;
  avisadosACopia:IPortDriverEventNotificationArray;
begin
  //avisar um driver faz ele soltar esta porta, e soltar chama DelProtocol, que
  //troca o ultimo pela posicao removida e encurta o vetor. Percorrendo o vetor
  //original o laco deixava para tras o driver que tinha sido movido - que
  //ficava com um ponteiro para esta porta, ja' destruida - e passava do fim
  //dele. Avisa-se sobre uma copia, e o original vai se esvaziando sozinho.
  //notifying a driver makes it release this port, and releasing calls
  //DelProtocol, which swaps the last entry into the removed slot and shrinks
  //the array. Walking the original array left behind the driver that had been
  //moved - holding a pointer to this very port, already gone - and ran past
  //its end. The notification walks a copy, and the original empties itself.
  protocolosACopia:=Copy(Protocols, 0, Length(Protocols));
  for c:=0 to High(protocolosACopia) do
    TProtocolDriver(protocolosACopia[c]).CommunicationPort := nil;
  SetLength(protocolosACopia, 0);

  avisadosACopia:=Copy(EventInterfaces, 0, Length(EventInterfaces));
  for c:=0 to High(avisadosACopia) do
    avisadosACopia[c].DoPortRemoved(self);
  SetLength(avisadosACopia, 0);
  PEventUpdater.Terminate;
  while PEventUpdater.WaitEnd(1)<>wrSignaled do
    Sleep(1);
  PEventUpdater.Destroy;
  Active := false;

  //o registro de trafego ficava aberto: destruir a porta com ele ligado
  //abandonava o TFileStream e o descritor de arquivo. Tem que vir antes de
  //PIOCmdCS, que e' onde SetLogActions entra.
  //the traffic log was left open: destroying the port with it on abandoned the
  //TFileStream and the file descriptor. This has to come before PIOCmdCS,
  //which is what SetLogActions enters.
  LogIOActions := false;

  SetLength(Protocols,0);
  PIOCmdCS.Destroy;
  PLockCS.Destroy;
  FreeAndNil(FStandbyCS);
  FreeAndNil(FProtocolsCS);
  PLockEvent.Destroy;
  inherited Destroy;
end;

procedure TCommPortDriver.AddProtocol(Prot:TComponent);
var
  c:LongInt;
  found, interfaced:Boolean;
begin
  interfaced := Supports(Prot,IPortDriverEventNotification);
  if not interfaced then
    if not (Prot is TProtocolDriver) then
      raise Exception.Create(SCompIsntADriver);

  found := false;
  if interfaced then begin
    for c:=0 to High(EventInterfaces) do
      if EventInterfaces[c]=(Prot as IPortDriverEventNotification) then begin
        found := true;
        break;
      end;
  end else begin
    for c:=0 to High(Protocols) do
      if Protocols[c]=Prot then begin
        found := true;
        break;
      end;
  end;

  if not found then begin
    if interfaced then begin
      c:=length(EventInterfaces);
      SetLength(EventInterfaces,c+1);
      EventInterfaces[c] := (Prot as IPortDriverEventNotification);
    end else begin
      c:=length(Protocols);
      SetLength(Protocols,c+1);
      Protocols[c] := Prot;
    end;
    //a protocol driver goes to EventInterfaces (it implements the notifications): the
    //redundancy needs the drivers themselves
    if Prot is TProtocolDriver then begin
      FProtocolsCS.Enter;
      try
        c:=Length(FDrivers);
        SetLength(FDrivers, c+1);
        FDrivers[c]:=Prot;
      finally
        FProtocolsCS.Leave;
      end;
    end;
  end;
end;

procedure TCommPortDriver.DelProtocol(Prot:TComponent);
var
  found, interfaced:Boolean;
  c:LongInt;
begin
  interfaced := Supports(Prot,IPortDriverEventNotification);
  found := false;
  if interfaced then begin
    for c:=0 to High(EventInterfaces) do
      if EventInterfaces[c]=(Prot as IPortDriverEventNotification) then begin
        found := true;
        break;
      end;
  end else begin
    for c:=0 to High(Protocols) do
      if Protocols[c]=Prot then begin
        found := true;
        break;
      end;
  end;

  if found then begin
    if interfaced then begin
      EventInterfaces[c] := EventInterfaces[High(EventInterfaces)];
      SetLength(EventInterfaces,High(EventInterfaces));
    end else begin
      Protocols[c] := Protocols[High(Protocols)];
      SetLength(Protocols,High(Protocols));
    end;
  end;

  FProtocolsCS.Enter;
  try
    for c:=0 to High(FDrivers) do
      if FDrivers[c]=Prot then begin
        FDrivers[c]:=FDrivers[High(FDrivers)];
        SetLength(FDrivers, High(FDrivers));
        break;
      end;
  finally
    FProtocolsCS.Leave;
  end;
end;

function  TCommPortDriver.ComSettingsOK:Boolean;
begin
   Result:=false;
end;

procedure TCommPortDriver.IOCommand(cmd:TIOCommand; Packet:PIOPacket);
begin
  if csDestroying in ComponentState then
     exit;

  FDelayBetweenCmds:=Packet^.DelayBetweenCommand;
  case cmd of
    iocRead:
      Read(Packet);
    iocReadWrite:
      begin
        Read(Packet);
        NeedSleepBetweenRW;
        Write(Packet);
      end;
    iocWrite:
      Write(Packet);
    iocWriteRead:
      begin
        Write(Packet);
        NeedSleepBetweenRW;
        Read(Packet);
      end;
  end;
  FRXBytes := FRXBytes + Packet^.Received;
  FTXBytes := FTXBytes + Packet^.Written;
end;

procedure TCommPortDriver.CommError(WriteCmd:Boolean; Error:TIOResult);
const
  What:array[Boolean] of String = ('read', 'write');
var
  evt:TCommPortErrorEvent;
begin
  if PSLogWants(lcComm, llWarning) then
    PSLog(Self, lcComm, llWarning, What[WriteCmd]+' failed: '+IOResultName(Error));

  if WriteCmd then begin
    evt := @DoWriteError
  end else begin
    evt := @DoReadError;
  end;

  if Assigned(evt) then
    if MainThreadID=GetCurrentThreadId then
      evt(error)
    else
      PEventUpdater.DoCommErrorEvent(evt,Error, true);
end;

procedure TCommPortDriver.CommPortOpened;
var
  c:LongInt;
begin
  if [csDestroying]*ComponentState<>[] then exit;

  if MainThreadID=GetCurrentThreadId then
    DoPortOpened(Self)
  else
    PEventUpdater.DoCommPortEvent(@DoPortOpened, true);

  for c:=0 to High(EventInterfaces) do
    if ntePortOpen in EventInterfaces[c].NotifyThisEvents then
      PEventUpdater.DoCommPortEvent(EventInterfaces[c].GetPortOpenedEvent, false);
end;

procedure TCommPortDriver.CommPortOpenError;
begin
  if [csDestroying]*ComponentState<>[] then exit;
  LogConnection(llError, 'open failed', true);

  if MainThreadID=GetCurrentThreadId then
    DoPortOpenError(self)
  else
    PEventUpdater.DoCommPortEvent(@DoPortOpenError, true);
end;

procedure TCommPortDriver.CommPortClose;
var
  c:LongInt;
begin
  if [csDestroying]*ComponentState<>[] then exit;

  if MainThreadID=GetCurrentThreadId then
    DoPortClose(self)
  else
    PEventUpdater.DoCommPortEvent(@DoPortClose, true);

  for c:=0 to High(EventInterfaces) do
    if ntePortClosed in EventInterfaces[c].NotifyThisEvents then
      PEventUpdater.DoCommPortEvent(EventInterfaces[c].GetPortClosedEvent, false);
end;

procedure TCommPortDriver.CommPortCloseError;
begin
  if [csDestroying]*ComponentState<>[] then exit;
  LogConnection(llError, 'close failed', true);

  if MainThreadID=GetCurrentThreadId then
    DoPortCloseError(self)
  else
    PEventUpdater.DoCommPortEvent(@DoPortCloseError, true);
end;

procedure TCommPortDriver.CommPortDisconected;
var
  c:LongInt;
begin
  if [csDestroying]*ComponentState<>[] then exit;
  LogConnection(llWarning, 'connection lost', true);

  if MainThreadID=GetCurrentThreadId then
    DoPortDisconnected(Self)
  else
    PEventUpdater.DoCommPortEvent(@DoPortDisconnected, true);
  for c:=0 to High(EventInterfaces) do
    if ntePortDisconnected in EventInterfaces[c].NotifyThisEvents then
      PEventUpdater.DoCommPortEvent(EventInterfaces[c].GetPortDisconnectedEvent, false);
end;

////////////////////////////////////////////////////////////////////////////////
////////////////////////////////////////////////////////////////////////////////
////////////////////////////////////////////////////////////////////////////////

procedure TCommPortDriver.DoReadError(Error:TIOResult);
begin
  if Assigned(FOnCommErrorReading) then
    FOnCommErrorReading(Error);
end;

procedure TCommPortDriver.DoWriteError(Error:TIOResult);
begin
  if Assigned(FOnCommErrorWriting) then
    FOnCommErrorWriting(Error);
end;

procedure TCommPortDriver.DoPortOpened(sender:TObject);
begin
  if Assigned(FOnCommPortOpened) then
    FOnCommPortOpened(sender);
end;

procedure TCommPortDriver.DoPortOpenError(sender:TObject);
begin
  if Assigned(FOnCommPortOpenError) then
    FOnCommPortOpenError(sender);
end;

procedure TCommPortDriver.DoPortClose(sender:TObject);
begin
  if Assigned(FOnCommPortClosed) then
    FOnCommPortClosed(sender);
end;

procedure TCommPortDriver.DoPortCloseError(sender:TObject);
begin
  if Assigned(FOnCommPortCloseError) then
    FOnCommPortCloseError(sender);
end;

procedure TCommPortDriver.DoPortDisconnected(sender:TObject);
begin
  if Assigned(FOnCommPortDisconnected) then
    FOnCommPortDisconnected(sender);
end;

procedure TCommPortDriver.Loaded;
begin
  inherited Loaded;
  SetActive(FReadActive);
  SetLogActions(FReadedLogActions);
end;

procedure TCommPortDriver.TimerStatistics(Sender:TObject);
begin
  FCommandsSecond:= PPacketID - FLastPkgId;
  FTXBytesSecond := FTXBytes  - FTXBytesLast;
  FRXBytesSecond := FRXBytes  - FRXBytesLast;

  FRXBytesLast := FRXBytes;
  FTXBytesLast := FTXBytes;
  FLastPkgId  := PPacketID;
end;

function TCommPortDriver.GetLocked:Boolean;
begin
  Result := (PLockedBy<>0);
end;

function TCommPortDriver.Lock(DriverID:Cardinal):Boolean;
begin
  //espera todos acabarem seus comandos.
  //waits everyone finish their commands.
  while PUnlocked>0 do
    CrossThreadSwitch;

  try
    PLockCS.Enter;
    if PLockedBy=0 then begin
      PLockedBy := DriverID;
      PLockEvent.ResetEvent;
      Result := true;
    end else
      Result := false;
  finally
    PLockCS.Leave;
  end;
end;

function TCommPortDriver.Unlock(DriverID:Cardinal):Boolean;
begin
  try
    PLockCS.Enter;
    if (PLockedBy=0) or (DriverID=PLockedBy) then begin
      PLockedBy := 0;
      PLockEvent.SetEvent;
      Result := true;
    end else
      Result := false;
  finally
    PLockCS.Leave;
  end;
end;

function TCommPortDriver.WaitForData(TimeoutMs:LongInt):Boolean;
begin
  Result := true;
end;

function TCommPortDriver.ReallyActive:Boolean;
begin
  //in standby the device is reached by the master, in another process: that is what shows
  if FStandby then
    Result:=PActive and MasterReachesTheDevice
  else
    Result:=LocalReallyActive;
end;

function TCommPortDriver.MasterReachesTheDevice:Boolean;
var
  c:LongInt;
begin
  Result:=false;
  if FProtocolsCS=nil then exit;
  FProtocolsCS.Enter;
  try
    for c:=0 to High(FDrivers) do
      if TProtocolDriver(FDrivers[c]).DeviceConnected then
        exit(true);
  finally
    FProtocolsCS.Leave;
  end;
end;

procedure TCommPortDriver.MasterDeviceStateChanged;
begin
  if [csDestroying, csDesigning]*ComponentState<>[] then exit;
  ShowMirror(false);
end;

procedure TCommPortDriver.ShowMirror(Closing:Boolean);
var
  shown:Boolean;
begin
  if not FStandby then exit;
  shown:=PActive and MasterReachesTheDevice;
  //only a change is told, whoever sees it first
  if InterLockedExchange(FMirrorShown, Ord(shown))=Ord(shown) then exit;
  if shown then begin
    LogConnection(llInfo, 'standby: the master reaches the device');
    CommPortOpened;
  end else if Closing then
    CommPortClose
  else begin
    LogConnection(llWarning, 'standby: the master does not reach the device');
    MirrorDisconnected;
  end;
end;

procedure TCommPortDriver.MirrorDisconnected;
var
  c:LongInt;
begin
  //as CommPortDisconected, without its log: there is no OS error of this process to tell
  if [csDestroying]*ComponentState<>[] then exit;
  if MainThreadID=GetCurrentThreadId then
    DoPortDisconnected(Self)
  else
    PEventUpdater.DoCommPortEvent(@DoPortDisconnected, true);
  for c:=0 to High(EventInterfaces) do
    if ntePortDisconnected in EventInterfaces[c].NotifyThisEvents then
      PEventUpdater.DoCommPortEvent(EventInterfaces[c].GetPortDisconnectedEvent, false);
end;

function TCommPortDriver.LocalReallyActive:Boolean;
begin
  if [csDesigning]*ComponentState<>[] then begin
    if FExclusiveDevice then begin
      Result:=false;
    end else begin
      Result:=PActive;
    end;
  end else
    Result:=PActive and not FStandby;
end;

procedure TCommPortDriver.RenewHandle;
begin

end;

function TCommPortDriver.getPortId: TPortUniqueID;
begin

end;

procedure TCommPortDriver.SetActive(v:Boolean);
begin
  //se esta carregando as propriedades
  //if it is being loading.
  if csReading in ComponentState then begin
    FReadActive := v;
    exit;
  end;

  if FStandbyCS=nil then exit; //destroyed already (Destroy sets Active after the end)
  FStandbyCS.Enter;
  try
    DoSetActive(v);
  finally
    FStandbyCS.Leave;
  end;
end;

procedure TCommPortDriver.DoSetActive(v:Boolean);
var
   x:boolean;
begin

  //evita a abertura/fechamento da porta em edição, quando um dispositivo
  //e de uso exclusivo (porta serial).
  //
  //avoid the open/close of communication port in design-time if the communication
  //port is exclusive (like a serial port)
  if FExclusiveDevice and (csDesigning in ComponentState) then begin
    if v then begin
      if ComSettingsOK then begin
        PActive := true;
      end;
    end else begin
      PActive := false;
    end;
  end else if FStandby then begin
    //the drivers follow another process: what is asked is kept, the device stays closed
    //(it was closed when the standby began) until one of them may use it
    PActive:=v;
    //the events still follow ReallyActive, which shows the master's connection
    ShowMirror(not v);
  end else begin
    if v then begin
       InternalPortStart(x);
       PActive:=x;
    end else begin
       InternalPortStop(x);
       PActive:=x=false
    end;
  end;
end;

function TCommPortDriver.DriversNeedTheDevice:Boolean;
var
  c:LongInt;
begin
  FProtocolsCS.Enter;
  try
    //a port with no driver is used by whoever opened it
    Result:=Length(FDrivers)=0;
    for c:=0 to High(FDrivers) do
      if TProtocolDriver(FDrivers[c]).DeviceAccessAllowed then
        exit(true);
  finally
    FProtocolsCS.Leave;
  end;
end;

procedure TCommPortDriver.UpdateDeviceUse;
var
  standby, x:Boolean;
begin
  if (FStandbyCS=nil) or ([csDestroying, csDesigning]*ComponentState<>[]) then exit;
  FStandbyCS.Enter;
  try
    standby:=not DriversNeedTheDevice;
    if standby=FStandby then exit;
    //ReallyActive turns false first: no new I/O starts on a port about to close
    FStandby:=standby;
    //while the form is loaded PActive is still false: Loaded opens it (or not)
    if PActive and not (FExclusiveDevice and (csDesigning in ComponentState)) then begin
      if standby then begin
        LogConnection(llInfo, 'standby: the drivers of this port follow another process');
        InternalPortStop(x);
        //closed (that was told): from now on the events show the master's connection
        InterLockedExchange(FMirrorShown, 0);
        ShowMirror(false);
      end else begin
        LogConnection(llInfo, 'standby ends: a driver of this port may use the device');
        InterLockedExchange(FMirrorShown, 0);
        InternalPortStart(x);
        PActive:=x;
      end;
    end else
      InterLockedExchange(FMirrorShown, 0);
  finally
    FStandbyCS.Leave;
  end;
end;

procedure TCommPortDriver.OpenInEditMode(v:Boolean);
begin

end;

procedure TCommPortDriver.SetReadRetries(AValue: Cardinal);
begin
  if FReadRetries=AValue then Exit;
  InterLockedExchange(LongInt(FReadRetries),AValue);
end;

procedure TCommPortDriver.SetWriteRetries(AValue: Cardinal);
begin
  if FWriteRetries=AValue then Exit;
  InterLockedExchange(LongInt(FWriteRetries),AValue);
end;

function TCommPortDriver.IOCommandSync(Cmd:TIOCommand; ToWrite:BYTES; BytesToRead,
                                 BytesToWrite, DriverID, DelayBetweenCmds:Cardinal;
                                 CallBack:TDriverCallBack;
                                 Res1:TObject; Res2:Pointer;
                                 OnBegin:TNotifyEvent = nil;
                                 OnEnd:TNotifyEvent = nil):Cardinal;
var
  PPacket:TIOPacket;
  InLockCS, InIOCmdCS:Boolean;
begin
  try
    InLockCS:=false;
    InIOCmdCS:=false;

    Result := 0;

    if (csDestroying in ComponentState) or (FExclusiveDevice and (csDesigning in ComponentState)) then
       exit;

    //verify if another driver is the owner of the comm port...
    PLockCS.Enter;
    InLockCS:=true;
    while (PLockedBy<>0) and (PLockedBy<>DriverID) do begin
       PLockCS.Leave;
       InLockCS:=false;
       PLockEvent.WaitFor($FFFFFFFF);
       PLockCS.Enter;
       InLockCS:=true;
    end;
    InterLockedIncrement(PUnlocked);
    PLockCS.Leave;
    InLockCS:=false;

    PIOCmdCS.Enter;
    InIOCmdCS:=true;
    if (not LocalReallyActive) then
       exit;

    if Assigned(OnBegin) then
      OnBegin(Self);

    inc(PPacketID);

    //cria o pacote
    //creates de command packet.
    PPacket.PacketID := PPacketID;
    PPacket.WriteIOResult := iorNone;
    PPacket.ToWrite := BytesToWrite;
    PPacket.Written := 0;
    PPacket.WriteRetries := FWriteRetries;

    PPacket.BufferToWrite := ToWrite;

    PPacket.DelayBetweenCommand := DelayBetweenCmds;
    PPacket.ReadIOResult := iorNone;
    PPacket.ToRead := BytesToRead;
    PPacket.Received := 0;
    PPacket.ReadRetries := FReadRetries;
    PPacket.Res1 := Res1;
    PPacket.Res2 := Res2;
    SetLength(PPacket.BufferToRead,BytesToRead);

    //executes the I/O command.
    InternalIOCommand(Cmd,@PPacket);
    if Assigned(CallBack) then
      CallBack(PPacket);

    //free the buffers
    SetLength(PPacket.BufferToWrite,0);
    SetLength(PPacket.BufferToRead, 0);

    //return the command ID.
    Result := PPacketID;

    if Assigned(OnEnd) then
      OnEnd(Self);
  finally
    if InIOCmdCS then
      PIOCmdCS.Leave;

    if InLockCS then
      PLockCS.Leave;

    InterLockedDecrement(PUnlocked);
  end;
end;

function TCommPortDriver.IOCommandSync(Cmd: TIOCommand; BytesToWrite: Cardinal;
  ToWrite: BYTES; BytesToRead, DriverID, DelayBetweenCmds: Cardinal;
  pkt: PIOPacket; OnBegin: TNotifyEvent; OnEnd: TNotifyEvent): Cardinal;
var
  InLockCS, InIOCmdCS:Boolean;
  PPacket:PIOPacket;
begin
  try
    InLockCS:=false;
    InIOCmdCS:=false;

    Result := 0;

    if pkt=nil then
      new(PPacket)
    else
      PPacket:=pkt;

    if (csDestroying in ComponentState) or (FExclusiveDevice and (csDesigning in ComponentState)) then
       exit;

    //verify if another driver is the owner of the comm port...
    PLockCS.Enter;
    InLockCS:=true;
    while (PLockedBy<>0) and (PLockedBy<>DriverID) do begin
       PLockCS.Leave;
       InLockCS:=false;
       PLockEvent.WaitFor($FFFFFFFF);
       PLockCS.Enter;
       InLockCS:=true;
    end;
    InterLockedIncrement(PUnlocked);
    PLockCS.Leave;
    InLockCS:=false;

    PIOCmdCS.Enter;
    InIOCmdCS:=true;

    inc(PPacketID);

    //cria o pacote
    //creates de command packet.
    PPacket^.PacketID := PPacketID;
    PPacket^.WriteIOResult := iorNone;
    PPacket^.ToWrite := BytesToWrite;
    PPacket^.Written := 0;
    PPacket^.WriteRetries := FWriteRetries;

    PPacket^.BufferToWrite := ToWrite;

    PPacket^.DelayBetweenCommand := DelayBetweenCmds;
    PPacket^.ReadIOResult := iorNone;
    PPacket^.ToRead := BytesToRead;
    PPacket^.Received := 0;
    PPacket^.ReadRetries := FReadRetries;
    PPacket^.Res1 := nil;
    PPacket^.Res2 := nil;
    SetLength(PPacket^.BufferToRead,BytesToRead);

    if (not LocalReallyActive) then
      exit;

    //o aviso de comeco solta a secao critica de quem chamou, e o de fim a
    //retoma: os dois tem que andar juntos. Ficava antes do teste acima, entao
    //com a porta fechada o comeco era dado e o fim nunca vinha - uma vez por
    //ciclo de varredura, enquanto o equipamento estivesse fora do ar.
    //the begin notification releases the caller's critical section and the end
    //one takes it back: the two must travel together. It used to sit before the
    //test above, so with the port closed the begin was given and the end never
    //came - once per scan cycle, for as long as the device stayed down.
    if Assigned(OnBegin) then
      OnBegin(Self);

    //executes the I/O command.
    InternalIOCommand(Cmd,@PPacket^);

    //free the buffers
    if pkt=nil then begin
      SetLength(PPacket^.BufferToWrite,0);
      SetLength(PPacket^.BufferToRead, 0);
    end;

    //return the command ID.
    Result := PPacketID;

    if Assigned(OnEnd) then
      OnEnd(Self);
  finally
    if pkt=nil then
      Dispose(PPacket);

    if InIOCmdCS then
      PIOCmdCS.Leave;

    if InLockCS then
      PLockCS.Leave;

    InterLockedDecrement(PUnlocked);
  end;
end;

procedure TCommPortDriver.InternalIOCommand(cmd:TIOCommand; Packet:PIOPacket);
begin
  try
     PIOCmdCS.Enter;
     //verify if the communication port is active.
     if LocalReallyActive then begin
       //try
         //executes the I/O command.
         IOCommand(cmd,Packet);
       //except
       //  if cmd in [iocRead, iocReadWrite, iocWriteRead] then
       //    Packet^.ReadIOResult := iorPortError;
       //  if cmd in [iocWrite, iocReadWrite, iocWriteRead] then
       //    Packet^.WriteIOResult := iorPortError;
       //end;
     end else begin
       if cmd in [iocRead, iocReadWrite, iocWriteRead] then
         Packet^.ReadIOResult := iorNotReady;
       if cmd in [iocWrite, iocReadWrite, iocWriteRead] then
         Packet^.WriteIOResult := iorNotReady;
     end;
     // dados de bytes
     Traffic(cmd, Packet^);
     if PSLogWants(lcComm, llTrace) then
       LogIOTraffic(cmd, Packet^);
     if FLogActions then
       LogAction(cmd, Packet^);
  finally
     PIOCmdCS.Leave;
  end;
end;

procedure TCommPortDriver.InternalPortStart(var Ok:Boolean);
begin
  try
     PIOCmdCS.Enter;
     PortStart(ok);
     RefreshLastOSError;
     if Ok then begin
       LogConnection(llInfo, 'port started');
       CommPortOpened;
     end else
       CommPortOpenError;
  finally
     PIOCmdCS.Leave;
  end;
end;

procedure TCommPortDriver.InternalPortStop(var Ok:Boolean);
begin
  try
     PIOCmdCS.Enter;
     PortStop(ok);
     RefreshLastOSError;
     if Ok then begin
       LogConnection(llInfo, 'port stopped');
       CommPortClose;
     end else
       CommPortCloseError;
  finally
     PIOCmdCS.Leave;
  end;
end;

procedure TCommPortDriver.InternalClearALLBuffers;
begin
  try
     PIOCmdCS.Enter;
     ClearALLBuffers;
  finally
     PIOCmdCS.Leave;
  end;
end;

procedure TCommPortDriver.DoExceptionInActive;
begin
  if PActive then begin
    if (ComponentState*[csDesigning]=[]) or ((ComponentState*[csDesigning]<>[]) and FExclusiveDevice=false) then
      raise Exception.Create(SimpossibleToChangeWhenActive);
  end;
end;

procedure TCommPortDriver.RefreshLastOSError;
{$IFNDEF FPC}
{$IF defined(WIN32) or defined(WIN64)}
var
  buffer:PAnsiChar;
{$IFEND}
{$ENDIF}
begin
{$IFDEF FPC}
  FLastOSErrorNumber:=GetLastOSError;
  FLastOSErrorMessage:=SysErrorMessage(FLastOSErrorNumber);
{$ELSE}
{$IF defined(WIN32) or defined(WIN64)}
  FLastOSErrorNumber:=GetLastError;
  GetMem(buffer, 512);
  if FormatMessageA(FORMAT_MESSAGE_FROM_SYSTEM,nil,FLastOSErrorNumber,LANG_NEUTRAL,Buffer,512,nil)<>0 then begin
    FLastOSErrorMessage:=Buffer;
    FreeMem(buffer);
  end else
    FLastOSErrorMessage:=SFaultGettingLastOSError;
{$IFEND}
{$ENDIF}
end;

procedure  TCommPortDriver.SetLogActions(Log:Boolean);
var
  canopen:Boolean;
begin
  PIOCmdCS.Enter;
  try
    canopen:=false;
    if Log=FLogActions then exit;

    if [csReading]*ComponentState<>[] then begin
      FReadedLogActions:=Log;
      exit;
    end;

    if [csDesigning]*ComponentState<>[] then begin
      canopen:=(Trim(FLogFile)<>'');
      exit;
    end;

    if log then begin
      if not FileExists(FLogFile) then begin
        FLogFileStream:=TFileStream.Create(FLogFile,fmCreate);
        FLogFileStream.Destroy;
      end;
      FLogFileStream:=TFileStream.Create(FLogFile,fmOpenReadWrite+fmShareDenyWrite);
      FLogFileStream.Position:=FLogFileStream.Size;
    end else
      FreeAndNil(FLogFileStream);
    canopen:=true;
  finally
    FLogActions:=Log and canopen;
    PIOCmdCS.Leave;
  end;
end;

procedure  TCommPortDriver.SetLogFile(nFile:AnsiString);
var
  islogging:Boolean;
begin
  PIOCmdCS.Enter;
  try
    if nFile=FLogFile then exit;
    islogging:=FLogActions;
    LogIOActions:=false;
    FLogFile:=nFile;
    LogIOActions:=islogging;
  finally
    PIOCmdCS.Leave;
  end;
end;

procedure  TCommPortDriver.LogAction(cmd:TIOCommand; Packet:TIOPacket);
  function bufferToHex(Buf:BYTES):AnsiString;
  var
    c:LongInt;
  begin
    Result:='';
    for c:=0 to High(Buf) do
      Result:=Result+IntToHex(Buf[c],2)+' ';
  end;

  function TranslateCmdName(cmd:TIOCommand):AnsiString;
  begin
    case cmd of
      iocNone:
        Result := 'iocNone     ';
      iocRead:
        Result := 'iocRead     ';
      iocReadWrite:
        Result := 'iocReadWrite';
      iocWrite:
        Result := 'iocWrite    ';
      iocWriteRead:
        Result := 'iocWriteRead';
    end;
  end;

  function TranslateResultName(res:TIOResult):AnsiString;
  const
    EnumMap: array[TIOResult] of AnsiString = ('iorOK',
                                               'iorTimeOut',
                                               'iorNotReady',
                                               'iorNone',
                                               'iorPortError');
  begin
    Result := EnumMap[res];
  end;

  var
    FS:TStringStream;
    timestamp:AnsiString;
begin
  if not FLogActions then exit;

  if [csDesigning]*ComponentState<>[] then exit;

  try
    FS:=TStringStream.Create('');
    timestamp := FormatDateTime('mmm-dd hh:nn:ss.zzz',Now);
    if cmd=iocRead then begin
      fs.WriteString(timestamp+', '+TranslateCmdName(cmd)+', Result='+TranslateResultName(Packet.ReadIOResult) +', Received: '+bufferToHex(Packet.BufferToRead)+LineEnding);
    end;
    if cmd=iocReadWrite then begin
      fs.WriteString(timestamp+', '+TranslateCmdName(cmd)+', Result='+TranslateResultName(Packet.ReadIOResult) +', Received: '+bufferToHex(Packet.BufferToRead)+LineEnding);
      fs.WriteString(timestamp+', '+TranslateCmdName(cmd)+', Result='+TranslateResultName(Packet.WriteIOResult)+', Written:    '+bufferToHex(Packet.BufferToWrite)+LineEnding);
    end;

    if cmd=iocWriteRead then begin
      fs.WriteString(timestamp+', '+TranslateCmdName(cmd)+', Result='+TranslateResultName(Packet.WriteIOResult)+', Written:    '+bufferToHex(Packet.BufferToWrite)+LineEnding);
      fs.WriteString(timestamp+', '+TranslateCmdName(cmd)+', Result='+TranslateResultName(Packet.ReadIOResult) +', Received: '+bufferToHex(Packet.BufferToRead)+LineEnding);
    end;

    if cmd=iocWrite then begin
      fs.WriteString(timestamp+', '+TranslateCmdName(cmd)+', Result='+TranslateResultName(Packet.WriteIOResult)+', Written:    '+bufferToHex(Packet.BufferToWrite)+LineEnding);
    end;
    FS.Position:=0;
    FLogFileStream.CopyFrom(FS,FS.Size);
  finally
    FS.Free;
  end;
end;

// efetua amostragem do trafefgo recebidos e enviados //////////////////////////
function TCommPortDriver.LogDescription:String;
begin
  Result := '';
end;

procedure TCommPortDriver.LogConnection(Level:TpSCADALogLevel; const Msg:String;
  WithOSError:Boolean);
var
  s, d:String;
begin
  if not PSLogWants(lcConnection, Level) then exit;
  s := Msg;
  d := LogDescription;
  if d<>'' then s := s+' ('+d+')';
  if WithOSError and (FLastOSErrorNumber<>0) then
    s := s+Format(': OS error %d, %s', [FLastOSErrorNumber, Trim(FLastOSErrorMessage)]);
  PSLog(Self, lcConnection, Level, s);
end;

procedure TCommPortDriver.LogIOTraffic(cmd:TIOCommand; const Packet:TIOPacket);

  procedure LogWrite;
  begin
    PSLog(Self, lcComm, llTrace,
          Format('TX %d/%d %s', [Packet.Written, Packet.ToWrite, IOResultName(Packet.WriteIOResult)]),
          Copy(Packet.BufferToWrite, 0, Packet.Written));
  end;

  procedure LogRead;
  begin
    PSLog(Self, lcComm, llTrace,
          Format('RX %d/%d %s', [Packet.Received, Packet.ToRead, IOResultName(Packet.ReadIOResult)]),
          Copy(Packet.BufferToRead, 0, Packet.Received));
  end;

begin
  //in the order the port did them
  case cmd of
    iocWrite:     LogWrite;
    iocRead:      LogRead;
    iocWriteRead: begin LogWrite; LogRead; end;
    iocReadWrite: begin LogRead; LogWrite; end;
  end;
end;

procedure  TCommPortDriver.Traffic(cmd:TIOCommand; Packet:TIOPacket);
  function bufferToHex(Buf:BYTES):AnsiString;
  var
    c:LongInt;
  begin
    Result:='';
    for c:=0 to High(Buf) do
      Result:=Result+IntToHex(Buf[c],2)+' ';
  end;

begin
  //estas duas propriedades mostram o que passou pelo fio no ultimo comando.
  //Antes, o trecho lido era guardado em dois acumuladores que nunca eram
  //limpos e depois emendados, entao uma leitura pura seguida de um escreve-le
  //mostrava os dois quadros grudados; e iocWrite e iocReadWrite nao
  //atualizavam nada, deixando a tela com o quadro do comando anterior.
  //these two properties show what went over the wire on the last command.
  //Before, the part read was kept in two accumulators that were never cleared
  //and then concatenated, so a plain read followed by a write-read showed both
  //frames glued together; and iocWrite and iocReadWrite updated nothing,
  //leaving the previous command's frame on screen.
  if cmd in [iocWrite, iocWriteRead, iocReadWrite] then
    FTraffic_send := bufferToHex(Packet.BufferToWrite);

  if cmd in [iocRead, iocWriteRead, iocReadWrite] then
    FTraffic_receiver := bufferToHex(Packet.BufferToRead);
end;

end.
