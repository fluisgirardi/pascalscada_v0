{$i ../common/language.inc}
{$IFDEF PORTUGUES}
{:
@abstract(Implementação da base de um driver de protocolo.)
@author(Fabio Luis Girardi fabio@pascalscada.com)
}
{$ELSE}
{:
@abstract(Unit that implements a base class of protocol driver.)
@author(Fabio Luis Girardi fabio@pascalscada.com)


****************************** History  *******************************
***********************************************************************
07/2013 - Moved OpenTagEditor to TagBuilderAssistant to remove form dependencies
@author(Juanjo Montero <juanjo.montero@gmail.com>)
***********************************************************************

}
{$ENDIF}
unit ProtocolDriver;

interface

uses
  SysUtils, Classes, CommPort, CommTypes, ProtocolTypes, protscanupdate,
  protscan, CrossEvent, Tag, syncobjs, fgl, redundancytypes
  {$IFNDEF FPC}, Windows{$ENDIF};

type
  TTagList = specialize TFPGList<TTag>;

  {$IFDEF PORTUGUES}
  {:
  @abstract(Classe base para drivers de protocolo.)

  @author(Fabio Luis Girardi fabio@pascalscada.com)

  Para você criar um novo driver, basta sobrescrever alguns métodos e funções,
  de acordo com as necessidades de seu driver de protocolo. São eles:

  @code(procedure DoAddTag(TagObj:TTag);)
  Sobrescreva esse procedimento para adicionar tags ao scan do driver. Faça as
  devidas verificações do tag nesse método e caso ele não seja um tag válido
  gere uma excessão para abortar a adição do tag no driver.
  Não esqueça de chamar o método herdado com @code(inherited DoAddTag(TagObj:TTag))
  para adicionar o tag na classe base (@name).

  @code(procedure DoDelTag(TagObj:TTag);)
  Procedimento por remover tags do scan do driver. Não esqueça de chamar o
  método herdado com @code(inherited DoDelTag(TagObj:TTag)) para remover o tag
  da classe base (@name).

  @code(procedure DoScanRead(Sender:TObject; var NeedSleep:LongInt);)
  Prodimento chamado para verificar se há algum tag necessitando ser lido.

  @code(procedure DoGetValue(TagObj:TTagRec; var values:TScanReadRec);)
  Procedimento chamado pelo driver para retornar os valores lidos que estão
  em algum gerenciador de memória para os tags.

  @code(function DoWrite(const tagrec:TTagRec; const Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult;)
  Executa as escritas de valores sincronas e assincronas dos tags. É este método
  que escreve os valores do tag no seu equipamento.

  @code(function DoRead (const tagrec:TTagRec; var   Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult;)
  Executa as leituras sincronas e assincronas dos tags. É o método que vai
  buscar os valores no seu equipamento.

  @code(function  SizeOfTag(Tag:TTag; isWrite:Boolean; var ProtocolTagType:TProtocolTagType):BYTE; )
  Função responsável por informar o tamanho das palavras de dados em bits
  que o tag está referenciando.

  Sobrescrevendo esses métodos e rotinas, seu driver estará pronto. @bold(Veja
  a documentação detalhada de cada método para enteder como cada um funciona.)
  }
  {$ELSE}

  {$ENDIF}

  { TProtocolDriver }

  TProtocolDriver = class(TComponent, IPortDriverEventNotification)
  private
    //Array de tags associados ao driver.
    //Array of linked tags.
    PTags:TTagList;

    //Armazena se o protocolo está em modo somente leitura
    //stores if the protocol is in read-only mode
    FReadOnly:LongInt;

    //Tempo de gasto em millisegundos atualizando valores dos tags (e seus dependentes)
    //Time used in milliseconds to update the tag value and their dependents. 
    FUserUpdateTime:Double;

    //thread de execução do scan dos tags
    //Scan read thread object
    PScanReadThread:TScanThread;
    ////Thread de execução de escritas
    ////scan write thead object
    //PScanWriteThread:TScanThread;
    //thread de atualização dos pedidos dos tags
    //thread that updates tag values.
    PScanUpdateThread:TScanUpdate;

    //excessao caso o index to tag esteja fora dos limites
    //raises an exception if the that index is out of bounds.
    procedure DoExceptionIndexOut(index:LongInt);
    function GetIsReadOnly: Boolean;

    //metodos para manipulação da lista de tags
    //procedures to handle the taglist.
    function  GetTagCount:LongInt;
    function  GetTag(index:LongInt):TTag;
    function  GetTagName(index:LongInt):AnsiString;
    function  GetTagByName(Nome:AnsiString):TTag;

    //metodo chamado pela thread de scan para ler valores do dispositivo.
    //procedure called to read data from your device.
    procedure SafeScanRead(Sender:TObject; var NeedSleep:LongInt);
    //metodo chamado pela thred de scan de escrita para escrever valores no dispositivo.
    //procedure called by the scan write thread to write data on your device.
    function  SafeScanWrite(const TagRec:TTagRec; const values:TArrayOfDouble):TProtocolIOResult;
    procedure SafeScanMultiWrite(const Requests:TScanReqRecArray);
    //metodo chamado para atualizar o valor de um tag (simples ou bloco)
    //procedure called to update the value of an tag (single or block)
    procedure SafeGetValue(const TagRec:TTagRec; var values:TScanReadRec);

    function SafeSingleScanRead(var TagRec: TTagRec; var values: TArrayOfDouble): TProtocolIOResult;

    procedure DoPortOpened(Sender: TObject);
    procedure DoPortClosed(Sender: TObject);
    procedure DoPortDisconnected(Sender: TObject);
    procedure DoPortRemoved(Sender:TObject);

    procedure SetIsReadOnly(AValue: Boolean);
    procedure UpdateUserTime(usertime:Double);
  private
    FRedundancy:TDriverRedundancy;
    FRedundancyRole:LongInt;  //a TRedundancyRole, read without locks
    FRedundancyAgent:TRedundancyDriverHooks;
    FOnRedundancyRoleChange:TNotifyEvent;
    FPortUseCS:TCriticalSection; //PCommPort for the redundancy (the port is told off the main thread)
    FMasterDeviceConnected:LongInt; //follower: whether its master reaches the device (from the master)
    procedure SetRedundancy(AValue:TDriverRedundancy);
    //: Tells the driver (DeviceAccessChanged) and its port when the access to the device changes; no driver lock held.
    procedure RedundancyAccessChanged(OldRole, NewRole:TRedundancyRole);
    procedure RedundancyTransportGone(Sender:TObject);
    function  AccessOf(Role:TRedundancyRole):Boolean;
    procedure RedundancySettingsChanged(Sender:TObject);
    function  GetRedundancyRole:TRedundancyRole;
    //: True while the driver must not talk to the device (follower, or looking for the master).
    function  RedundancyFollows:Boolean;
    procedure DoRedundancyRoleChange;
    procedure StartRedundancyAgent;
  protected
    {$IFDEF PORTUGUES}
    {:
    Chamado pelo agente de redundancia quando o papel do driver muda. Toma os
    locks do driver: depois dele nenhuma varredura do papel antigo esta' em
    andamento.
    }
    {$ELSE}
    {:
    Called by the redundancy agent when the role of the driver changes. Takes
    the driver's locks: after it no scan of the old role is in progress.
    }
    {$ENDIF}
    procedure SetRedundancyRole(NewRole:TRedundancyRole);
    //: Master side of the redundancy: values of several tags at once (one lock).
    procedure RedundancyGetValues(const Recs:array of TTagRec; var Values:array of TScanReadRec);
    //: Master side of the redundancy: a write asked by a follower.
    function  RedundancyWrite(const TagRec:TTagRec; const Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult;
    //: Master side of the redundancy: a batch of writes asked by a follower.
    procedure RedundancyMultiWrite(var Writes:TMultiWriteArray; Sync:Boolean);
    //: Master side of the redundancy: a read asked by a follower.
    function  RedundancyRead(const TagRec:TTagRec; out Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult;
    procedure Loaded; override;
  protected
    //metodo chamado para atualizar o valores de varios tags (simples ou bloco)
    //procedure called to update values of multiples tag (single or block)
    function  GetMultipleValues(var MultiValues:TArrayOfScanUpdateRec):LongInt;

    {$IFDEF PORTUGUES}
    {:
    Informa ao driver que uma operação de alta latência irá começar, fazendo
    que ele libere os recursos para atualização dos tags.
    }
    {$ELSE}
    {:
    Tells to driver that a high latency operation will begins, releasing some
    resources of the driver.
    }
    {$ENDIF}
    procedure HighLatencyOperationWillBegin(Sender:TObject);

    {$IFDEF PORTUGUES}
    {:
    Informa ao driver que uma operação de alta latência foi finalizada,
    recuperando os recursos necessários para o driver.
    }
    {$ELSE}
    {:
    Tells to driver that a high latency operation was ended, taking back some
    resources back to driver.
    }
    {$ENDIF}
    procedure HighLatencyOperationWasEnded(Sender:TObject);

  protected
    {$IFDEF PORTUGUES}
    {:
    Flag que informa ao driver se ao menos uma variavel deve ser lida a cada
    ciclo de scan do driver.
    }
    {$ELSE}
    {:
    Tells if at least one item must be read at each scan cycle of protocol driver.
    }
    {$ENDIF}
    PReadSomethingAlways:Boolean;

    {$IFDEF PORTUGUES}
    {:
    O driver pode ter lido um tag antes da hora dele (ver ReadSomethingAlways): a thread de
    atualização entrega o valor se ele for mais novo que o do tag, sem esperar o tempo do tag.
    }
    {$ELSE}
    {:
    The driver may have read a tag ahead of its time (see ReadSomethingAlways): the update thread
    hands the value over when it is newer than the tag's, without waiting for the tag's own time.
    }
    {$ENDIF}
    PDeliverReadAhead:Boolean;
    //The last pass of GetMultipleValues found the port closed (see PortRecovered there).
    PPortWasInError:Boolean;

    {$IFDEF PORTUGUES}
    //: Faltando comentário
    {$ELSE}
    //: Missing comment.
    {$ENDIF}
    PUpdatingMultipleTags:Integer;

    {$IFDEF PORTUGUES}
    // Indica se o driver está pronto.
    {$ELSE}
    //: Tells if the protocol driver is ready
    {$ENDIF}
    FProtocolReady:Boolean;

    {$IFDEF PORTUGUES}
    //: Armazena a ID (número único) do driver.
    {$ELSE}
    //: Stores the unique identification of protocol driver.
    {$ENDIF}
    PDriverID:Cardinal;

    {$IFDEF PORTUGUES}
    //: Armazena o driver de porta associado a esse driver de protocolo.
    {$ELSE}
    //: Stores the communication port driver used by protocol driver.
    {$ENDIF}
    PCommPort:TCommPortDriver;

    {$IFDEF PORTUGUES}
    //: Armazena o ID (número único) esses pedidos.
    {$ELSE}
    //: Stores the unique identification of each kind of request.
    {$ENDIF}
    FScanReadID, FScanWriteID, FReadID, FWriteID:Cardinal;

    {$IFDEF PORTUGUES}
    //: Mutex que proteje o driver de protocolo.
    {$ELSE}
    //: Mutex that protect the protocol driver.
    {$ENDIF}
    FReadCS, FWriteCS:TCriticalSection;

    {$IFDEF PORTUGUES}
    //: Forca a suspensão das threads, a fim de manter a execução correta do sistema.
    {$ELSE}
    //: Stop thread to keep the normal execution of the all system.
    {$ENDIF}
    FPause:TCrossEvent;

    {$IFDEF PORTUGUES}
    //: Mutex que proteje as chamadas de scan do driver.
    {$ELSE}
    //: Mutex that protect the scan procedures of the protocol driver.
    {$ENDIF}
    PCallersCS:TCriticalSection;

    {$IFDEF PORTUGUES}
    {:
    Retorna o procedimento do driver de protocolo que deve ser chamado quando
    a porta de comunicação é aberta.

    @seealso(PortOpened)
    @seealso(NotifyThisEvents)
    }
    {$ELSE}
    {:
    Returns the procedure of protocol driver that must be called when the
    communication port was open.

    @seealso(PortOpened)
    @seealso(NotifyThisEvents)
    }
    {$ENDIF}
    function  GetPortOpenedEvent:TNotifyEvent;

    {$IFDEF PORTUGUES}
    {:
    Retorna o procedimento do driver de protocolo que deve ser chamado quando
    a porta de comunicação é fechada.
    @seealso(PortClosed)
    @seealso(NotifyThisEvents)
    }
    {$ELSE}
    {:
    Returns the procedure of protocol driver that must be called when the
    communication port was closed.
    @seealso(PortClosed)
    @seealso(NotifyThisEvents)
    }
    {$ENDIF}
    function  GetPortClosedEvent:TNotifyEvent;

    {$IFDEF PORTUGUES}
    {:
    Retorna o procedimento do driver de protocolo que deve ser chamado quando
    a porta de comunicação é desconectada.
    @seealso(PortDisconnected)
    @seealso(NotifyThisEvents)
    }
    {$ELSE}
    {:
    Returns the procedure of protocol driver that must be called when the
    communication port was disconnected.
    @seealso(PortDisconnected)
    @seealso(NotifyThisEvents)
    }
    {$ENDIF}
    function  GetPortDisconnectedEvent:TNotifyEvent;

    {$IFDEF PORTUGUES}
    {:
    Retorna os eventos de porta de comunicação que o driver de protocolo deseja
    ser notificado.
    @seealso(PortOpened)
    @seealso(PortClosed)
    @seealso(PortDisconnected)
    @seealso(TNotifyEvent)
    }
    {$ELSE}
    {:
    Returns what's the events of communication port driver must be notified to
    protocol driver.
    @seealso(PortOpened)
    @seealso(PortClosed)
    @seealso(PortDisconnected)
    @seealso(TNotifyEvent)
    }
    {$ENDIF}
    function  NotifyThisEvents:TNotifyThisEvents; virtual;

    function NeedsExternalPort:Boolean; virtual;

    {$IFDEF PORTUGUES}
    {:
    Redundancia: chamado quando o driver ganha (Allowed verdadeiro, virou mestre
    ou saiu da redundancia) ou perde (seguidor, ou procurando o mestre) o direito
    de falar com o equipamento. A porta de comunicacao ja' e' tratada pela classe
    base (fica em espera, ver TCommPortDriver.RedundancyStandby); um driver que
    tem a propria conexao (OPC UA, MQTT, Codesys) a derruba aqui, para o
    equipamento ver uma conexao so'. Roda na thread do agente de redundancia,
    sem as travas do driver; nenhuma varredura do papel antigo esta' em andamento.
    }
    {$ELSE}
    {:
    Redundancy: called when the driver gains (Allowed true: it became the master
    or left the redundancy) or loses (follower, or looking for the master) the
    right to talk to the device. The communication port is handled by the base
    class already (it stands by, see TCommPortDriver.RedundancyStandby); a
    driver with a connection of its own (OPC UA, MQTT, Codesys) drops it here,
    so that the device sees a single connection. Runs on the thread of the
    redundancy agent, without the driver's locks; no scan of the old role is in
    progress.
    }
    {$ENDIF}
    procedure DeviceAccessChanged(Allowed:Boolean); virtual;

    {$IFDEF PORTUGUES}
    {:
    Se este processo esta' conectado ao equipamento: por padrao, se a porta de
    comunicacao esta' de fato aberta (TCommPortDriver.LocalReallyActive). Um
    driver com conexao propria (OPC UA, MQTT, Codesys) informa a dela. E' o que
    o mestre manda aos seguidores (ver DeviceConnected); pode ser chamado de
    qualquer thread, sem as travas do driver.
    }
    {$ELSE}
    {:
    Whether this process is connected to the device: by default, whether the
    communication port is really open (TCommPortDriver.LocalReallyActive). A
    driver with a connection of its own (OPC UA, MQTT, Codesys) tells its own.
    It is what the master sends to the followers (see DeviceConnected); may be
    called from any thread, without the driver's locks.
    }
    {$ENDIF}
    function LocalDeviceConnected:Boolean; virtual;

    //: Redundancy: the agent of a follower stores here what its master tells.
    procedure SetMasterDeviceConnected(AValue:Boolean);

    {$IFDEF PORTUGUES}
    {:
    Procedimento chamado pela porta de comunicação é aberta.
    @seealso(NotifyThisEvents)
    @seealso(GetPortOpenedEvent)
    }
    {$ELSE}
    {:
    Procedure called by the communication port when it was open.
    @seealso(NotifyThisEvents)
    @seealso(GetPortOpenedEvent)
    }
    {$ENDIF}
    procedure PortOpened(Sender: TObject); virtual;

    {$IFDEF PORTUGUES}
    {:
    Procedimento chamado pela porta de comunicação é fechada.
    @seealso(NotifyThisEvents)
    @seealso(GetPortClosedEvent)
    }
    {$ELSE}
    {:
    Procedure called by the communication port when it was closed.
    @seealso(NotifyThisEvents)
    @seealso(GetPortClosedEvent)
    }
    {$ENDIF}
    procedure PortClosed(Sender: TObject); virtual;

    {$IFDEF PORTUGUES}
    {:
    Procedimento chamado pela porta de comunicação é desconectada.
    @seealso(NotifyThisEvents)
    @seealso(GetPortClosedEvent)
    }
    {$ELSE}
    {:
    Procedure called by the communication port when it was disconnected.
    @seealso(NotifyThisEvents)
    @seealso(GetPortDisconnectedEvent)
    }
    {$ENDIF}
    procedure PortDisconnected(Sender: TObject); virtual;


    {$IFDEF PORTUGUES}
    //: Configura a porta de comunicação que será usada pelo driver.
    {$ELSE}
    //: Sets the communication port driver that will be used by the protocol driver.
    {$ENDIF}
    procedure SetCommPort(CommPort:TCommPortDriver);

    {$IFDEF PORTUGUES}
    {:
    Copia uma estrutura TIOPacket para outra.
    @param(Source TIOPacket. Estrutura de origem dos dados.)
    @param(Dest TIOPacket. Estrutura para onde os dados serão copiados.)
    }
    {$ELSE}
    {:
    Copies a TIOPacket to another
    @param(Source TIOPacket. Source record.)
    @param(Dest TIOPacket. Destination record.)
    }
    {$ENDIF}
    procedure CopyIOPacket(const Source:TIOPacket; var Dest:TIOPacket);

    {$IFDEF PORTUGUES}
    {:
    Callback que o driver de porta (TCommPortDriver) irá chamar para retornar os
    resultados de E/S.
    @param(Result TIOPacket. Estrutura com os dados de retorno da solicitação
           de I/O. @bold(É automaticamente destruida após retornar desse
           método.)
    }
    {$ELSE}
    {:
    Callback called by the communication port driver to returns the result of I/O.
    @param(Result TIOPacket. Record with the data and I/O results returned by
    the communication port. @bold(Is destroyed automaticaly.)
    }
    {$ENDIF}
    procedure CommPortCallBack(var Result:TIOPacket); virtual;

    {$IFDEF PORTUGUES}
    {:
    Método chamado para adicionar um tag ao scan driver.
    @param(TagObj TTag. Tag a adicionar como dependente do driver.)
    @seealso(AddTag)
    }
    {$ELSE}
    {:
    Procedure called to add a tag into the scan of the protocol driver.
    @param(TagObj TTag. Tag to be added into the scan of protocol driver.)
    @seealso(AddTag)
    }
    {$ENDIF}
    procedure DoAddTag(TagObj:TTag; TagValid:Boolean); virtual;

    {$IFDEF PORTUGUES}
    {:
    Método chamado pelo driver de protocolo para remover um tag do scan do driver.
    @param(TagObj TTag. Tag dependente para remover do driver.)
    @seealso(RemoveTag)
    }
    {$ELSE}
    {:
    Procedure called to remove a tag from the scan of the protocol driver.
    @param(TagObj TTag. Tag to be removed of the scan of protocol driver.)
    @seealso(RemoveTag)
    }
    {$ENDIF}
    procedure DoDelTag(TagObj:TTag); virtual;

    {$IFDEF PORTUGUES}
    {:
    Método chamado pelas threads do driver de protocolo para verificar se há tags
    que precisam ser lidos do dispositivo.
    @param(Sender TObject. Thread que está solicitando a varredura de atualização.)
    @param(NeedSleep LongInt. Caso o procedimento não encontrou nada que precise
                              ser lido, escreva um valor negativo na variável para
                              forçar o scheduler do seu sistema operacional a
                              executar outra thread ou um valor positivo para
                              fazer a thread de scan dormir. O tempo que ela
                              ficará dormindo é o valor escrito nessa variável.
                              Caso o seu driver encontrou algum tag necessitando
                              de atualização, retorne 0 (Zero).)
    @seealso(TProtocolDriver.DoRead)
    }
    {$ELSE}
    {:
    Procedure called by the protocol driver threads to check if has some tags
    that must be updated/readed from device.
    @param(Sender TObject. Thread that's calling the procedure.)
    @param(NeedSleep LongInt. If the procedure did not found anything to be
    read/updated, write in this variable a negative value to force the scheduler
    of the OS to switch to another thread, or a positive value to make the caller
    thread sleep. The time of the sleep is the value of this variable. If this
    procedure found some tag that was updated, write 0 (zero) on this variable.)
    @seealso(TProtocolDriver.DoRead)
    }
    {$ENDIF}
    procedure DoScanRead(Sender:TObject; var NeedSleep:LongInt); virtual; abstract;

    {$IFDEF PORTUGUES}
    {:
    Método chamado pelas threads do driver de protocolo para atualizar os valores
    dos tags.
    @param(TagRec TTagRec. Estrutura com informações do tag.)
    @param(values TScanReadRec. Armazena os valores que serão enviados ao tag.)
    }
    {$ELSE}
    {:
    Procedure called by the protocol driver threads to update the tag values.
    @param(TagRec TTagRec. Structure with informations about the tag.)
    @param(values TScanReadRec. Array with the tag values.)
    }
    {$ENDIF}
    procedure DoGetValue(TagRec:TTagRec; var values:TScanReadRec); virtual; abstract;

    {$IFDEF PORTUGUES}
    {:
    Função chamada para escrever valores de um tag (simples ou bloco) no
    equipamento.

    @param(tagrec TTagRec. Estrutura com informações do tag.)
    @param(Values TArrayOfDouble. Valores a serem escritos no equipamento.)

    @returns(TProtocolIOResult).
    }
    {$ELSE}
    {:
    Function called to write tag values (single or block) on device.

    @param(tagrec TTagRec. Strucutre with informations about the tag.)
    @param(Values TArrayOfDouble. Values to be written on device.)

    @returns(TProtocolIOResult).
    }
    {$ENDIF}
    function DoWrite(const tagrec:TTagRec; const Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult; virtual; abstract;

    {$IFDEF PORTUGUES}
    {:
    Função chamada para escrever os valores de VARIOS tags no equipamento de uma vez. A
    implementação padrão chama DoWrite uma vez por item, na ordem; um driver que consegue
    reunir as escritas numa só requisição (S7CommPlus, por exemplo) a sobrescreve.

    Cada item tem o seu próprio Result: uma escrita que falha não impede nem altera as
    outras. O driver tem que preencher o Result de TODOS os itens.

    @param(Writes TMultiWriteArray. As escritas a fazer; o Result de cada uma é preenchido.)
    @param(Sync Boolean. Verdadeiro quando chamada por MultiWrite (síncrona), falso quando
           vem da thread de scan (ScanMultiWrite).)
    }
    {$ELSE}
    {:
    Function called to write the values of SEVERAL tags on the device at once. The default
    implementation calls DoWrite once per item, in order; a driver that can gather the
    writes into a single request (S7CommPlus, for instance) overrides it.

    Each item has its own Result: a write that fails neither prevents nor changes the
    others. The driver must fill the Result of EVERY item.

    @param(Writes TMultiWriteArray. The writes to do; each one's Result is filled in.)
    @param(Sync Boolean. True when called by MultiWrite (synchronous), false when it comes
           from the scan thread (ScanMultiWrite).)
    }
    {$ENDIF}
    procedure DoMultiWrite(var Writes:TMultiWriteArray; Sync:Boolean); virtual;

    {$IFDEF PORTUGUES}
    {:
    Função chamada para ler valores do equipamento.

    @param(tagrec TTagRec. Estrutura com informações do tag.)
    @param(Values TArrayOfDouble. Array que irá armazenar os valores lidos do equipamento.)

    @returns(TProtocolIOResult).
    }
    {$ELSE}
    {:
    Function called to read values from your device.

    @param(tagrec TTagRec. Strucutre with informations about the tag.)
    @param(Values TArrayOfDouble. Array that will store the values read from your device.)

    @returns(TProtocolIOResult).
    }
    {$ENDIF}
    function DoRead (const tagrec:TTagRec; out   Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult; virtual; abstract;

    {$IFDEF PORTUGUES}
    //: Informa ao driver se ele deve ler algum tag a todo scan.
    {$ELSE}
    //: Tells if the protocol driver must read something on each scan cycle.
    {$ENDIF}
    property ReadSomethingAlways:Boolean read PReadSomethingAlways write PReadSomethingAlways default true;

    {$IFDEF PORTUGUES}
    //: Habilita/desabilita o modo somente leitura do protocolo.
    {$ELSE}
    //: Average time in milliseconds used to update values of tags and their dependents.
    {$ENDIF}
    property ReadOnly:Boolean read GetIsReadOnly write SetIsReadOnly;
  public
    //: @exclude
    constructor Create(AOwner:TComponent); override;

    //: @exclude
    procedure AfterConstruction; override;

    //: @exclude
    destructor  Destroy; override;

    {$IFDEF PORTUGUES}
    {:
    Adiciona um tag ao scan do driver.
    @param(Tag TTag. Tag a adicionar no scan do driver.)
    @raises(Exception caso alguma configuração esteja errada.)
    }
    {$ELSE}
    {:
    Add a tag into the scan cycle of the protocol driver.
    @param(Tag TTag. Tag to be added into scan cycle of the protocol driver.)
    @raises(Exception if something is wrong.)
    }
    {$ENDIF}
    procedure AddTag(TagObj:TTag);


    procedure StartUpdateMultipleTags;
    procedure StopUpdateMultipleTags;

    {$IFDEF PORTUGUES}
    {:
    Remove um tag do scan do driver.
    @param(Tag TTag. Tag a remover do scan do driver.)
    }
    {$ELSE}
    {:
    Remove a tag from the scan cycle of the protocol driver.
    @param(Tag TTag. Tag to be removed.)
    }
    {$ENDIF}
    procedure RemoveTag(TagObj:TTag);

    {$IFDEF PORTUGUES}
    {:
    Função que informa se o Tag está associado ao driver.
    @param(TagObj TTag. Tag que deseja saber se está associado ao driver.)
    @returns(@true caso o tag esteja associado ao driver.)
    }
    {$ELSE}
    {:
    Function that returns if the tag is already linked with the protocol driver.
    @param(TagObj TTag. Tag to be checked if it's linked.)
    @returns(@true if the tag is linked with protocol.)
    }
    {$ENDIF}
    function  IsMyTag(TagObj:TTag):Boolean;

    {$IFDEF PORTUGUES}
    {:
    Função que retorna o tamanho em bits do registrador mapeado pelo tag.
    @param(Tag TTag. Tag que se deseja saber o tamanho do registrador.)
    @param(isWrite Boolean. Caso @true, informa o tamanho em bits usando as
           funções de escrita.)
    @returns(Tamanho em bits do registrador associado ou 0 (zero) caso falhe.)
    }
    {$ELSE}
    {:
    Returns the word size of the tag on protocol, in bits.
    @param(Tag TTag. Tag that wants know the word size.)
    @param(isWrite Boolean. If @true, returns the word size if want know the size
           using the write function.)
    @returns(The current word size on protocol of the tag, OR 0 (zero) if it fails.)
    }
    {$ENDIF}
    function  SizeOfTag(aTag:TTag; isWrite:Boolean; var ProtocolTagType:TProtocolTagType):BYTE; virtual; abstract;

    {$IFDEF PORTUGUES}
    {:
    Solicita uma leitura por scan (@bold(assincrona)) de um tag.
    @param(tagrec TTagRec. Estrutura com as informações do tag que se deseja ler.)
    @returns(Cardinal. Número único do pedido de leitura por scan.)
    }
    {$ELSE}
    {:
    Requests a tag update.
    @param(tagrec TTagRec. Record with informations about the tag.)
    @returns(Cardinal. The unique identification number of the request.)
    }
    {$ENDIF}
    function  SingleScanRead(const tagrec:TTagRec):Cardinal;

    {$IFDEF PORTUGUES}
    {:
    Solicita a escrita por scan (assincrona) de um tag.
    @param(tagrec TTagRec. Estrutura com as informações do tag que se deseja escrever.)
    @param(Values TArrayOfDouble Conjunto de valores a escrever.)
    @returns(Cardinal. Número único do pedido de escrita por scan.)
    }
    {$ELSE}
    {:
    Write values @bold(asynchronous) using the scan of the protocol driver.
    @param(tagrec TTagRec. Record with informations about the tag.)
    @param(Values TArrayOfDouble Values to be written.)
    @returns(Cardinal. The unique identification number of the request.)
    }
    {$ENDIF}
    function  ScanWrite(const tagrec:TTagRec; const Values:TArrayOfDouble):Cardinal;

    {$IFDEF PORTUGUES}
    {:
    Solicita a escrita por scan (assincrona) de VARIOS tags, atendida de uma vez pelo driver
    (DoMultiWrite). Cada item segue como uma escrita por scan comum: tem o seu numero de
    pedido (Tag.ID, em ordem a partir do retornado) e o seu callback recebe o seu proprio
    resultado.
    @param(Writes TMultiWriteArray. Os tags e valores a escrever; o campo Result e' ignorado.)
    @returns(Cardinal. Numero do pedido do primeiro item, ou 0 se nada foi pedido.)
    }
    {$ELSE}
    {:
    Write values of SEVERAL tags @bold(asynchronous) using the scan of the protocol driver,
    served at once by the driver (DoMultiWrite). Each item goes on as an ordinary scan
    write: it has its own request number (Tag.ID, in order from the one returned) and its
    callback gets its own result.
    @param(Writes TMultiWriteArray. The tags and values to write; the Result field is ignored.)
    @returns(Cardinal. The request number of the first item, or 0 if nothing was requested.)
    }
    {$ENDIF}
    function  ScanMultiWrite(const Writes:TMultiWriteArray):Cardinal;

    {$IFDEF PORTUGUES}
    {:
    Solicita a leitura (sincrona) de um tag.
    @param(tagrec TTagRec. Estrutura com as informações do tag que se deseja ler.)
    }
    {$ELSE}
    {:
    Read the tag value from the device (synchronous).
    @param(tagrec TTagRec. Record with informations about the tag.)
    }
    {$ENDIF}
    procedure Read(const tagrec:TTagRec);

    {$IFDEF PORTUGUES}
    {:
    Escreve valores de um tag (sincrono).
    @param(tagrec TTagRec. Estrutura com as informações do tag que se deseja escrever.)
    @param(Values TArrayOfDouble Conjunto de valores a escrever.)
    }
    {$ELSE}
    {:
    Write the tag values (synchronous).
    @param(tagrec TTagRec. Record with informations about the tag.)
    @param(Values TArrayOfDouble Values to be written.)
    }
    {$ENDIF}
    procedure Write(const tagrec:TTagRec; const Values:TArrayOfDouble);

    {$IFDEF PORTUGUES}
    {:
    Escreve os valores de varios tags (sincrono), reunidos pelo driver quando ele sabe fazer
    isso (DoMultiWrite). O Result de cada item diz como foi aquela escrita, e o callback de
    cada tag (se houver) recebe o seu proprio resultado.
    @param(Writes TMultiWriteArray. Os tags e valores a escrever; o Result e' preenchido.)
    }
    {$ELSE}
    {:
    Write the values of several tags (synchronous), gathered by the driver when it knows
    how (DoMultiWrite). Each item's Result says how that write went, and each tag's callback
    (if any) gets its own result.
    @param(Writes TMultiWriteArray. The tags and values to write; Result is filled in.)
    }
    {$ENDIF}
    procedure MultiWrite(var Writes:TMultiWriteArray);

    {$IFDEF PORTUGUES}
    //: Retorna o endereço literal de um tag.
    {$ELSE}
    //: Returns the literal address of the tag.
    {$ENDIF}
    function LiteralTagAddress(aTag:TTag; aBlockTag:TTag=nil):AnsiString; virtual;

    {$IFDEF PORTUGUES}
    //: Conta os tags dependentes desse driver de protocolo.
    {$ELSE}
    //: Return how many tags are on scan cycle of the protocol driver.
    {$ENDIF}
    property TagCount:LongInt read GetTagCount;

    {$IFDEF PORTUGUES}
    //: Lista cada tag dependente desse driver.
    {$ELSE}
    //: Return the tags using the index.
    {$ENDIF}
    property Tag[index:LongInt]:TTag read GetTag;

    {$IFDEF PORTUGUES}
    //: Lista o nome de cada tag dependente desse driver.
    {$ELSE}
    //: Return the tag names.
    {$ENDIF}
    property TagName[index:LongInt]:AnsiString read GetTagName;

    {$IFDEF PORTUGUES}
    //: Lista cada tag dependente desse driver usando o nome do tag como indice.
    {$ELSE}
    //: Returns the tag by the name index.
    {$ENDIF}
    property TagByName[Nome:AnsiString]:TTag read GetTagByName;

    {$IFDEF PORTUGUES}
    //: Chama o editor de tags do driver.
    {$ELSE}
    //: Opens the Tag Builder of the protocol driver (if exists)
    {$ENDIF}
    procedure OpenTagEditor(InsertHook:TAddTagInEditorHook;
      CreateProc:TCreateTagProc); virtual;

    {$IFDEF PORTUGUES}
    //: Diz ao editor de componente se ha um editor de tag definido.
    {$ELSE}
    //: Tell to the protocol editor if the current protocol has a tab builder tool defined.
    {$ENDIF}
    function HasTabBuilderEditor:Boolean; virtual;

    {$IFDEF PORTUGUES}
    //: Diz se este driver sabe listar os tags do equipamento (ListTags).
    {$ELSE}
    //: Tells whether this driver knows how to list the device's tags (ListTags).
    {$ENDIF}
    function SupportsListTags:Boolean; virtual;

    {$IFDEF PORTUGUES}
    {:
      Lista os tags do equipamento, num formato que é o mesmo para qualquer driver que
      saiba fazer isso (ver SupportsListTags): o que o Tag Builder lê, mas para uso em
      tempo de execução - por exemplo, uma aplicação que monta a lista de tags sozinha.

      A porta de comunicação precisa estar ativa; a leitura é síncrona e pode levar
      segundos num equipamento grande. A lista traz as estruturas (tkStructure) e
      os membros delas como entradas próprias; elementos de array e tipos internos do
      equipamento ficam de fora.

      @param(Tags Recebe a lista. Vazia se nada foi lido.)
      @param(ForceReload Se @true, descarta uma lista que o driver tenha guardado e lê
             de novo (nos drivers que guardam).)
      @returns(ioOk: a lista está completa. ioPartialOk: veio só o que deu tempo de ler.
               ioIllegalFunction: o driver não sabe listar. Outro valor: não foi possível
               ler - porta inativa, sem conexão.)
    }
    {$ELSE}
    {:
      Lists the device's tags, in a format that is the same for every driver that knows
      how to do it (see SupportsListTags): what the Tag Builder reads, but for use at
      run time - for instance an application that builds its own tag list.

      The communication port must be active; the read is synchronous and may take
      seconds on a big device. The list has the structures (tkStructure) and their
      members as entries of their own; array elements and the device's internal types
      are left out.

      @param(Tags Receives the list. Empty if nothing was read.)
      @param(ForceReload When @true, drops a list the driver has kept and reads again
             (on the drivers that keep one).)
      @returns(ioOk: the list is complete. ioPartialOk: only what could be read in time.
               ioIllegalFunction: the driver does not know how to list. Any other value:
               it could not be read - port not active, no connection.)
    }
    {$ENDIF}
    function ListTags(out Tags:TPLCTagInfoArray; ForceReload:Boolean = false):TProtocolIOResult; virtual;
  published
    {$IFDEF PORTUGUES}
    {:
    Driver de porta que será usado para realizar as operações de comunicação
    do protoloco.
    @seealso(TCommPortDriver)
    }
    {$ELSE}
    {:
    Communication port driver used by the protocol driver.
    @seealso(TCommPortDriver)
    }
    {$ENDIF}
    property CommunicationPort:TCommPortDriver read PCommPort write SetCommPort nodefault;

    {$IFDEF PORTUGUES}
    //: Identificação (número único) do driver.
    {$ELSE}
    //: Unique protocol identification.
    {$ENDIF}
    property DriverID:Cardinal read PDriverID;

    {$IFDEF PORTUGUES}
    //: Tempo médio em millisegundos gasto atualizando valores dos tags e seus dependentes.
    {$ELSE}
    //: Average time in milliseconds used to update values of tags and their dependents.
    {$ENDIF}
    property AvgTagUpdateTime:Double read FUserUpdateTime;

    {$IFDEF PORTUGUES}
    //: Papel atual do driver no seu grupo redundante.
    {$ELSE}
    //: Current role of the driver in its redundant group.
    {$ENDIF}
    property RedundancyRole:TRedundancyRole read GetRedundancyRole;

    {$IFDEF PORTUGUES}
    {:
    Se o driver pode falar com o equipamento agora: fora da redundancia, como
    mestre e sempre em tempo de projeto; nao como seguidor ou procurando o mestre.
    }
    {$ELSE}
    {:
    Whether the driver may talk to the device now: outside the redundancy, as the
    master and always at design time; not as a follower or looking for the master.
    }
    {$ENDIF}
    function DeviceAccessAllowed:Boolean;

    {$IFDEF PORTUGUES}
    {:
    Se o equipamento esta' conectado. Num seguidor (ou procurando o mestre) e' o
    que o mestre informou pelo grupo redundante - falso sem mestre -; nos outros
    casos, a conexao deste processo (LocalDeviceConnected). Uma porta em espera
    responde isto em TCommPortDriver.ReallyActive.
    }
    {$ELSE}
    {:
    Whether the device is connected. On a follower (or while looking for the
    master) it is what the master told through the redundant group - false with
    no master -; otherwise, the connection of this process
    (LocalDeviceConnected). A port that stands by answers this in
    TCommPortDriver.ReallyActive.
    }
    {$ENDIF}
    function DeviceConnected:Boolean;

    {$IFDEF PORTUGUES}
    {:
    Redundancia: varios processos (ou maquinas) com o mesmo driver, e so' um,
    o mestre, fala com o equipamento; os outros recebem os valores dele.
    }
    {$ELSE}
    {:
    Redundancy: several processes (or machines) with the same driver, and only
    one, the master, talks to the device; the others get the values from it.
    }
    {$ENDIF}
    property Redundancy:TDriverRedundancy read FRedundancy write SetRedundancy;

    {$IFDEF PORTUGUES}
    //: Chamado (na thread principal) quando o papel do driver muda.
    {$ELSE}
    //: Called (on the main thread) when the role of the driver changes.
    {$ENDIF}
    property OnRedundancyRoleChange:TNotifyEvent read FOnRedundancyRoleChange write FOnRedundancyRoleChange;
  end;

var

  {$IFDEF PORTUGUES}
  {:
  Contador de drivers criados, usado para gerar nomes únicos dos eventos
  seções críticas e semaforos em ambiente Windows.

  @bold(Não altere o valor dessa variável.)
  }
  {$ELSE}
  {:
  Protocol driver counter, used to generate unique names of events, mutexes and
  semaphores on Windows platforms.

  @bold(Don't change the value of this variable.)
  }
  {$ENDIF}
   DriverCount:Cardinal;

implementation

uses dateutils, PLCTag, hsstrings, math, pascalScadaMTPCPU, pscadalog,
  redundancyagent;

{$IFDEF PORTUGUES}
//: Publica um pedido de escrita (lcTag, llDebug) com o tag como fonte e os valores.
{$ELSE}
//: Posts a write request (lcTag, llDebug) with the tag as the source and the values.
{$ENDIF}
procedure LogWriteRequest(Driver:TObject; const tagrec:TTagRec; const Values:TArrayOfDouble;
                          const Kind:String);
const
  MaxShown = 8;
var
  src:TObject;
  s:String;
  i:Integer;
begin
  if not PSLogWants(lcTag, llDebug) then exit;
  //the callback is a method of the tag that asked
  if Assigned(tagrec.CallBack) then
    src := TObject(TMethod(tagrec.CallBack).Data)
  else
    src := Driver;
  s := '';
  for i:=0 to Min(High(Values), MaxShown-1) do begin
    if i>0 then s := s+', ';
    s := s+FloatToStr(Values[i]);
  end;
  if Length(Values)>MaxShown then
    s := s+Format(', ... (%d values)', [Length(Values)]);
  PSLog(src, lcTag, llDebug, Format('%s write requested: [%s]', [Kind, s]));
end;

const
  //The longest, in ms, the update thread waits for the driver to read a tag whose time has come
  //(see TProtocolDriver.GetMultipleValues).
  MaxWaitForDueTag = 20;

////////////////////////////////////////////////////////////////////////////////
//             inicio da implementação de TProtocolDriver
//                 implementation of TProtocolDriver
////////////////////////////////////////////////////////////////////////////////

constructor TProtocolDriver.Create(AOwner:TComponent);
begin
  inherited Create(AOwner);
  FScanReadID  := 0;
  FScanWriteID := 0;
  FReadID      := 0;
  FWriteID     := 0;

  PUpdatingMultipleTags:=0;

  FReadOnly:=0;
  //atomic: a driver may be created outside the main thread, and two of them got one id
  PDriverID := InterLockedIncrement(DriverCount)-1;
  PTags:=TTagList.Create;

  FProtocolReady:=true;

  FReadCS := TCriticalSection.Create;
  FWriteCS:= TCriticalSection.Create;

  FPause := TCrossEvent.Create(true, true);

  PCallersCS := TCriticalSection.Create;
  FPortUseCS := TCriticalSection.Create;

  FRedundancyRole := Ord(rrStandalone);
  FRedundancy := TDriverRedundancy.Create(Self);
  FRedundancy.OnChange := @RedundancySettingsChanged;
  FRedundancy.OnTransportGone := @RedundancyTransportGone;

  PScanUpdateThread := TScanUpdate.Create(true, Self, @UpdateUserTime);
  {$IFNDEF WINCE}
  PScanUpdateThread.Priority:=tpHighest;
  {$ENDIF}
  PScanUpdateThread.LogOwner       := Self;
  PScanUpdateThread.OnGetValue     := @SafeGetValue;
  PScanUpdateThread.OnScanTags     := @GetMultipleValues;

  PScanReadThread := TScanThread.Create(true, PScanUpdateThread);
  {$IFNDEF WINCE}
  PScanReadThread.Priority:=tpTimeCritical;
  {$ENDIF}
  PScanReadThread.LogOwner           := Self;
  PScanReadThread.OnDoScanRead       := @SafeScanRead;
  PScanReadThread.OnDoScanWrite      := @SafeScanWrite;
  PScanReadThread.OnDoScanMultiWrite := @SafeScanMultiWrite;
  PScanReadThread.OnDoSingleScanRead := @SafeSingleScanRead;
end;

procedure TProtocolDriver.AfterConstruction;
begin
  Inherited AfterConstruction;
  PScanUpdateThread.WakeUp;

  PScanReadThread.WakeUp;
  PScanReadThread.WaitLoopStarts;

  //PScanWriteThread.WakeUp;
  //PScanWriteThread.WaitInit;
end;

destructor TProtocolDriver.Destroy;
var
  c:LongInt;
begin
  //the agent goes while the scan threads still run: leaving the master role removes the
  //shadow tags through the driver, and a follower's requests must fail, not hang
  if FRedundancyAgent<>nil then
    TRedundancyAgent(FRedundancyAgent).Shutdown;
  TThread.RemoveQueuedEvents(@DoRedundancyRoleChange);

  PScanReadThread.Terminate;
  PScanReadThread.WaitFor;
  PScanReadThread.Destroy;

  //PScanWriteThread.Terminate;
  //PScanWriteThread.WaitFor;
  //PScanWriteThread.Destroy;

  PScanUpdateThread.Terminate;
  PScanUpdateThread.WaitFor;
  PScanUpdateThread.Destroy;

  //so' um TPLCTag tem RemoveDriver: o driver aceita qualquer TTag escaneavel, e o
  //cast cego escrevia alem do fim dos que nao sao (corrompia o heap).
  //only a TPLCTag has RemoveDriver: the driver takes any scannable TTag, and the
  //blind cast wrote past the end of those that are not (it corrupted the heap).
  for c:=PTags.Count-1 downto 0 do
    if TObject(PTags.Items[c]) is TPLCTag then
      TPLCTag(PTags.Items[c]).RemoveDriver;

  SetCommPort(nil);

  FReadCS.Destroy;
  FWriteCS.Destroy;

  FPause.Destroy;
  
  FreeAndNil(PTags);
  PCallersCS.Destroy;
  FreeAndNil(FPortUseCS);
  FreeAndNil(FRedundancyAgent);
  FreeAndNil(FRedundancy);
  inherited Destroy;
end;


procedure TProtocolDriver.SetCommPort(CommPort:TCommPortDriver);
var
  oldPort:TCommPortDriver;
  changed:Boolean;
begin
  //first, before the driver's locks: the redundancy agent holds it while it tells the port
  //(and never takes the driver's locks then), so the port cannot go away under it
  FPortUseCS.Enter;
  try
    oldPort:=nil;
    changed:=false;
    try
      //tenta entrar no Mutex
      //try enter on mutex
      while not FPause.ResetEvent do
        CrossThreadSwitch;

      FWriteCS.Enter;
      FReadCS.Enter;

      //se for a mesma porta cai fora...
      //if is the same communication port, exit.
      if CommPort=PCommPort then exit;

      oldPort:=PCommPort;
      if PCommPort<>nil then begin
        if PCommPort.LockedBy=PDriverID then
          PCommPort.Unlock(PDriverID);
        PCommPort.DelProtocol(Self);
      end;

      if CommPort<>nil then begin
        CommPort.AddProtocol(Self);
      end;
      PCommPort := CommPort;
      changed:=true;
    finally
      FReadCS.Leave;
      FWriteCS.Leave;
      FPause.SetEvent;
    end;
    //redundancy: the old port may have lost its last driver that uses the device, the new
    //one may have only followers now (no driver lock held: a port may open here)
    if changed then begin
      if oldPort<>nil then oldPort.UpdateDeviceUse;
      if CommPort<>nil then CommPort.UpdateDeviceUse;
    end;
  finally
    FPortUseCS.Leave;
  end;
end;

procedure TProtocolDriver.DoAddTag(TagObj:TTag; TagValid:Boolean);
begin
  if PTags.IndexOf(TagObj)<>-1 then
    raise Exception.Create(STagAlreadyRegiteredWithThisDriver);

  PTags.Add(TagObj);

  (TagObj as IScanableTagInterface).SetTagValidity(TagValid);
end;

procedure TProtocolDriver.DoDelTag(TagObj:TTag);
begin
  if PTags.Count<=0 then exit;

  if PTags.IndexOf(TagObj)<>-1 then begin
    (TagObj as IScanableTagInterface).SetTagValidity(false);
    PTags.Remove(TagObj);
  end;
end;

procedure TProtocolDriver.AddTag(TagObj:TTag);
begin
  if not Supports(TagObj, IScanableTagInterface) then
    raise Exception.Create(SScanableNotSupported);

  try
    //tenta entrar no Mutex
    //try enter on mutex

    if InterLockedExchange(PUpdatingMultipleTags,PUpdatingMultipleTags)=0 then begin
      while not FPause.ResetEvent do
        CrossThreadSwitch;

      FWriteCS.Enter;
      FReadCS.Enter;
    end;

    DoAddTag(TagObj,false);
    if FRedundancyAgent<>nil then
      FRedundancyAgent.TagRegistered(TagObj);
  finally
    if InterLockedExchange(PUpdatingMultipleTags,PUpdatingMultipleTags)=0 then begin
      FReadCS.Leave;
      FWriteCS.Leave;
      while not FPause.SetEvent do
        CrossThreadSwitch;
    end;
  end;
end;

procedure TProtocolDriver.StartUpdateMultipleTags;
begin
  //if I'm the first starting this multiple tags update,
  //gets the mutexes
  if InterLockedIncrement(PUpdatingMultipleTags)=1 then begin
    while not FPause.ResetEvent do
      CrossThreadSwitch;

    FWriteCS.Enter;
    FReadCS.Enter;
  end;
end;

procedure TProtocolDriver.StopUpdateMultipleTags;
begin
  if InterLockedDecrement(PUpdatingMultipleTags)<=0 then begin

    FReadCS.Leave;
    FWriteCS.Leave;

    while not FPause.SetEvent do
      CrossThreadSwitch;

    InterLockedExchange(PUpdatingMultipleTags, 0);
  end;
end;

procedure TProtocolDriver.RemoveTag(TagObj:TTag);
begin
  try
    //tenta entrar no Mutex
    //try enter on mutex
    if InterLockedExchange(PUpdatingMultipleTags,PUpdatingMultipleTags)=0 then begin
      while not FPause.ResetEvent do
        CrossThreadSwitch;

      FWriteCS.Enter;
      FReadCS.Enter;
    end;

    DoDelTag(TagObj);
    if FRedundancyAgent<>nil then
      FRedundancyAgent.TagUnregistered(TagObj);
  finally
    if InterLockedExchange(PUpdatingMultipleTags,PUpdatingMultipleTags)=0 then begin
      FReadCS.Leave;
      FWriteCS.Leave;

      while not FPause.SetEvent do
        CrossThreadSwitch;
    end;
  end;
end;

procedure TProtocolDriver.DoExceptionIndexOut(index:LongInt);
begin
  if (index>=PTags.Count) then
    raise Exception.Create(SoutOfBounds);
end;

function TProtocolDriver.GetIsReadOnly: Boolean;
var
  FInReadOnlyMode: LongInt;
begin
  InterLockedExchange(FInReadOnlyMode,FReadOnly);
  Result:=FInReadOnlyMode=1;
end;

function TProtocolDriver.GetTagCount: LongInt;
begin
  //FCritical.Enter;
  try
    InterLockedExchange(Result, PTags.Count);
  finally
    //FCritical.Leave;
  end;
end;

function TProtocolDriver.GetTag(index:LongInt):TTag;
begin
  //FCritical.Enter;
  try
    DoExceptionIndexOut(index);
    result:=PTags[index];
  finally
    //FCritical.Leave;
  end;
end;

function TProtocolDriver.GetTagName(index:LongInt):AnsiString;
begin
  Result:='';
  //FCritical.Enter;
  try
    DoExceptionIndexOut(index);
    result:=PTags[index].Name;
  finally
    //FCritical.Leave;
  end;

end;

function TProtocolDriver.GetTagByName(Nome:AnsiString):TTag;
var
  c:LongInt;
begin
  Result := nil;
  //FCritical.Enter;
  try
    for c:=0 to PTags.Count-1 do
      if PTags.Items[c].Name = Nome then begin
        Result := PTags.Items[c];
        break;
      end;
  finally
    //FCritical.Leave;
  end;
end;

function TProtocolDriver.IsMyTag(TagObj:TTag):Boolean;
begin
  Result := false;
  //FCritical.Enter;
  try
    Result:=PTags.IndexOf(TagObj)<>-1;
  finally
    //FCritical.Leave;
  end;
end;

function TProtocolDriver.SingleScanRead(const tagrec: TTagRec): Cardinal;
var
   pkg:PScanReqRec;
begin
  try
    PCallersCS.Enter;
    //verifica se esta em edição, caso positivo evita o comando.
    //check if is in design-time
    if (csReading in ComponentState) or
       (csDestroying in ComponentState) then begin
       Result := 0;
       exit;
    end;

    //incrementa o contador de scanReads
    //zera o contador para evitar overflow;
    //
    //increment the scan read unique identification
    if FScanReadID=$FFFFFFFF then
       FScanReadID := 1
    else
       inc(FScanReadID);

    //cria um pacote de leitura por scan
    //creates the message of scan read
    New(pkg);
    //copia o TagRec
    //copy the tagrec
    pkg^.Tag:=tagrec;
    //copia o id da requisição
    //copy the request id
    pkg^.Tag.ID:=FScanReadID;
    //copia os valores
    //copy the values
    SetLength(pkg^.Values, 0);
    pkg^.RequestResult:=ioNone;
    pkg^.ClkMonotonicTStamp:=GetTickCount64;

    //posta uma mensagem de Leitura por Scan
    //send a message requesting a scanread
    if (PScanUpdateThread<>nil) then
      PScanReadThread.SingleScanRead(pkg);

    Result := FScanReadID;

  finally
    PCallersCS.Leave;
  end;
end;

function TProtocolDriver.ScanWrite(const tagrec:TTagRec; const Values:TArrayOfDouble):Cardinal;
var
   pkg:PScanReqRec;
begin
  LogWriteRequest(Self, tagrec, Values, 'scan');
  //read only protocol.
  if GetIsReadOnly then begin
    //o callback e' opcional em toda a API: testar antes de chamar, como faz o
    //caminho normal logo abaixo.
    //the callback is optional all over the API: test before calling it, the
    //same way the normal path below does.
    if assigned(tagrec.CallBack) then
      tagrec.CallBack(0, Values,GetTickCount64,tcScanWrite,ioReadOnlyProtocol,tagrec.RealOffset);
    Result:=0;
    exit;
  end;

  try
    PCallersCS.Enter;
    //verifica se esta em edição, caso positivo evita o comando.
    //check if is in design-time.
    if (csReading in ComponentState) or
       (csDestroying in ComponentState) then begin
       Result := 0;
       exit;
    end;

    //incrementa o contador de ScanWrites
    //zera o contador para evitar overflow;
    //
    //increment the scan write unique identification
    if FScanWriteID=$FFFFFFFF then
       FScanWriteID := 1
    else
       inc(FScanWriteID);
       
    //cria um pacote de escrita por scan
    //creates the message of scan write
    New(pkg);
    FillByte(pkg^,SizeOf(Pkg^),0);
    //copia o TagRec
    //copy the tagrec
    pkg^.Tag:=tagrec;
    pkg^.Tag.Path:=tagrec.Path;
    //copia o id da requisição
    //copy the request id
    pkg^.Tag.ID:=FScanWriteID;
    //copia os valores
    //copy the values
    pkg^.Values := Values;
    pkg^.RequestResult:=ioNone;
    pkg^.ClkMonotonicTStamp:=GetTickCount64;

    //posta uma mensagem de Escrita por Scan
    //send the scanwrite message to thread.
    if (PScanReadThread<>nil) then begin
      PScanReadThread.ScanWrite(pkg);
      CrossThreadSwitch;
    end;

    Result := FScanWriteID;
  finally
    PCallersCS.Leave;
  end;
end;

procedure TProtocolDriver.Read(const tagrec:TTagRec);
var
  res:TProtocolIOResult;
  Values:TArrayOfDouble;
begin
  if RedundancyFollows then begin
    if FRedundancyAgent<>nil then
      res:=FRedundancyAgent.FollowerRead(tagrec, Values, true)
    else
      res:=ioGatewayUnavailable;
    if assigned(tagrec.CallBack) then
      tagrec.CallBack(0, Values,GetTickCount64,tcRead,res,tagrec.RealOffset);
    exit;
  end;
  try
    //tenta entrar no Mutex
    //try enter on mutex
    while not FPause.ResetEvent do
      CrossThreadSwitch;

    FWriteCS.Enter;
    FReadCS.Enter;
    res := DoRead(tagrec,Values,true);
    if assigned(tagrec.CallBack) then
      tagrec.CallBack(0, Values,GetTickCount64,tcRead,res,tagrec.RealOffset);
  finally
    FReadCS.Leave;
    FWriteCS.Leave;
    FPause.SetEvent;
    SetLength(Values,0);
  end;
end;

procedure TProtocolDriver.Write(const tagrec:TTagRec; const Values:TArrayOfDouble);
var
  res:TProtocolIOResult;
begin
  LogWriteRequest(Self, tagrec, Values, 'sync');
  if GetIsReadOnly then begin
    //vide ScanWrite: callback opcional, testar antes de chamar.
    //see ScanWrite: the callback is optional, test before calling it.
    if assigned(tagrec.CallBack) then
      tagrec.CallBack(0, Values,GetTickCount64,tcWrite,ioReadOnlyProtocol,tagrec.RealOffset);
    exit;
  end;

  if RedundancyFollows then begin
    if FRedundancyAgent<>nil then
      res:=FRedundancyAgent.FollowerWrite(tagrec, Values, true)
    else
      res:=ioGatewayUnavailable;
    if assigned(tagrec.CallBack) then
      tagrec.CallBack(0, Values,GetTickCount64,tcWrite,res,tagrec.RealOffset);
    exit;
  end;

  try
    //tenta entrar no Mutex
    //try enter on mutex
    while not FPause.ResetEvent do
      CrossThreadSwitch;

    FWriteCS.Enter;
    FReadCS.Enter;

    res := DoWrite(tagrec,Values,true);
    if assigned(tagrec.CallBack) then
      tagrec.CallBack(0, Values,GetTickCount64,tcWrite,res,tagrec.RealOffset);
  finally
    FReadCS.Leave;
    FWriteCS.Leave;
    FPause.SetEvent;
  end;
end;

procedure TProtocolDriver.DoMultiWrite(var Writes:TMultiWriteArray; Sync:Boolean);
var
  i:LongInt;
begin
  for i:=0 to High(Writes) do
    Writes[i].Result := DoWrite(Writes[i].Tag, Writes[i].Values, Sync);
end;

procedure TProtocolDriver.MultiWrite(var Writes:TMultiWriteArray);
var
  i:LongInt;
begin
  if Length(Writes)=0 then exit;
  for i:=0 to High(Writes) do
    LogWriteRequest(Self, Writes[i].Tag, Writes[i].Values, 'sync (multiple)');

  if GetIsReadOnly then begin
    for i:=0 to High(Writes) do begin
      Writes[i].Result := ioReadOnlyProtocol;
      //vide Write: callback opcional, testar antes de chamar.
      //see Write: the callback is optional, test before calling it.
      if assigned(Writes[i].Tag.CallBack) then
        Writes[i].Tag.CallBack(0, Writes[i].Values, GetTickCount64, tcWrite, ioReadOnlyProtocol, Writes[i].Tag.RealOffset);
    end;
    exit;
  end;

  if RedundancyFollows then begin
    if FRedundancyAgent<>nil then
      FRedundancyAgent.FollowerMultiWrite(Writes, true)
    else
      for i:=0 to High(Writes) do
        Writes[i].Result:=ioGatewayUnavailable;
    for i:=0 to High(Writes) do
      if assigned(Writes[i].Tag.CallBack) then
        Writes[i].Tag.CallBack(0, Writes[i].Values, GetTickCount64, tcWrite, Writes[i].Result, Writes[i].Tag.RealOffset);
    exit;
  end;

  try
    //tenta entrar no Mutex
    //try enter on mutex
    while not FPause.ResetEvent do
      CrossThreadSwitch;

    FWriteCS.Enter;
    FReadCS.Enter;

    DoMultiWrite(Writes, true);
    for i:=0 to High(Writes) do
      if assigned(Writes[i].Tag.CallBack) then
        Writes[i].Tag.CallBack(0, Writes[i].Values, GetTickCount64, tcWrite, Writes[i].Result, Writes[i].Tag.RealOffset);
  finally
    FReadCS.Leave;
    FWriteCS.Leave;
    FPause.SetEvent;
  end;
end;

function TProtocolDriver.ScanMultiWrite(const Writes:TMultiWriteArray):Cardinal;
var
  multi:PScanMultiReqRec;
  pkg:PScanReqRec;
  i:LongInt;
begin
  Result := 0;
  if Length(Writes)=0 then exit;
  for i:=0 to High(Writes) do
    LogWriteRequest(Self, Writes[i].Tag, Writes[i].Values, 'scan (multiple)');

  //read only protocol.
  if GetIsReadOnly then begin
    for i:=0 to High(Writes) do
      if assigned(Writes[i].Tag.CallBack) then
        Writes[i].Tag.CallBack(0, Writes[i].Values, GetTickCount64, tcScanWrite, ioReadOnlyProtocol, Writes[i].Tag.RealOffset);
    exit;
  end;

  try
    PCallersCS.Enter;
    //verifica se esta em edição, caso positivo evita o comando.
    //check if is in design-time.
    if (csReading in ComponentState) or
       (csDestroying in ComponentState) then
       exit;

    New(multi);
    SetLength(multi^.Requests, Length(Writes));
    for i:=0 to High(Writes) do begin
      //cada item e' um pedido de escrita por scan completo, igual ao de ScanWrite: e' assim
      //que o resultado chega ao tag pelo mesmo caminho de sempre.
      //each item is a complete scan write request, the same as ScanWrite's: that is how the
      //result reaches the tag through the usual path.
      if FScanWriteID=$FFFFFFFF then
         FScanWriteID := 1
      else
         inc(FScanWriteID);

      New(pkg);
      FillByte(pkg^,SizeOf(Pkg^),0);
      pkg^.Tag:=Writes[i].Tag;
      pkg^.Tag.Path:=Writes[i].Tag.Path;
      pkg^.Tag.ID:=FScanWriteID;
      pkg^.Values := Writes[i].Values;
      pkg^.RequestResult:=ioNone;
      pkg^.ClkMonotonicTStamp:=GetTickCount64;
      multi^.Requests[i] := pkg;
      if i=0 then
        Result := FScanWriteID;
    end;

    if (PScanReadThread<>nil) then begin
      PScanReadThread.ScanMultiWrite(multi);
      CrossThreadSwitch;
    end else begin
      for i:=0 to High(multi^.Requests) do
        Dispose(multi^.Requests[i]);
      SetLength(multi^.Requests, 0);
      Dispose(multi);
      Result := 0;
    end;
  finally
    PCallersCS.Leave;
  end;
end;

function TProtocolDriver.LiteralTagAddress(aTag: TTag; aBlockTag: TTag):AnsiString;
begin
  Result:='';
end;

procedure TProtocolDriver.OpenTagEditor(InsertHook: TAddTagInEditorHook;
  CreateProc: TCreateTagProc);
begin
  raise Exception.Create('This protocol driver do not have a Tag Builder tool defined.');
end;

function TProtocolDriver.HasTabBuilderEditor: Boolean;
begin
  Result:=False;
end;

function TProtocolDriver.SupportsListTags: Boolean;
begin
  Result:=false;
end;

function TProtocolDriver.ListTags(out Tags: TPLCTagInfoArray; ForceReload: Boolean): TProtocolIOResult;
begin
  SetLength(Tags, 0);
  Result:=ioIllegalFunction;
end;

procedure TProtocolDriver.CommPortCallBack(var Result:TIOPacket);
begin
  if Result.Res2<>nil then
     CopyIOPacket(Result,PIOPacket(Result.Res2)^);
  if Result.res1 is TCrossEvent then
     TCrossEvent(Result.res1).SetEvent;
end;

procedure TProtocolDriver.CopyIOPacket(const Source:TIOPacket; var Dest:TIOPacket);
begin
  Dest.PacketID := Source.PacketID;
  Dest.WriteIOResult := Source.WriteIOResult;
  Dest.ToWrite := Source.ToWrite;
  Dest.Written := Source.Written;
  Dest.WriteRetries := Source.WriteRetries;
  Dest.DelayBetweenCommand := Source.DelayBetweenCommand;
  Dest.ReadIOResult := Source.ReadIOResult;
  Dest.ToRead := Source.ToRead;
  Dest.Received := Source.Received;
  Dest.ReadRetries := Source.ReadRetries;
  SetLength(Dest.BufferToRead, 0);
  SetLength(Dest.BufferToWrite, 0);
  Dest.BufferToRead := Source.BufferToRead;
  Dest.BufferToWrite:= Source.BufferToWrite;
  Dest.Res1 := Source.Res1;
  Dest.Res2 := Source.Res2;
end;

procedure TProtocolDriver.SafeScanRead(Sender:TObject; var NeedSleep:LongInt);
begin
   //a follower (or a driver looking for its master) never talks to the device
   if RedundancyFollows then begin
     NeedSleep:=20;
     exit;
   end;
   try
      FPause.WaitFor($FFFFFFFF);
      FWriteCS.Enter;
      FReadCS.Enter;
      DoScanRead(Sender, NeedSleep);
   finally
      FReadCS.Leave;
      FWriteCS.Leave;
      CrossThreadSwitch;
   end;
end;

function  TProtocolDriver.SafeScanWrite(const TagRec:TTagRec; const values:TArrayOfDouble):TProtocolIOResult;
begin

  if GetIsReadOnly then begin
    Result:=ioReadOnlyProtocol;
    exit;
  end;

  if RedundancyFollows then begin
    if FRedundancyAgent<>nil then
      Result:=FRedundancyAgent.FollowerWrite(TagRec, values, false)
    else
      Result:=ioGatewayUnavailable;
    exit;
  end;

  try
    //tenta entrar no Mutex
    //try enter on mutex
    while not FPause.ResetEvent do
      CrossThreadSwitch;

    FWriteCS.Enter;
    FReadCS.Enter;

    Result := DoWrite(TagRec,values,false)
  finally
    FReadCS.Leave;
    FWriteCS.Leave;
    FPause.SetEvent;
  end;
end;

procedure TProtocolDriver.SafeScanMultiWrite(const Requests:TScanReqRecArray);
var
  Writes:TMultiWriteArray;
  i:LongInt;
begin
  if GetIsReadOnly then begin
    for i:=0 to High(Requests) do
      Requests[i]^.RequestResult := ioReadOnlyProtocol;
    exit;
  end;

  SetLength(Writes, Length(Requests));
  for i:=0 to High(Requests) do begin
    Writes[i].Tag := Requests[i]^.Tag;
    Writes[i].Values := Requests[i]^.Values;
    Writes[i].Result := ioNone;
  end;

  if RedundancyFollows then begin
    if FRedundancyAgent<>nil then
      FRedundancyAgent.FollowerMultiWrite(Writes, false)
    else
      for i:=0 to High(Writes) do
        Writes[i].Result:=ioGatewayUnavailable;
    for i:=0 to High(Requests) do
      Requests[i]^.RequestResult := Writes[i].Result;
    exit;
  end;

  try
    //tenta entrar no Mutex
    //try enter on mutex
    while not FPause.ResetEvent do
      CrossThreadSwitch;

    FWriteCS.Enter;
    FReadCS.Enter;

    DoMultiWrite(Writes, false);
  finally
    FReadCS.Leave;
    FWriteCS.Leave;
    FPause.SetEvent;
  end;

  for i:=0 to High(Requests) do
    Requests[i]^.RequestResult := Writes[i].Result;
end;

function  TProtocolDriver.SafeSingleScanRead(var TagRec:TTagRec; var values:TArrayOfDouble):TProtocolIOResult;
begin
  if RedundancyFollows then begin
    if FRedundancyAgent<>nil then
      Result:=FRedundancyAgent.FollowerRead(TagRec, values, false)
    else
      Result:=ioGatewayUnavailable;
    exit;
  end;
  try
    //tenta entrar no Mutex
    //try enter on mutex
    while not FPause.ResetEvent do
      CrossThreadSwitch;

    FWriteCS.Enter;
    FReadCS.Enter;

    Result := DoRead(TagRec,values,false)
  finally
    FReadCS.Leave;
    FWriteCS.Leave;
    FPause.SetEvent;
  end;
end;

procedure TProtocolDriver.SafeGetValue(const TagRec:TTagRec; var values:TScanReadRec);
begin
  try
    //tenta entrar no Mutex
    //try enter on mutex
    while not FPause.ResetEvent do
      CrossThreadSwitch;

    FReadCS.Enter;

    if RedundancyFollows then begin
      if (FRedundancyAgent=nil) or (not Assigned(TagRec.CallBack)) or
         (not FRedundancyAgent.FollowerGetValue(TTag(TMethod(TagRec.CallBack).Data), values, 0)) then begin
        values.LastQueryResult:=ioGatewayUnavailable;
        values.ClkMonotonicTStamp:=GetTickCount64;
      end;
    end else
      DoGetValue(TagRec,values);
  finally
    FReadCS.Leave;
    FPause.SetEvent;
  end;
end;

function  TProtocolDriver.GetMultipleValues(var MultiValues:TArrayOfScanUpdateRec):LongInt;
var
  t, valueSet, IntTagCount:LongInt;
  first:Boolean;
  tagiface:IScanableTagInterface;
  tr:TTagRec;
  remainingMs, waitDue:Int64;
  ScanReadRec:TScanReadRec;
  doneOne, PortError, PortRecovered, follows:Boolean;
  ErrorStatus: TProtocolIOResult;
  agent:TRedundancyDriverHooks;
begin
  doneOne:=false;
  //(it was never set: whether the first tag counted depended on what the stack held)
  first:=true;
  try
    Result:=0;
    valueSet:=-1;
    
    //tenta entrar no Mutex
    //try enter on mutex
    while not FPause.ResetEvent do
      CrossThreadSwitch;

    FReadCS.Enter;

    if ComponentState*[csDestroying]<>[] then exit;
    PortError:=false;
    follows:=RedundancyFollows;
    agent:=FRedundancyAgent;

    //a follower does not use its port: the values come from the master
    if NeedsExternalPort and not follows then begin
      if (PCommPort=nil) then begin
        PortError:=true;
        ErrorStatus:=ioNullCommPort;
      end else begin
        if (PCommPort.ReallyActive=false) then begin
          PortError:=true;
          ErrorStatus:=ioCommPortClosed;
        end;
      end;
    end;

    IntTagCount := TagCount;
    PortRecovered := PPortWasInError and (not PortError);
    PPortWasInError := PortError;

    for t:=0 to TagCount-1 do begin
      //Supports with the out parameter, not "as": the cast goes through a hidden temporary
      //that holds the tag too and is only released in the epilogue, after the lock (see below)
      //the master reads the tags of its followers too, but they are not delivered here
      if (agent<>nil) and agent.IsShadowTag(Tag[t]) then continue;
      if Supports(Tag[t], IScanableTagInterface, tagiface) then begin
        if tagiface.IsValidTag then begin

          if PReadSomethingAlways then
            remainingMs:=tagiface.RemainingMiliseconds
          else
            remainingMs:=tagiface.RemainingMilisecondsForNextScan;

          //se o tempo restante é maior que zero
          //if the remaining time is greater than zero.
          if remainingMs>0 then begin
            if first then begin
              Result:=remainingMs;
              first:=false;
            end else
              Result := Min(remainingMs, Result);
          end;

          //A driver that reads tags ahead of their time (PDeliverReadAhead) may have a value newer
          //than the tag's own for a tag that is not due: it is handed over too, without changing
          //the wait above.
          if (remainingMs<=0) or (PDeliverReadAhead and PReadSomethingAlways) then begin

            tagiface.BuildTagRec(tr,0,0);
            SetLength(ScanReadRec.Values, tr.Size);
            if PortError then begin
              ScanReadRec.ClkMonotonicTStamp:=GetTickCount64;
              ScanReadRec.LastQueryResult:=ErrorStatus;
              ScanReadRec.Offset:=0;
              ScanReadRec.ReadFaults:=0;
              ScanReadRec.ReadsOK:=0;
              ScanReadRec.RealOffset:=0;
            end else if follows then begin
              //nothing from the master yet: not handed over (stamp 0)
              if (agent=nil) or (not agent.FollowerGetValue(Tag[t], ScanReadRec, tagiface.GetLastUpdateTimestamp)) then begin
                ScanReadRec.ClkMonotonicTStamp:=0;
                ScanReadRec.LastQueryResult:=ioNone;
              end;
            end else
              DoGetValue(tr, ScanReadRec);

            //The port came back after an outage: the stamp of what the driver read can be older than
            //the stamp of the last error handed to the tag (the error is stamped when it is handed
            //over, the pass may have started with the port still closed). The tag would drop that
            //value and, for a tag that is only told when its value changes, keep the old one for
            //good. The first pass after the outage hands over what the driver has, newer or not.
            if PortRecovered and (ScanReadRec.LastQueryResult=ioOk) and
               (ScanReadRec.ClkMonotonicTStamp<=tagiface.GetLastUpdateTimestamp) then
              ScanReadRec.ClkMonotonicTStamp:=tagiface.GetLastUpdateTimestamp+1;

            if (remainingMs<=0) and (ScanReadRec.ClkMonotonicTStamp<=tagiface.GetLastUpdateTimestamp) then begin
              //A tag whose time has come and that the driver has not read yet. It must not be left
              //out of the wait: if only the tags that got a value counted, a slow tag that did
              //(1000 ms) made the update thread sleep ~1 s while a fast one (15 ms) sat there
              //waiting for its turn - its value then reached the screen once a second. A fraction
              //of its update time (never over MaxWaitForDueTag, never under 1) is the longest it
              //has to wait for the driver to read it.
              waitDue:=tagiface.GetUpdateTime div 4;
              if waitDue>MaxWaitForDueTag then waitDue:=MaxWaitForDueTag;
              if waitDue<1 then waitDue:=1;
              if first then begin
                Result:=waitDue;
                first:=false;
              end else
                Result:=Min(waitDue, Result);
            end;

            if ScanReadRec.ClkMonotonicTStamp>tagiface.GetLastUpdateTimestamp then begin
              //calcula o tempo para a proxima atualização
              if first then begin
                 Result:=tagiface.GetUpdateTime-(GetTickCount64 - ScanReadRec.ClkMonotonicTStamp);
                 first:=false;
               end else
                 Result := Min(tagiface.GetUpdateTime-(GetTickCount64 - ScanReadRec.ClkMonotonicTStamp), Result);

              doneOne:=true;
              inc(valueSet);
              SetLength(MultiValues,valueSet+1);

              MultiValues[valueSet].LastResult        :=ScanReadRec.LastQueryResult;
              MultiValues[valueSet].CallBack          :=tr.CallBack;
              MultiValues[valueSet].Values            :=ScanReadRec.Values;
              MultiValues[valueSet].ClkMonotonicTStamp:=ScanReadRec.ClkMonotonicTStamp;
            end;
          end;
        end;
      end;
    end;

  finally
    //The last tag's interface must go before the lock does: once FReadCS is free, RemoveTag
    //may let the tag be destroyed (the 50 ms below gave it all the time it needed), and the
    //_Release of the function's epilogue then ran on a freed object - an access violation
    //that also skipped the finalization of ScanReadRec (24 bytes leaked) and was swallowed
    //by the update loop (ut.scanlog ATagDestroyedWhileTheDriverWaitsIsNotTouchedAfterwards).
    tagiface:=nil;
    FReadCS.Leave;
    FPause.SetEvent;
    if (ErrorStatus in [ioNullCommPort, ioCommPortClosed]) or (IntTagCount<=0) then
      Sleep(50);
  end;
end;

function  TProtocolDriver.GetPortOpenedEvent:TNotifyEvent;
begin
  Result := @DoPortOpened;
end;

function  TProtocolDriver.GetPortClosedEvent:TNotifyEvent;
begin
  Result := @DoPortClosed;
end;

function  TProtocolDriver.GetPortDisconnectedEvent:TNotifyEvent;
begin
  Result := @DoPortDisconnected;
end;

function  TProtocolDriver.NotifyThisEvents:TNotifyThisEvents;
begin
  Result:=[];
end;

function TProtocolDriver.NeedsExternalPort: Boolean;
begin
  Result:=true;
end;

procedure TProtocolDriver.DoPortOpened(Sender: TObject);
begin
  try
    //tenta entrar no Mutex
    //try enter on mutex
    while not FPause.ResetEvent do
      CrossThreadSwitch;

    FWriteCS.Enter;
    FReadCS.Enter;

    PortOpened(Sender);
  finally
    FReadCS.Leave;
    FWriteCS.Leave;
    FPause.SetEvent;
  end;
end;

procedure TProtocolDriver.DoPortClosed(Sender: TObject);
begin
  try
    //tenta entrar no Mutex
    //try enter on mutex
    while not FPause.ResetEvent do
      CrossThreadSwitch;

    FWriteCS.Enter;
    FReadCS.Enter;

    PortClosed(Sender);
  finally
    FReadCS.Leave;
    FWriteCS.Leave;
    FPause.SetEvent;
  end;
end;

procedure TProtocolDriver.DoPortDisconnected(Sender: TObject);
begin
  try
    //tenta entrar no Mutex
    //try enter on mutex
    while not FPause.ResetEvent do
      CrossThreadSwitch;

    FWriteCS.Enter;
    FReadCS.Enter;

    PortDisconnected(Sender);
  finally
    FReadCS.Leave;
    FWriteCS.Leave;
    FPause.SetEvent;
  end;
end;

procedure TProtocolDriver.DoPortRemoved(Sender:TObject);
begin
  if CommunicationPort=Sender then
    CommunicationPort:=nil;
end;

procedure TProtocolDriver.SetIsReadOnly(AValue: Boolean);
begin
  if AValue then
    InterLockedExchange(FReadOnly,1)
  else
    InterLockedExchange(FReadOnly, 0);
end;

procedure TProtocolDriver.UpdateUserTime(usertime: Double);
begin
  FUserUpdateTime:=usertime;
end;

procedure TProtocolDriver.HighLatencyOperationWillBegin(Sender: TObject);
begin
  FReadCS.Leave;
end;

procedure TProtocolDriver.HighLatencyOperationWasEnded(Sender: TObject);
begin
  FReadCS.Enter;
end;

procedure TProtocolDriver.PortOpened(Sender: TObject);
begin

end;

procedure TProtocolDriver.PortClosed(Sender: TObject);
begin

end;

procedure TProtocolDriver.PortDisconnected(Sender: TObject);
begin

end;

procedure TProtocolDriver.SetRedundancy(AValue:TDriverRedundancy);
begin
  FRedundancy.Assign(AValue);
end;

procedure TProtocolDriver.RedundancySettingsChanged(Sender:TObject);
var
  old:TRedundancyRole;
begin
  //at design time there is no redundancy: the driver stays standalone (the Tag Builders
  //and the editors talk to the device through it)
  if csDesigning in ComponentState then exit;

  //no scan while a redundant driver has not found its role (also while it is loaded)
  old:=GetRedundancyRole;
  if FRedundancy.Mode<>rmDisabled then begin
    if old=rrStandalone then begin
      InterLockedExchange(FRedundancyRole, Ord(rrElecting));
      RedundancyAccessChanged(old, rrElecting);
    end;
  end else if FRedundancyAgent=nil then begin
    InterLockedExchange(FRedundancyRole, Ord(rrStandalone));
    RedundancyAccessChanged(old, rrStandalone);
  end;

  if [csLoading, csReading, csDesigning, csDestroying]*ComponentState<>[] then exit;
  StartRedundancyAgent;
end;

procedure TProtocolDriver.Loaded;
begin
  inherited Loaded;
  if [csDesigning]*ComponentState<>[] then exit;
  StartRedundancyAgent;
end;

procedure TProtocolDriver.StartRedundancyAgent;
var
  c:LongInt;
  agent:TRedundancyAgent;
begin
  if FRedundancyAgent=nil then begin
    if FRedundancy.Mode=rmDisabled then exit;
    agent:=TRedundancyAgent.Create(Self);
    //the tags already registered (loaded before the driver, for instance) are told at once,
    //and no AddTag/RemoveTag can slip between the list and the agent taking over
    try
      while not FPause.ResetEvent do
        CrossThreadSwitch;
      FWriteCS.Enter;
      FReadCS.Enter;
      FRedundancyAgent:=agent;
      for c:=0 to PTags.Count-1 do
        agent.TagRegistered(PTags.Items[c]);
    finally
      FReadCS.Leave;
      FWriteCS.Leave;
      FPause.SetEvent;
    end;
  end;
  TRedundancyAgent(FRedundancyAgent).SettingsChanged;
end;

function TProtocolDriver.GetRedundancyRole:TRedundancyRole;
begin
  Result:=TRedundancyRole(InterLockedExchangeAdd(FRedundancyRole, 0));
end;

function TProtocolDriver.RedundancyFollows:Boolean;
begin
  Result:=GetRedundancyRole in [rrElecting, rrFollower];
end;

procedure TProtocolDriver.SetRedundancyRole(NewRole:TRedundancyRole);
var
  old:TRedundancyRole;
begin
  try
    while not FPause.ResetEvent do
      CrossThreadSwitch;
    FWriteCS.Enter;
    FReadCS.Enter;
    old:=TRedundancyRole(InterLockedExchange(FRedundancyRole, Ord(NewRole)));
  finally
    FReadCS.Leave;
    FWriteCS.Leave;
    FPause.SetEvent;
  end;
  if old=NewRole then exit;
  RedundancyAccessChanged(old, NewRole);
  if PSLogWants(lcConnection, llInfo) then
    PSLog(Self, lcConnection, llInfo, Format('redundancy role: %s -> %s',
          [RedundancyRoleName(old), RedundancyRoleName(NewRole)]));
  if Assigned(FOnRedundancyRoleChange) and not (csDestroying in ComponentState) then
    TThread.Queue(nil, @DoRedundancyRoleChange);
end;

function TProtocolDriver.AccessOf(Role:TRedundancyRole):Boolean;
begin
  Result:=Role in [rrStandalone, rrMaster];
end;

function TProtocolDriver.DeviceAccessAllowed:Boolean;
begin
  Result:=(csDesigning in ComponentState) or AccessOf(GetRedundancyRole);
end;

procedure TProtocolDriver.DeviceAccessChanged(Allowed:Boolean);
begin
end;

procedure TProtocolDriver.RedundancyTransportGone(Sender:TObject);
begin
  //the transport (a TRedundancyManager) is being destroyed: the agent lets go of it before
  //this returns, then starts again on the default transport
  if FRedundancyAgent<>nil then
    TRedundancyAgent(FRedundancyAgent).DetachTransport;
  //the owner is going too: nothing to start again
  if not (csDestroying in ComponentState) then
    RedundancySettingsChanged(Self);
end;

function TProtocolDriver.LocalDeviceConnected:Boolean;
var
  port:TCommPortDriver;
begin
  port:=PCommPort;
  Result:=(port<>nil) and port.LocalReallyActive;
end;

procedure TProtocolDriver.SetMasterDeviceConnected(AValue:Boolean);
begin
  if InterLockedExchange(FMasterDeviceConnected, Ord(AValue))=Ord(AValue) then exit;
  if csDestroying in ComponentState then exit;
  //a port standing by shows it (ReallyActive and its events)
  FPortUseCS.Enter;
  try
    if PCommPort<>nil then
      PCommPort.MasterDeviceStateChanged;
  finally
    FPortUseCS.Leave;
  end;
end;

function TProtocolDriver.DeviceConnected:Boolean;
begin
  if RedundancyFollows then
    Result:=InterLockedExchangeAdd(FMasterDeviceConnected, 0)<>0
  else
    Result:=LocalDeviceConnected;
end;

procedure TProtocolDriver.RedundancyAccessChanged(OldRole, NewRole:TRedundancyRole);
var
  allowed:Boolean;
begin
  allowed:=AccessOf(NewRole);
  if AccessOf(OldRole)=allowed then exit;
  if csDestroying in ComponentState then exit;
  //a connection of the driver's own goes before the port, as the port goes before it
  //comes back: the device never sees the old master and the new one at once from here
  if not allowed then
    try
      DeviceAccessChanged(false);
    except
      on E:Exception do
        PSLog(Self, lcConnection, llError, 'DeviceAccessChanged raised '+E.ClassName+': '+E.Message);
    end;
  FPortUseCS.Enter;
  try
    if PCommPort<>nil then
      PCommPort.UpdateDeviceUse;
  finally
    FPortUseCS.Leave;
  end;
  if allowed then
    try
      DeviceAccessChanged(true);
    except
      on E:Exception do
        PSLog(Self, lcConnection, llError, 'DeviceAccessChanged raised '+E.ClassName+': '+E.Message);
    end;
end;

procedure TProtocolDriver.DoRedundancyRoleChange;
begin
  if Assigned(FOnRedundancyRoleChange) then
    FOnRedundancyRoleChange(Self);
end;

procedure TProtocolDriver.RedundancyGetValues(const Recs:array of TTagRec; var Values:array of TScanReadRec);
var
  i:LongInt;
  err:TProtocolIOResult;
  portError:Boolean;
begin
  try
    while not FPause.ResetEvent do
      CrossThreadSwitch;
    FReadCS.Enter;

    portError:=false;
    err:=ioNone;
    if NeedsExternalPort then begin
      if PCommPort=nil then begin
        portError:=true;
        err:=ioNullCommPort;
      end else if not PCommPort.ReallyActive then begin
        portError:=true;
        err:=ioCommPortClosed;
      end;
    end;

    for i:=0 to High(Recs) do begin
      SetLength(Values[i].Values, Recs[i].Size);
      Values[i].Offset:=Recs[i].OffSet;
      Values[i].RealOffset:=Recs[i].RealOffset;
      Values[i].ReadsOK:=0;
      Values[i].ReadFaults:=0;
      Values[i].ClkMonotonicTStamp:=0;
      Values[i].LastQueryResult:=ioNone;
      if portError then begin
        Values[i].LastQueryResult:=err;
        Values[i].ClkMonotonicTStamp:=GetTickCount64;
      end else
        DoGetValue(Recs[i], Values[i]);
    end;
  finally
    FReadCS.Leave;
    FPause.SetEvent;
  end;
end;

function TProtocolDriver.RedundancyWrite(const TagRec:TTagRec; const Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult;
begin
  LogWriteRequest(Self, TagRec, Values, 'redundancy follower');
  if GetIsReadOnly then exit(ioReadOnlyProtocol);
  if RedundancyFollows then exit(ioGatewayUnavailable);
  try
    while not FPause.ResetEvent do
      CrossThreadSwitch;
    FWriteCS.Enter;
    FReadCS.Enter;
    Result:=DoWrite(TagRec, Values, Sync);
  finally
    FReadCS.Leave;
    FWriteCS.Leave;
    FPause.SetEvent;
  end;
end;

procedure TProtocolDriver.RedundancyMultiWrite(var Writes:TMultiWriteArray; Sync:Boolean);
var
  i:LongInt;
  res:TProtocolIOResult;
begin
  for i:=0 to High(Writes) do
    LogWriteRequest(Self, Writes[i].Tag, Writes[i].Values, 'redundancy follower (multiple)');
  res:=ioNone;
  if GetIsReadOnly then
    res:=ioReadOnlyProtocol
  else if RedundancyFollows then
    res:=ioGatewayUnavailable;
  if res<>ioNone then begin
    for i:=0 to High(Writes) do
      Writes[i].Result:=res;
    exit;
  end;
  try
    while not FPause.ResetEvent do
      CrossThreadSwitch;
    FWriteCS.Enter;
    FReadCS.Enter;
    DoMultiWrite(Writes, Sync);
  finally
    FReadCS.Leave;
    FWriteCS.Leave;
    FPause.SetEvent;
  end;
end;

function TProtocolDriver.RedundancyRead(const TagRec:TTagRec; out Values:TArrayOfDouble; Sync:Boolean):TProtocolIOResult;
begin
  Values:=nil;
  if RedundancyFollows then exit(ioGatewayUnavailable);
  try
    while not FPause.ResetEvent do
      CrossThreadSwitch;
    FWriteCS.Enter;
    FReadCS.Enter;
    Result:=DoRead(TagRec, Values, Sync);
  finally
    FReadCS.Leave;
    FWriteCS.Leave;
    FPause.SetEvent;
  end;
end;

initialization

DriverCount:=1;

end.
