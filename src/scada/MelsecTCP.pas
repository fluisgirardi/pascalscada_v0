{$i ../common/language.inc}
{$IFDEF PORTUGUES}
{:
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  @abstract(Implementa o driver MC PROTOCOL.)
}
{$ELSE}
{:
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  @abstract(Unit that implements the MC PROTOCOL driver.)
}
{$ENDIF}

unit MelsecTCP;

{$IFDEF FPC}
{$mode delphi}
{$IFDEF DEBUG}
  {$DEFINE FDEBUG}
{$ENDIF}
{$ENDIF}

interface

uses
  MelsecDriver, Tag, commtypes, Classes;

type
  TMelsecTCPDriver = class(TMelsecDriver)
  protected
    function  EncodePkg(TagObj:TTagRec; ToWrite:TArrayOfDouble; var ResultLen:LongInt):BYTES; override;
    function  DecodePkg(pkg:TIOPacket; out values:TArrayOfDouble):TProtocolIOResult; override;
    function RemainingBytesWrite(buffer: BYTES): LongInt; override;
    function RemainingBytesRead(buffer:BYTES; TagObj:TTagRec): LongInt; override;
    function PlcDeviceType(memReadWriteFunction: integer): integer; override;
  public
  constructor Create(AOwner: TComponent); override;
  published
    property ReadSomethingAlways;
    property Output_M_MaxHole;
    property Output_SM_MaxHole;
    property Output_L_MaxHole;
    property Output_F_MaxHole;
    property Output_V_MaxHole;
    property Output_X_MaxHole;
    property Output_Y_MaxHole;
    property Output_B_MaxHole;
    property Register_D_MaxHole;
    property Register_SD_MaxHole;
    property PLCSeries;
  end;

implementation

uses Math, PLCMemoryManager, SysUtils{$IFDEF FDEBUG}, LCLProc{$ENDIF};

{ TMelsecTCPDriver }

constructor TMelsecTCPDriver.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  PInternalDelayBetweenCmds:=0;
  PFirstRequestLen:=9;
  PFuncByteOffset:=11;
  PCRCLen:=0;
end;

function TMelsecTCPDriver.DecodePkg(pkg: TIOPacket;
  out values: TArrayOfDouble): TProtocolIOResult;
var
   i,c,c2,plc:LongInt;
   address, len:Cardinal;
   endcode:LongInt;
   umValor:TArrayOfDouble;
   foundPLC:Boolean;
   {$IFDEF FDEBUG}
   debug:string;
   {$ENDIF}
begin
  //o pedido e' montado pelo proprio driver e diz o que foi perguntado: leitura
  //e escrita de bit ocupam 22 bytes, escrita de palavra 23. Sem eles os testes
  //abaixo indexariam o vetor fora dos seus limites.
  //the request is built by the driver itself and says what was asked: reads and
  //bit writes are 22 bytes long, word writes 23. Without them the tests below
  //would index the array out of bounds.
  if Length(pkg.BufferToWrite)<22 then begin
    Result:=ioDriverError;
    exit;
  end;

  //se algumas das IOs falhou,
  //if some IO fail.
  Result:=ioOk;
  case pkg.WriteIOResult of
    iorTimeOut:
      Result:=ioTimeOut;
    iorNotReady,
    iorNone:
      Result:=ioDriverError;
    iorPortError:
      Result := ioCommError;
  end;

  if (Result=ioOk)then
    case pkg.ReadIOResult of
      iorTimeOut:
        Result:=ioTimeOut;
      iorNotReady,
      iorNone:
        Result:=ioDriverError;
      iorPortError:
        Result := ioCommError;
    end;

  //a resposta tem 11 bytes de cabecalho antes do primeiro dado: subcabecalho,
  //rede, CLP, modulo de E/S, estacao, tamanho e o codigo de termino.
  //the response header is 11 bytes long before the first data byte.
  if (Result=ioOk) AND (Length(pkg.BufferToRead)<11) then
    Result := ioCommError;

  //se o endereco retornado nao conferem com o selecionado...
  //if the address in the incoming packet is different of the requested
  if (Result=ioOk) AND (pkg.BufferToWrite[6]<>pkg.BufferToRead[6]) then begin
    {$IFDEF FDEBUG}
    debug := '';
    for c := 0 to High(pkg.BufferToRead) do
      debug := debug + IntToHex(pkg.BufferToRead[c], 2);
    DebugLn('Pacotes diferem no endereço. Hex do pacote recebido:');
    DebugLn(debug);
    {$ENDIF}
    Result := ioCommError;
  end;

  //codigo de termino: zero e' sucesso, qualquer outro valor e' recusa do CLP
  //e o que vem atras dele nao e' dado.
  //end code: zero means success, anything else is a refusal from the PLC and
  //what follows it is not data.
  if (Result=ioOk) then begin
    endcode := pkg.BufferToRead[9] + (pkg.BufferToRead[10] shl 8);
    if endcode<>0 then
      Result := ioPLCError;
  end;

  //procura o plc
  //search de PLC
  foundPLC := false;
  for plc := 0 to High(PMelsecPLC) do
    //if PMelsecPLC[plc].Station = pkg.BufferToWrite[6] then begin
    if PMelsecPLC[plc].Station = 1 then begin
      foundPLC := true;
      break;
    end;

  //endereco e quantidade saem do pedido e valem tanto para gravar os valores
  //quanto para marcar a falha na area, entao ficam fora do if de resultado -
  //os ramos de falha os usavam sem nunca terem atribuido valor a eles.
  //address and length come from the request and are needed both to store the
  //values and to mark the fault, so they are computed outside the result test.
  address := 0;
  len     := 0;
  if Length(pkg.BufferToWrite)>=22 then begin
    address := pkg.BufferToWrite[15] + (pkg.BufferToWrite[16] shl 8) + (pkg.BufferToWrite[17] shl 16);
    if (pkg.BufferToWrite[12] = 4) then  //leitura / read
      len := pkg.BufferToWrite[19]
    else
      len := (pkg.BufferToWrite[10] shl 8) + pkg.BufferToWrite[11];
  end;

  //comeca a decodificar o pacote...
  //decodes the packet.

  //se for bit
  if (pkg.BufferToWrite[13] = 1) then //byte
  begin
    if (pkg.BufferToWrite[12] = 20) then //escrita
    begin
      if Result=ioOk then
      begin
        SetLength(values,len);

        //a escrita de bit monta um pedido de 22 bytes, entao o indice 22 nao
        //existe nele - ler os dois era passar do fim do vetor.
        //a bit write builds a 22 byte request, so index 22 is not there -
        //reading both was running past the end of the array.
        i := 0;
        while (i<len) do
        begin
           values[i] := pkg.BufferToWrite[21];
           inc(i);
        end;

        if Length(PMelsecPLC)>0 then
        begin
          case pkg.BufferToWrite[18] of
            144: PMelsecPLC[0].OutPuts_M.SetValues(address,len,1,Values,Result);
            145: PMelsecPLC[0].OutPuts_SM.SetValues(address,len,1,Values,Result);
            146: PMelsecPLC[0].OutPuts_L.SetValues(address,len,1,Values,Result);
            147: PMelsecPLC[0].OutPuts_F.SetValues(address,len,1,Values,Result);
            148: PMelsecPLC[0].OutPuts_V.SetValues(address,len,1,Values,Result);
            156: PMelsecPLC[0].OutPuts_X.SetValues(address,len,1,Values,Result);
            157: PMelsecPLC[0].OutPuts_Y.SetValues(address,len,1,Values,Result);
            160: PMelsecPLC[0].OutPuts_B.SetValues(address,len,1,Values,Result);
          end;
        end;
      end
      else
        if foundPLC then
        begin
          case pkg.BufferToWrite[18] of
            144: PMelsecPLC[plc].OutPuts_M.SetFault(address,len,1,Result);
            145: PMelsecPLC[plc].OutPuts_SM.SetFault(address,len,1,Result);
            146: PMelsecPLC[plc].OutPuts_L.SetFault(address,len,1,Result);
            147: PMelsecPLC[plc].OutPuts_F.SetFault(address,len,1,Result);
            148: PMelsecPLC[plc].OutPuts_V.SetFault(address,len,1,Result);
            156: PMelsecPLC[plc].OutPuts_X.SetFault(address,len,1,Result);
            157: PMelsecPLC[plc].OutPuts_Y.SetFault(address,len,1,Result);
            160: PMelsecPLC[plc].OutPuts_B.SetFault(address,len,1,Result);
          end;
        end;
    end;

    if (pkg.BufferToWrite[12] = 4) then //leitura
    begin
      //acerta onde vao ser colocados os valores decodificados...
      //where the data decoded will be stored.
      if Result=ioOk then
      begin
        SetLength(Values,len);
        SetLength(umValor,1);

        for I := 0 to len - 1 do
        begin
          c2 := (i div 2) + 11;
          if c2>=Length(pkg.BufferToRead) then begin
            //resposta mais curta do que o pedido: o que falta nao foi lido
            //response shorter than the request: the rest was not read
            Result := ioCommError;
            break;
          end;
          if (i mod 2 = 0) then
            umValor[0]:= byte(pkg.BufferToRead[c2] shr 4)
          else
          begin
            c := LongInt(byte(pkg.BufferToRead[c2]));
            if c = 17 then
              c := 1;
            if c = 16 then
              c := 0;
            umValor[0] := c;
          end;
          Values[i] := umValor[0];
          if Length(PMelsecPLC)>0 then
          begin
            case pkg.BufferToWrite[18] of
              144: PMelsecPLC[0].OutPuts_M.SetValues(address,1,1,umValor,Result);
              145: PMelsecPLC[0].OutPuts_SM.SetValues(address,1,1,umValor,Result);
              146: PMelsecPLC[0].OutPuts_L.SetValues(address,1,1,umValor,Result);
              147: PMelsecPLC[0].OutPuts_F.SetValues(address,1,1,umValor,Result);
              148: PMelsecPLC[0].OutPuts_V.SetValues(address,1,1,umValor,Result);
              156: PMelsecPLC[0].OutPuts_X.SetValues(address,1,1,umValor,Result);
              157: PMelsecPLC[0].OutPuts_Y.SetValues(address,1,1,umValor,Result);
              160: PMelsecPLC[0].OutPuts_B.SetValues(address,1,1,umValor,Result);
            end;
          end;
          address := address + 1;
        end;
      end
      else
        if foundPLC then
        begin
          case pkg.BufferToWrite[18] of
            144: PMelsecPLC[0].OutPuts_M.SetFault(address,len,1,Result);
            145: PMelsecPLC[0].OutPuts_SM.SetFault(address,len,1,Result);
            146: PMelsecPLC[0].OutPuts_L.SetFault(address,len,1,Result);
            147: PMelsecPLC[0].OutPuts_F.SetFault(address,len,1,Result);
            148: PMelsecPLC[0].OutPuts_V.SetFault(address,len,1,Result);
            156: PMelsecPLC[0].OutPuts_X.SetFault(address,len,1,Result);
            157: PMelsecPLC[0].OutPuts_Y.SetFault(address,len,1,Result);
            160: PMelsecPLC[0].OutPuts_B.SetFault(address,len,1,Result);
          end;
        end;
    end;
  end;








  ///////////////////////////////////////
  /// se for float
  if (pkg.BufferToWrite[13] = 0) then //float
  begin
    //escrita
    if (pkg.BufferToWrite[12] = 20) then //escrita
    begin
      if Result=ioOk then
      begin
        SetLength(values,len);

        i := 0;
        while (i<len) do
        begin
          if Length(pkg.BufferToWrite)>=23 then
            values[i] := pkg.BufferToWrite[21] + pkg.BufferToWrite[22]
          else
            values[i] := pkg.BufferToWrite[21];
          inc(i);
        end;

        if Length(PMelsecPLC)>0 then
        begin
          case pkg.BufferToWrite[18] of
            168: PMelsecPLC[0].Registers_D.SetValues(address,len,1,Values,Result);
            169: PMelsecPLC[0].Registers_SD.SetValues(address,len,1,Values,Result);
          end;
        end;
      end
      else
        if foundPLC then
        begin
          case pkg.BufferToWrite[18] of
            168: PMelsecPLC[plc].Registers_D.SetFault(address,len,1,Result);
            169: PMelsecPLC[plc].Registers_SD.SetFault(address,len,1,Result);
          end;
        end;
    end;

    //leitura
    if (pkg.BufferToWrite[12] = 4) then //leitura
    begin
      if Result=ioOk then
      begin
        SetLength(Values,len);
        SetLength(umValor,1);

        for i:=0 to Len-1 do
        begin
          if (12+i*2)>=Length(pkg.BufferToRead) then begin
            //resposta mais curta do que o pedido: o que falta nao foi lido
            //response shorter than the request: the rest was not read
            Result := ioCommError;
            break;
          end;
          umValor[0]:=(LongInt(pkg.BufferToRead[11+(i*2)])) + LongInt(pkg.BufferToRead[12+i*2] shl 8);
          Values[i]:=umValor[0];

          if Length(PMelsecPLC)>0 then
          begin
            case pkg.BufferToWrite[18] of
              168: PMelsecPLC[0].Registers_D.SetValues(address,1,1,umValor,Result);
              169: PMelsecPLC[0].Registers_SD.SetValues(address,1,1,umValor,Result);
            end;
          end;
          address := address + 1;
        end;

      end
      else
        if foundPLC then
        begin
          case pkg.BufferToWrite[18] of
            168: PMelsecPLC[0].Registers_D.SetFault(address,len,1,Result);
            169: PMelsecPLC[0].Registers_SD.SetFault(address,len,1,Result);
          end;
        end;
    end;
  end;
end;

function TMelsecTCPDriver.EncodePkg(TagObj: TTagRec; ToWrite: TArrayOfDouble;
  var ResultLen: Integer): BYTES;
var
  NetworkNumber, PcNumber, IoNumber, ChannelNumber, CpuTimer,
  iMainCommand, iSubCommand, frame, dataLength: integer;
begin
  //checa se é um pacote de escrita de valores ou de leitura
  //que está sendo codificado.
  //
  //Verify if is packet to write data on device that is being encoded.

  //de leitura de valores...
  //read data from slave.
  if ToWrite=nil then
  begin
    case TagObj.ReadFunction of
      $01..$08: begin
        //codifica pedido de leitura de entradas, saidas,
        //bloco de registradores e registrador simples.
        //encode a packet to read input, outputs, register or analog registers
        frame         := 80;
        networkNumber := 0;
        PcNumber      := 255;
        IoNumber      := 1023;
        ChannelNumber := 0;
        dataLength    := 12;
        CpuTimer      := 16;
        iMainCommand  := 1025;
        iSubCommand   := 1;

        SetLength(Result,22);
        Result[00] := frame;
        Result[01] := frame shr 8;
        Result[02] := NetworkNumber;
        Result[03] := PcNumber;
        Result[04] := IoNumber;
        Result[05] := IoNumber shr 8;
        Result[06] := ChannelNumber;
        Result[07] := dataLength;
        Result[08] := dataLength shr 8;
        Result[09] := CpuTimer;
        Result[10] := CpuTimer shr 8;
        Result[11] := iMainCommand;
        Result[12] := iMainCommand shr 8;
        Result[13] := iSubCommand;
        Result[14] := iSubCommand shr 8;

        Result[15] := TagObj.Address;
        Result[16] := TagObj.Address shr 8;
        Result[17] := TagObj.Address shr 16;
        Result[18] := PlcDeviceType(TagObj.ReadFunction);
        Result[19] := TagObj.Size;
        Result[20] := TagObj.Size shr 8;
        Result[21] := 0;
      end;

      $09,$10: begin
        //codifica pedido de leitura de entradas, saidas,
        //bloco de registradores e registrador simples.
        //
        //encode a packet to read input, outputs, register or analog registers
        //valores fixos
        frame         := 80;
        networkNumber := 0;
        PcNumber      := 255;
        IoNumber      := 1023;
        ChannelNumber := 0;
        CpuTimer      := 16;
        iMainCommand  := 1025;
        dataLength    := 12;
        iSubCommand   := 0;

        SetLength(Result,22);
        Result[00] := frame;
        Result[01] := frame shr 8;
        Result[02] := NetworkNumber;
        Result[03] := PcNumber;
        Result[04] := IoNumber; //size of the packet, bHi
        Result[05] := IoNumber shr 8; //size of the packet, bLo
        Result[06] := ChannelNumber;
        Result[07] := dataLength;
        Result[08] := dataLength shr 8;
        Result[09] := CpuTimer;
        Result[10] := CpuTimer shr 8;
        Result[11] := iMainCommand;
        Result[12] := iMainCommand shr 8;
        Result[13] := iSubCommand;
        Result[14] := iSubCommand shr 8;

        Result[15] := TagObj.Address;
        Result[16] := TagObj.Address shr 8;
        Result[17] := TagObj.Address shr 16;
        Result[18] := PlcDeviceType(TagObj.ReadFunction);
        Result[19] := TagObj.Size;
        Result[20] := TagObj.Size shr 8;
        Result[21] := 0;
      end;

      else
      begin
        SetLength(Result,0);
      end;
    end;

    // Calcula o tamanho do pacote resposta
    // computes the size of the incoming packet.
    case TagObj.ReadFunction of
      $01..$08:
        ResultLen := 9 +(TagObj.Size div 8)+IfThen((TagObj.Size mod 8)<>0,1,0);
      $09..$10:
        ResultLen := 9+(TagObj.Size*2);
      else
      begin
        ResultLen := 0;
      end;
    end;
  end
  else
  begin
    case TagObj.WriteFunction of
      $01..$08: begin
        //escreve uma saida...
        //encodes a packet to write a single coil.
        frame         := 80;
        networkNumber := 0;
        PcNumber      := 255;
        IoNumber      := 1023;
        ChannelNumber := 0;
        CpuTimer      := 16;
        iMainCommand  := 5121;
        dataLength    := 13;
        iSubCommand   := 1;

        SetLength(Result,22);
        Result[00] := frame;
        Result[01] := frame shr 8;
        Result[02] := NetworkNumber;
        Result[03] := PcNumber;
        Result[04] := IoNumber; //size of the packet, bHi
        Result[05] := IoNumber shr 8; //size of the packet, bLo
        Result[06] := ChannelNumber;
        Result[07] := dataLength;
        Result[08] := dataLength shr 8;
        Result[09] := CpuTimer;
        Result[10] := CpuTimer shr 8;
        Result[11] := iMainCommand;
        Result[12] := iMainCommand shr 8;
        Result[13] := iSubCommand;
        Result[14] := iSubCommand shr 8;

        Result[15] := TagObj.Address;
        Result[16] := TagObj.Address shr 8;
        Result[17] := TagObj.Address shr 16;
        Result[18] := PlcDeviceType(TagObj.WriteFunction);
        Result[19] := $01;
        Result[20] := byte($00 shr 8);
        if Trunc(ToWrite[0]) = 0 then
          Result[21] := byte(0)
        else
          Result[21] := byte(16);
        Result[22] := 0;
      end;

      $09,$10: begin
        //PFirstRequestLen := 9;
        //codifica pedido de leitura de entradas, saidas,
        //bloco de registradores e registrador simples.
        //
        //encode a packet to read input, outputs, register or analog registers
        //valores fixos
        frame         := 80;
        networkNumber := 0;
        PcNumber      := 255;
        IoNumber      := 1023;
        ChannelNumber := 0;
        CpuTimer      := 16;
        iMainCommand  := 5121;
        dataLength    := 14;
        iSubCommand   := 0;

        SetLength(Result,23);
        Result[00] := frame;
        Result[01] := frame shr 8;
        Result[02] := NetworkNumber;
        Result[03] := PcNumber;
        Result[04] := IoNumber; //size of the packet, bHi
        Result[05] := IoNumber shr 8; //size of the packet, bLo
        Result[06] := ChannelNumber;
        Result[07] := dataLength;
        Result[08] := dataLength shr 8;
        Result[09] := CpuTimer;
        Result[10] := CpuTimer shr 8;
        Result[11] := iMainCommand;
        Result[12] := iMainCommand shr 8;
        Result[13] := iSubCommand;
        Result[14] := iSubCommand shr 8;

        Result[15] := TagObj.Address;
        Result[16] := TagObj.Address shr 8;
        Result[17] := TagObj.Address shr 16;
        Result[18] := PlcDeviceType(TagObj.WriteFunction);
        Result[19] := $01;
        Result[20] := $00;
        Result[21] := Trunc(ToWrite[0]);
        Result[22] := Trunc(ToWrite[0]) shr 8;
        Result[23] := 0;
      end;
      else
      begin
        SetLength(Result,0);
      end;
    end;
    // Calcula o tamanho do pacote resposta
    // computes the size of the incoming packet.
    case TagObj.WriteFunction of
      $01..$10:
        ResultLen := 12;
      else
      begin
        ResultLen := 0;
      end;
    end;
  end;
end;

function TMelsecTCPDriver.PlcDeviceType(memReadWriteFunction: integer): integer;
begin
  case memReadWriteFunction of
    $01: Result := $90; //memory M
    $02: Result := $91; //memory SM
    $03: Result := $92; //memory L
    $04: Result := $93; //memory F
    $05: Result := $94; //memory V
    $06: Result := $9C; //memory X
    $07: Result := $9D; //memory Y
    $08: Result := $A0; //memory B
//    $09: Result := $A1; //memory SB
//    $11: Result := $A2; //memory DX
//    $12: Result := $A3; //memory DY
    $09: Result := $A8; //memory D
    $10: Result := $A9; //memory SD
  end;
end;

function TMelsecTCPDriver.RemainingBytesWrite(buffer: BYTES): LongInt;
begin
  if buffer[7] = 4 then
    Result := 4
  else
    Result := 3;
  if buffer[7] = 2 then
    Result := 0;
  if buffer[2] = 166 then
    Result := 7;
  if buffer[2] = 208 then
    Result := 6;
end;

function TMelsecTCPDriver.RemainingBytesRead(buffer: BYTES;
  TagObj: TTagRec): LongInt;
var
  qttags: integer;
begin
  if (TagObj.ReadFunction in [1,2,3,4,5,6,7,8]) then //bytes
  begin
    Result := 2;
    if buffer[2] = 208 then
      Result := 4;
    if buffer[2] = 166 then
      Result := 5;
    if ((buffer[0] = 0) and (buffer[1] = 0) and (buffer[2] = 0)) then
      Result := 6;
    qttags := TagObj.Size;
    if qttags <= 2 then
      Result := Result + 1
    else
    begin
      if (qttags mod 2 <> 0) then
        Result := Result + 1;
      Result := Result + (qttags div 2);
    end;
  end;
  if (TagObj.ReadFunction in [9,10,16]) then //float
  begin
    Result := 3;
    if buffer[2] = 208 then
      Result := 5;
    if buffer[2] = 166 then
      Result := 6;
    if buffer[7] = 2 then
      Result := 0;
    qttags := TagObj.Size;
    Result := Result + (qttags * 2) - 1
  end;
end;

end.
