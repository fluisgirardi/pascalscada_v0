{$i ../src/common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Apoio aos testes: carrega um componente do texto de um form.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Propriedades renomeadas ou removidas continuam sendo lidas de forms antigos
  (DefineProperties). Para provar isso, o teste escreve o form como o IDE o
  gravava e o carrega no componente.
}
{$ELSE}
{:
  @abstract(Test support: loads a component from the text of a form.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Renamed or removed properties are still read from old forms
  (DefineProperties). To prove it, the test writes the form the way the IDE
  saved it and loads it into the component.
}
{$ENDIF}
unit testsupport.streaming;

{$mode objfpc}{$H+}

interface

uses
  Classes;

//: Loads Instance from FormText, the text form of an .lfm ("object X: TClass ... end").
procedure LoadFromFormText(Instance:TComponent; const FormText:String);

implementation

procedure LoadFromFormText(Instance:TComponent; const FormText:String);
var
  Text, Bin:TMemoryStream;
  S:AnsiString;
begin
  S:=FormText;
  Text:=TMemoryStream.Create;
  Bin:=TMemoryStream.Create;
  try
    if S<>'' then
      Text.WriteBuffer(S[1], Length(S));
    Text.Position:=0;
    ObjectTextToBinary(Text, Bin);
    Bin.Position:=0;
    Bin.ReadComponent(Instance);
  finally
    Text.Free;
    Bin.Free;
  end;
end;

end.
