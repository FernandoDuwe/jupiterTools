unit uJupiterRichMemoScript;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, jupiterScript, JupiterApp, JupiterConsts, PascalScript,
  uPSComponent;

type

  { TJupiterRichMemoScript }

  TJupiterRichMemoScript = class(TJupiterScriptLibrary)
  protected
    function Internal_GetName : String; override;
  public
    procedure DoCompile(prSender: TPSScript); override;
    function AnalyseCode: TJupiterScriptAnalyserList; override;
  end;

implementation

{ TJupiterRichMemoScript }

function TJupiterRichMemoScript.Internal_GetName: String;
begin
  Result := 'Jupiter.RichMemo';
end;

procedure TJupiterRichMemoScript.DoCompile(prSender: TPSScript);
begin
  inherited DoCompile(prSender);
end;

function TJupiterRichMemoScript.AnalyseCode: TJupiterScriptAnalyserList;
begin
  Result := inherited AnalyseCode;
end;

end.

