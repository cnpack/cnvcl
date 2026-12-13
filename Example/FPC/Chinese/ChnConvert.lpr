program ChnConvert;

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

uses
{$IFnDEF FPC}
{$ELSE}
  Interfaces,
{$ENDIF}
  Forms,
  UMain in 'uMain.pas' {ChnConvertForm},
  CnChinese in '..\..\..\Source\Common\CnChinese.pas',
  CnBase64 in '..\..\..\Source\Crypto\CnBase64.pas',
  CnNative in '..\..\..\Source\Crypto\CnNative.pas';

{$R *.res}

begin
  Application.Initialize;
  Application.Title := 'CnChinese Convert Demo (FPC)';
  Application.CreateForm(TChnConvertForm, ChnConvertForm);
  Application.Run;
end.
