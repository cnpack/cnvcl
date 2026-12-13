program ChnConvert;

uses
  Forms,
  UnitChnConvert in 'UnitChnConvert.pas' {ChnConvertForm},
  CnChinese in '..\..\..\Source\Common\CnChinese.pas',
  CnBase64 in '..\..\..\Source\Crypto\CnBase64.pas',
  CnNative in '..\..\..\Source\Crypto\CnNative.pas';

{$R *.RES}

begin
  Application.Initialize;
  Application.Title := 'CnChinese Convert Demo';
  Application.CreateForm(TChnConvertForm, ChnConvertForm);
  Application.Run;
end.
