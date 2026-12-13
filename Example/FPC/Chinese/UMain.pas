unit UMain;

{ CnChinese 简繁转换 FPC/Lazarus 示例：
  Lazarus 的 TMemo.Text 是 UTF-8 编码的 AnsiString，因此流程为：
    UTF8Decode -> CnSimplifiedToTraditionalW / CnTraditionalToSimplifiedW
    -> UTF8Encode
  其中 WideString 版转换接口在所有编译器版本下均可用（包括 FPC），
  内部走 Unicode 桥（CP936/CP950）完成转换，与 ConvertZ 8.02 逐字节一致。 }

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  StdCtrls, ExtCtrls, LCLProc, CnChinese;

type
  TChnConvertForm = class(TForm)
    MemoSrc: TMemo;
    PanelMid: TPanel;
    BtnS2T: TButton;
    BtnT2S: TButton;
    MemoDst: TMemo;
    procedure BtnS2TClick(Sender: TObject);
    procedure BtnT2SClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
  end;

var
  ChnConvertForm: TChnConvertForm;

implementation

{$R *.lfm}

procedure TChnConvertForm.FormCreate(Sender: TObject);
begin
  BtnS2T.Caption := '简到繁';
  BtnT2S.Caption := '繁到简';
  MemoSrc.Lines.Clear;
  MemoSrc.Lines.Add('头发和发财不同，面包与面条有别，皇后出宫，后果自负。');
  MemoSrc.Lines.Add('乾隆的宫殿干燥，一公里外的台面上，老板冲茶计划划船，面孔干干净净。');
  MemoDst.Lines.Clear;
end;

procedure TChnConvertForm.BtnS2TClick(Sender: TObject);
var
  Ws: WideString;
begin
  Ws := UTF8Decode(MemoSrc.Text);
  Ws := CnSimplifiedToTraditionalW(Ws);
  MemoDst.Text := UTF8Encode(Ws);
end;

procedure TChnConvertForm.BtnT2SClick(Sender: TObject);
var
  Ws: WideString;
begin
  Ws := UTF8Decode(MemoDst.Text);
  Ws := CnTraditionalToSimplifiedW(Ws);
  MemoSrc.Text := UTF8Encode(Ws);
end;

end.
