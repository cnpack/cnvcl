unit UnitChnConvert;

{ CnChinese 简繁转换示例：
  - Unicode 编译器（D2009+）调用 string 重载的 CnSimplifiedToTraditional /
    CnTraditionalToSimplified（内部经 Unicode 桥转换）
  - 非 Unicode 编译器（D5-D2007）调用 AnsiString 重载的 CnGbkToBig5 /
    CnBig5ToGbk（直接按字节转换）
  注意：非 Unicode 编译器下 TMemo 按 ANSI（简体中文系统为 CP936）显示，
  转换出的 Big5 字节在界面上会显示为其他汉字，属于 ANSI 系统显示限制，
  转换本身仍逐字节正确；繁->简时取回的是原始 Big5 字节，结果不受影响。 }

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  StdCtrls, ExtCtrls, CnChinese;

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

{$R *.DFM}

procedure TChnConvertForm.FormCreate(Sender: TObject);
begin
{$IFDEF UNICODE}
  Caption := Caption + ' (Unicode)';
{$ELSE}
  Caption := Caption + ' (Ansi)';
{$ENDIF}
  BtnS2T.Caption := '简到繁';
  BtnT2S.Caption := '繁到简';
  MemoSrc.Lines.Clear;
  MemoSrc.Lines.Add('头发和发财不同，面包与面条有别，皇后出宫，后果自负。');
  MemoSrc.Lines.Add('乾隆的宫殿干燥，一公里外的台面上，老板冲茶计划划船，面孔干干净净。');
  MemoDst.Lines.Clear;
end;

procedure TChnConvertForm.BtnS2TClick(Sender: TObject);
begin
{$IFDEF UNICODE}
  // Unicode 编译器：直接转换 Unicode 字符串（内部经 CP936/CP950 桥）
  MemoDst.Text := CnSimplifiedToTraditional(MemoSrc.Text);
{$ELSE}
  // 非 Unicode 编译器：AnsiString（GBK）到 Big5 逐字节转换
  MemoDst.Text := CnGbkToBig5(MemoSrc.Text);
{$ENDIF}
end;

procedure TChnConvertForm.BtnT2SClick(Sender: TObject);
begin
{$IFDEF UNICODE}
  MemoSrc.Text := CnTraditionalToSimplified(MemoDst.Text);
{$ELSE}
  MemoSrc.Text := CnBig5ToGbk(MemoDst.Text);
{$ENDIF}
end;

end.
