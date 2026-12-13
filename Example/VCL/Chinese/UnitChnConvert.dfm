object ChnConvertForm: TChnConvertForm
  Left = 220
  Top = 130
  Width = 745
  Height = 545
  Caption = 'Simplified/Traditional Chinese Convert Demo'
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'MS Sans Serif'
  Font.Style = []
  OldCreateOrder = False
  OnCreate = FormCreate
  PixelsPerInch = 96
  TextHeight = 13
  object MemoSrc: TMemo
    Left = 0
    Top = 0
    Width = 737
    Height = 217
    Align = alTop
    ScrollBars = ssVertical
    TabOrder = 0
  end
  object PanelMid: TPanel
    Left = 0
    Top = 217
    Width = 737
    Height = 45
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 1
    object BtnS2T: TButton
      Left = 32
      Top = 8
      Width = 120
      Height = 29
      TabOrder = 0
      OnClick = BtnS2TClick
    end
    object BtnT2S: TButton
      Left = 200
      Top = 8
      Width = 120
      Height = 29
      TabOrder = 1
      OnClick = BtnT2SClick
    end
  end
  object MemoDst: TMemo
    Left = 0
    Top = 262
    Width = 737
    Height = 251
    Align = alClient
    ScrollBars = ssVertical
    TabOrder = 2
  end
end
