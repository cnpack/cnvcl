{******************************************************************************}
{                                                                              }
{                       CnPack For Delphi/C++Builder                           }
{                     中国人自己的开放源码第三方开发包                         }
{                   (C)Copyright 2001-2026 CnPack 开发组                       }
{                   ------------------------------------                       }
{                                                                              }
{            本开发包是开源的自由软件，您可以遵照 CnPack 的发布协议来修        }
{        改和重新发布这一程序。                                                }
{                                                                              }
{            发布这一开发包的目的是希望它有用，但没有任何担保。甚至没有        }
{        适合特定目的而隐含的担保。更详细的情况请参阅 CnPack 发布协议。        }
{                                                                              }
{            您应该已经和开发包一起收到一份 CnPack 发布协议的副本。如果        }
{        还没有，可访问我们的网站：                                            }
{                                                                              }
{            网站地址：https://www.cnpack.org                                  }
{            电子邮件：master@cnpack.org                                       }
{                                                                              }
{******************************************************************************}

unit CnJPEG;
{* |<PRE>
===============================================================================
* 单元名称：CnJPEG
* 单元说明：JPEG (JFIF) 图像格式读写单元
*           纯 Pascal 实现 JPEG 编解码，不依赖外部 DLL
*           支持 Baseline/Progressive JPEG 的读取和写入
*           通过 TGraphic 继承接入 Delphi TPicture 体系
* 开发平台：PWin98SE + Delphi 5.0
* 兼容平台：Delphi 5~最新版、FPC
* 操作系统：Windows / MacOS (FPC)
* 修改记录：2026.12.20 V1.1
*               编码时写进文件的量化表不再多排一次 ZigZag，缩放改成和 libjpeg 相同的整数运算
*               解码时按 JFIF、Adobe APP14 和分量编号判断三个分量是按 YCbCr 还是按 RGB 存的
*               CMYK 文件的换算改成 R = C × K ÷ 255，降采样的三个分量按各自的采样因子插值
*               缩放解码的逆变换改成和 libjpeg 相同的算法，输出的是整个块里对应小方块的平均
*               渐进式解码：非交错扫描按实际的块数走，DC 精化位或进系数，AC 精化按 RS 码、符号位、
*               修正位的顺序读，重启间隔按单元计，不合规的扫描组织拒绝
*               渐进式编码：AC 首扫先取绝对值再移位，精化扫描的修正位不再丢、顺序改正，
*               AC 扫描按实际的块数走，每个扫描按实际用到的符号各建一张 Huffman 表
*           2026.06.29 V1.0
*               创建单元
===============================================================================
|</PRE>}

interface

{$I CnPack.inc}

uses
  Windows, SysUtils, Classes, Graphics, CnNative;

const
  // JPEG Marker 常量
  CN_JPEG_SOI   = $FFD8;  // Start of Image
  CN_JPEG_EOI   = $FFD9;  // End of Image
  CN_JPEG_SOS   = $FFDA;  // Start of Scan
  CN_JPEG_DQT   = $FFDB;  // Define Quantization Table
  CN_JPEG_DHT   = $FFC4;  // Define Huffman Table
  CN_JPEG_DRI   = $FFDD;  // Define Restart Interval
  CN_JPEG_SOF0  = $FFC0;  // Baseline DCT
  CN_JPEG_SOF1  = $FFC1;  // Extended DCT
  CN_JPEG_SOF2  = $FFC2;  // Progressive DCT
  CN_JPEG_APP0  = $FFE0;  // JFIF
  CN_JPEG_APP1  = $FFE1;  // EXIF
  CN_JPEG_APP14 = $FFEE;  // Adobe
  CN_JPEG_COM   = $FFFE;  // Comment
  CN_JPEG_RST0  = $FFD0;  // Restart Marker 0
  CN_JPEG_RST7  = $FFD7;  // Restart Marker 7
  CN_JPEG_TEM   = $FF01;  // Temporary marker

  // 标准 JPEG ZigZag 扫描顺序
  CN_JPEG_ZIGZAG_ORDER: array[0..63] of Byte = (
     0,  1,  8, 16,  9,  2,  3, 10,
    17, 24, 32, 25, 18, 11,  4,  5,
    12, 19, 26, 33, 40, 48, 41, 34,
    27, 20, 13,  6,  7, 14, 21, 28,
    35, 42, 49, 56, 57, 50, 43, 36,
    29, 22, 15, 23, 30, 37, 44, 51,
    58, 59, 52, 45, 38, 31, 39, 46,
    53, 60, 61, 54, 47, 55, 62, 63
  );

  // 逆序表：ZigZagInv[natural_pos] = zigzag_pos
  CN_JPEG_ZIGZAG_INV: array[0..63] of Byte = (
     0,  1,  5,  6, 14, 15, 27, 28,
     2,  4,  7, 13, 16, 26, 29, 42,
     3,  8, 12, 17, 25, 30, 41, 43,
     9, 11, 18, 24, 31, 40, 44, 53,
    10, 19, 23, 32, 39, 45, 52, 54,
    20, 22, 33, 38, 46, 51, 55, 60,
    21, 34, 37, 47, 50, 56, 59, 61,
    35, 36, 48, 49, 57, 58, 62, 63
  );

  // 标准 DC 亮度 Huffman 表 (JPEG T.81 Annex K, Table K.3)
  CN_JPEG_STD_DC_LUMINANCE_BITS: array[1..16] of Byte = (
    0, 1, 5, 1, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0, 0, 0
  );
  CN_JPEG_STD_DC_LUMINANCE_VAL: array[0..11] of Byte = (
    0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11
  );

  // 标准 AC 亮度 Huffman 表 (Table K.5)
  CN_JPEG_STD_AC_LUMINANCE_BITS: array[1..16] of Byte = (
    0, 2, 1, 3, 3, 2, 4, 3, 5, 5, 4, 4, 0, 0, 1, $7D
  );
  CN_JPEG_STD_AC_LUMINANCE_VAL: array[0..161] of Byte = (
    $01, $02, $03, $00, $04, $11, $05, $12,
    $21, $31, $41, $06, $13, $51, $61, $07,
    $22, $71, $14, $32, $81, $91, $A1, $08,
    $23, $42, $B1, $C1, $15, $52, $D1, $F0,
    $24, $33, $62, $72, $82, $09, $0A, $16,
    $17, $18, $19, $1A, $25, $26, $27, $28,
    $29, $2A, $34, $35, $36, $37, $38, $39,
    $3A, $43, $44, $45, $46, $47, $48, $49,
    $4A, $53, $54, $55, $56, $57, $58, $59,
    $5A, $63, $64, $65, $66, $67, $68, $69,
    $6A, $73, $74, $75, $76, $77, $78, $79,
    $7A, $83, $84, $85, $86, $87, $88, $89,
    $8A, $92, $93, $94, $95, $96, $97, $98,
    $99, $9A, $A2, $A3, $A4, $A5, $A6, $A7,
    $A8, $A9, $AA, $B2, $B3, $B4, $B5, $B6,
    $B7, $B8, $B9, $BA, $C2, $C3, $C4, $C5,
    $C6, $C7, $C8, $C9, $CA, $D2, $D3, $D4,
    $D5, $D6, $D7, $D8, $D9, $DA, $E1, $E2,
    $E3, $E4, $E5, $E6, $E7, $E8, $E9, $EA,
    $F1, $F2, $F3, $F4, $F5, $F6, $F7, $F8,
    $F9, $FA
  );

type
  ECnJPEGException = class(Exception);

  TCnJPEGColorSpace = (jcRGB, jcGrayscale, jcCMYK);
  {* JPEG 颜色空间
  |<BR>  jcRGB       — RGB 彩色
  |<BR>  jcGrayscale — 灰度
  |<BR>  jcCMYK      — CMYK（Adobe APP14 标识）}

  TCnJPEGPerformance = (jpBestQuality, jpBestSpeed);
  {* 解码性能/质量权衡
  |<BR>  jpBestQuality — 使用精确 IDCT
  |<BR>  jpBestSpeed   — 使用快速 IDCT}

  TCnJPEGScale = (jsFullSize, jsHalf, jsQuarter, jsEighth);
  {* 解码缩放比例
  |<BR>  jsFullSize — 原始尺寸
  |<BR>  jsHalf     — 1/2 尺寸
  |<BR>  jsQuarter  — 1/4 尺寸
  |<BR>  jsEighth   — 1/8 尺寸}

  TCnJPEGPixelFormat = (jf24Bit, jf8Bit);
  {* 输出像素格式
  |<BR>  jf24Bit — 24 位真彩色
  |<BR>  jf8Bit  — 8 位灰度（仅 Grayscale 模式）}

  TCnJPEGQualityRange = 1..100;
  {* JPEG 压缩质量范围，1 最低，100 最高}

  //============================================================================
  // 辅助类型
  //============================================================================

  TCnJPEGHuffmanLookahead = record
    Valid: Boolean;
    Code: Byte;
    Size: Byte;
  end;

  TCnJPEGHuffmanTable = record
  {* Huffman 解码表}
    Bits: array[1..16] of Byte;      // 每个码长的码字数量
    HuffVal: array[0..255] of Byte;  // Huffman 值表
    MinCode: array[1..16] of Word;   // 运行时生成的最小码字
    MaxCode: array[1..16] of Word;   // 运行时生成的最大码字
    ValPtr: array[1..16] of Integer; // 运行时生成的值表指针
    Lookahead: array[0..255] of TCnJPEGHuffmanLookahead; // 8 位前缀快速查找
  end;
  PCnJPEGHuffmanTable = ^TCnJPEGHuffmanTable;

  TCnJPEGComponentInfo = record
  {* JPEG 分量信息（从 SOF 解析）}
    ID: Byte;
    HSampFactor: Byte;   // 水平采样因子
    VSampFactor: Byte;   // 垂直采样因子
    QuantTableID: Byte;  // 量化表 ID
    DCTableID: Byte;     // DC Huffman 表 ID
    ACTableID: Byte;     // AC Huffman 表 ID
  end;

  //============================================================================
  // TCnJPEGBitReader — 位读取器
  //============================================================================

  TCnJPEGBitReader = class
  {* JPEG 熵编码数据的位读取器}
  private
    FStream: TStream;
    FBitBuf: Cardinal;
    FBitCnt: Integer;
    FMarker: Byte;       // 读出的 RST marker 类型
    FEOF: Boolean;
    FHitMarker: Word;    // 遇到的非 RST marker 代码（0=无）
  public
    constructor Create(AStream: TStream);
    function GetBits(Count: Integer): Integer;
    function GetBit: Integer;
    procedure ResetDC;
    procedure AlignToByte;
    procedure ClearMarker;
    function IsEOF: Boolean;
    function HitMarker: Word;
  end;

  //============================================================================
  // TCnJPEGBitWriter — 位写入器
  //============================================================================

  TCnJPEGBitWriter = class
  {* JPEG 熵编码数据的位写入器}
  private
    FStream: TStream;
    FBitBuf: Cardinal;
    FBitCnt: Integer;
  public
    constructor Create(AStream: TStream);
    procedure PutBits(Code: Cardinal; Size: Integer);
    procedure PutBit(Bit: Integer);
    procedure Flush;
  end;

  //============================================================================
  // TCnJPEGMarker — Marker 读取器
  //============================================================================

  TCnJPEGMarker = class
  {* JPEG 文件 marker 解析器，顺序读取流中的标记段}
  private
    FStream: TStream;
    FSegmentEnd: Int64;
    function ReadByte: Byte;
    function ReadWord: Word;
    procedure ReadBuf(var Buf; Count: Integer);
    procedure SkipBytes(Count: Integer);
  public
    constructor Create(AStream: TStream);
    function ReadMarker: Word;           // 读取下一个 marker（0xFF + code）
    function ReadSegment(Data: TStream): Integer; // 读取 marker 段数据，返回段长度
    function Position: Int64;
    procedure Seek(Pos: Int64);
    procedure SetSegmentEnd(EndPos: Int64);
    procedure ClearSegmentEnd;
  end;

  //============================================================================
  // TCnJPEGDecoder — 解码器（内部类）
  //============================================================================

  TCnJPEGDecoder = class
  {* JPEG 解码器，将 JPEG 流解码为 TBitmap}
  private
    FScale: TCnJPEGScale;
    FPerformance: TCnJPEGPerformance;
    FSmoothing: Boolean;
    FProgressiveDisplay: Boolean;

    // 帧参数
    FWidth: Integer;
    FHeight: Integer;
    FBitDepth: Integer;
    FNumComponents: Integer;
    FColorSpace: TCnJPEGColorSpace;
    FProgressive: Boolean;

    // 分量参数
    FComponents: array[0..3] of TCnJPEGComponentInfo;

    // MCU 参数
    FMCUWidth: Integer;
    FMCUHeight: Integer;
    FMCUsPerRow: Integer;
    FMCUsPerCol: Integer;
    FBlocksInMCU: Integer;
    FMaxH: Byte;
    FMaxV: Byte;

    // 扫描分量信息
    FScanCompCount: Integer;
    FScanCompIdx: array[0..3] of Integer;

    // 渐进式扫描参数
    FScanSs: Byte;       // 频谱选择起始
    FScanSe: Byte;       // 频谱选择结束
    FScanAh: Byte;       // 前一次逼近精度
    FScanAl: Byte;       // 本次逼近精度

    // 量化表
    FQuantTables: array[0..3] of array[0..63] of Word;
    FQuantTableDefined: array[0..3] of Boolean;

    // Huffman 表
    FDCTables: array[0..3] of TCnJPEGHuffmanTable;
    FACTables: array[0..3] of TCnJPEGHuffmanTable;
    FDCTableDefined: array[0..3] of Boolean;
    FACTableDefined: array[0..3] of Boolean;

    // 重启间隔
    FRestartInterval: Integer;

    // 位读取器
    FBitReader: TCnJPEGBitReader;

    // DC 预测值
    FPrevDC: array[0..3] of Integer;

    // 渐进式系数存储
    FCoefBlocks: array of array of SmallInt;
    FCompBlocksPerRow: array[0..3] of Integer;
    FCompBlocksPerCol: array[0..3] of Integer;

    // Adobe APP14 的 Transform 字段；文件头里有没有 JFIF（APP0）、Adobe（APP14）标记
    FAdobeTransform: Byte;
    FSawJFIF: Boolean;
    FSawAdobe: Boolean;
    // 三个分量的文件按 RGB（而不是 YCbCr）存储
    FRGBCoded: Boolean;

    procedure ParseDQT(Marker: TCnJPEGMarker; SegLen: Integer);
    procedure ParseDHT(Marker: TCnJPEGMarker; SegLen: Integer);
    procedure ParseSOF(Marker: TCnJPEGMarker; SegLen: Integer; MarkerCode: Word);
    procedure ParseSOS(Marker: TCnJPEGMarker; SegLen: Integer);
    procedure ParseDRI(Marker: TCnJPEGMarker; SegLen: Integer);
    procedure ParseAPP0(Marker: TCnJPEGMarker; SegLen: Integer);
    procedure ParseAPP14(Marker: TCnJPEGMarker; SegLen: Integer);
    procedure DetermineColorCoding;
    function SampleSubsampled(const Buf: array of Byte; BufW, BufH, X, Y,
      SubH, SubV: Integer): Byte;
    procedure CalculateMCUParams;
    procedure ValidateCoefficientStorage;
    function HuffmanDecode(var Table: TCnJPEGHuffmanTable): Byte;
    procedure DecodeScanBaseline(OutBmp: TBitmap; Marker: TCnJPEGMarker);
    procedure DecodeScanProgressive(OutBmp: TBitmap; Stream: TStream; Marker: TCnJPEGMarker);
    procedure DecodeMCU(MCUX, MCUY: Integer; OutBmp: TBitmap);
    procedure DecodeBlock(CompIdx: Integer; var Coef: array of SmallInt);
    procedure DequantizeAndIDCT(var Coef: array of SmallInt;
      QuantID: Integer; var OutPixels: array of Byte;
      CompIdx: Integer; AScale: TCnJPEGScale);
    procedure ApplySmoothing(OutBmp: TBitmap);
    function ScaledOutWidth: Integer;
    function ScaledOutHeight: Integer;
    // 渐进式专用方法
    procedure AllocCoefBlocks;
    function GetCoefBlockPtr(CompIdx, BlockX, BlockY: Integer): PSmallInt;
    procedure DecodeDCScanProgressive;
    procedure DecodeACScanProgressive;
    procedure FinalizeProgressive(OutBmp: TBitmap);
    function GetScanBlocksPerRow(CompIdx: Integer): Integer;
    function GetScanBlocksPerCol(CompIdx: Integer): Integer;
    procedure DecodeDCProgressiveBlock(CompIdx: Integer;
      DCTable: PCnJPEGHuffmanTable; CoefPtr: PSmallInt);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Decode(Stream: TStream; OutBmp: TBitmap;
      AScale: TCnJPEGScale; APerformance: TCnJPEGPerformance;
      ASmoothing: Boolean; AProgressiveDisplay: Boolean);
    property Width: Integer read FWidth;
    property Height: Integer read FHeight;
    property ColorSpace: TCnJPEGColorSpace read FColorSpace;
    property Progressive: Boolean read FProgressive;
    property NumComponents: Integer read FNumComponents;
  end;

  //============================================================================
  // TCnJPEGEncoder — 编码器（内部类）
  //============================================================================

  TCnJPEGEncoder = class
  {* JPEG 编码器，将 TBitmap 编码为 JPEG 流}
  private
    FQuality: TCnJPEGQualityRange;
    FGrayscale: Boolean;
    FProgressive: Boolean;
    FStream: TStream;

    FWidth: Integer;
    FHeight: Integer;
    FNumComponents: Integer;

    FHSampFactor: array[0..3] of Byte;
    FVSampFactor: array[0..3] of Byte;

    FQuantTables: array[0..3] of array[0..63] of Word;
    FDCTables: array[0..3] of TCnJPEGHuffmanTable;
    FACTables: array[0..3] of TCnJPEGHuffmanTable;

    FBitWriter: TCnJPEGBitWriter;

    // Huffman 编码查找表
    FDCEncCode: array[0..1, 0..255] of Cardinal;
    FDCEncSize: array[0..1, 0..255] of Byte;
    FACEncCode: array[0..1, 0..255] of Cardinal;
    FACEncSize: array[0..1, 0..255] of Byte;

    // DC 预测值
    FPrevDC: array[0..3] of Integer;

    // MCU 参数
    FMaxH: Byte;
    FMaxV: Byte;
    FMCUWidth: Integer;
    FMCUHeight: Integer;
    FMCUsPerRow: Integer;
    FMCUsPerCol: Integer;

    // 渐进式编码：预计算的 DCT 系数存储
    FCoefBlocks: array[0..3] of array of SmallInt;
    FCompBlocksPerRow: array[0..3] of Integer;
    FCompBlocksPerCol: array[0..3] of Integer;
    // 渐进式的 AC 扫描各符号出现的次数：每个扫描先走一遍只统计，据此建 Huffman 表
    FACFreq: array[0..255] of Integer;

    procedure BuildQuantTables(Quality: Integer);
    procedure BuildStandardHuffmanTables;
    procedure BuildEncLookup(const Bits: array of Byte;
      const HuffVal: array of Byte; NumVals: Integer;
      var EncCode: array of Cardinal; var EncSize: array of Byte);
    procedure WriteWord(W: Word);
    procedure WriteSOI;
    procedure WriteAPP0;
    procedure WriteDQT;
    procedure WriteSOF0;
    procedure WriteSOF2;
    procedure WriteDHT;
    procedure WriteSOS;
    procedure WriteSOSProgressive(Ss, Se, Ah, Al: Byte; CompList: array of Integer;
      NumComps: Integer);
    procedure WriteEOI;
    procedure EncodeMCU(SrcBmp: TBitmap; MCUX, MCUY: Integer);
    procedure EncodeBlock(Pixels: array of Byte; CompIdx: Integer;
      QuantID: Integer; var PrevDC: Integer);
    // 渐进式编码辅助
    procedure ComputeAllCoefBlocks(SrcBmp: TBitmap);
    function GetEncCoefBlockPtr(CompIdx, BlockX, BlockY: Integer): PSmallInt;
    procedure EncodeProgressive(SrcBmp: TBitmap);
    procedure EncodeDCFirstScan(CompList: array of Integer; NumComps: Integer; Al: Byte);
    procedure EncodeDCRefineScan(CompList: array of Integer; NumComps: Integer; Ah, Al: Byte);
    procedure EncodeACFirstScan(CompIdx: Integer; Ss, Se, Al: Byte;
      Emit: Boolean);
    procedure EncodeACRefineScan(CompIdx: Integer; Ss, Se, Ah, Al: Byte;
      Emit: Boolean);
    procedure WriteSOSForScan(Ss, Se, Ah, Al: Byte; CompIdx: Integer; IsAC: Boolean);
    function GetScanBlocksPerRow(CompIdx: Integer): Integer;
    function GetScanBlocksPerCol(CompIdx: Integer): Integer;
    procedure BuildScanACTable(TblIdx: Integer);
    procedure WriteDHTDC;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Encode(SrcBmp: TBitmap; AStream: TStream;
      AQuality: TCnJPEGQualityRange; AGrayscale: Boolean;
      AProgressive: Boolean);
  end;

  //============================================================================
  // TCnJPEGData — 内部数据类
  //============================================================================

  TCnJPEGData = class(TPersistent)
  {* 持有原始 JPEG 压缩数据的内部类，支持引用计数}
  private
    FData: TMemoryStream;
    FWidth: Integer;
    FHeight: Integer;
    FGrayscale: Boolean;
    FProgressive: Boolean;
    FColorSpace: TCnJPEGColorSpace;
    FBitDepth: Integer;
    FRefCount: Integer;
    procedure ParseHeader;
  public
    constructor Create;
    destructor Destroy; override;
    procedure LoadFromStream(Stream: TStream);
    procedure SaveToStream(Stream: TStream);
    procedure Assign(Source: TPersistent); override;
    procedure AddRef;
    procedure Release;

    property Data: TMemoryStream read FData;
    property Width: Integer read FWidth;
    property Height: Integer read FHeight;
    property Grayscale: Boolean read FGrayscale;
    property Progressive: Boolean read FProgressive;
    property ColorSpace: TCnJPEGColorSpace read FColorSpace;
    property BitDepth: Integer read FBitDepth;
    property RefCount: Integer read FRefCount;
  end;

  //============================================================================
  // TCnJPEGImage — 主类
  //============================================================================

  TCnJPEGImage = class(TGraphic)
  {* JPEG (JFIF) 图像类，纯 Pascal 实现 JPEG 编解码。
  |<BR> 继承自 TGraphic，可通过 TPicture.LoadFromFile 直接加载 .jpg/.jpeg 文件。
  |<BR> 支持读取和写入 Baseline/Progressive JPEG。}
  private
    FData: TCnJPEGData;
    FBitmap: TBitmap;
    FModified: Boolean;

    FCompressionQuality: TCnJPEGQualityRange;
    FGrayscale: Boolean;
    FPixelFormat: TCnJPEGPixelFormat;
    FPerformance: TCnJPEGPerformance;
    FProgressiveDisplay: Boolean;
    FProgressiveEncoding: Boolean;
    FScale: TCnJPEGScale;
    FSmoothing: Boolean;
    FTransparentColor: TColor;

    procedure FreeBitmap;
    procedure EnsureJPEGDataValid;
    procedure CreateBitmap;
    procedure NewJPEGData;
    function GetBitmap: TBitmap;
    procedure SetCompressionQuality(Value: TCnJPEGQualityRange);
    procedure SetGrayscale(Value: Boolean);
    procedure SetPixelFormat(Value: TCnJPEGPixelFormat);
    procedure SetPerformance(Value: TCnJPEGPerformance);
    procedure SetProgressiveDisplay(Value: Boolean);
    procedure SetProgressiveEncoding(Value: Boolean);
    procedure SetScale(Value: TCnJPEGScale);
    procedure SetSmoothing(Value: Boolean);
    procedure SetTransparentColor(Value: TColor);
  protected
    function GetEmpty: Boolean; override;
    function GetHeight: Integer; override;
    function GetWidth: Integer; override;
    function GetTransparent: Boolean; override;
    procedure SetTransparent(Value: Boolean); override;
    procedure SetHeight(Value: Integer); override;
    procedure SetWidth(Value: Integer); override;
    procedure AssignTo(Dest: TPersistent); override;
    procedure DefineProperties(Filer: TFiler); override;
    procedure ReadData(Stream: TStream); override;
    procedure WriteData(Stream: TStream); override;
  public
    constructor Create; override;
    destructor Destroy; override;

    procedure LoadFromStream(Stream: TStream); override;
    procedure SaveToStream(Stream: TStream); override;
    procedure LoadFromFile(const FileName: string); override;
    procedure SaveToFile(const FileName: string); override;
    procedure Draw(ACanvas: TCanvas; const Rect: TRect); override;
    procedure Assign(Source: TPersistent); override;

    procedure Compress;
    procedure DIBNeeded;
    procedure JPEGNeeded;

    procedure LoadFromClipboardFormat(AFormat: Word; AData: THandle;
      APalette: HPALETTE); {$IFNDEF FPC} override; {$ENDIF}
    procedure SaveToClipboardFormat(var Format: Word; var Data: THandle;
      var APalette: HPALETTE); {$IFNDEF FPC} override; {$ENDIF}

    procedure Clear; {$IFDEF FPC} override; {$ENDIF}

    property CompressionQuality: TCnJPEGQualityRange
      read FCompressionQuality write SetCompressionQuality;
    {* 压缩质量 (1-100)，影响编码时的量化表}

    property Grayscale: Boolean
      read FGrayscale write SetGrayscale;
    {* 是否以灰度模式编解码}

    property PixelFormat: TCnJPEGPixelFormat
      read FPixelFormat write SetPixelFormat;
    {* 输出位图像素格式}

    property Performance: TCnJPEGPerformance
      read FPerformance write SetPerformance;
    {* 解码性能模式}

    property ProgressiveDisplay: Boolean
      read FProgressiveDisplay write SetProgressiveDisplay;
    {* 渐进式显示（解码时逐次逼近）}

    property ProgressiveEncoding: Boolean
      read FProgressiveEncoding write SetProgressiveEncoding;
    {* 编码为渐进式 JPEG}

    property Scale: TCnJPEGScale
      read FScale write SetScale;
    {* 解码缩放比例}

    property Smoothing: Boolean
      read FSmoothing write SetSmoothing;
    {* 解码后块边界平滑}

    property TransparentColor: TColor
      read FTransparentColor write SetTransparentColor;
    {* 透明色（用于 Draw 时的透明处理）}

    property Bitmap: TBitmap read GetBitmap;
    {* 解码后的位图（只读访问，触发解码）}

    property NewBitmap: TBitmap read FBitmap;
    {* 内部位图对象引用（用于直接操作）}

    property NewJPEG: TCnJPEGData read FData;
    {* 内部 JPEG 数据对象引用}
  end;

// 注册/注销
procedure RegisterCnJPEG;
{* 向 TPicture 注册 TCnJPEGImage，关联 .jpg/.jpeg 扩展名}

procedure UnregisterCnJPEG;
{* 从 TPicture 注销 TCnJPEGImage}

procedure CnJPEGBuildHuffmanTable(var Table: TCnJPEGHuffmanTable);
{* 创建 Huffman 码表，供内部测试用}

implementation

resourcestring
  SCnErrorUnexpectedEndOfJpegData = 'Unexpected End of JPEG Data';
  SCnErrorInvalidSegmentLength = 'Invalid Segment Length';
  SCnErrorInvalidQuantizationTableId = 'Invalid Quantization Table ID';
  SCnErrorInvalidHuffmanTableId = 'Invalid Huffman Table ID';
  SCnErrorInvalidHuffmanTable = 'Invalid JPEG Huffman Table';
  SCnErrorInvalidHuffmanCode = 'Invalid JPEG Huffman Code';
  SCnErrorInvalidImageSize = 'Invalid JPEG Image Size';
  SCnErrorInvalidSamplingFactors = 'Invalid JPEG Sampling Factors';
  SCnErrorUndefinedJpegTable = 'Undefined JPEG Table';
  SCnErrorUnsupportedScanOrganization = 'Unsupported JPEG Scan Organization';
  SCnErrorMissingJpegFrame = 'Invalid JPEG: Missing Frame or Scan';
  SCnErrorUnsupportedSamplePrecision = 'Unsupported Sample Precision: ';
  SCnErrorTooManyComponents = 'Too Many Components: ';
  SCnErrorTooManyScanComponents = 'Too Many Scan Components';
  SCnErrorInvalidJpegMissingSoi = 'Invalid JPEG: Missing SOI';
  SCnErrorNoJpegDataToDecode = 'No JPEG Data to Decode';
  SCnErrorNoImageData = 'No Image Data';
  SCnErrorCannotWriteJpegData = 'Cannot Write JPEG Data';
  SCnErrorCannotAllocateClipboardMemory = 'Cannot Allocate Clipboard Memory';

//============================================================================
// 常量定义
//============================================================================

const
  CN_JPEG_MAX_COMPONENTS = 4;
  CN_JPEG_BLOCK_SIZE = 64;    // 8x8
  CN_JPEG_MAX_ABS_BITS = 15;  // 8-bit 精度下最大为 11，留余量；保证 1 shl N 在 Integer 内

  // 渐进式编码：给每个 AC 扫描建 Huffman 表时，符号次数统计到这个数就不再加（总次数有限，码长有界）
  CN_JPEG_FREQ_CAP = 1 shl 12;
  CN_JPEG_MAX_CODE_LEN = 40;    // 建表时码长的上限，挪短之后不超过 16
  CN_JPEG_EOB_TAIL_LIMIT = 8192;// EOB 游程里攒下的尾段修正位到了这么多位就先把游程写出去

type
  // 逆变换余弦表的类型，下标是 [u][x]
  TCnJPEGIDCTCosTable = array[0..7, 0..7] of Integer;
  PCnJPEGIDCTCosTable = ^TCnJPEGIDCTCosTable;

const
  // IDCT 余弦表（定点，缩放因子 2^15 = 32768）
  // idct_cos[u][x] = round(C(u) * cos((2x+1)*u*PI/16) * 32768)
  // C(0) = 1/sqrt(2), C(u) = 1 for u > 0
  CN_JPEG_IDCT_COS: TCnJPEGIDCTCosTable = (
    ( 23170,  23170,  23170,  23170,  23170,  23170,  23170,  23170),
    ( 32138,  27245,  18204,   6392,  -6392, -18204, -27245, -32138),
    ( 30274,  12539, -12539, -30274, -30274, -12539,  12539,  30274),
    ( 27245,  -6392, -32138, -18204,  18204,  32138,   6392, -27245),
    ( 23170, -23170, -23170,  23170,  23170, -23170, -23170,  23170),
    ( 18204, -32138,   6392,  27245, -27245,  -6392,  32138, -18204),
    ( 12539, -30274,  30274, -12539, -12539,  30274, -30274,  12539),
    (  6392, -18204,  27245, -32138,  32138, -27245,  18204,  -6392)
  );

  // 缩放解码用的逆变换余弦表（定点，缩放因子 2^15 = 32768），M 是输出的块大小，4、2、1 各一张
  // M×M 的每个输出样点是整个块里对应的 (8/M)×(8/M) 个像素的平均（和 libjpeg 的缩放逆变换相同），
  // 所以 64 个系数全都参与，只是各乘一个只和频率有关的系数
  // 记 r = 8/M，则 cos_M[u][x] = round( C(u) * ( SUM(i = 0..r-1)
  //   cos((2*(r*x+i)+1)*u*PI/16) ) / r * 32768 )，其中 0 <= u < 8、0 <= x < M，其余的格是 0
  // M = 8 时它就是上面的 CN_JPEG_IDCT_COS
  // 只取左上角 M×M 个系数、或者基函数照 8 点的周期取值，得到的都不是缩小后的图
  CN_JPEG_IDCT_COS4: TCnJPEGIDCTCosTable = (
    ( 23170,  23170,  23170,  23170,       0,       0,       0,       0),
    ( 29692,  12299, -12299, -29692,       0,       0,       0,       0),
    ( 21407, -21407, -21407,  21407,       0,       0,       0,       0),
    ( 10426, -25172,  25172, -10426,       0,       0,       0,       0),
    (     0,       0,       0,       0,       0,       0,       0,       0),
    ( -6967,  16819, -16819,   6967,       0,       0,       0,       0),
    ( -8867,   8867,   8867,  -8867,       0,       0,       0,       0),
    ( -5906,  -2446,   2446,   5906,       0,       0,       0,       0)
  );
  CN_JPEG_IDCT_COS2: TCnJPEGIDCTCosTable = (
    ( 23170,  23170,       0,       0,       0,       0,       0,       0),
    ( 20995, -20995,       0,       0,       0,       0,       0,       0),
    (     0,       0,       0,       0,       0,       0,       0,       0),
    ( -7373,   7373,       0,       0,       0,       0,       0,       0),
    (     0,       0,       0,       0,       0,       0,       0,       0),
    (  4926,  -4926,       0,       0,       0,       0,       0,       0),
    (     0,       0,       0,       0,       0,       0,       0,       0),
    ( -4176,   4176,       0,       0,       0,       0,       0,       0)
  );
  CN_JPEG_IDCT_COS1: TCnJPEGIDCTCosTable = (
    ( 23170,       0,       0,       0,       0,       0,       0,       0),
    (     0,       0,       0,       0,       0,       0,       0,       0),
    (     0,       0,       0,       0,       0,       0,       0,       0),
    (     0,       0,       0,       0,       0,       0,       0,       0),
    (     0,       0,       0,       0,       0,       0,       0,       0),
    (     0,       0,       0,       0,       0,       0,       0,       0),
    (     0,       0,       0,       0,       0,       0,       0,       0),
    (     0,       0,       0,       0,       0,       0,       0,       0)
  );

  // 标准亮度量化表（自然顺序）
  CN_JPEG_STD_LUMINANCE_QUANT: array[0..63] of Byte = (
    16, 11, 10, 16, 24, 40, 51, 61,
    12, 12, 14, 19, 26, 58, 60, 55,
    14, 13, 16, 24, 40, 57, 69, 56,
    14, 17, 22, 29, 51, 87, 80, 62,
    18, 22, 37, 56, 68,109,103, 77,
    24, 35, 55, 64, 81,104,113, 92,
    49, 64, 78, 87,103,121,120,101,
    72, 92, 95, 98,112,100,103, 99
  );

  // 标准色度量化表（自然顺序）
  CN_JPEG_STD_CHROMINANCE_QUANT: array[0..63] of Byte = (
    17, 18, 24, 47, 99, 99, 99, 99,
    18, 21, 26, 66, 99, 99, 99, 99,
    24, 26, 56, 99, 99, 99, 99, 99,
    47, 66, 99, 99, 99, 99, 99, 99,
    99, 99, 99, 99, 99, 99, 99, 99,
    99, 99, 99, 99, 99, 99, 99, 99,
    99, 99, 99, 99, 99, 99, 99, 99,
    99, 99, 99, 99, 99, 99, 99, 99
  );

  // 标准 DC 色度 Huffman 表 (Table K.4)
  CN_JPEG_STD_DC_CHROMINANCE_BITS: array[1..16] of Byte = (
    0, 3, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0
  );
  CN_JPEG_STD_DC_CHROMINANCE_VAL: array[0..11] of Byte = (
    0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11
  );

  // 标准 AC 色度 Huffman 表 (Table K.6)
  CN_JPEG_STD_AC_CHROMINANCE_BITS: array[1..16] of Byte = (
    0, 2, 1, 2, 4, 4, 3, 4, 7, 5, 4, 4, 0, 1, 2, $77
  );
  CN_JPEG_STD_AC_CHROMINANCE_VAL: array[0..161] of Byte = (
    $00, $01, $02, $11, $03, $04, $21, $31,
    $05, $12, $41, $51, $06, $13, $22, $61,
    $07, $71, $32, $81, $14, $42, $91, $A1,
    $08, $23, $33, $B1, $C1, $15, $52, $D1,
    $F0, $24, $34, $62, $72, $82, $09, $0A,
    $16, $17, $18, $19, $1A, $25, $26, $27,
    $28, $29, $2A, $35, $36, $37, $38, $39,
    $3A, $43, $44, $45, $46, $47, $48, $49,
    $4A, $53, $54, $55, $56, $57, $58, $59,
    $5A, $63, $64, $65, $66, $67, $68, $69,
    $6A, $73, $74, $75, $76, $77, $78, $79,
    $7A, $83, $84, $85, $86, $87, $88, $89,
    $8A, $92, $93, $94, $95, $96, $97, $98,
    $99, $9A, $A2, $A3, $A4, $A5, $A6, $A7,
    $A8, $A9, $AA, $B2, $B3, $B4, $B5, $B6,
    $B7, $B8, $B9, $BA, $C2, $C3, $C4, $C5,
    $C6, $C7, $C8, $C9, $CA, $D2, $D3, $D4,
    $D5, $D6, $D7, $D8, $D9, $DA, $E1, $E2,
    $E3, $E4, $E5, $E6, $E7, $E8, $E9, $EA,
    $F1, $F2, $F3, $F4, $F5, $F6, $F7, $F8,
    $F9, $FA
  );

var
  CN_JPEG_CLIPBOARD_FORMAT: Word = 0;

//============================================================================
// 辅助函数
//============================================================================

function CnJPEGCheckedMulInt(A, B: Integer): Integer;
var
  V: Int64;
begin
  if (A < 0) or (B < 0) then
    raise ECnJPEGException.Create(SCnErrorInvalidImageSize);
  V := Int64(A) * Int64(B);
  if V > High(Integer) then
    raise ECnJPEGException.Create(SCnErrorInvalidImageSize);
  Result := Integer(V);
end;

procedure CnJPEGWriteExact(Stream: TStream; const Buffer; Count: Integer);
var
  P: PByte;
  Written: Integer;
begin
  if Count < 0 then
    raise ECnJPEGException.Create(SCnErrorCannotWriteJpegData);
  P := @Buffer;
  while Count > 0 do
  begin
    Written := Stream.Write(P^, Count);
    if Written <= 0 then
      raise ECnJPEGException.Create(SCnErrorCannotWriteJpegData);
    Inc(P, Written);
    Dec(Count, Written);
  end;
end;

function CnJPEGScaledDimension(Value: Integer; Scale: TCnJPEGScale): Integer;
begin
  case Scale of
    jsHalf:    Result := (Value + 1) div 2;
    jsQuarter: Result := (Value + 3) div 4;
    jsEighth:  Result := (Value + 7) div 8;
  else
    Result := Value;
  end;
end;

procedure CnJPEGRefineCoefficient(var Coef: SmallInt; Bit, Al: Byte);
var
  V: Integer;
begin
  if Bit = 0 then Exit;
  // 第 Al 位已经是 1，说明这个系数就是以 2^Al 为幅值新写进来的，修正位不改变它
  V := Integer(Coef);
  if (V and (1 shl Al)) <> 0 then Exit;
  if V < 0 then
    Dec(V, 1 shl Al)
  else
    Inc(V, 1 shl Al);
  // 系数顶到上下限只可能是数据不对（首次扫描存进去的时候限过幅），留在限幅上，不让它回绕
  if V < Low(SmallInt) then
    V := Low(SmallInt);
  if V > High(SmallInt) then
    V := High(SmallInt);
  Coef := SmallInt(V);
end;

// YCbCr→RGB 查找表（消除解码循环中的浮点运算）
var
  CnJPEGCrToR: array[0..255] of Integer;
  CnJPEGCbToG: array[0..255] of Integer;
  CnJPEGCrToG: array[0..255] of Integer;
  CnJPEGCbToB: array[0..255] of Integer;

procedure CnJPEGInitYCbCrTables;
var
  I: Integer;
begin
  for I := 0 to 255 do
  begin
    CnJPEGCrToR[I] := Round(1.402 * (I - 128));
    CnJPEGCbToG[I] := -Round(0.34414 * (I - 128));
    CnJPEGCrToG[I] := -Round(0.71414 * (I - 128));
    CnJPEGCbToB[I] := Round(1.772 * (I - 128));
  end;
end;

procedure CnJPEGBuildHuffmanTable(var Table: TCnJPEGHuffmanTable);
var
  I, J, K: Integer;
  Total, NextCode: Integer;
  Code: Integer;
  LookBits: Integer;
  LookSize: Integer;
begin
  Total := 0;
  NextCode := 0;
  for I := 1 to 16 do
  begin
    Inc(Total, Table.Bits[I]);
    if Total > 256 then
      raise ECnJPEGException.Create(SCnErrorInvalidHuffmanTable);
    if NextCode + Table.Bits[I] > (1 shl I) then
      raise ECnJPEGException.Create(SCnErrorInvalidHuffmanTable);
    NextCode := (NextCode + Table.Bits[I]) shl 1;
  end;

  // 生成 MinCode/MaxCode/ValPtr 数组
  K := 0;
  Code := 0;
  for I := 1 to 16 do
  begin
    Table.ValPtr[I] := K;
    if Table.Bits[I] > 0 then
    begin
      Table.MinCode[I] := Code;
      Inc(Code, Table.Bits[I]);
      Table.MaxCode[I] := Code - 1;
      Inc(K, Table.Bits[I]);
    end
    else
    begin
      Table.MinCode[I] := 0;
      Table.MaxCode[I] := $FFFF; // -1 表示该码长无码字
    end;
    Code := Code shl 1;
  end;

  // 生成 8 位 Lookahead 快速查找表
  for I := 0 to 255 do
  begin
    Table.Lookahead[I].Valid := False;
    Table.Lookahead[I].Code := 0;
    Table.Lookahead[I].Size := 0;
  end;

  Code := 0;
  K := 0;
  for I := 1 to 16 do
  begin
    for J := 1 to Table.Bits[I] do
    begin
      if I <= 8 then
      begin
        // 对所有以当前码字为前缀的 8 位组合填入
        LookBits := Code shl (8 - I);
        for LookSize := 0 to (1 shl (8 - I)) - 1 do
        begin
          Table.Lookahead[LookBits or LookSize].Valid := True;
          Table.Lookahead[LookBits or LookSize].Code := Table.HuffVal[K];
          Table.Lookahead[LookBits or LookSize].Size := I;
        end;
      end;
      Inc(K);
      Inc(Code);
    end;
    Code := Code shl 1;
  end;
end;

//============================================================================
// TCnJPEGBitReader
//============================================================================

constructor TCnJPEGBitReader.Create(AStream: TStream);
begin
  inherited Create;
  FStream := AStream;
  FBitBuf := 0;
  FBitCnt := 0;
  FMarker := 0;
  FEOF := False;
  FHitMarker := 0;
end;

function TCnJPEGBitReader.GetBit: Integer;
begin
  Result := GetBits(1);
end;

function TCnJPEGBitReader.GetBits(Count: Integer): Integer;
var
  B: Byte;
begin
  while FBitCnt < Count do
  begin
    if FStream.Read(B, 1) <> 1 then
    begin
      FEOF := True;
      raise ECnJPEGException.Create(SCnErrorUnexpectedEndOfJpegData);
    end;

    if B = $FF then
    begin
      // 读取下一字节
      if FStream.Read(B, 1) <> 1 then
      begin
        FEOF := True;
        raise ECnJPEGException.Create(SCnErrorUnexpectedEndOfJpegData);
      end;

      if B = $00 then
      begin
        // FF 00 → 数据中的 FF
        B := $FF;
      end
      else if (B >= $D0) and (B <= $D7) then
      begin
        // 重启标记 RST0-RST7：记录并重置位缓冲
        FMarker := B;
        FBitBuf := 0;
        FBitCnt := 0;
        Continue;  // 继续读取新重启间隔的数据
      end
      else if B = $D9 then
      begin
        // EOI
        FHitMarker := $FFD9;
        FEOF := True;
        Result := 0;
        Exit;
      end
      else
      begin
        // 其他标记（SOS/DHT/DRI 等），记录并当作 EOF 处理
        FHitMarker := $FF00 or B;
        FEOF := True;
        Result := 0;
        Exit;
      end;
    end;

    // 将字节加入位缓冲（高位在前）
    FBitBuf := (FBitBuf shl 8) or Cardinal(B);
    Inc(FBitCnt, 8);
  end;

  Dec(FBitCnt, Count);
  Result := (FBitBuf shr FBitCnt) and ((Cardinal(1) shl Count) - 1);
end;

procedure TCnJPEGBitReader.ResetDC;
begin
  FBitBuf := 0;
  FBitCnt := 0;
  FMarker := 0;
end;

procedure TCnJPEGBitReader.AlignToByte;
begin
  FBitBuf := 0;
  FBitCnt := 0;
end;

procedure TCnJPEGBitReader.ClearMarker;
begin
  FMarker := 0;
end;

function TCnJPEGBitReader.IsEOF: Boolean;
begin
  Result := FEOF;
end;

function TCnJPEGBitReader.HitMarker: Word;
begin
  Result := FHitMarker;
end;

//============================================================================
// TCnJPEGBitWriter
//============================================================================

constructor TCnJPEGBitWriter.Create(AStream: TStream);
begin
  inherited Create;
  FStream := AStream;
  FBitBuf := 0;
  FBitCnt := 0;
end;

procedure TCnJPEGBitWriter.PutBit(Bit: Integer);
begin
  PutBits(Cardinal(Bit), 1);
end;

procedure TCnJPEGBitWriter.PutBits(Code: Cardinal; Size: Integer);
var
  B: Byte;
begin
  while Size > 0 do
  begin
    Dec(Size);
    FBitBuf := (FBitBuf shl 1) or ((Code shr Size) and 1);
    Inc(FBitCnt);
    if FBitCnt = 8 then
    begin
      B := Byte(FBitBuf);
      CnJPEGWriteExact(FStream, B, 1);
      if B = $FF then
      begin
        B := $00;
        CnJPEGWriteExact(FStream, B, 1);
      end;
      FBitBuf := 0;
      FBitCnt := 0;
    end
  end;
end;

procedure TCnJPEGBitWriter.Flush;
var
  B: Byte;
begin
  if FBitCnt > 0 then
  begin
    // 用 1 填充剩余位
    FBitBuf := FBitBuf shl (8 - FBitCnt);
    FBitBuf := FBitBuf or ((1 shl (8 - FBitCnt)) - 1);
    B := Byte(FBitBuf);
    CnJPEGWriteExact(FStream, B, 1);
    if B = $FF then
    begin
      B := $00;
      CnJPEGWriteExact(FStream, B, 1);
    end;
    FBitBuf := 0;
    FBitCnt := 0;
  end;
end;

//============================================================================
// TCnJPEGMarker
//============================================================================

constructor TCnJPEGMarker.Create(AStream: TStream);
begin
  inherited Create;
  FStream := AStream;
  FSegmentEnd := -1;
end;

function TCnJPEGMarker.ReadByte: Byte;
begin
  if (FSegmentEnd >= 0) and (FStream.Position >= FSegmentEnd) then
    raise ECnJPEGException.Create(SCnErrorUnexpectedEndOfJpegData);
  if FStream.Read(Result, 1) <> 1 then
    raise ECnJPEGException.Create(SCnErrorUnexpectedEndOfJpegData);
end;

function TCnJPEGMarker.ReadWord: Word;
var
  Hi, Lo: Byte;
begin
  Hi := ReadByte;
  Lo := ReadByte;
  Result := (Hi shl 8) or Lo;
end;

procedure TCnJPEGMarker.ReadBuf(var Buf; Count: Integer);
var
  P: PByte;
  Remaining: Integer;
  Read: Integer;
begin
  if Count < 0 then
    raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
  if (FSegmentEnd >= 0) and (FStream.Position + Int64(Count) > FSegmentEnd) then
    raise ECnJPEGException.Create(SCnErrorUnexpectedEndOfJpegData);
  P := @Buf;
  Remaining := Count;
  while Remaining > 0 do
  begin
    Read := FStream.Read(P^, Remaining);
    if Read <= 0 then
      raise ECnJPEGException.Create(SCnErrorUnexpectedEndOfJpegData);
    Inc(P, Read);
    Dec(Remaining, Read);
  end;
end;

procedure TCnJPEGMarker.SkipBytes(Count: Integer);
begin
  if Count < 0 then
    raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
  if (FSegmentEnd >= 0) and (FStream.Position + Int64(Count) > FSegmentEnd) then
    raise ECnJPEGException.Create(SCnErrorUnexpectedEndOfJpegData);
  if FStream.Position + Int64(Count) > FStream.Size then
    raise ECnJPEGException.Create(SCnErrorUnexpectedEndOfJpegData);
  FStream.Seek(Count, soFromCurrent);
end;

function TCnJPEGMarker.ReadMarker: Word;
var
  B: Byte;
begin
  repeat
    // Scan for FF marker prefix
    repeat
      B := ReadByte;
    until B = $FF;

    // Skip padding FF bytes
    repeat
      B := ReadByte;
    until B <> $FF;

    // FF 00 is byte-stuffing (escaped FF), not a marker.
    // Skip it and continue scanning for the next real marker.
  until B <> $00;

  Result := $FF00 or B;
end;

function TCnJPEGMarker.ReadSegment(Data: TStream): Integer;
var
  SegLen: Word;
  Buf: array[0..4095] of Byte;
  Remaining: Integer;
  Read: Integer;
begin
  SegLen := ReadWord;
  Result := SegLen;
  if SegLen < 2 then
    raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
  Dec(SegLen, 2); // 减去长度字段自身

  Remaining := SegLen;
  while Remaining > 0 do
  begin
    if Remaining > SizeOf(Buf) then
      Read := SizeOf(Buf)
    else
      Read := Remaining;
    ReadBuf(Buf, Read);
    CnJPEGWriteExact(Data, Buf, Read);
    Dec(Remaining, Read);
  end;
end;

function TCnJPEGMarker.Position: Int64;
begin
  Result := FStream.Position;
end;

procedure TCnJPEGMarker.Seek(Pos: Int64);
begin
  if (Pos < 0) or (FSegmentEnd >= 0) and (Pos > FSegmentEnd) then
    raise ECnJPEGException.Create(SCnErrorUnexpectedEndOfJpegData);
  FStream.Position := Pos;
end;

procedure TCnJPEGMarker.SetSegmentEnd(EndPos: Int64);
begin
  if (EndPos < FStream.Position) or (EndPos > FStream.Size) then
    raise ECnJPEGException.Create(SCnErrorUnexpectedEndOfJpegData);
  FSegmentEnd := EndPos;
end;

procedure TCnJPEGMarker.ClearSegmentEnd;
begin
  FSegmentEnd := -1;
end;

//============================================================================
// TCnJPEGDecoder
//============================================================================

constructor TCnJPEGDecoder.Create;
begin
  inherited Create;
  FScale := jsFullSize;
  FPerformance := jpBestQuality;
  FSmoothing := False;
  FProgressiveDisplay := False;
  FWidth := 0;
  FHeight := 0;
  FBitDepth := 8;
  FNumComponents := 3;
  FColorSpace := jcRGB;
  FProgressive := False;
  FRestartInterval := 0;
  FillChar(FQuantTableDefined[0], SizeOf(FQuantTableDefined), 0);
  FillChar(FDCTableDefined[0], SizeOf(FDCTableDefined), 0);
  FillChar(FACTableDefined[0], SizeOf(FACTableDefined), 0);
  FBitReader := nil;
  FAdobeTransform := 0;
  FSawJFIF := False;
  FSawAdobe := False;
  FRGBCoded := False;
end;

destructor TCnJPEGDecoder.Destroy;
begin
  if FBitReader <> nil then
    FBitReader.Free;
  inherited Destroy;
end;

procedure TCnJPEGDecoder.ParseDQT(Marker: TCnJPEGMarker; SegLen: Integer);
var
  Remaining: Integer;
  Prec: Byte;
  TableID: Byte;
  I: Integer;
  B: Byte;
begin
  if SegLen < 2 then
    raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);

  Remaining := SegLen - 2;
  while Remaining > 0 do
  begin
    if Remaining < 1 then
      raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);

    B := Marker.ReadByte;
    Dec(Remaining);
    Prec := B shr 4;       // 精度：0=8bit, 1=16bit
    TableID := B and $0F;  // 表 ID (0-3)
    if TableID > 3 then
      raise ECnJPEGException.Create(SCnErrorInvalidQuantizationTableId);
    if (Prec > 1) or ((Prec = 0) and (Remaining < 64)) or
       ((Prec = 1) and (Remaining < 128)) then
      raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);

    for I := 0 to 63 do
    begin
      if Prec = 0 then
      begin
        FQuantTables[TableID, CN_JPEG_ZIGZAG_ORDER[I]] := Marker.ReadByte;
        Dec(Remaining);
      end
      else
      begin
        FQuantTables[TableID, CN_JPEG_ZIGZAG_ORDER[I]] := Marker.ReadWord;
        Dec(Remaining, 2);
      end;
    end;
    FQuantTableDefined[TableID] := True;
  end;
end;

procedure TCnJPEGDecoder.ParseDHT(Marker: TCnJPEGMarker; SegLen: Integer);
var
  Remaining: Integer;
  Tc, Th: Byte;
  B: Byte;
  I: Integer;
  Count: Integer;
  Table: PCnJPEGHuffmanTable;
begin
  if SegLen < 2 then
    raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
  Remaining := SegLen - 2;
  while Remaining > 0 do
  begin
    if Remaining < 17 then
      raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
    B := Marker.ReadByte;
    Dec(Remaining);
    Tc := B shr 4;        // 表类别：0=DC, 1=AC
    Th := B and $0F;      // 表 ID (0-3)
    if Tc > 1 then
      raise ECnJPEGException.Create(SCnErrorInvalidHuffmanTable);
    if Th > 3 then
      raise ECnJPEGException.Create(SCnErrorInvalidHuffmanTableId);

    if Tc = 0 then
      Table := @FDCTables[Th]
    else
      Table := @FACTables[Th];

    // 读取 16 字节 BITS
    for I := 1 to 16 do
    begin
      Table.Bits[I] := Marker.ReadByte;
      Dec(Remaining);
    end;

    // 计算总码字数
    Count := 0;
    for I := 1 to 16 do
      Inc(Count, Table.Bits[I]);
    if Count > 256 then
      raise ECnJPEGException.Create(SCnErrorInvalidHuffmanTable);
    if Remaining < Count then
      raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);

    // 读取 HUFFVAL
    for I := 0 to Count - 1 do
    begin
      Table.HuffVal[I] := Marker.ReadByte;
      Dec(Remaining);
    end;

    // 构建查找表
    CnJPEGBuildHuffmanTable(Table^);
    if Tc = 0 then
      FDCTableDefined[Th] := True
    else
      FACTableDefined[Th] := True;
  end;
end;
procedure TCnJPEGDecoder.ParseSOF(Marker: TCnJPEGMarker; SegLen: Integer;
  MarkerCode: Word);
var
  Precision: Byte;
  Nf: Byte;
  I, J: Integer;
  B: Byte;
  C: TCnJPEGComponentInfo;
begin
  if SegLen < 8 then
    raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
  Precision := Marker.ReadByte;
  if Precision <> 8 then
    raise ECnJPEGException.Create(SCnErrorUnsupportedSamplePrecision + IntToStr(Precision));

  FHeight := Marker.ReadWord;
  FWidth := Marker.ReadWord;
  if (FWidth = 0) or (FHeight = 0) then
    raise ECnJPEGException.Create(SCnErrorInvalidImageSize);
  Nf := Marker.ReadByte;
  FNumComponents := Nf;

  if Nf > CN_JPEG_MAX_COMPONENTS then
    raise ECnJPEGException.Create(SCnErrorTooManyComponents + IntToStr(Nf));
  if (Nf <> 1) and (Nf <> 3) and (Nf <> 4) then
    raise ECnJPEGException.Create(SCnErrorTooManyComponents + IntToStr(Nf));

  for I := 0 to Nf - 1 do
  begin
    C.ID := Marker.ReadByte;
    for J := 0 to I - 1 do
      if FComponents[J].ID = C.ID then
        raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
    B := Marker.ReadByte;
    C.HSampFactor := B shr 4;
    C.VSampFactor := B and $0F;
    if (C.HSampFactor = 0) or (C.VSampFactor = 0) or
       (C.HSampFactor > 4) or (C.VSampFactor > 4) then
      raise ECnJPEGException.Create(SCnErrorInvalidSamplingFactors);
    C.QuantTableID := Marker.ReadByte;
    if C.QuantTableID > 3 then
      raise ECnJPEGException.Create(SCnErrorInvalidQuantizationTableId);
    C.DCTableID := 0;
    C.ACTableID := 0;
    FComponents[I] := C;
  end;

  // 设置色彩空间
  if Nf = 1 then
  begin
    FColorSpace := jcGrayscale;
  end
  else if Nf = 3 then
  begin
    FColorSpace := jcRGB;
  end
  else if Nf = 4 then
  begin
    FColorSpace := jcCMYK;
  end;

  // 设置渐进标志
  if MarkerCode = CN_JPEG_SOF2 then
    FProgressive := True
  else
    FProgressive := False;
end;

procedure TCnJPEGDecoder.ParseSOS(Marker: TCnJPEGMarker; SegLen: Integer);
var
  Ns: Byte;
  I, J: Integer;
  Cs, B: Byte;
begin
  if SegLen < 6 then
    raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
  Ns := Marker.ReadByte;  // 扫描分量数
  FScanCompCount := Ns;
  if (Ns = 0) or (Ns > CN_JPEG_MAX_COMPONENTS) then
    raise ECnJPEGException.Create(SCnErrorTooManyScanComponents);

  for I := 0 to Ns - 1 do
  begin
    Cs := Marker.ReadByte;  // 分量选择器
    B := Marker.ReadByte;   // DC/AC 表 ID
    if (B shr 4 > 3) or (B and $0F > 3) then
      raise ECnJPEGException.Create(SCnErrorInvalidHuffmanTableId);

    // 查找分量索引
    FScanCompIdx[I] := -1;
    for J := 0 to FNumComponents - 1 do
    begin
      if FComponents[J].ID = Cs then
      begin
        FScanCompIdx[I] := J;
        FComponents[J].DCTableID := B shr 4;
        FComponents[J].ACTableID := B and $0F;
        Break;
      end;
    end;
    if FScanCompIdx[I] < 0 then
      raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
    for J := 0 to I - 1 do
      if FScanCompIdx[J] = FScanCompIdx[I] then
        raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
  end;

  FScanSs := Marker.ReadByte;  // Ss（频谱选择起始）
  FScanSe := Marker.ReadByte;  // Se（频谱选择结束）
  B := Marker.ReadByte;        // Ah/Al（逐次逼近参数）
  FScanAh := B shr 4;
  FScanAl := B and $0F;
  if (FScanSs > FScanSe) or (FScanSe > 63) or
     (FScanAh > 13) or (FScanAl > 13) then
    raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
  if FProgressive then
  begin
    // 渐进式的扫描组织（T.81 附录 G）：DC 扫描的 Ss、Se 都是 0；AC 扫描只含一个分量；
    // 精化扫描的 Al 等于 Ah 减 1。不合规的扫描解不出有意义的数据，和 Baseline 一样拒绝
    if FScanSs = 0 then
    begin
      if FScanSe <> 0 then
        raise ECnJPEGException.Create(SCnErrorUnsupportedScanOrganization);
    end
    else if FScanCompCount <> 1 then
      raise ECnJPEGException.Create(SCnErrorUnsupportedScanOrganization);
    if (FScanAh > 0) and (FScanAl <> FScanAh - 1) then
      raise ECnJPEGException.Create(SCnErrorUnsupportedScanOrganization);
  end;
  for I := 0 to FScanCompCount - 1 do
  begin
    J := FScanCompIdx[I];
    if not FQuantTableDefined[FComponents[J].QuantTableID] then
      raise ECnJPEGException.Create(SCnErrorUndefinedJpegTable);
    if (FScanSs = 0) and not FDCTableDefined[FComponents[J].DCTableID] then
      raise ECnJPEGException.Create(SCnErrorUndefinedJpegTable);
    if (FScanSs > 0) and not FACTableDefined[FComponents[J].ACTableID] then
      raise ECnJPEGException.Create(SCnErrorUndefinedJpegTable);
  end;
end;

procedure TCnJPEGDecoder.ParseDRI(Marker: TCnJPEGMarker; SegLen: Integer);
begin
  if SegLen <> 4 then
    raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
  FRestartInterval := Marker.ReadWord;
end;

procedure TCnJPEGDecoder.ParseAPP0(Marker: TCnJPEGMarker; SegLen: Integer);
var
  Ident: array[0..4] of AnsiChar;
  Version: Word;
  Units: Byte;
  XDensity, YDensity: Word;
  ThumbW, ThumbH: Byte;
begin
  if SegLen < 16 then
    raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);

  Marker.ReadBuf(Ident[0], 5);
  if (Ident[0] = 'J') and (Ident[1] = 'F') and (Ident[2] = 'I') and
     (Ident[3] = 'F') and (Ident[4] = #0) then
  begin
    Version := Marker.ReadWord;
    Units := Marker.ReadByte;
    XDensity := Marker.ReadWord;
    YDensity := Marker.ReadWord;
    ThumbW := Marker.ReadByte;
    ThumbH := Marker.ReadByte;
    FSawJFIF := True;
    // 跳过缩略图数据
    if (ThumbW > 0) and (ThumbH > 0) then
      Marker.SkipBytes(ThumbW * ThumbH * 3);
  end
  else
  begin
    // 非 JFIF APP0，跳过剩余数据
    Marker.SkipBytes(SegLen - 2 - 5);
  end;
end;

procedure TCnJPEGDecoder.ParseAPP14(Marker: TCnJPEGMarker; SegLen: Integer);
var
  Ident: array[0..4] of AnsiChar;
  Version: Word;
  Transform: Byte;
begin
  if SegLen < 14 then
    raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);

  Marker.ReadBuf(Ident[0], 5);
  if (Ident[0] = 'A') and (Ident[1] = 'd') and (Ident[2] = 'o') and
    (Ident[3] = 'b') and (Ident[4] = 'e') then
  begin
    Version := Marker.ReadWord;
    Marker.ReadWord; // Flags0
    Marker.ReadWord; // flags
    Transform := Marker.ReadByte;
    FAdobeTransform := Transform;
    FSawAdobe := True;
    // Transform：四个分量时 0、1 是 CMYK，2 是 YCCK；三个分量时 0 是 RGB，1 是 YCbCr
    if FNumComponents = 4 then
      FColorSpace := jcCMYK;
  end
  else
  begin
    Marker.SkipBytes(SegLen - 2 - 5);
  end;
end;

procedure TCnJPEGDecoder.DetermineColorCoding;
begin
  // 三个分量的 JPEG 不一定是 YCbCr：带 JFIF 标记的一定是；不带的话，Adobe APP14 的
  // Transform = 0 表示三个分量原样存的是 RGB，没有 APP14 时看分量编号是不是 'R' 'G' 'B'
  FRGBCoded := False;
  if (FNumComponents = 3) and not FSawJFIF then
  begin
    if FSawAdobe then
      FRGBCoded := FAdobeTransform = 0
    else
      FRGBCoded := (FComponents[0].ID = Ord('R')) and
                   (FComponents[1].ID = Ord('G')) and
                   (FComponents[2].ID = Ord('B'));
  end;
end;

function TCnJPEGDecoder.SampleSubsampled(const Buf: array of Byte;
  BufW, BufH, X, Y, SubH, SubV: Integer): Byte;
var
  FX, FY, X0, Y0, X1, Y1: Integer;
begin
  // 从 MCU 内该分量的样点里取 (X, Y) 处的值，没有降采样时直接取；有降采样时在相邻的
  // 四个样点之间双线性插值（和三个分量时色度的做法相同）
  if (SubH = FMaxH) and (SubV = FMaxV) then
  begin
    Result := Buf[Y * BufW + X];
    Exit;
  end;
  FX := (X * SubH * 256) div FMaxH;
  FY := (Y * SubV * 256) div FMaxV;
  X0 := FX shr 8;
  Y0 := FY shr 8;
  X1 := X0 + 1;
  Y1 := Y0 + 1;
  if X1 >= BufW then X1 := X0;
  if Y1 >= BufH then Y1 := Y0;
  Result := Byte(((Buf[Y0 * BufW + X0] * (256 - (FX and $FF)) * (256 - (FY and $FF)) +
                  Buf[Y0 * BufW + X1] * (FX and $FF) * (256 - (FY and $FF)) +
                  Buf[Y1 * BufW + X0] * (256 - (FX and $FF)) * (FY and $FF) +
                  Buf[Y1 * BufW + X1] * (FX and $FF) * (FY and $FF)) shr 16));
end;

procedure TCnJPEGDecoder.CalculateMCUParams;
var
  I, K: Integer;
  MaxH, MaxV: Byte;
begin
  MaxH := 1;
  MaxV := 1;
  for I := 0 to FNumComponents - 1 do
  begin
    if FComponents[I].HSampFactor > MaxH then
      MaxH := FComponents[I].HSampFactor;
    if FComponents[I].VSampFactor > MaxV then
      MaxV := FComponents[I].VSampFactor;
  end;
  FMaxH := MaxH;
  FMaxV := MaxV;

  FMCUWidth := CnJPEGCheckedMulInt(8, MaxH);
  FMCUHeight := CnJPEGCheckedMulInt(8, MaxV);
  FMCUsPerRow := (FWidth + FMCUWidth - 1) div FMCUWidth;
  FMCUsPerCol := (FHeight + FMCUHeight - 1) div FMCUHeight;

  // 构建 MCU 块布局
  K := 0;
  for I := 0 to FNumComponents - 1 do
    Inc(K, CnJPEGCheckedMulInt(FComponents[I].HSampFactor,
      FComponents[I].VSampFactor));
  FBlocksInMCU := K;
end;

procedure TCnJPEGDecoder.ValidateCoefficientStorage;
var
  I, BlocksPerRow, BlocksPerCol, TotalBlocks, CoefCount: Integer;
begin
  for I := 0 to FNumComponents - 1 do
  begin
    BlocksPerRow := CnJPEGCheckedMulInt(FMCUsPerRow, FComponents[I].HSampFactor);
    BlocksPerCol := CnJPEGCheckedMulInt(FMCUsPerCol, FComponents[I].VSampFactor);
    TotalBlocks := CnJPEGCheckedMulInt(BlocksPerRow, BlocksPerCol);
    CoefCount := CnJPEGCheckedMulInt(TotalBlocks, CN_JPEG_BLOCK_SIZE);
    CnJPEGCheckedMulInt(CoefCount, SizeOf(SmallInt));
  end;
end;

function TCnJPEGDecoder.HuffmanDecode(var Table: TCnJPEGHuffmanTable): Byte;
var
  L: Integer;
  Code: Integer;
begin
  Code := 0;
  for L := 1 to 16 do
  begin
    Code := (Code shl 1) or FBitReader.GetBit;
    if (Table.Bits[L] > 0) and (Code >= Table.MinCode[L]) and
      (Code <= Table.MaxCode[L]) then
    begin
      Result := Table.HuffVal[Table.ValPtr[L] + Code - Table.MinCode[L]];
      Exit;
    end;
  end;
  raise ECnJPEGException.Create(SCnErrorInvalidHuffmanCode);
end;

function TCnJPEGDecoder.ScaledOutWidth: Integer;
begin
  case FScale of
    jsHalf:    Result := (FWidth + 1) div 2;
    jsQuarter: Result := (FWidth + 3) div 4;
    jsEighth:  Result := (FWidth + 7) div 8;
  else
    Result := FWidth;
  end;
end;

function TCnJPEGDecoder.ScaledOutHeight: Integer;
begin
  case FScale of
    jsHalf:    Result := (FHeight + 1) div 2;
    jsQuarter: Result := (FHeight + 3) div 4;
    jsEighth:  Result := (FHeight + 7) div 8;
  else
    Result := FHeight;
  end;
end;

procedure TCnJPEGDecoder.DecodeBlock(CompIdx: Integer;
  var Coef: array of SmallInt);
var
  K: Integer;
  S: Byte;
  RS: Byte;
  Run, Size: Byte;
  Diff, Val: Integer;
  DCTable, ACTable: PCnJPEGHuffmanTable;
begin
  // 清零系数
  FillChar(Coef[0], 128, 0);

  DCTable := @FDCTables[FComponents[CompIdx].DCTableID];
  ACTable := @FACTables[FComponents[CompIdx].ACTableID];

  // 解码 DC 系数
  S := HuffmanDecode(DCTable^);
  if S > CN_JPEG_MAX_ABS_BITS then
    raise ECnJPEGException.Create(SCnErrorInvalidHuffmanCode);

  if S = 0 then
    Diff := 0
  else
  begin
    Diff := FBitReader.GetBits(S);
    if Diff < (1 shl (S - 1)) then
      Diff := Diff - (1 shl S) + 1;
  end;
  Inc(FPrevDC[CompIdx], Diff);
  Coef[0] := SmallInt(FPrevDC[CompIdx]);

  // 解码 AC 系数
  K := 1;
  while K < 64 do
  begin
    RS := HuffmanDecode(ACTable^);
    Run := RS shr 4;
    Size := RS and $0F;

    if Size = 0 then
    begin
      if Run = 0 then
        Break  // EOB
      else if Run = 15 then
        Inc(K, 16)  // ZRL
      else
        Break;  // 无效，当作 EOB
      Continue;
    end;

    Inc(K, Run);
    if K >= 64 then Break;

    Val := FBitReader.GetBits(Size);
    if Val < (1 shl (Size - 1)) then
      Val := Val - (1 shl Size) + 1;

    Coef[CN_JPEG_ZIGZAG_ORDER[K]] := SmallInt(Val);
    Inc(K);
  end;
end;

procedure TCnJPEGDecoder.DequantizeAndIDCT(var Coef: array of SmallInt;
  QuantID: Integer; var OutPixels: array of Byte;
  CompIdx: Integer; AScale: TCnJPEGScale);
var
  I, X, Y, U, V, M: Integer;
  DQ: array[0..63] of Integer;
  Tmp: array[0..63] of Int64;  // Int64: keep full intermediate precision
  Sum: Int64;
  CosTbl: PCnJPEGIDCTCosTable;
begin
  // 缩放逆变换：输出块的大小 M 由 AScale 决定，每个输出样点是整个块里对应小方块的平均
  // M=8: full 8x8; M=4: half size; M=2: quarter size; M=1: DC only
  case AScale of
    jsHalf:    M := 4;
    jsQuarter: M := 2;
    jsEighth:  M := 1;
  else
    M := 8;
  end;
  // 余弦表随 M 选（见 CN_JPEG_IDCT_COS4 等的说明）；64 个系数全都参与
  case M of
    4: CosTbl := @CN_JPEG_IDCT_COS4;
    2: CosTbl := @CN_JPEG_IDCT_COS2;
    1: CosTbl := @CN_JPEG_IDCT_COS1;
  else
    CosTbl := @CN_JPEG_IDCT_COS;
  end;
  for I := 0 to 63 do
    DQ[I] := Coef[I] * FQuantTables[QuantID, I];

  // 行变换: Tmp[x*8+v] = sum_u cos[u][x] * DQ[v*8+u], 然后 >> 16
  for V := 0 to 7 do
  begin
    for X := 0 to M - 1 do
    begin
      Sum := 0;
      for U := 0 to 7 do
        Inc(Sum, Int64(CosTbl^[U, X]) * DQ[V * 8 + U]);
      Tmp[X * 8 + V] := Sum;  // no intermediate truncation, keep full precision
    end;
  end;

  // 列变换: Out[y*M+x] = (sum_{v=0}^{7} cos[v][y] * Tmp[x*8+v]) >> 32, +128, clamp
  for X := 0 to M - 1 do
  begin
    for Y := 0 to M - 1 do
    begin
      Sum := 0;
      for V := 0 to 7 do
        Inc(Sum, Int64(CosTbl^[V, Y]) * Tmp[X * 8 + V]);
      Sum := SarInt64(Sum + Int64($7FFFFFFF) + 1, 32);
      Inc(Sum, 128);
      if Sum < 0 then Sum := 0;
      if Sum > 255 then Sum := 255;
      OutPixels[Y * M + X] := Byte(Sum);
    end;
  end;
end;

procedure TCnJPEGDecoder.DecodeMCU(MCUX, MCUY: Integer; OutBmp: TBitmap);
var
  CompIdx, BX, BY, PX, PY: Integer;
  Coef: array[0..63] of SmallInt;
  Pixels: array[0..63] of Byte;
  M, ScaledMCUW, ScaledMCUH: Integer;
  CompBuf: array[0..3, 0..1023] of Byte;
  CompW, CompH: array[0..3] of Integer;
  OutX, OutY: Integer;
  MaxPX, MaxPY: Integer;
  YVal, CbVal, CrVal, AVal: Byte;
  CbX0, CbY0, CbX1, CbY1: Integer;
  CbFX, CbFY: Integer;  // fractional position for bilinear
  Cb00, Cb01, Cb10, Cb11: Byte;
  Cr00, Cr01, Cr10, Cr11: Byte;
  R, G, B: Integer;
  RowPtr: PByteArray;
  ImgX, ImgY: Integer;
  SubH, SubV: Integer;  // chroma subsampling factors
begin
  // Determine scaled block size
  case FScale of
    jsHalf:    M := 4;
    jsQuarter: M := 2;
    jsEighth:  M := 1;
  else
    M := 8;
  end;
  FillChar(CompBuf[0, 0], SizeOf(CompBuf), 0);

  // 解码每个分量的每个块
  for CompIdx := 0 to FNumComponents - 1 do
  begin
    CompW[CompIdx] := M * FComponents[CompIdx].HSampFactor;
    CompH[CompIdx] := M * FComponents[CompIdx].VSampFactor;

    for BY := 0 to FComponents[CompIdx].VSampFactor - 1 do
      for BX := 0 to FComponents[CompIdx].HSampFactor - 1 do
      begin
        DecodeBlock(CompIdx, Coef);
        DequantizeAndIDCT(Coef, FComponents[CompIdx].QuantTableID,
          Pixels, CompIdx, FScale);

        // 将 8×8 像素复制到分量缓冲
        for PY := 0 to M - 1 do
          for PX := 0 to M - 1 do
            CompBuf[CompIdx, (BY * M + PY) * CompW[CompIdx] + (BX * M + PX)] :=
              Pixels[PY * M + PX];
      end;
  end;

  // 上采样 + 色彩转换 + 写入位图
  ScaledMCUW := M * FMaxH;
  ScaledMCUH := M * FMaxV;
  MaxPX := ScaledMCUW;
  MaxPY := ScaledMCUH;
  if MCUX = FMCUsPerRow - 1 then
    MaxPX := ScaledOutWidth - MCUX * ScaledMCUW;
  if MCUY = FMCUsPerCol - 1 then
    MaxPY := ScaledOutHeight - MCUY * ScaledMCUH;

  OutX := MCUX * ScaledMCUW;
  OutY := MCUY * ScaledMCUH;

  for PY := 0 to MaxPY - 1 do
  begin
    ImgY := OutY + PY;
    if ImgY >= ScaledOutHeight then Break;
    if ImgY >= OutBmp.Height then Break;

    RowPtr := OutBmp.ScanLine[ImgY];

    for PX := 0 to MaxPX - 1 do
    begin
      ImgX := OutX + PX;
      if ImgX >= ScaledOutWidth then Break;
      if ImgX >= OutBmp.Width then Break;

      if FNumComponents = 1 then
      begin
        // 灰度
        YVal := CompBuf[0, PY * CompW[0] + PX];
        RowPtr[ImgX * 3]     := YVal;  // B
        RowPtr[ImgX * 3 + 1] := YVal;  // G
        RowPtr[ImgX * 3 + 2] := YVal;  // R
      end
      else if (FNumComponents = 3) and FRGBCoded then
      begin
        // 按 RGB 存储的文件：三个分量原样就是 R、G、B，不做颜色变换
        R := SampleSubsampled(CompBuf[0], CompW[0], CompH[0], PX, PY,
          FComponents[0].HSampFactor, FComponents[0].VSampFactor);
        G := SampleSubsampled(CompBuf[1], CompW[1], CompH[1], PX, PY,
          FComponents[1].HSampFactor, FComponents[1].VSampFactor);
        B := SampleSubsampled(CompBuf[2], CompW[2], CompH[2], PX, PY,
          FComponents[2].HSampFactor, FComponents[2].VSampFactor);
        RowPtr[ImgX * 3]     := Byte(B);
        RowPtr[ImgX * 3 + 1] := Byte(G);
        RowPtr[ImgX * 3 + 2] := Byte(R);
      end
      else if FNumComponents = 3 then
      begin
        // YCbCr → RGB
        YVal := CompBuf[0, PY * CompW[0] + PX];

        // Bilinear interpolation for chroma
        SubH := FComponents[1].HSampFactor;
        SubV := FComponents[1].VSampFactor;
        if (SubH = FMaxH) and (SubV = FMaxV) then
        begin
          // No subsampling - direct access
          CbVal := CompBuf[1, PY * CompW[1] + PX];
          CrVal := CompBuf[2, PY * CompW[2] + PX];
        end
        else
        begin
          // Bilinear interpolation
          // Map PX,PY from full-res to chroma-res with fixed-point fractions
          CbFX := (PX * SubH * 256) div FMaxH;
          CbFY := (PY * SubV * 256) div FMaxV;
          CbX0 := CbFX shr 8;
          CbY0 := CbFY shr 8;
          CbX1 := CbX0 + 1;
          CbY1 := CbY0 + 1;
          if CbX1 >= CompW[1] then CbX1 := CbX0;
          if CbY1 >= CompH[1] then CbY1 := CbY0;

          Cb00 := CompBuf[1, CbY0 * CompW[1] + CbX0];
          Cb10 := CompBuf[1, CbY0 * CompW[1] + CbX1];
          Cb01 := CompBuf[1, CbY1 * CompW[1] + CbX0];
          Cb11 := CompBuf[1, CbY1 * CompW[1] + CbX1];
          Cr00 := CompBuf[2, CbY0 * CompW[2] + CbX0];
          Cr10 := CompBuf[2, CbY0 * CompW[2] + CbX1];
          Cr01 := CompBuf[2, CbY1 * CompW[2] + CbX0];
          Cr11 := CompBuf[2, CbY1 * CompW[2] + CbX1];

          // Fixed-point bilinear: (256-w)*(256-h)*c00 + w*(256-h)*c10 + ...
          // Result >> 16, using 8-bit fractional weights
          CbVal := Byte(((Cb00 * (256 - (CbFX and $FF)) * (256 - (CbFY and $FF)) +
                          Cb10 * (CbFX and $FF) * (256 - (CbFY and $FF)) +
                          Cb01 * (256 - (CbFX and $FF)) * (CbFY and $FF) +
                          Cb11 * (CbFX and $FF) * (CbFY and $FF)) shr 16));
          CrVal := Byte(((Cr00 * (256 - (CbFX and $FF)) * (256 - (CbFY and $FF)) +
                          Cr10 * (CbFX and $FF) * (256 - (CbFY and $FF)) +
                          Cr01 * (256 - (CbFX and $FF)) * (CbFY and $FF) +
                          Cr11 * (CbFX and $FF) * (CbFY and $FF)) shr 16));
        end;

        // Use lookup tables for color conversion (avoids per-pixel Round)
        R := YVal + CnJPEGCrToR[CrVal];
        G := YVal + CnJPEGCbToG[CbVal] + CnJPEGCrToG[CrVal];
        B := YVal + CnJPEGCbToB[CbVal];
        if R < 0 then R := 0;
        if R > 255 then R := 255;
        if G < 0 then G := 0;
        if G > 255 then G := 255;
        if B < 0 then B := 0;
        if B > 255 then B := 255;

        RowPtr[ImgX * 3]     := Byte(B);  // B
        RowPtr[ImgX * 3 + 1] := Byte(G);  // G
        RowPtr[ImgX * 3 + 2] := Byte(R);  // R

      end
      else if FNumComponents = 4 then
      begin
        // CMYK → RGB，Adobe 的约定是四个分量存的都是取反后的值（0 表示该色料全量），
        // 所以 R = C * K / 255，不再取反
        YVal := CompBuf[0, PY * CompW[0] + PX];
        CbVal := SampleSubsampled(CompBuf[1], CompW[1], CompH[1], PX, PY,
          FComponents[1].HSampFactor, FComponents[1].VSampFactor);
        CrVal := SampleSubsampled(CompBuf[2], CompW[2], CompH[2], PX, PY,
          FComponents[2].HSampFactor, FComponents[2].VSampFactor);
        AVal := SampleSubsampled(CompBuf[3], CompW[3], CompH[3], PX, PY,
          FComponents[3].HSampFactor, FComponents[3].VSampFactor);
        if FAdobeTransform = 2 then
        begin
          // YCCK: YCbCr to RGB, then multiply by K
          R := YVal + CnJPEGCrToR[CrVal];
          G := YVal + CnJPEGCbToG[CbVal] + CnJPEGCrToG[CrVal];
          B := YVal + CnJPEGCbToB[CbVal];
          R := (R * AVal) div 255;
          G := (G * AVal) div 255;
          B := (B * AVal) div 255;
        end
        else
        begin
          // CMYK（transform = 0，或者没有 APP14）
          R := YVal * AVal div 255;
          G := CbVal * AVal div 255;
          B := CrVal * AVal div 255;
        end;
        if R < 0 then R := 0;
        if R > 255 then R := 255;
        if G < 0 then G := 0;
        if G > 255 then G := 255;
        if B < 0 then B := 0;
        if B > 255 then B := 255;
        RowPtr[ImgX * 3]     := Byte(B);
        RowPtr[ImgX * 3 + 1] := Byte(G);
        RowPtr[ImgX * 3 + 2] := Byte(R);
      end;
    end;
  end;
end;

procedure TCnJPEGDecoder.DecodeScanBaseline(OutBmp: TBitmap; Marker: TCnJPEGMarker);
var
  MCUX, MCUY: Integer;
  MCUCount: Integer;
  TotalMCUs: Integer;
  I: Integer;
begin
  MCUCount := 0;
  TotalMCUs := FMCUsPerRow * FMCUsPerCol;

  for MCUY := 0 to FMCUsPerCol - 1 do
  begin
    for MCUX := 0 to FMCUsPerRow - 1 do
    begin
      DecodeMCU(MCUX, MCUY, OutBmp);
      Inc(MCUCount);

      // 重启间隔处理
      if (FRestartInterval > 0) and
         (MCUCount mod FRestartInterval = 0) and
         (MCUCount < TotalMCUs) then
      begin
        // 对齐到字节边界（丢弃填充位）
        FBitReader.AlignToByte;
        // 重置 DC 预测值
        for I := 0 to FNumComponents - 1 do
          FPrevDC[I] := 0;
        // 清除 RST 标记
        FBitReader.ClearMarker;
      end;
    end;
  end;

  FBitReader.AlignToByte;
  if Marker.ReadMarker <> CN_JPEG_EOI then
    raise ECnJPEGException.Create(SCnErrorUnexpectedEndOfJpegData);
end;

procedure TCnJPEGDecoder.AllocCoefBlocks;
var
  I, TotalBlocks: Integer;
begin
  // 先初始化一维数组，再清空每个二维子数组，确保从干净状态开始
  SetLength(FCoefBlocks, CN_JPEG_MAX_COMPONENTS);
  for I := 0 to CN_JPEG_MAX_COMPONENTS - 1 do
  begin
    FCompBlocksPerRow[I] := 0;
    FCompBlocksPerCol[I] := 0;
    SetLength(FCoefBlocks[I], 0);
  end;

  for I := 0 to FNumComponents - 1 do
  begin
    FCompBlocksPerRow[I] := CnJPEGCheckedMulInt(FMCUsPerRow,
      FComponents[I].HSampFactor);
    FCompBlocksPerCol[I] := CnJPEGCheckedMulInt(FMCUsPerCol,
      FComponents[I].VSampFactor);
    TotalBlocks := CnJPEGCheckedMulInt(FCompBlocksPerRow[I],
      FCompBlocksPerCol[I]);
    TotalBlocks := CnJPEGCheckedMulInt(TotalBlocks, CN_JPEG_BLOCK_SIZE);
    SetLength(FCoefBlocks[I], TotalBlocks);
    FillChar(FCoefBlocks[I][0], CnJPEGCheckedMulInt(TotalBlocks,
      SizeOf(SmallInt)), 0);
  end;
end;

function TCnJPEGDecoder.GetCoefBlockPtr(CompIdx, BlockX, BlockY: Integer): PSmallInt;
var
  BlockIdx: Integer;
begin
  BlockIdx := BlockY * FCompBlocksPerRow[CompIdx] + BlockX;
  Result := @FCoefBlocks[CompIdx][BlockIdx * 64];
end;

function TCnJPEGDecoder.GetScanBlocksPerRow(CompIdx: Integer): Integer;
begin
  // 非交错扫描里这个分量一行有多少个块：(宽 × 水平采样因子 + MCU 宽 - 1) div MCU 宽
  // 它不大于按 MCU 补齐的 FCompBlocksPerRow，系数块的行距用的是后者
  Result := (CnJPEGCheckedMulInt(FWidth, FComponents[CompIdx].HSampFactor) +
    FMCUWidth - 1) div FMCUWidth;
end;

function TCnJPEGDecoder.GetScanBlocksPerCol(CompIdx: Integer): Integer;
begin
  Result := (CnJPEGCheckedMulInt(FHeight, FComponents[CompIdx].VSampFactor) +
    FMCUHeight - 1) div FMCUHeight;
end;

procedure TCnJPEGDecoder.DecodeDCProgressiveBlock(CompIdx: Integer;
  DCTable: PCnJPEGHuffmanTable; CoefPtr: PSmallInt);
var
  S: Byte;
  Diff: Integer;
begin
  if FScanAh = 0 then
  begin
    // 首次扫描：Huffman 解码 DC 差分值
    S := HuffmanDecode(DCTable^);
    if S > CN_JPEG_MAX_ABS_BITS then
      raise ECnJPEGException.Create(SCnErrorInvalidHuffmanCode);

    if S = 0 then
      Diff := 0
    else
    begin
      Diff := FBitReader.GetBits(S);
      if Diff < (1 shl (S - 1)) then
        Diff := Diff - (1 shl S) + 1;
    end;
    Inc(FPrevDC[CompIdx], Diff);
    // 逐次逼近的首扫存的是差分值累加后左移 Al 位的结果，低 Al 位是 0
    CoefPtr^ := SmallInt(FPrevDC[CompIdx] shl FScanAl);
  end
  else
  begin
    // 精化扫描：读 1 位修正位，为 1 就把第 Al 位置上（T.81 G.1.2.1）
    // 首扫存的是真值向下取整到 2^Al 的倍数，负系数同样是少存了一个 2^Al，
    // 所以不分符号，都是把这一位或上去
    if FBitReader.GetBit = 1 then
      CoefPtr^ := SmallInt(Integer(CoefPtr^) or (1 shl FScanAl));
  end;
end;

procedure TCnJPEGDecoder.DecodeDCScanProgressive;
var
  MCUX, MCUY: Integer;
  CompIdx, ScanIdx: Integer;
  BX, BY: Integer;
  BlockX, BlockY: Integer;
  BlocksPerRow, BlocksPerCol: Integer;
  DCTable: PCnJPEGHuffmanTable;
  UnitCount, TotalUnits: Integer;
begin
  // 重启间隔按 MCU 计：交错扫描的一个 MCU 含各分量的若干个块，非交错扫描的一个 MCU 就是一个块
  UnitCount := 0;

  if FScanCompCount > 1 then
  begin
    // 交错扫描：按 MCU 走，每个分量在 MCU 里按采样因子有若干个块，图像不够的补齐
    TotalUnits := FMCUsPerRow * FMCUsPerCol;

    for MCUY := 0 to FMCUsPerCol - 1 do
    begin
      for MCUX := 0 to FMCUsPerRow - 1 do
      begin
        for ScanIdx := 0 to FScanCompCount - 1 do
        begin
          CompIdx := FScanCompIdx[ScanIdx];
          DCTable := @FDCTables[FComponents[CompIdx].DCTableID];

          for BY := 0 to FComponents[CompIdx].VSampFactor - 1 do
            for BX := 0 to FComponents[CompIdx].HSampFactor - 1 do
              DecodeDCProgressiveBlock(CompIdx, DCTable,
                GetCoefBlockPtr(CompIdx,
                  MCUX * FComponents[CompIdx].HSampFactor + BX,
                  MCUY * FComponents[CompIdx].VSampFactor + BY));
        end;

        Inc(UnitCount);
        // 重启：对齐到字节边界（丢掉填充位），重置各分量的 DC 预测值
        if (FRestartInterval > 0) and
           (UnitCount mod FRestartInterval = 0) and
           (UnitCount < TotalUnits) then
        begin
          FBitReader.AlignToByte;
          for ScanIdx := 0 to FNumComponents - 1 do
            FPrevDC[ScanIdx] := 0;
          FBitReader.ClearMarker;
        end;
      end;
    end;
  end
  else
  begin
    // 非交错扫描（只含一个分量）：按这个分量实际的块数走，不补齐到整个 MCU（T.81 B.2.3）
    CompIdx := FScanCompIdx[0];
    DCTable := @FDCTables[FComponents[CompIdx].DCTableID];
    BlocksPerRow := GetScanBlocksPerRow(CompIdx);
    BlocksPerCol := GetScanBlocksPerCol(CompIdx);
    TotalUnits := BlocksPerRow * BlocksPerCol;

    for BlockY := 0 to BlocksPerCol - 1 do
    begin
      for BlockX := 0 to BlocksPerRow - 1 do
      begin
        DecodeDCProgressiveBlock(CompIdx, DCTable,
          GetCoefBlockPtr(CompIdx, BlockX, BlockY));

        Inc(UnitCount);
        if (FRestartInterval > 0) and
           (UnitCount mod FRestartInterval = 0) and
           (UnitCount < TotalUnits) then
        begin
          FBitReader.AlignToByte;
          FPrevDC[CompIdx] := 0;
          FBitReader.ClearMarker;
        end;
      end;
    end;
  end;
end;

procedure TCnJPEGDecoder.DecodeACScanProgressive;
var
  BlockX, BlockY: Integer;
  CompIdx: Integer;
  K: Integer;
  RS: Byte;
  Run, Size: Byte;
  Val, NewVal: Integer;
  CoefPtr: PSmallIntArray;
  ACTable: PCnJPEGHuffmanTable;
  BlocksPerRow, BlocksPerCol: Integer;
  BlockCount, TotalBlocks: Integer;
  EOBRun: Integer;
  Val64: Int64;
begin
  // AC 扫描是非交错的（单分量）：按这个分量实际的块数走，不补齐到整个 MCU（T.81 B.2.3）
  CompIdx := FScanCompIdx[0];
  if CompIdx < 0 then Exit;
  ACTable := @FACTables[FComponents[CompIdx].ACTableID];

  BlocksPerRow := GetScanBlocksPerRow(CompIdx);
  BlocksPerCol := GetScanBlocksPerCol(CompIdx);
  TotalBlocks := BlocksPerRow * BlocksPerCol;

  BlockCount := 0;
  EOBRun := 0;

  for BlockY := 0 to BlocksPerCol - 1 do
  begin
    for BlockX := 0 to BlocksPerRow - 1 do
    begin
      CoefPtr := PSmallIntArray(GetCoefBlockPtr(CompIdx, BlockX, BlockY));

      if FScanAh = 0 then
      begin
        // 首次 AC 扫描
        if EOBRun > 0 then
          Dec(EOBRun)  // EOB 游程跳过当前块
        else
        begin
          K := FScanSs;
          while K <= FScanSe do
          begin
            RS := HuffmanDecode(ACTable^);
            Run := RS shr 4;
            Size := RS and $0F;

            if Size = 0 then
            begin
              if Run = 15 then
              begin
                Inc(K, 16);  // ZRL
                Continue;
              end;
              // EOB run: EOBn where n=Run (0..14)
              EOBRun := 1 shl Run;
              if Run > 0 then
                EOBRun := EOBRun + FBitReader.GetBits(Run);
              Dec(EOBRun);  // current block counts as 1
              Break;
            end;

            Inc(K, Run);
            if K > FScanSe then Break;

            Val := FBitReader.GetBits(Size);
            if Val < (1 shl (Size - 1)) then
              Val := Val - (1 shl Size) + 1;

            // Shift in Int64 to avoid overflow, then clamp to SmallInt
            Val64 := Int64(Val) shl FScanAl;
            if Val64 > High(SmallInt) then
              Val64 := High(SmallInt);
            if Val64 < Low(SmallInt) then
              Val64 := Low(SmallInt);

            CoefPtr[CN_JPEG_ZIGZAG_ORDER[K]] := SmallInt(Val64);
            Inc(K);
          end;
        end;
      end
      else
      begin
        // AC 精化扫描，读取顺序照 T.81 图 G.7：
        //   在当前位置读 RS 码；是新系数（低 4 位不是 0）就紧接着读符号位；
        //   再往后走，已有的非零系数各读一位修正位，零系数把游程计数减一，停在计数减到负数的
        //   那个零位置上，新系数放在那里（ZRL 是一边读修正位一边跨过 16 个零系数）；
        //   读到 EOBn 之后，从当前位置到谱选终点，已有的非零系数各读一位修正位
        K := FScanSs;
        if EOBRun = 0 then
        begin
          while K <= FScanSe do
          begin
            RS := HuffmanDecode(ACTable^);
            Run := RS shr 4;
            Size := RS and $0F;
            NewVal := 0;

            if Size <> 0 then
            begin
              // 新系数的幅值是 2^Al，RS 码的低 4 位是 1；符号位紧跟在 RS 码后面
              if FBitReader.GetBit = 1 then
                NewVal := 1 shl FScanAl
              else
                NewVal := -(1 shl FScanAl);
            end
            else if Run < 15 then
            begin
              // EOBn：游程长度是 2^Run 加上 Run 位附加值，本块算在游程里
              EOBRun := 1 shl Run;
              if Run > 0 then
                EOBRun := EOBRun + FBitReader.GetBits(Run);
              Break;
            end;
            // Run = 15、Size = 0 是 ZRL，后面只往后走，不放进新系数

            // 往后走：已有的非零系数读修正位，零系数把游程计数减一，
            // 停在游程计数减到负数的那个零位置上
            while True do
            begin
              if CoefPtr[CN_JPEG_ZIGZAG_ORDER[K]] <> 0 then
                CnJPEGRefineCoefficient(CoefPtr[CN_JPEG_ZIGZAG_ORDER[K]],
                  FBitReader.GetBit, FScanAl)
              else
              begin
                if Run = 0 then
                  Break;
                Dec(Run);
              end;
              Inc(K);
              if K > FScanSe then
                Break;  // 走出了谱选范围，还没停在该停的位置上
            end;

            if NewVal <> 0 then
            begin
              if K > FScanSe then
                Break;
              CoefPtr[CN_JPEG_ZIGZAG_ORDER[K]] := SmallInt(NewVal);
            end;
            Inc(K);
          end;
        end;

        if EOBRun > 0 then
        begin
          // 从当前位置到谱选终点，已有的非零系数各读一位修正位
          while K <= FScanSe do
          begin
            if CoefPtr[CN_JPEG_ZIGZAG_ORDER[K]] <> 0 then
              CnJPEGRefineCoefficient(CoefPtr[CN_JPEG_ZIGZAG_ORDER[K]],
                FBitReader.GetBit, FScanAl);
            Inc(K);
          end;
          Dec(EOBRun);
        end;
      end;

      Inc(BlockCount);
      if (FRestartInterval > 0) and
         (BlockCount mod FRestartInterval = 0) and
         (BlockCount < TotalBlocks) then
      begin
        FBitReader.AlignToByte;
        FBitReader.ClearMarker;
        EOBRun := 0;
      end;
    end;
  end;
end;

procedure TCnJPEGDecoder.FinalizeProgressive(OutBmp: TBitmap);
var
  CompIdx, BX, BY, PX, PY: Integer;
  BlockX, BlockY: Integer;
  Coef: array[0..63] of SmallInt;
  Pixels: array[0..63] of Byte;
  CompBuf: array[0..3, 0..1023] of Byte;
  CompW, CompH: array[0..3] of Integer;
  MCUX, MCUY: Integer;
  OutX, OutY: Integer;
  MaxPX, MaxPY: Integer;
  YVal, CbVal, CrVal: Byte;
  CbX0, CbY0, CbX1, CbY1: Integer;
  CbFX, CbFY: Integer;
  Cb00, Cb01, Cb10, Cb11: Byte;
  Cr00, Cr01, Cr10, Cr11: Byte;
  R, G, B: Integer;
  RowPtr: PByteArray;
  ImgX, ImgY: Integer;
  AVal: Byte;
  M, ScaledMCUW, ScaledMCUH: Integer;
  SubH, SubV: Integer;
begin
  // Determine scaled block size
  case FScale of
    jsHalf:    M := 4;
    jsQuarter: M := 2;
    jsEighth:  M := 1;
  else
    M := 8;
  end;
  for MCUY := 0 to FMCUsPerCol - 1 do
  begin
    for MCUX := 0 to FMCUsPerRow - 1 do
    begin
      FillChar(CompBuf[0, 0], SizeOf(CompBuf), 0);

      for CompIdx := 0 to FNumComponents - 1 do
      begin
        CompW[CompIdx] := M * FComponents[CompIdx].HSampFactor;
        CompH[CompIdx] := M * FComponents[CompIdx].VSampFactor;

        for BY := 0 to FComponents[CompIdx].VSampFactor - 1 do
          for BX := 0 to FComponents[CompIdx].HSampFactor - 1 do
          begin
            BlockX := MCUX * FComponents[CompIdx].HSampFactor + BX;
            BlockY := MCUY * FComponents[CompIdx].VSampFactor + BY;

            // 从系数块存储中取出系数
            Move(GetCoefBlockPtr(CompIdx, BlockX, BlockY)^,
              Coef[0], 128);

            DequantizeAndIDCT(Coef, FComponents[CompIdx].QuantTableID,
              Pixels, CompIdx, FScale);

            for PY := 0 to M - 1 do
              for PX := 0 to M - 1 do
                CompBuf[CompIdx, (BY * M + PY) * CompW[CompIdx] + (BX * M + PX)] :=
                  Pixels[PY * M + PX];
          end;
      end;

      // 上采样 + 色彩转换 + 写入位图（与 DecodeMCU 相同逻辑）
      ScaledMCUW := M * FMaxH;
      ScaledMCUH := M * FMaxV;
      MaxPX := ScaledMCUW;
      MaxPY := ScaledMCUH;
      if MCUX = FMCUsPerRow - 1 then
        MaxPX := ScaledOutWidth - MCUX * ScaledMCUW;
      if MCUY = FMCUsPerCol - 1 then
        MaxPY := ScaledOutHeight - MCUY * ScaledMCUH;

      OutX := MCUX * ScaledMCUW;
      OutY := MCUY * ScaledMCUH;

      for PY := 0 to MaxPY - 1 do
      begin
        ImgY := OutY + PY;
        if ImgY >= ScaledOutHeight then Break;
        if ImgY >= OutBmp.Height then Break;

        RowPtr := OutBmp.ScanLine[ImgY];

        for PX := 0 to MaxPX - 1 do
        begin
          ImgX := OutX + PX;
          if ImgX >= ScaledOutWidth then Break;
          if ImgX >= OutBmp.Width then Break;

          if FNumComponents = 1 then
          begin
            YVal := CompBuf[0, PY * CompW[0] + PX];
            RowPtr[ImgX * 3]     := YVal;
            RowPtr[ImgX * 3 + 1] := YVal;
            RowPtr[ImgX * 3 + 2] := YVal;
          end
          else if (FNumComponents = 3) and FRGBCoded then
          begin
            // 按 RGB 存储的文件：三个分量原样就是 R、G、B，不做颜色变换
            R := SampleSubsampled(CompBuf[0], CompW[0], CompH[0], PX, PY,
              FComponents[0].HSampFactor, FComponents[0].VSampFactor);
            G := SampleSubsampled(CompBuf[1], CompW[1], CompH[1], PX, PY,
              FComponents[1].HSampFactor, FComponents[1].VSampFactor);
            B := SampleSubsampled(CompBuf[2], CompW[2], CompH[2], PX, PY,
              FComponents[2].HSampFactor, FComponents[2].VSampFactor);
            RowPtr[ImgX * 3]     := Byte(B);
            RowPtr[ImgX * 3 + 1] := Byte(G);
            RowPtr[ImgX * 3 + 2] := Byte(R);
          end
          else if FNumComponents = 3 then
          begin
            YVal := CompBuf[0, PY * CompW[0] + PX];

            // Bilinear interpolation for chroma
            SubH := FComponents[1].HSampFactor;
            SubV := FComponents[1].VSampFactor;
            if (SubH = FMaxH) and (SubV = FMaxV) then
            begin
              CbVal := CompBuf[1, PY * CompW[1] + PX];
              CrVal := CompBuf[2, PY * CompW[2] + PX];
            end
            else
            begin
              CbFX := (PX * SubH * 256) div FMaxH;
              CbFY := (PY * SubV * 256) div FMaxV;
              CbX0 := CbFX shr 8;
              CbY0 := CbFY shr 8;
              CbX1 := CbX0 + 1;
              CbY1 := CbY0 + 1;
              if CbX1 >= CompW[1] then CbX1 := CbX0;
              if CbY1 >= CompH[1] then CbY1 := CbY0;

              Cb00 := CompBuf[1, CbY0 * CompW[1] + CbX0];
              Cb10 := CompBuf[1, CbY0 * CompW[1] + CbX1];
              Cb01 := CompBuf[1, CbY1 * CompW[1] + CbX0];
              Cb11 := CompBuf[1, CbY1 * CompW[1] + CbX1];
              Cr00 := CompBuf[2, CbY0 * CompW[2] + CbX0];
              Cr10 := CompBuf[2, CbY0 * CompW[2] + CbX1];
              Cr01 := CompBuf[2, CbY1 * CompW[2] + CbX0];
              Cr11 := CompBuf[2, CbY1 * CompW[2] + CbX1];

              CbVal := Byte(((Cb00 * (256 - (CbFX and $FF)) * (256 - (CbFY and $FF)) +
                              Cb10 * (CbFX and $FF) * (256 - (CbFY and $FF)) +
                              Cb01 * (256 - (CbFX and $FF)) * (CbFY and $FF) +
                              Cb11 * (CbFX and $FF) * (CbFY and $FF)) shr 16));
              CrVal := Byte(((Cr00 * (256 - (CbFX and $FF)) * (256 - (CbFY and $FF)) +
                              Cr10 * (CbFX and $FF) * (256 - (CbFY and $FF)) +
                              Cr01 * (256 - (CbFX and $FF)) * (CbFY and $FF) +
                              Cr11 * (CbFX and $FF) * (CbFY and $FF)) shr 16));
            end;

            R := YVal + CnJPEGCrToR[CrVal];
            G := YVal + CnJPEGCbToG[CbVal] + CnJPEGCrToG[CrVal];
            B := YVal + CnJPEGCbToB[CbVal];
            if R < 0 then R := 0;
            if R > 255 then R := 255;
            if G < 0 then G := 0;
            if G > 255 then G := 255;
            if B < 0 then B := 0;
            if B > 255 then B := 255;

            RowPtr[ImgX * 3]     := Byte(B);
            RowPtr[ImgX * 3 + 1] := Byte(G);
            RowPtr[ImgX * 3 + 2] := Byte(R);
          end
          else if FNumComponents = 4 then
          begin
            // CMYK → RGB，Adobe 的约定是四个分量存的都是取反后的值（0 表示该色料全量），
            // 所以 R = C * K / 255，不再取反
            YVal := CompBuf[0, PY * CompW[0] + PX];
            CbVal := SampleSubsampled(CompBuf[1], CompW[1], CompH[1], PX, PY,
              FComponents[1].HSampFactor, FComponents[1].VSampFactor);
            CrVal := SampleSubsampled(CompBuf[2], CompW[2], CompH[2], PX, PY,
              FComponents[2].HSampFactor, FComponents[2].VSampFactor);
            AVal := SampleSubsampled(CompBuf[3], CompW[3], CompH[3], PX, PY,
              FComponents[3].HSampFactor, FComponents[3].VSampFactor);
            if FAdobeTransform = 2 then
            begin
              // YCCK: YCbCr to RGB, then multiply by K
              R := YVal + CnJPEGCrToR[CrVal];
              G := YVal + CnJPEGCbToG[CbVal] + CnJPEGCrToG[CrVal];
              B := YVal + CnJPEGCbToB[CbVal];
              R := (R * AVal) div 255;
              G := (G * AVal) div 255;
              B := (B * AVal) div 255;
            end
            else
            begin
              // CMYK（transform = 0，或者没有 APP14）
              R := YVal * AVal div 255;
              G := CbVal * AVal div 255;
              B := CrVal * AVal div 255;
            end;
            if R < 0 then R := 0;
            if R > 255 then R := 255;
            if G < 0 then G := 0;
            if G > 255 then G := 255;
            if B < 0 then B := 0;
            if B > 255 then B := 255;
            RowPtr[ImgX * 3]     := Byte(B);
            RowPtr[ImgX * 3 + 1] := Byte(G);
            RowPtr[ImgX * 3 + 2] := Byte(R);
          end;
        end;
      end;
    end;
  end;
end;

procedure TCnJPEGDecoder.DecodeScanProgressive(OutBmp: TBitmap;
  Stream: TStream; Marker: TCnJPEGMarker);
var
  Code: Word;
  SegLen: Word;
  SegEnd: Int64;
  HitMarker: Word;
begin
  // 预分配系数块存储
  AllocCoefBlocks;

  // 渐进式多扫描循环（首个 SOS 已在 Decode 中解析）
  repeat
    // 初始化 DC 预测值
    FillChar(FPrevDC[0], SizeOf(FPrevDC), 0);

    // 创建位读取器
    if FBitReader <> nil then
      FBitReader.Free;
    FBitReader := TCnJPEGBitReader.Create(Stream);

    // 解码当前扫描
    if FScanSs = 0 then
      DecodeDCScanProgressive
    else
      DecodeACScanProgressive;

    // 释放位读取器
    HitMarker := FBitReader.HitMarker;
    if not FBitReader.IsEOF then
      FBitReader.AlignToByte;
    FBitReader.Free;
    FBitReader := nil;

    // 确定下一个 marker
    if HitMarker <> 0 then
    begin
      // BitReader 遇到了 marker，流位置在 marker 代码之后
      // 回退 2 字节重新读取 marker
      Stream.Seek(-2, soFromCurrent);
      Code := Marker.ReadMarker;
    end
    else
    begin
      // 从流中读取下一个 marker
      Code := Marker.ReadMarker;
    end;

    if Code = CN_JPEG_EOI then Break;

    // 处理扫描间的 marker
    SegLen := Marker.ReadWord;
    if SegLen < 2 then
      raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
    SegEnd := Marker.Position + Int64(SegLen) - 2;
    Marker.SetSegmentEnd(SegEnd);
    while True do
    begin
      if Code = CN_JPEG_SOS then
      begin
        ParseSOS(Marker, SegLen);
        if Marker.Position < SegEnd then
          Marker.SkipBytes(SegEnd - Marker.Position);
        if Marker.Position <> SegEnd then
          raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
        Marker.ClearSegmentEnd;
        Break;  // 继续下一次扫描
      end
      else if Code = CN_JPEG_DHT then
      begin
        ParseDHT(Marker, SegLen);
      end
      else if Code = CN_JPEG_DRI then
      begin
        ParseDRI(Marker, SegLen);
      end
      else
      begin
        // 跳过未知段
        if SegLen >= 2 then
          Marker.SkipBytes(SegLen - 2);
      end;

      if Marker.Position < SegEnd then
        Marker.SkipBytes(SegEnd - Marker.Position);
      if Marker.Position <> SegEnd then
        raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
      Marker.ClearSegmentEnd;

      Code := Marker.ReadMarker;
      if Code = CN_JPEG_EOI then Break;
      SegLen := Marker.ReadWord;
      if SegLen < 2 then
        raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
      SegEnd := Marker.Position + Int64(SegLen) - 2;
      Marker.SetSegmentEnd(SegEnd);
    end;

    if Code = CN_JPEG_EOI then Break;
  until False;

  // 所有扫描完成：反量化 + IDCT + 色彩转换
  FinalizeProgressive(OutBmp);
end;

procedure TCnJPEGDecoder.ApplySmoothing(OutBmp: TBitmap);
var
  X, Y: Integer;
  Row0, Row1, Row2: PByteArray;
  BmpW, BmpH: Integer;
  R, G, B: Integer;
  TmpBmp: TBitmap;
  DstRow: PByteArray;
begin
  if not FSmoothing then Exit;
  if FScale <> jsFullSize then Exit;

  BmpW := OutBmp.Width;
  BmpH := OutBmp.Height;
  if (BmpW < 3) or (BmpH < 3) then Exit;

  TmpBmp := TBitmap.Create;
  try
    TmpBmp.HandleType := bmDIB;
    TmpBmp.PixelFormat := pf24bit;
    TmpBmp.Width := BmpW;
    TmpBmp.Height := BmpH;
    TmpBmp.Canvas.Draw(0, 0, OutBmp);

    for Y := 1 to BmpH - 2 do
    begin
      Row0 := TmpBmp.ScanLine[Y - 1];
      Row1 := TmpBmp.ScanLine[Y];
      Row2 := TmpBmp.ScanLine[Y + 1];
      DstRow := OutBmp.ScanLine[Y];

      for X := 1 to BmpW - 2 do
      begin
        // 简单 3x3 平均滤波（仅在块边界处）
        if ((X mod 8 = 0) or (Y mod 8 = 0)) then
        begin
          B := (Row0[(X-1)*3] + Row0[X*3] + Row0[(X+1)*3] +
                Row1[(X-1)*3] + Row1[X*3] + Row1[(X+1)*3] +
                Row2[(X-1)*3] + Row2[X*3] + Row2[(X+1)*3]) div 9;
          G := (Row0[(X-1)*3+1] + Row0[X*3+1] + Row0[(X+1)*3+1] +
                Row1[(X-1)*3+1] + Row1[X*3+1] + Row1[(X+1)*3+1] +
                Row2[(X-1)*3+1] + Row2[X*3+1] + Row2[(X+1)*3+1]) div 9;
          R := (Row0[(X-1)*3+2] + Row0[X*3+2] + Row0[(X+1)*3+2] +
                Row1[(X-1)*3+2] + Row1[X*3+2] + Row1[(X+1)*3+2] +
                Row2[(X-1)*3+2] + Row2[X*3+2] + Row2[(X+1)*3+2]) div 9;
          DstRow[X*3] := Byte(B);
          DstRow[X*3+1] := Byte(G);
          DstRow[X*3+2] := Byte(R);
        end;
      end;
    end;
  finally
    TmpBmp.Free;
  end;
end;

procedure TCnJPEGDecoder.Decode(Stream: TStream; OutBmp: TBitmap;
  AScale: TCnJPEGScale; APerformance: TCnJPEGPerformance;
  ASmoothing: Boolean; AProgressiveDisplay: Boolean);
var
  Marker: TCnJPEGMarker;
  Code: Word;
  SegLen: Word;
  SegEnd: Int64;
  I: Integer;
begin
  FScale := AScale;
  FPerformance := APerformance;
  FSmoothing := ASmoothing;
  FProgressiveDisplay := AProgressiveDisplay;
  FRestartInterval := 0;
  // 解码器对象可以接着解下一个文件，这几个只认文件头的状态要清掉
  FAdobeTransform := 0;
  FSawJFIF := False;
  FSawAdobe := False;
  FRGBCoded := False;

  Stream.Position := 0;
  Marker := TCnJPEGMarker.Create(Stream);
  try
    // 1. 读取 SOI
    Code := Marker.ReadMarker;
    if Code <> CN_JPEG_SOI then
      raise ECnJPEGException.Create(SCnErrorInvalidJpegMissingSoi);

    // 2. 循环读取 marker
    repeat
      Code := Marker.ReadMarker;

      // 无段 marker
      if Code = CN_JPEG_EOI then
        Break;
      if Code = CN_JPEG_TEM then
        Continue;
      if (Code >= CN_JPEG_RST0) and (Code <= CN_JPEG_RST7) then
        Continue;

      // 读取段长度
      SegLen := Marker.ReadWord;
      if SegLen < 2 then
        raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
      SegEnd := Marker.Position + Int64(SegLen) - 2;
      Marker.SetSegmentEnd(SegEnd);

      case Code of
        CN_JPEG_APP0:
          ParseAPP0(Marker, SegLen);
        CN_JPEG_APP14:
          ParseAPP14(Marker, SegLen);
        CN_JPEG_DQT:
          ParseDQT(Marker, SegLen);
        CN_JPEG_DHT:
          ParseDHT(Marker, SegLen);
        CN_JPEG_DRI:
          ParseDRI(Marker, SegLen);
        CN_JPEG_SOF0, CN_JPEG_SOF1:
          ParseSOF(Marker, SegLen, Code);
        CN_JPEG_SOF2:
          ParseSOF(Marker, SegLen, Code);
        CN_JPEG_SOS:
          begin
            ParseSOS(Marker, SegLen);
            if Marker.Position < SegEnd then
              Marker.SkipBytes(SegEnd - Marker.Position);
            if Marker.Position <> SegEnd then
              raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
            Marker.ClearSegmentEnd;
            Break;
          end;
      else
        begin
          // 跳过未知段
          if SegLen >= 2 then
            Marker.SkipBytes(SegLen - 2);
        end;
      end;

      // Safety net: skip any unconsumed segment data
      if Marker.Position < SegEnd then
        Marker.SkipBytes(SegEnd - Marker.Position);
      if Marker.Position <> SegEnd then
        raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
      Marker.ClearSegmentEnd;
    until False;

    // 3. 计算 MCU 参数
    if not FProgressive then
    begin
      if (FScanCompCount <> FNumComponents) or
         (FScanSs <> 0) or (FScanSe <> 63) or
         (FScanAh <> 0) or (FScanAl <> 0) then
        raise ECnJPEGException.Create(SCnErrorUnsupportedScanOrganization);
      for I := 0 to FNumComponents - 1 do
        if FScanCompIdx[I] <> I then
          raise ECnJPEGException.Create(SCnErrorUnsupportedScanOrganization);
    end;
    // 三个分量的文件：定下是按 YCbCr 还是按 RGB 存的
    DetermineColorCoding;
    CalculateMCUParams;
    ValidateCoefficientStorage;

    // 4. 设置输出位图
    OutBmp.HandleType := bmDIB;
    OutBmp.PixelFormat := pf24bit;
    OutBmp.Width := ScaledOutWidth;
    OutBmp.Height := ScaledOutHeight;

    for I := 0 to 3 do
      FPrevDC[I] := 0;

    // 6. 解码扫描数据
    if FProgressive then
      DecodeScanProgressive(OutBmp, Stream, Marker)
    else
    begin
      // Baseline：创建位读取器并解码
      FBitReader := TCnJPEGBitReader.Create(Stream);
      try
        DecodeScanBaseline(OutBmp, Marker);
      finally
        FBitReader.Free;
        FBitReader := nil;
      end;
    end;

      // 7. 平滑处理
      ApplySmoothing(OutBmp);
  finally
    Marker.Free;
  end;
end;

//============================================================================
// TCnJPEGEncoder
//============================================================================

constructor TCnJPEGEncoder.Create;
begin
  inherited Create;
  FQuality := 75;
  FGrayscale := False;
  FProgressive := False;
  FStream := nil;
  FBitWriter := nil;
end;

destructor TCnJPEGEncoder.Destroy;
begin
  if FBitWriter <> nil then
    FBitWriter.Free;
  inherited Destroy;
end;

procedure TCnJPEGEncoder.BuildQuantTables(Quality: Integer);
var
  I: Integer;
  Scale: Integer;
  Q: Int64;
begin
  // 缩放系数和 libjpeg 的 jpeg_quality_scaling 相同：质量 50 时为 100（原表不变）
  if Quality < 1 then Quality := 1;
  if Quality > 100 then Quality := 100;
  if Quality < 50 then
    Scale := 5000 div Quality
  else
    Scale := 200 - Quality * 2;

  // 亮度量化表，标准表常量是自然顺序，FQuantTables 也按自然顺序存放：
  // 量化时用自然下标取步长，写 DQT 时才换成 ZigZag 顺序
  for I := 0 to 63 do
  begin
    Q := (Int64(CN_JPEG_STD_LUMINANCE_QUANT[I]) * Scale + 50) div 100;
    if Q < 1 then Q := 1;
    if Q > 255 then Q := 255;
    FQuantTables[0, I] := Word(Q);
  end;

  // 色度量化表
  for I := 0 to 63 do
  begin
    Q := (Int64(CN_JPEG_STD_CHROMINANCE_QUANT[I]) * Scale + 50) div 100;
    if Q < 1 then Q := 1;
    if Q > 255 then Q := 255;
    FQuantTables[1, I] := Word(Q);
  end;
end;

procedure TCnJPEGEncoder.BuildEncLookup(const Bits: array of Byte;
  const HuffVal: array of Byte; NumVals: Integer;
  var EncCode: array of Cardinal; var EncSize: array of Byte);
var
  I, K: Integer;
  Code: Cardinal;
  L: Integer;
begin
  for I := 0 to 255 do
  begin
    EncCode[I] := 0;
    EncSize[I] := 0;
  end;

  Code := 0;
  K := 0;
  for L := 1 to 16 do
  begin
    for I := 1 to Bits[L - 1] do  // 开放数组 0 基，原数组 1 基
    begin
      EncCode[HuffVal[K]] := Code;
      EncSize[HuffVal[K]] := L;
      Inc(Code);
      Inc(K);
      if K >= NumVals then Break;
    end;
    if K >= NumVals then Break;
    Code := Code shl 1;
  end;
end;

procedure TCnJPEGEncoder.BuildStandardHuffmanTables;
var
  I: Integer;
begin
  // 复制标准 BITS/HUFFVAL 到解码表结构
  for I := 1 to 16 do
  begin
    FDCTables[0].Bits[I] := CN_JPEG_STD_DC_LUMINANCE_BITS[I];
    FDCTables[1].Bits[I] := CN_JPEG_STD_DC_CHROMINANCE_BITS[I];
    FACTables[0].Bits[I] := CN_JPEG_STD_AC_LUMINANCE_BITS[I];
    FACTables[1].Bits[I] := CN_JPEG_STD_AC_CHROMINANCE_BITS[I];
  end;
  for I := 0 to 11 do
  begin
    FDCTables[0].HuffVal[I] := CN_JPEG_STD_DC_LUMINANCE_VAL[I];
    FDCTables[1].HuffVal[I] := CN_JPEG_STD_DC_CHROMINANCE_VAL[I];
  end;
  for I := 0 to 161 do
  begin
    FACTables[0].HuffVal[I] := CN_JPEG_STD_AC_LUMINANCE_VAL[I];
    FACTables[1].HuffVal[I] := CN_JPEG_STD_AC_CHROMINANCE_VAL[I];
  end;

  // 构建编码查找表
  BuildEncLookup(CN_JPEG_STD_DC_LUMINANCE_BITS,
    CN_JPEG_STD_DC_LUMINANCE_VAL, 12,
    FDCEncCode[0], FDCEncSize[0]);
  BuildEncLookup(CN_JPEG_STD_DC_CHROMINANCE_BITS,
    CN_JPEG_STD_DC_CHROMINANCE_VAL, 12,
    FDCEncCode[1], FDCEncSize[1]);
  BuildEncLookup(CN_JPEG_STD_AC_LUMINANCE_BITS,
    CN_JPEG_STD_AC_LUMINANCE_VAL, 162,
    FACEncCode[0], FACEncSize[0]);
  BuildEncLookup(CN_JPEG_STD_AC_CHROMINANCE_BITS,
    CN_JPEG_STD_AC_CHROMINANCE_VAL, 162,
    FACEncCode[1], FACEncSize[1]);
end;

procedure TCnJPEGEncoder.WriteWord(W: Word);
begin
  W := UInt16ToBigEndian(W);
  CnJPEGWriteExact(FStream, W, 2);
end;

procedure TCnJPEGEncoder.WriteSOI;
var
  W: Word;
begin
  W := CN_JPEG_SOI;
  WriteWord(W);
end;

procedure TCnJPEGEncoder.WriteAPP0;
var
  W: Word;
  B: Byte;
  Ident: array[0..4] of AnsiChar;
begin
  W := CN_JPEG_APP0;
  WriteWord(W);
  W := 16;  // 段长度
  WriteWord(W);
  Ident := 'JFIF';
  CnJPEGWriteExact(FStream, Ident[0], 5);  // "JFIF\0"
  W := $0101;  // 版本 1.1
  WriteWord(W);
  B := 0;  // 密度单位（无单位）
  CnJPEGWriteExact(FStream, B, 1);
  W := 1;  // X 密度
  WriteWord(W);
  W := 1;  // Y 密度
  WriteWord(W);
  B := 0;  // 缩略图宽度
  CnJPEGWriteExact(FStream, B, 1);
  B := 0;  // 缩略图高度
  CnJPEGWriteExact(FStream, B, 1);
end;

procedure TCnJPEGEncoder.WriteDQT;
var
  W: Word;
  B: Byte;
  I, T: Integer;
begin
  for T := 0 to 1 do
  begin
    if FGrayscale and (T = 1) then Break;  // 灰度模式只写亮度表
    W := CN_JPEG_DQT;
    WriteWord(W);
    W := 2 + 1 + 64;  // 段长度
    WriteWord(W);
    B := T;  // 精度=0 (8bit), 表 ID=T
    CnJPEGWriteExact(FStream, B, 1);
    // 按 ZigZag 顺序写入量化表
    for I := 0 to 63 do
    begin
      B := Byte(FQuantTables[T, CN_JPEG_ZIGZAG_ORDER[I]]);
      CnJPEGWriteExact(FStream, B, 1);
    end;
  end;
end;

procedure TCnJPEGEncoder.WriteSOF0;
var
  W: Word;
  B: Byte;
begin
  W := CN_JPEG_SOF0;
  WriteWord(W);
  if FGrayscale then
    W := 2 + 1 + 2 + 2 + 1 + 1 * 3  // 1 分量
  else
    W := 2 + 1 + 2 + 2 + 1 + 3 * 3;  // 3 分量
  WriteWord(W);
  B := 8;  // 样本精度
  CnJPEGWriteExact(FStream, B, 1);
  W := FHeight;
  WriteWord(W);
  W := FWidth;
  WriteWord(W);
  if FGrayscale then
  begin
    B := 1;  // 分量数
    CnJPEGWriteExact(FStream, B, 1);
    B := 1;  // 分量 ID
    CnJPEGWriteExact(FStream, B, 1);
    B := $11;  // H=1, V=1
    CnJPEGWriteExact(FStream, B, 1);
    B := 0;  // 量化表 ID
    CnJPEGWriteExact(FStream, B, 1);
  end
  else
  begin
    B := 3;  // 分量数
    CnJPEGWriteExact(FStream, B, 1);
    // Y
    B := 1; CnJPEGWriteExact(FStream, B, 1);  // ID
    B := $22; CnJPEGWriteExact(FStream, B, 1);  // H=2, V=2
    B := 0; CnJPEGWriteExact(FStream, B, 1);  // 量化表 0
    // Cb
    B := 2; CnJPEGWriteExact(FStream, B, 1);
    B := $11; CnJPEGWriteExact(FStream, B, 1);  // H=1, V=1
    B := 1; CnJPEGWriteExact(FStream, B, 1);  // 量化表 1
    // Cr
    B := 3; CnJPEGWriteExact(FStream, B, 1);
    B := $11; CnJPEGWriteExact(FStream, B, 1);
    B := 1; CnJPEGWriteExact(FStream, B, 1);
  end;
end;

procedure TCnJPEGEncoder.WriteSOF2;
var
  W: Word;
  B: Byte;
begin
  W := CN_JPEG_SOF2;
  WriteWord(W);
  if FGrayscale then
    W := 2 + 1 + 2 + 2 + 1 + 1 * 3  // 1 分量
  else
    W := 2 + 1 + 2 + 2 + 1 + 3 * 3;  // 3 分量
  WriteWord(W);
  B := 8;  // 样本精度
  CnJPEGWriteExact(FStream, B, 1);
  W := FHeight;
  WriteWord(W);
  W := FWidth;
  WriteWord(W);
  if FGrayscale then
  begin
    B := 1;  // 分量数
    CnJPEGWriteExact(FStream, B, 1);
    B := 1;  // 分量 ID
    CnJPEGWriteExact(FStream, B, 1);
    B := $11;  // H=1, V=1
    CnJPEGWriteExact(FStream, B, 1);
    B := 0;  // 量化表 ID
    CnJPEGWriteExact(FStream, B, 1);
  end
  else
  begin
    B := 3;  // 分量数
    CnJPEGWriteExact(FStream, B, 1);
    // Y
    B := 1; CnJPEGWriteExact(FStream, B, 1);  // ID
    B := $22; CnJPEGWriteExact(FStream, B, 1);  // H=2, V=2
    B := 0; CnJPEGWriteExact(FStream, B, 1);  // 量化表 0
    // Cb
    B := 2; CnJPEGWriteExact(FStream, B, 1);
    B := $11; CnJPEGWriteExact(FStream, B, 1);  // H=1, V=1
    B := 1; CnJPEGWriteExact(FStream, B, 1);  // 量化表 1
    // Cr
    B := 3; CnJPEGWriteExact(FStream, B, 1);
    B := $11; CnJPEGWriteExact(FStream, B, 1);
    B := 1; CnJPEGWriteExact(FStream, B, 1);
  end;
end;

procedure TCnJPEGEncoder.WriteDHT;
var
  W: Word;
  B: Byte;
  I, T: Integer;
  Total: Integer;
begin
  for T := 0 to 1 do
  begin
    // DC 表
    Total := 0;
    for I := 1 to 16 do
      Inc(Total, FDCTables[T].Bits[I]);
    W := CN_JPEG_DHT;
    WriteWord(W);
    W := 2 + 1 + 16 + Total;
    WriteWord(W);
    B := T;  // DC 表, ID=T
    CnJPEGWriteExact(FStream, B, 1);
    for I := 1 to 16 do
    begin
      B := FDCTables[T].Bits[I];
      CnJPEGWriteExact(FStream, B, 1);
    end;
    for I := 0 to Total - 1 do
    begin
      B := FDCTables[T].HuffVal[I];
      CnJPEGWriteExact(FStream, B, 1);
    end;

    // AC 表
    Total := 0;
    for I := 1 to 16 do
      Inc(Total, FACTables[T].Bits[I]);
    W := CN_JPEG_DHT;
    WriteWord(W);
    W := 2 + 1 + 16 + Total;
    WriteWord(W);
    B := $10 or T;  // AC 表, ID=T
    CnJPEGWriteExact(FStream, B, 1);
    for I := 1 to 16 do
    begin
      B := FACTables[T].Bits[I];
      CnJPEGWriteExact(FStream, B, 1);
    end;
    for I := 0 to Total - 1 do
    begin
      B := FACTables[T].HuffVal[I];
      CnJPEGWriteExact(FStream, B, 1);
    end;

    if FGrayscale and (T = 0) then Break;  // 灰度只需一套表
  end;
end;

procedure TCnJPEGEncoder.WriteSOS;
var
  W: Word;
  B: Byte;
begin
  W := CN_JPEG_SOS;
  WriteWord(W);
  if FGrayscale then
    W := 2 + 1 + 1 * 2 + 3
  else
    W := 2 + 1 + 3 * 2 + 3;
  WriteWord(W);

  if FGrayscale then
  begin
    B := 1; CnJPEGWriteExact(FStream, B, 1);  // 分量数
    B := 1; CnJPEGWriteExact(FStream, B, 1);  // 分量 ID
    B := $00; CnJPEGWriteExact(FStream, B, 1);  // DC=0, AC=0
  end
  else
  begin
    B := 3; CnJPEGWriteExact(FStream, B, 1);  // 分量数
    B := 1; CnJPEGWriteExact(FStream, B, 1); B := $00; CnJPEGWriteExact(FStream, B, 1);  // Y: DC=0, AC=0
    B := 2; CnJPEGWriteExact(FStream, B, 1); B := $11; CnJPEGWriteExact(FStream, B, 1);  // Cb: DC=1, AC=1
    B := 3; CnJPEGWriteExact(FStream, B, 1); B := $11; CnJPEGWriteExact(FStream, B, 1);  // Cr: DC=1, AC=1
  end;

  B := 0; CnJPEGWriteExact(FStream, B, 1);  // Ss
  B := 63; CnJPEGWriteExact(FStream, B, 1);  // Se
  B := 0; CnJPEGWriteExact(FStream, B, 1);  // Ah=0, Al=0
end;

procedure TCnJPEGEncoder.WriteEOI;
var
  W: Word;
begin
  W := CN_JPEG_EOI;
  WriteWord(W);
end;

procedure TCnJPEGEncoder.WriteSOSForScan(Ss, Se, Ah, Al: Byte;
  CompIdx: Integer; IsAC: Boolean);
var
  W: Word;
  B, DCTbl, ACTbl: Byte;
begin
  W := CN_JPEG_SOS;
  WriteWord(W);
  W := 2 + 1 + 1 * 2 + 3;
  WriteWord(W);
  B := 1;
  CnJPEGWriteExact(FStream, B, 1);
  B := CompIdx + 1;
  CnJPEGWriteExact(FStream, B, 1);
  DCTbl := CompIdx;
  if DCTbl > 1 then DCTbl := 1;
  ACTbl := DCTbl;
  B := (DCTbl shl 4) or ACTbl;
  CnJPEGWriteExact(FStream, B, 1);
  B := Ss; CnJPEGWriteExact(FStream, B, 1);
  B := Se; CnJPEGWriteExact(FStream, B, 1);
  B := (Ah shl 4) or Al; CnJPEGWriteExact(FStream, B, 1);
end;

procedure TCnJPEGEncoder.WriteSOSProgressive(Ss, Se, Ah, Al: Byte;
  CompList: array of Integer; NumComps: Integer);
var
  W: Word;
  B: Byte;
  I, CompIdx: Integer;
  DCTbl, ACTbl: Byte;
begin
  W := CN_JPEG_SOS;
  WriteWord(W);
  W := 2 + 1 + NumComps * 2 + 3;
  WriteWord(W);
  B := NumComps;
  CnJPEGWriteExact(FStream, B, 1);
  for I := 0 to NumComps - 1 do
  begin
    CompIdx := CompList[I];
    B := CompIdx + 1;
    CnJPEGWriteExact(FStream, B, 1);
    DCTbl := CompIdx;
    if DCTbl > 1 then DCTbl := 1;
    ACTbl := DCTbl;
    B := (DCTbl shl 4) or ACTbl;
    CnJPEGWriteExact(FStream, B, 1);
  end;
  B := Ss; CnJPEGWriteExact(FStream, B, 1);
  B := Se; CnJPEGWriteExact(FStream, B, 1);
  B := (Ah shl 4) or Al; CnJPEGWriteExact(FStream, B, 1);
end;

function TCnJPEGEncoder.GetEncCoefBlockPtr(CompIdx, BlockX,
  BlockY: Integer): PSmallInt;
var
  BlockIdx: Integer;
begin
  BlockIdx := BlockY * FCompBlocksPerRow[CompIdx] + BlockX;
  Result := @FCoefBlocks[CompIdx][BlockIdx * 64];
end;

procedure TCnJPEGEncoder.EncodeBlock(Pixels: array of Byte; CompIdx: Integer;
  QuantID: Integer; var PrevDC: Integer);
var
  I, X, Y, U, V: Integer;
  F: array[0..63] of Integer;
  Tmp: array[0..63] of Integer;
  QCoef: array[0..63] of Integer;
  ZigCoef: array[0..63] of Integer;
  Sum: Int64;
  DCVal, Diff, S, RS: Integer;
  Run, Size, K: Integer;
  Val, A: Integer;
  TblIdx: Integer;
begin
  // 1. 电平偏移
  for I := 0 to 63 do
    F[I] := Pixels[I] - 128;

  // 2. FDCT（行变换 + 列变换）
  for Y := 0 to 7 do
    for U := 0 to 7 do
    begin
      Sum := 0;
      for X := 0 to 7 do
        Inc(Sum, Int64(CN_JPEG_IDCT_COS[U, X]) * F[X + Y * 8]);
      Tmp[U + Y * 8] := Integer(SarInt64(Sum, 16));
    end;
  for U := 0 to 7 do
    for V := 0 to 7 do
    begin
      Sum := 0;
      for Y := 0 to 7 do
        Inc(Sum, Int64(CN_JPEG_IDCT_COS[V, Y]) * Tmp[U + Y * 8]);
      QCoef[V * 8 + U] := Integer(SarInt64(Sum, 16));
    end;

  // 3. 量化
  for I := 0 to 63 do
  begin
    if QCoef[I] >= 0 then
      QCoef[I] := (QCoef[I] + FQuantTables[QuantID, I] div 2) div
        FQuantTables[QuantID, I]
    else
      QCoef[I] := -((-QCoef[I] + FQuantTables[QuantID, I] div 2) div
        FQuantTables[QuantID, I]);
  end;

  // 4. ZigZag 重排
  for I := 0 to 63 do
    ZigCoef[I] := QCoef[CN_JPEG_ZIGZAG_ORDER[I]];

  // 5. Huffman 编码
  TblIdx := 0;
  if CompIdx > 0 then TblIdx := 1;

  // DC 编码（差分）
  DCVal := ZigCoef[0];
  Diff := DCVal - PrevDC;
  PrevDC := DCVal;

  A := Abs(Diff);
  S := 0;
  while A > 0 do
  begin
    Inc(S);
    A := A shr 1;
  end;

  // 写 DC Huffman 码
  FBitWriter.PutBits(FDCEncCode[TblIdx, S], FDCEncSize[TblIdx, S]);
  // 写 DC 附加位
  if S > 0 then
  begin
    if Diff < 0 then
      Val := Diff + (1 shl S) - 1
    else
      Val := Diff;
    FBitWriter.PutBits(Cardinal(Val), S);
  end;

  // AC 编码
  K := 1;
  Run := 0;
  while K < 64 do
  begin
    if ZigCoef[K] = 0 then
    begin
      Inc(Run);
      Inc(K);
      Continue;
    end;

    // 输出零游程
    while Run >= 16 do
    begin
      // ZRL
      FBitWriter.PutBits(FACEncCode[TblIdx, $F0], FACEncSize[TblIdx, $F0]);
      Dec(Run, 16);
    end;

    // 计算系数的 category
    A := Abs(ZigCoef[K]);
    Size := 0;
    while A > 0 do
    begin
      Inc(Size);
      A := A shr 1;
    end;

    RS := (Run shl 4) or Size;
    FBitWriter.PutBits(FACEncCode[TblIdx, RS], FACEncSize[TblIdx, RS]);

    // 写系数附加位
    if ZigCoef[K] < 0 then
      Val := ZigCoef[K] + (1 shl Size) - 1
    else
      Val := ZigCoef[K];
    FBitWriter.PutBits(Cardinal(Val), Size);

    Run := 0;
    Inc(K);
  end;

  // 如果剩余都是零，写 EOB
  if Run > 0 then
    FBitWriter.PutBits(FACEncCode[TblIdx, $00], FACEncSize[TblIdx, $00]);
end;

procedure TCnJPEGEncoder.EncodeMCU(SrcBmp: TBitmap; MCUX, MCUY: Integer);
var
  Pixels: array[0..63] of Byte;
  BX, BY, PX, PY: Integer;
  R, G, B: Byte;
  ImgX, ImgY: Integer;
  RowPtr: PByteArray;
  YVal, CbVal, CrVal: Integer;
  YBuf: array[0..15, 0..15] of Byte;
  CbBuf, CrBuf: array[0..7, 0..7] of Byte;
  CbX, CbY: Integer;
begin
  // 读取 MCU 像素到缓冲区
  FillChar(YBuf, SizeOf(YBuf), 128);
  FillChar(CbBuf, SizeOf(CbBuf), 128);
  FillChar(CrBuf, SizeOf(CrBuf), 128);

  for PY := 0 to FMCUHeight - 1 do
  begin
    ImgY := MCUY * FMCUHeight + PY;
    if ImgY >= SrcBmp.Height then ImgY := SrcBmp.Height - 1;
    if ImgY < 0 then Continue;
    RowPtr := SrcBmp.ScanLine[ImgY];

    for PX := 0 to FMCUWidth - 1 do
    begin
      ImgX := MCUX * FMCUWidth + PX;
      if ImgX >= SrcBmp.Width then ImgX := SrcBmp.Width - 1;
      if ImgX < 0 then Continue;

      B := RowPtr[ImgX * 3];
      G := RowPtr[ImgX * 3 + 1];
      R := RowPtr[ImgX * 3 + 2];

      if FGrayscale then
      begin
        YBuf[PY, PX] := Byte(Round(0.299 * R + 0.587 * G + 0.114 * B));
      end
      else
      begin
        YVal := Round(0.299 * R + 0.587 * G + 0.114 * B);
        CbVal := Round(-0.16874 * R - 0.33126 * G + 0.5 * B) + 128;
        CrVal := Round(0.5 * R - 0.41869 * G - 0.08131 * B) + 128;
        if YVal < 0 then YVal := 0;
        if YVal > 255 then YVal := 255;
        if CbVal < 0 then CbVal := 0;
        if CbVal > 255 then CbVal := 255;
        if CrVal < 0 then CrVal := 0;
        if CrVal > 255 then CrVal := 255;
        YBuf[PY, PX] := Byte(YVal);
        // 4:2:0 下采样
        CbX := PX div 2;
        CbY := PY div 2;
        CbBuf[CbY, CbX] := Byte(CbVal);
        CrBuf[CbY, CbX] := Byte(CrVal);
      end;
    end;
  end;

  // 编码 Y 分量
  for BY := 0 to FMaxV - 1 do
    for BX := 0 to FMaxH - 1 do
    begin
      for PY := 0 to 7 do
        for PX := 0 to 7 do
          Pixels[PY * 8 + PX] := YBuf[BY * 8 + PY, BX * 8 + PX];
      EncodeBlock(Pixels, 0, 0, FPrevDC[0]);
    end;

  // 编码 Cb/Cr 分量
  if not FGrayscale then
  begin
    for PY := 0 to 7 do
      for PX := 0 to 7 do
        Pixels[PY * 8 + PX] := CbBuf[PY, PX];
    EncodeBlock(Pixels, 1, 1, FPrevDC[1]);

    for PY := 0 to 7 do
      for PX := 0 to 7 do
        Pixels[PY * 8 + PX] := CrBuf[PY, PX];
    EncodeBlock(Pixels, 2, 1, FPrevDC[2]);
  end;
end;

procedure TCnJPEGEncoder.Encode(SrcBmp: TBitmap; AStream: TStream;
  AQuality: TCnJPEGQualityRange; AGrayscale: Boolean;
  AProgressive: Boolean);
var
  I: Integer;
  MCUX, MCUY: Integer;
  SrcPF: TPixelFormat;
begin
  FQuality := AQuality;
  FGrayscale := AGrayscale;
  FProgressive := AProgressive;
  FStream := AStream;
  FWidth := SrcBmp.Width;
  FHeight := SrcBmp.Height;

  if FGrayscale then
  begin
    FNumComponents := 1;
    FMaxH := 1;
    FMaxV := 1;
    FHSampFactor[0] := 1;
    FVSampFactor[0] := 1;
  end
  else
  begin
    FNumComponents := 3;
    FMaxH := 2;
    FMaxV := 2;
    FHSampFactor[0] := 2; FVSampFactor[0] := 2;
    FHSampFactor[1] := 1; FVSampFactor[1] := 1;
    FHSampFactor[2] := 1; FVSampFactor[2] := 1;
  end;

  FMCUWidth := 8 * FMaxH;
  FMCUHeight := 8 * FMaxV;
  FMCUsPerRow := (FWidth + FMCUWidth - 1) div FMCUWidth;
  FMCUsPerCol := (FHeight + FMCUHeight - 1) div FMCUHeight;

  // 确保源位图是 24 位
  SrcPF := SrcBmp.PixelFormat;
  SrcBmp.HandleType := bmDIB;
  SrcBmp.PixelFormat := pf24bit;

  // 构建表
  BuildQuantTables(FQuality);
  BuildStandardHuffmanTables;

  // 初始化 DC 预测值
  for I := 0 to 3 do
    FPrevDC[I] := 0;

  if FProgressive then
  begin
    EncodeProgressive(SrcBmp);
  end
  else
  begin
    // 写入 JPEG 文件头
    WriteSOI;
    WriteAPP0;
    WriteDQT;
    WriteSOF0;
    WriteDHT;
    WriteSOS;

    // 创建位写入器
    FBitWriter := TCnJPEGBitWriter.Create(FStream);
    try
      // 编码所有 MCU
      for MCUY := 0 to FMCUsPerCol - 1 do
      begin
        for MCUX := 0 to FMCUsPerRow - 1 do
        begin
          EncodeMCU(SrcBmp, MCUX, MCUY);
        end;
      end;

      // 刷新位写入器
      FBitWriter.Flush;
    finally
      FBitWriter.Free;
      FBitWriter := nil;
    end;

    // 写入 EOI
    WriteEOI;
  end;

  // 恢复源位图格式
  if SrcPF <> pf24bit then
    SrcBmp.PixelFormat := SrcPF;
end;

procedure TCnJPEGEncoder.ComputeAllCoefBlocks(SrcBmp: TBitmap);
var
  MCUX, MCUY, BX, BY, PX, PY: Integer;
  R, G, B: Byte;
  ImgX, ImgY: Integer;
  RowPtr: PByteArray;
  YVal, CbVal, CrVal: Integer;
  YBuf: array[0..15, 0..15] of Byte;
  CbBuf, CrBuf: array[0..7, 0..7] of Byte;
  CbX, CbY: Integer;
  I, X, Y, U, V: Integer;
  F: array[0..63] of Integer;
  Tmp: array[0..63] of Integer;
  QCoef: array[0..63] of Integer;
  Sum: Int64;
  CoefPtr: PSmallIntArray;
  CompIdx, TotalBlocks: Integer;
begin
  for CompIdx := 0 to FNumComponents - 1 do
  begin
    FCompBlocksPerRow[CompIdx] := CnJPEGCheckedMulInt(FMCUsPerRow,
      FHSampFactor[CompIdx]);
    FCompBlocksPerCol[CompIdx] := CnJPEGCheckedMulInt(FMCUsPerCol,
      FVSampFactor[CompIdx]);
    TotalBlocks := CnJPEGCheckedMulInt(FCompBlocksPerRow[CompIdx],
      FCompBlocksPerCol[CompIdx]);
    TotalBlocks := CnJPEGCheckedMulInt(TotalBlocks, CN_JPEG_BLOCK_SIZE);
    SetLength(FCoefBlocks[CompIdx], TotalBlocks);
    FillChar(FCoefBlocks[CompIdx][0], CnJPEGCheckedMulInt(TotalBlocks,
      SizeOf(SmallInt)), 0);
  end;

  for MCUY := 0 to FMCUsPerCol - 1 do
  begin
    for MCUX := 0 to FMCUsPerRow - 1 do
    begin
      FillChar(YBuf, SizeOf(YBuf), 128);
      FillChar(CbBuf, SizeOf(CbBuf), 128);
      FillChar(CrBuf, SizeOf(CrBuf), 128);

      for PY := 0 to FMCUHeight - 1 do
      begin
        ImgY := MCUY * FMCUHeight + PY;
        if ImgY >= SrcBmp.Height then ImgY := SrcBmp.Height - 1;
        if ImgY < 0 then Continue;
        RowPtr := SrcBmp.ScanLine[ImgY];
        for PX := 0 to FMCUWidth - 1 do
        begin
          ImgX := MCUX * FMCUWidth + PX;
          if ImgX >= SrcBmp.Width then ImgX := SrcBmp.Width - 1;
          if ImgX < 0 then Continue;
          B := RowPtr[ImgX * 3];
          G := RowPtr[ImgX * 3 + 1];
          R := RowPtr[ImgX * 3 + 2];
          if FGrayscale then
            YBuf[PY, PX] := Byte(Round(0.299 * R + 0.587 * G + 0.114 * B))
          else
          begin
            YVal := Round(0.299 * R + 0.587 * G + 0.114 * B);
            CbVal := Round(-0.16874 * R - 0.33126 * G + 0.5 * B) + 128;
            CrVal := Round(0.5 * R - 0.41869 * G - 0.08131 * B) + 128;
            if YVal < 0 then YVal := 0;
            if YVal > 255 then YVal := 255;
            if CbVal < 0 then CbVal := 0;
            if CbVal > 255 then CbVal := 255;
            if CrVal < 0 then CrVal := 0;
            if CrVal > 255 then CrVal := 255;
            YBuf[PY, PX] := Byte(YVal);
            CbX := PX div 2;
            CbY := PY div 2;
            CbBuf[CbY, CbX] := Byte(CbVal);
            CrBuf[CbY, CbX] := Byte(CrVal);
          end;
        end;
      end;

      // 计算每个分量的 DCT 系数
      for BY := 0 to FMaxV - 1 do
        for BX := 0 to FMaxH - 1 do
        begin
          // FDCT for Y block
          for PY := 0 to 7 do
            for PX := 0 to 7 do
              F[PY * 8 + PX] := YBuf[BY * 8 + PY, BX * 8 + PX] - 128;
          // 行变换
          for Y := 0 to 7 do
            for U := 0 to 7 do
            begin
              Sum := 0;
              for X := 0 to 7 do
                Inc(Sum, Int64(CN_JPEG_IDCT_COS[U, X]) * F[X + Y * 8]);
              Tmp[U + Y * 8] := Integer(SarInt64(Sum, 16));
            end;
          // 列变换
          for U := 0 to 7 do
            for V := 0 to 7 do
            begin
              Sum := 0;
              for Y := 0 to 7 do
                Inc(Sum, Int64(CN_JPEG_IDCT_COS[V, Y]) * Tmp[U + Y * 8]);
              QCoef[V * 8 + U] := Integer(SarInt64(Sum, 16));
            end;
          // 量化
          for I := 0 to 63 do
          begin
            if QCoef[I] >= 0 then
              QCoef[I] := (QCoef[I] + FQuantTables[0, I] div 2) div FQuantTables[0, I]
            else
              QCoef[I] := -((-QCoef[I] + FQuantTables[0, I] div 2) div FQuantTables[0, I]);
          end;
          // 存储
          CoefPtr := PSmallIntArray(GetEncCoefBlockPtr(0,
            MCUX * FHSampFactor[0] + BX, MCUY * FVSampFactor[0] + BY));
          for I := 0 to 63 do
            CoefPtr[I] := SmallInt(QCoef[I]);
        end;

      if not FGrayscale then
      begin
        for CompIdx := 1 to 2 do
        begin
          // FDCT for Cb/Cr block
          for PY := 0 to 7 do
            for PX := 0 to 7 do
            begin
              if CompIdx = 1 then
                F[PY * 8 + PX] := CbBuf[PY, PX] - 128
              else
                F[PY * 8 + PX] := CrBuf[PY, PX] - 128;
            end;
          for Y := 0 to 7 do
            for U := 0 to 7 do
            begin
              Sum := 0;
              for X := 0 to 7 do
                Inc(Sum, Int64(CN_JPEG_IDCT_COS[U, X]) * F[X + Y * 8]);
              Tmp[U + Y * 8] := Integer(SarInt64(Sum, 16));
            end;
          for U := 0 to 7 do
            for V := 0 to 7 do
            begin
              Sum := 0;
              for Y := 0 to 7 do
                Inc(Sum, Int64(CN_JPEG_IDCT_COS[V, Y]) * Tmp[U + Y * 8]);
              QCoef[V * 8 + U] := Integer(SarInt64(Sum, 16));
            end;
          for I := 0 to 63 do
          begin
            if QCoef[I] >= 0 then
              QCoef[I] := (QCoef[I] + FQuantTables[1, I] div 2) div FQuantTables[1, I]
            else
              QCoef[I] := -((-QCoef[I] + FQuantTables[1, I] div 2) div FQuantTables[1, I]);
          end;
          CoefPtr := PSmallIntArray(GetEncCoefBlockPtr(CompIdx, MCUX, MCUY));
          for I := 0 to 63 do
            CoefPtr[I] := SmallInt(QCoef[I]);
        end;
      end;
    end;
  end;
end;

procedure TCnJPEGEncoder.EncodeDCFirstScan(CompList: array of Integer;
  NumComps: Integer; Al: Byte);
var
  MCUX, MCUY, ScanIdx, CompIdx, BX, BY: Integer;
  CoefPtr: PSmallIntArray;
  DCVal, Diff, S, A, Val: Integer;
  TblIdx: Integer;
begin
  for ScanIdx := 0 to 3 do
    FPrevDC[ScanIdx] := 0;

  for MCUY := 0 to FMCUsPerCol - 1 do
  begin
    for MCUX := 0 to FMCUsPerRow - 1 do
    begin
      for ScanIdx := 0 to NumComps - 1 do
      begin
        CompIdx := CompList[ScanIdx];
        TblIdx := CompIdx;
        if TblIdx > 1 then TblIdx := 1;
        for BY := 0 to FVSampFactor[CompIdx] - 1 do
          for BX := 0 to FHSampFactor[CompIdx] - 1 do
          begin
            CoefPtr := PSmallIntArray(GetEncCoefBlockPtr(CompIdx,
              MCUX * FHSampFactor[CompIdx] + BX,
              MCUY * FVSampFactor[CompIdx] + BY));
            DCVal := SarInt32(Integer(CoefPtr[0]), Al);
            Diff := DCVal - FPrevDC[CompIdx];
            FPrevDC[CompIdx] := DCVal;
            A := Abs(Diff);
            S := 0;
            while A > 0 do
            begin
              Inc(S);
              A := A shr 1;
            end;
            FBitWriter.PutBits(FDCEncCode[TblIdx, S], FDCEncSize[TblIdx, S]);
            if S > 0 then
            begin
              if Diff < 0 then
                Val := Diff + (1 shl S) - 1
              else
                Val := Diff;
              FBitWriter.PutBits(Cardinal(Val), S);
            end;
          end;
      end;
    end;
  end;
  FBitWriter.Flush;
end;

procedure TCnJPEGEncoder.EncodeDCRefineScan(CompList: array of Integer;
  NumComps: Integer; Ah, Al: Byte);
var
  MCUX, MCUY, ScanIdx, CompIdx, BX, BY: Integer;
  CoefPtr: PSmallIntArray;
  Bit: Integer;
begin
  for MCUY := 0 to FMCUsPerCol - 1 do
  begin
    for MCUX := 0 to FMCUsPerRow - 1 do
    begin
      for ScanIdx := 0 to NumComps - 1 do
      begin
        CompIdx := CompList[ScanIdx];
        for BY := 0 to FVSampFactor[CompIdx] - 1 do
          for BX := 0 to FHSampFactor[CompIdx] - 1 do
          begin
            CoefPtr := PSmallIntArray(GetEncCoefBlockPtr(CompIdx,
              MCUX * FHSampFactor[CompIdx] + BX,
              MCUY * FVSampFactor[CompIdx] + BY));
            Bit := (Abs(Integer(CoefPtr[0])) shr Al) and 1;
            FBitWriter.PutBit(Bit);
          end;
      end;
    end;
  end;
  FBitWriter.Flush;
end;

function TCnJPEGEncoder.GetScanBlocksPerRow(CompIdx: Integer): Integer;
begin
  // AC 扫描是非交错的，只含这个分量实际的块数，不补齐到整个 MCU（T.81 B.2.3）
  Result := (CnJPEGCheckedMulInt(FWidth, FHSampFactor[CompIdx]) +
    FMCUWidth - 1) div FMCUWidth;
end;

function TCnJPEGEncoder.GetScanBlocksPerCol(CompIdx: Integer): Integer;
begin
  Result := (CnJPEGCheckedMulInt(FHeight, FVSampFactor[CompIdx]) +
    FMCUHeight - 1) div FMCUHeight;
end;

procedure TCnJPEGEncoder.WriteDHTDC;
var
  W: Word;
  B: Byte;
  I, T, Total: Integer;
begin
  // 渐进式文件的 DC 表：标准的两张（灰度只有一张）。AC 表按扫描各建一张，见 BuildScanACTable
  for T := 0 to 1 do
  begin
    Total := 0;
    for I := 1 to 16 do
      Inc(Total, FDCTables[T].Bits[I]);
    W := CN_JPEG_DHT;
    WriteWord(W);
    W := 2 + 1 + 16 + Total;
    WriteWord(W);
    B := T;
    CnJPEGWriteExact(FStream, B, 1);
    for I := 1 to 16 do
    begin
      B := FDCTables[T].Bits[I];
      CnJPEGWriteExact(FStream, B, 1);
    end;
    for I := 0 to Total - 1 do
    begin
      B := FDCTables[T].HuffVal[I];
      CnJPEGWriteExact(FStream, B, 1);
    end;
    if FGrayscale then
      Break;
  end;
end;

procedure TCnJPEGEncoder.BuildScanACTable(TblIdx: Integer);
var
  Freq: array[0..256] of Integer;
  CodeSize, Others: array[0..256] of Integer;
  Bits: array[0..CN_JPEG_MAX_CODE_LEN] of Integer;
  BitsArr: array[0..15] of Byte;
  W: Word;
  B: Byte;
  I, J, C1, C2, V, P: Integer;
begin
  // 照 libjpeg 的 jpeg_gen_optimal_table 给一个 AC 扫描建 Huffman 表。256 号是虚设的符号，
  // 次数为 1，排在最后，占住全 1 的码，不写进文件
  for I := 0 to 255 do
    Freq[I] := FACFreq[I];
  Freq[256] := 1;
  for I := 0 to 256 do
  begin
    CodeSize[I] := 0;
    Others[I] := -1;
  end;

  // 反复合并次数最小的两个符号
  while True do
  begin
    C1 := -1;
    V := High(Integer);
    for I := 0 to 256 do
      if (Freq[I] <> 0) and (Freq[I] <= V) then
      begin
        V := Freq[I];
        C1 := I;
      end;
    C2 := -1;
    V := High(Integer);
    for I := 0 to 256 do
      if (Freq[I] <> 0) and (Freq[I] <= V) and (I <> C1) then
      begin
        V := Freq[I];
        C2 := I;
      end;
    if C2 < 0 then
      Break;
    Inc(Freq[C1], Freq[C2]);
    Freq[C2] := 0;
    Inc(CodeSize[C1]);
    while Others[C1] >= 0 do
    begin
      C1 := Others[C1];
      Inc(CodeSize[C1]);
    end;
    Others[C1] := C2;
    Inc(CodeSize[C2]);
    while Others[C2] >= 0 do
    begin
      C2 := Others[C2];
      Inc(CodeSize[C2]);
    end;
  end;

  for I := 0 to CN_JPEG_MAX_CODE_LEN do
    Bits[I] := 0;
  for I := 0 to 256 do
    if CodeSize[I] > 0 then
    begin
      if CodeSize[I] > CN_JPEG_MAX_CODE_LEN then
        raise ECnJPEGException.Create(SCnErrorInvalidHuffmanTable);
      Inc(Bits[CodeSize[I]]);
    end;
  // 超过 16 位的码两个一对地挪短（规范不允许码长超过 16 位）：这一对去掉，一个挪到短一位的位置上，
  // 再从次长的有码的位置上拿出一个，接出两个长一位的码
  for I := CN_JPEG_MAX_CODE_LEN downto 17 do
    while Bits[I] > 0 do
    begin
      J := I - 2;
      while Bits[J] = 0 do
        Dec(J);
      Dec(Bits[I], 2);
      Inc(Bits[I - 1]);
      Inc(Bits[J + 1], 2);
      Dec(Bits[J]);
    end;
  // 虚设的符号排在最后，占的是最长那一档里的最后一个码，从计数里去掉
  for I := 16 downto 1 do
    if Bits[I] > 0 then
    begin
      Dec(Bits[I]);
      Break;
    end;

  // 填 BITS 和 HUFFVAL：同样码长的按符号值从小到大排，虚设的符号不写
  P := 0;
  for I := 1 to 16 do
  begin
    BitsArr[I - 1] := Byte(Bits[I]);
    FACTables[TblIdx].Bits[I] := Byte(Bits[I]);
  end;
  for I := 1 to CN_JPEG_MAX_CODE_LEN do
    for J := 0 to 255 do
      if CodeSize[J] = I then
      begin
        FACTables[TblIdx].HuffVal[P] := Byte(J);
        Inc(P);
      end;
  BuildEncLookup(BitsArr, FACTables[TblIdx].HuffVal, P,
    FACEncCode[TblIdx], FACEncSize[TblIdx]);

  // 写 DHT
  W := CN_JPEG_DHT;
  WriteWord(W);
  W := 2 + 1 + 16 + P;
  WriteWord(W);
  B := $10 or TblIdx;
  CnJPEGWriteExact(FStream, B, 1);
  for I := 1 to 16 do
  begin
    B := BitsArr[I - 1];
    CnJPEGWriteExact(FStream, B, 1);
  end;
  for I := 0 to P - 1 do
  begin
    B := FACTables[TblIdx].HuffVal[I];
    CnJPEGWriteExact(FStream, B, 1);
  end;
end;

procedure TCnJPEGEncoder.EncodeACFirstScan(CompIdx: Integer;
  Ss, Se, Al: Byte; Emit: Boolean);
var
  BlockX, BlockY, K: Integer;
  CoefPtr: PSmallIntArray;
  Run, Size, Val, Mag: Integer;
  TblIdx, EOBRun, BlocksPerRow, BlocksPerCol: Integer;
  Started: Boolean;

  // Emit 为 False 时不写数据，只统计各符号出现的次数
  procedure PutCode(ARS: Integer);
  begin
    if Emit then
      FBitWriter.PutBits(FACEncCode[TblIdx, ARS], FACEncSize[TblIdx, ARS])
    else if FACFreq[ARS] < CN_JPEG_FREQ_CAP then
      Inc(FACFreq[ARS]);
  end;

  procedure PutBits(AVal, ASize: Integer);
  begin
    if Emit then
      FBitWriter.PutBits(Cardinal(AVal), ASize);
  end;

  procedure FlushEOBRun;
  var
    N, Cat: Integer;
  begin
    if EOBRun <= 0 then Exit;
    // 游程长度是 1 写 EOB0，否则写 EOBn（n 是游程长度的最高位）加 n 位附加值
    if EOBRun = 1 then
      PutCode($00)
    else
    begin
      Cat := 0;
      N := EOBRun;
      while N > 1 do
      begin
        N := N shr 1;
        Inc(Cat);
      end;
      PutCode(Cat shl 4);
      PutBits(EOBRun - (1 shl Cat), Cat);
    end;
    EOBRun := 0;
  end;

  // 本块要写符号了，前面的 EOB 游程先写出去
  procedure StartBlock;
  begin
    if not Started then
    begin
      FlushEOBRun;
      Started := True;
    end;
  end;

begin
  TblIdx := CompIdx;
  if TblIdx > 1 then TblIdx := 1;

  BlocksPerRow := GetScanBlocksPerRow(CompIdx);
  BlocksPerCol := GetScanBlocksPerCol(CompIdx);
  EOBRun := 0;

  for BlockY := 0 to BlocksPerCol - 1 do
  begin
    for BlockX := 0 to BlocksPerRow - 1 do
    begin
      CoefPtr := PSmallIntArray(GetEncCoefBlockPtr(CompIdx, BlockX, BlockY));

      Started := False;
      Run := 0;
      for K := Ss to Se do
      begin
        // 幅值是绝对值再右移 Al 位。带符号的右移不行：-1、-2 右移 1 位都得 -1
        Mag := Abs(Integer(CoefPtr[CN_JPEG_ZIGZAG_ORDER[K]])) shr Al;
        if Mag = 0 then
        begin
          Inc(Run);
          Continue;
        end;

        while Run >= 16 do
        begin
          StartBlock;
          PutCode($F0);
          Dec(Run, 16);
        end;

        Size := 0;
        Val := Mag;
        while Val > 0 do
        begin
          Inc(Size);
          Val := Val shr 1;
        end;

        StartBlock;
        PutCode((Run shl 4) or Size);
        // 负数写的是幅值按位取反
        if CoefPtr[CN_JPEG_ZIGZAG_ORDER[K]] < 0 then
          Val := (1 shl Size) - 1 - Mag
        else
          Val := Mag;
        PutBits(Val, Size);

        Run := 0;
      end;

      // 末尾还有零（或者整块都是零）：本块算进 EOB 游程，等后面的块要写符号时再把游程写出去
      if Run > 0 then
      begin
        Inc(EOBRun);
        if EOBRun = 32767 then
          FlushEOBRun;
      end;
    end;
  end;

  if EOBRun > 0 then
    FlushEOBRun;

  if Emit then
    FBitWriter.Flush;
end;

procedure TCnJPEGEncoder.EncodeACRefineScan(CompIdx: Integer;
  Ss, Se, Ah, Al: Byte; Emit: Boolean);
var
  BlockX, BlockY, K, I: Integer;
  CoefPtr: PSmallIntArray;
  Mag: array[0..63] of Integer;
  Pending: array[0..63] of Integer;
  TailBits: array of Byte;
  PendingCount, TailCount: Integer;
  Run, TblIdx, EOBRun, BlocksPerRow, BlocksPerCol: Integer;
  LastNew: Integer;
  Started: Boolean;

  // Emit 为 False 时不写数据，只统计各符号出现的次数
  procedure PutCode(ARS: Integer);
  begin
    if Emit then
      FBitWriter.PutBits(FACEncCode[TblIdx, ARS], FACEncSize[TblIdx, ARS])
    else if FACFreq[ARS] < CN_JPEG_FREQ_CAP then
      Inc(FACFreq[ARS]);
  end;

  procedure PutBits(AVal, ASize: Integer);
  begin
    if Emit then
      FBitWriter.PutBits(Cardinal(AVal), ASize);
  end;

  procedure PutPending;
  var
    J: Integer;
  begin
    for J := 0 to PendingCount - 1 do
      PutBits(Pending[J], 1);
    PendingCount := 0;
  end;

  procedure FlushEOBRun;
  var
    N, Cat, J: Integer;
  begin
    if EOBRun <= 0 then Exit;
    if EOBRun = 1 then
      PutCode($00)
    else
    begin
      Cat := 0;
      N := EOBRun;
      while N > 1 do
      begin
        N := N shr 1;
        Inc(Cat);
      end;
      PutCode(Cat shl 4);
      PutBits(EOBRun - (1 shl Cat), Cat);
    end;
    // 游程里各个块的尾段修正位排在 EOBn 码后面（只统计的那一遍没有存这些位，只记了位数）
    if Emit then
      for J := 0 to TailCount - 1 do
        PutBits(TailBits[J], 1);
    TailCount := 0;
    EOBRun := 0;
  end;

  // 本块要写符号了，前面的 EOB 游程先收尾
  procedure StartBlock;
  begin
    if not Started then
    begin
      FlushEOBRun;
      Started := True;
    end;
  end;

begin
  TblIdx := CompIdx;
  if TblIdx > 1 then TblIdx := 1;

  BlocksPerRow := GetScanBlocksPerRow(CompIdx);
  BlocksPerCol := GetScanBlocksPerCol(CompIdx);
  EOBRun := 0;
  TailCount := 0;

  for BlockY := 0 to BlocksPerCol - 1 do
  begin
    for BlockX := 0 to BlocksPerRow - 1 do
    begin
      CoefPtr := PSmallIntArray(GetEncCoefBlockPtr(CompIdx, BlockX, BlockY));
      // 幅值 1 的是新系数，2 以上是以前扫描写入的老系数（只带一位修正位）。
      // LastNew 是最后一个新系数的位置，没有新系数时是 -1
      LastNew := -1;
      for K := Ss to Se do
      begin
        Mag[K] := Abs(Integer(CoefPtr[CN_JPEG_ZIGZAG_ORDER[K]])) shr Al;
        if Mag[K] = 1 then
          LastNew := K;
      end;

      PendingCount := 0;
      Run := 0;
      Started := False;
      for K := Ss to Se do
      begin
        if Mag[K] = 0 then
        begin
          Inc(Run);
          // 游程满 16 个零、后面还有新系数时写 ZRL，后面跟着途中攒下的修正位。
          // 块尾的零不写 ZRL，折进 EOB
          if (Run = 16) and (K < LastNew) then
          begin
            StartBlock;
            PutCode($F0);
            PutPending;
            Run := 0;
          end;
          Continue;
        end;

        if Mag[K] >= 2 then
        begin
          // 老系数的修正位先攒着，跟着下一个 ZRL 或 RS 码写出
          Pending[PendingCount] := Mag[K] and 1;
          Inc(PendingCount);
          Continue;
        end;

        // 新系数：RS 码、符号位，然后是攒下的修正位
        StartBlock;
        PutCode((Run shl 4) or 1);
        if CoefPtr[CN_JPEG_ZIGZAG_ORDER[K]] < 0 then
          PutBits(0, 1)
        else
          PutBits(1, 1);
        PutPending;
        Run := 0;
      end;

      if LastNew < Se then
      begin
        // 最后一个新系数后面还有位置（零，或者只需要修正位的老系数）：本块以 EOB 结束，算进 EOB 游程。
        // 还没写过符号的块不用写任何码。攒下的修正位是 EOB 之后的尾段，排在游程的 EOBn 码后面
        Inc(EOBRun);
        if Emit and (Length(TailBits) < TailCount + PendingCount) then
          SetLength(TailBits, TailCount + PendingCount + 1024);
        for I := 0 to PendingCount - 1 do
        begin
          if Emit then
            TailBits[TailCount] := Byte(Pending[I]);
          Inc(TailCount);
        end;
        PendingCount := 0;
        // 游程长度和攒下的位数都有上限，到了就先把游程写出去
        if (EOBRun = 32767) or (TailCount >= CN_JPEG_EOB_TAIL_LIMIT) then
          FlushEOBRun;
      end;
    end;
  end;

  if EOBRun > 0 then
    FlushEOBRun;

  if Emit then
    FBitWriter.Flush;
end;

procedure TCnJPEGEncoder.EncodeProgressive(SrcBmp: TBitmap);
var
  CompList: array[0..3] of Integer;
  NumComps, I, TblIdx: Integer;
  SrcPF: TPixelFormat;
begin
  SrcPF := SrcBmp.PixelFormat;
  SrcBmp.HandleType := bmDIB;
  SrcBmp.PixelFormat := pf24bit;

  // 1. 预计算所有 DCT 系数
  ComputeAllCoefBlocks(SrcBmp);

  // 2. 写入文件头。DC 用标准表；AC 表按每个扫描实际用到的符号各建一张，写在那个扫描的前面
  WriteSOI;
  WriteAPP0;
  WriteDQT;
  WriteSOF2;
  WriteDHTDC;

  // 3. DC 首次扫描（所有分量交错，Al=1）
  NumComps := FNumComponents;
  for I := 0 to NumComps - 1 do
    CompList[I] := I;
  WriteSOSProgressive(0, 0, 0, 1, CompList, NumComps);
  FBitWriter := TCnJPEGBitWriter.Create(FStream);
  try
    EncodeDCFirstScan(CompList, NumComps, 1);
  finally
    FBitWriter.Free;
    FBitWriter := nil;
  end;

  // 4. DC 精化扫描（Ah=1, Al=0）
  WriteSOSProgressive(0, 0, 1, 0, CompList, NumComps);
  FBitWriter := TCnJPEGBitWriter.Create(FStream);
  try
    EncodeDCRefineScan(CompList, NumComps, 1, 0);
  finally
    FBitWriter.Free;
    FBitWriter := nil;
  end;

  // 5. AC 首次扫描 + 精化扫描，每个分量各一遍 (Ss=1, Se=63, 首扫 Ah=0, Al=1；精化 Ah=1, Al=0)。
  //    每个扫描编码两遍：第一遍只统计符号出现的次数，据此建这个扫描的 Huffman 表、写 DHT；
  //    第二遍才写数据
  for I := 0 to NumComps - 1 do
  begin
    TblIdx := I;
    if TblIdx > 1 then
      TblIdx := 1;

    FillChar(FACFreq[0], SizeOf(FACFreq), 0);
    EncodeACFirstScan(I, 1, 63, 1, False);
    BuildScanACTable(TblIdx);
    WriteSOSForScan(1, 63, 0, 1, I, True);
    FBitWriter := TCnJPEGBitWriter.Create(FStream);
    try
      EncodeACFirstScan(I, 1, 63, 1, True);
    finally
      FBitWriter.Free;
      FBitWriter := nil;
    end;

    FillChar(FACFreq[0], SizeOf(FACFreq), 0);
    EncodeACRefineScan(I, 1, 63, 1, 0, False);
    BuildScanACTable(TblIdx);
    WriteSOSForScan(1, 63, 1, 0, I, True);
    FBitWriter := TCnJPEGBitWriter.Create(FStream);
    try
      EncodeACRefineScan(I, 1, 63, 1, 0, True);
    finally
      FBitWriter.Free;
      FBitWriter := nil;
    end;
  end;

  // 6. 写入 EOI
  WriteEOI;

  // 恢复源位图格式
  if SrcPF <> pf24bit then
    SrcBmp.PixelFormat := SrcPF;
end;

//============================================================================
// TCnJPEGData
//============================================================================

constructor TCnJPEGData.Create;
begin
  inherited Create;
  FData := TMemoryStream.Create;
  FWidth := 0;
  FHeight := 0;
  FGrayscale := False;
  FProgressive := False;
  FColorSpace := jcRGB;
  FBitDepth := 8;
  FRefCount := 1;
end;

destructor TCnJPEGData.Destroy;
begin
  FData.Free;
  inherited Destroy;
end;

procedure TCnJPEGData.LoadFromStream(Stream: TStream);
begin
  FData.Clear;
  FData.CopyFrom(Stream, 0);
  FData.Position := 0;
  ParseHeader;
end;

procedure TCnJPEGData.SaveToStream(Stream: TStream);
var
  Buf: array[0..4095] of Byte;
  Count: Integer;
begin
  FData.Position := 0;
  repeat
    Count := FData.Read(Buf, SizeOf(Buf));
    if Count > 0 then
      CnJPEGWriteExact(Stream, Buf, Count);
  until Count = 0;
end;
procedure TCnJPEGData.Assign(Source: TPersistent);
begin
  if Source = Self then Exit;
  if Source is TCnJPEGData then
  begin
    FData.Clear;
    FData.CopyFrom(TCnJPEGData(Source).FData, 0);
    FWidth := TCnJPEGData(Source).FWidth;
    FHeight := TCnJPEGData(Source).FHeight;
    FGrayscale := TCnJPEGData(Source).FGrayscale;
    FProgressive := TCnJPEGData(Source).FProgressive;
    FColorSpace := TCnJPEGData(Source).FColorSpace;
    FBitDepth := TCnJPEGData(Source).FBitDepth;
    FRefCount := 1;
  end
  else
    inherited Assign(Source);
end;

procedure TCnJPEGData.AddRef;
begin
  InterlockedIncrement(FRefCount);
end;

procedure TCnJPEGData.Release;
begin
  if InterlockedDecrement(FRefCount) = 0 then
    Free;
end;

procedure TCnJPEGData.ParseHeader;
var
  Marker: TCnJPEGMarker;
  Code: Word;
  SegLen: Word;
  SegEnd: Int64;
  Precision: Byte;
  Nf: Byte;
  I, J: Integer;
  B: Byte;
  CompIDs: array[0..3] of Byte;
  HaveSOF, HaveSOS: Boolean;
begin
  FWidth := 0;
  FHeight := 0;
  FGrayscale := False;
  FProgressive := False;
  FColorSpace := jcRGB;
  FBitDepth := 8;
  HaveSOF := False;
  HaveSOS := False;

  FData.Position := 0;
  Marker := TCnJPEGMarker.Create(FData);
  try
    // 读取 SOI
    Code := Marker.ReadMarker;
    if Code <> CN_JPEG_SOI then
      raise ECnJPEGException.Create(SCnErrorInvalidJpegMissingSoi);

    // 循环读取 marker
    repeat
      Code := Marker.ReadMarker;

      // 无段 marker
      if Code = CN_JPEG_EOI then
        Break;
      if Code = CN_JPEG_TEM then
        Continue;
      if (Code >= CN_JPEG_RST0) and (Code <= CN_JPEG_RST7) then
        Continue;

      // 读取段长度
      SegLen := Marker.ReadWord;
      if SegLen < 2 then
        raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
      SegEnd := Marker.Position + Int64(SegLen) - 2;
      Marker.SetSegmentEnd(SegEnd);

      // SOF marker — 解析帧头
      if (Code = CN_JPEG_SOF0) or (Code = CN_JPEG_SOF1) or
         (Code = CN_JPEG_SOF2) then
      begin
        Precision := Marker.ReadByte;
        if Precision <> 8 then
          raise ECnJPEGException.Create(SCnErrorUnsupportedSamplePrecision + IntToStr(Precision));
        FHeight := Marker.ReadWord;
        FWidth := Marker.ReadWord;
        if (FWidth = 0) or (FHeight = 0) then
          raise ECnJPEGException.Create(SCnErrorInvalidImageSize);
        Nf := Marker.ReadByte;
        if (Nf <> 1) and (Nf <> 3) and (Nf <> 4) then
          raise ECnJPEGException.Create(SCnErrorTooManyComponents + IntToStr(Nf));
        FBitDepth := Precision;

        // 跳过分量信息
        FillChar(CompIDs[0], SizeOf(CompIDs), 0);
        for I := 0 to Nf - 1 do
        begin
          B := Marker.ReadByte; // ID
          for J := 0 to I - 1 do
            if CompIDs[J] = B then
              raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
          CompIDs[I] := B;
          B := Marker.ReadByte; // 采样因子
          if (B shr 4 = 0) or (B and $0F = 0) or
             (B shr 4 > 4) or (B and $0F > 4) then
            raise ECnJPEGException.Create(SCnErrorInvalidSamplingFactors);
          B := Marker.ReadByte; // 量化表 ID
          if B > 3 then
            raise ECnJPEGException.Create(SCnErrorInvalidQuantizationTableId);
        end;
        HaveSOF := True;

        // 设置色彩空间和灰度标志
        if Nf = 1 then
        begin
          FGrayscale := True;
          FColorSpace := jcGrayscale;
        end
        else if Nf = 4 then
        begin
          FGrayscale := False;
          FColorSpace := jcCMYK;
        end
        else
        begin
          FGrayscale := False;
          FColorSpace := jcRGB;
        end;

        // 设置渐进标志
        if Code = CN_JPEG_SOF2 then
          FProgressive := True
        else
          FProgressive := False;
      end
      else if Code = CN_JPEG_SOS then
      begin
        // SOS — 停止解析
        HaveSOS := True;
        if Marker.Position < SegEnd then
          Marker.SkipBytes(SegEnd - Marker.Position);
        if Marker.Position <> SegEnd then
          raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
        Marker.ClearSegmentEnd;
        Break;
      end
      else
      begin
        // 跳过未知段
        if SegLen >= 2 then
          Marker.SkipBytes(SegLen - 2);
      end;
      if Marker.Position < SegEnd then
        Marker.SkipBytes(SegEnd - Marker.Position);
      if Marker.Position <> SegEnd then
        raise ECnJPEGException.Create(SCnErrorInvalidSegmentLength);
      Marker.ClearSegmentEnd;
    until False;

    if (not HaveSOF) or (not HaveSOS) then
      raise ECnJPEGException.Create(SCnErrorMissingJpegFrame);

  finally
    Marker.Free;
  end;
end;

//============================================================================
// TCnJPEGImage
//============================================================================

constructor TCnJPEGImage.Create;
begin
  inherited Create;
  FData := nil;
  FBitmap := nil;
  FModified := False;
  FCompressionQuality := 100;
  FGrayscale := False;
  FPixelFormat := jf24Bit;
  FPerformance := jpBestQuality;
  FProgressiveDisplay := False;
  FProgressiveEncoding := False;
  FScale := jsFullSize;
  FSmoothing := False;
  FTransparentColor := clDefault;
end;

destructor TCnJPEGImage.Destroy;
begin
  FreeBitmap;
  if FData <> nil then
  begin
    FData.Release;
    FData := nil;
  end;
  inherited Destroy;
end;

procedure TCnJPEGImage.FreeBitmap;
begin
  if FBitmap <> nil then
  begin
    FBitmap.Free;
    FBitmap := nil;
  end;
end;

procedure TCnJPEGImage.EnsureJPEGDataValid;
begin
  // If bitmap was modified (e.g. assigned from TBitmap), compress it
  // to FData before freeing, so DIBNeeded can re-decode from valid JPEG data
  if FModified and (FBitmap <> nil) then
    Compress;
end;

procedure TCnJPEGImage.CreateBitmap;
begin
  FreeBitmap;
  FBitmap := TBitmap.Create;
  FBitmap.HandleType := bmDIB;
end;

procedure TCnJPEGImage.NewJPEGData;
begin
  if FData <> nil then
    FData.Release;
  FData := TCnJPEGData.Create;
end;

function TCnJPEGImage.GetBitmap: TBitmap;
begin
  DIBNeeded;
  Result := FBitmap;
end;

procedure TCnJPEGImage.SetCompressionQuality(Value: TCnJPEGQualityRange);
begin
  if FCompressionQuality <> Value then
  begin
    FCompressionQuality := Value;
    FModified := True;
  end;
end;

procedure TCnJPEGImage.SetGrayscale(Value: Boolean);
begin
  if FGrayscale <> Value then
  begin
    FGrayscale := Value;
    if Value then
      FPixelFormat := jf8Bit;
    EnsureJPEGDataValid;
    FreeBitmap;
    FModified := True;
  end;
end;

procedure TCnJPEGImage.SetPixelFormat(Value: TCnJPEGPixelFormat);
begin
  if FPixelFormat <> Value then
  begin
    FPixelFormat := Value;
    EnsureJPEGDataValid;
    FreeBitmap;
  end;
end;

procedure TCnJPEGImage.SetPerformance(Value: TCnJPEGPerformance);
begin
  if FPerformance <> Value then
  begin
    FPerformance := Value;
    EnsureJPEGDataValid;
    FreeBitmap;
  end;
end;

procedure TCnJPEGImage.SetProgressiveDisplay(Value: Boolean);
begin
  FProgressiveDisplay := Value;
end;

procedure TCnJPEGImage.SetProgressiveEncoding(Value: Boolean);
begin
  if FProgressiveEncoding <> Value then
  begin
    FProgressiveEncoding := Value;
    FModified := True;
  end;
end;

procedure TCnJPEGImage.SetScale(Value: TCnJPEGScale);
begin
  if FScale <> Value then
  begin
    FScale := Value;
    EnsureJPEGDataValid;
    FreeBitmap;
  end;
end;

procedure TCnJPEGImage.SetSmoothing(Value: Boolean);
begin
  if FSmoothing <> Value then
  begin
    FSmoothing := Value;
    EnsureJPEGDataValid;
    FreeBitmap;
  end;
end;

procedure TCnJPEGImage.SetTransparentColor(Value: TColor);
begin
  FTransparentColor := Value;
end;

function TCnJPEGImage.GetEmpty: Boolean;
begin
  Result := (FData = nil) and (FBitmap = nil);
end;

function TCnJPEGImage.GetHeight: Integer;
begin
  if FBitmap <> nil then
    Result := FBitmap.Height
  else if FData <> nil then
    Result := CnJPEGScaledDimension(FData.Height, FScale)
  else
    Result := 0;
end;

function TCnJPEGImage.GetWidth: Integer;
begin
  if FBitmap <> nil then
    Result := FBitmap.Width
  else if FData <> nil then
    Result := CnJPEGScaledDimension(FData.Width, FScale)
  else
    Result := 0;
end;

function TCnJPEGImage.GetTransparent: Boolean;
begin
  Result := FTransparentColor <> clDefault;
end;

procedure TCnJPEGImage.SetTransparent(Value: Boolean);
begin
  if Value then
  begin
    if FTransparentColor = clDefault then
      FTransparentColor := clWhite;
  end
  else
    FTransparentColor := clDefault;
end;

procedure TCnJPEGImage.SetHeight(Value: Integer);
begin
  // 不允许直接修改尺寸
end;

procedure TCnJPEGImage.SetWidth(Value: Integer);
begin
  // 不允许直接修改尺寸
end;

procedure TCnJPEGImage.AssignTo(Dest: TPersistent);
begin
  if Dest is TBitmap then
  begin
    DIBNeeded;
    if FBitmap <> nil then
    begin
      Dest.Assign(FBitmap);
      TBitmap(Dest).HandleType := bmDIB;
    end
    else
    begin
      TBitmap(Dest).Width := 0;
      TBitmap(Dest).Height := 0;
    end;
  end
  else if Dest is TCnJPEGImage then
    TCnJPEGImage(Dest).Assign(Self)
  else
    inherited AssignTo(Dest);
end;

procedure TCnJPEGImage.LoadFromStream(Stream: TStream);
begin
  NewJPEGData;
  FData.LoadFromStream(Stream);
  FreeBitmap;
  FGrayscale := FData.Grayscale;
  FProgressiveEncoding := FData.Progressive;
  FModified := False;
  Changed(Self);
end;

procedure TCnJPEGImage.SaveToStream(Stream: TStream);
begin
  JPEGNeeded;
  if FModified then
    Compress;
  if FData <> nil then
    FData.SaveToStream(Stream);
end;

procedure TCnJPEGImage.LoadFromFile(const FileName: string);
var
  Stream: TFileStream;
begin
  Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    LoadFromStream(Stream);
  finally
    Stream.Free;
  end;
end;

procedure TCnJPEGImage.SaveToFile(const FileName: string);
var
  Stream: TFileStream;
begin
  Stream := TFileStream.Create(FileName, fmCreate);
  try
    SaveToStream(Stream);
  finally
    Stream.Free;
  end;
end;

procedure TCnJPEGImage.Draw(ACanvas: TCanvas; const Rect: TRect);
begin
  if GetEmpty then Exit;
  DIBNeeded;
  if FBitmap = nil then Exit;
  StretchBlt(ACanvas.Handle,
    Rect.Left, Rect.Top,
    Rect.Right - Rect.Left, Rect.Bottom - Rect.Top,
    FBitmap.Canvas.Handle,
    0, 0, FBitmap.Width, FBitmap.Height,
    SRCCOPY);
end;

procedure TCnJPEGImage.Assign(Source: TPersistent);
begin
  if Source = Self then Exit;
  if Source = nil then
    Clear
  else if Source is TCnJPEGImage then
  begin
    // If source has a modified bitmap (e.g. assigned from TBitmap),
    // compress it first so FData contains valid JPEG data
    if TCnJPEGImage(Source).FModified and (TCnJPEGImage(Source).FBitmap <> nil) then
      TCnJPEGImage(Source).Compress;

    if FData <> nil then
      FData.Release;
    FData := TCnJPEGImage(Source).FData;
    if FData <> nil then
      FData.AddRef;

    // Also copy the bitmap if source has one (avoids re-decode on Draw)
    FreeBitmap;
    if TCnJPEGImage(Source).FBitmap <> nil then
    begin
      CreateBitmap;
      FBitmap.Assign(TCnJPEGImage(Source).FBitmap);
    end;

    FCompressionQuality := TCnJPEGImage(Source).FCompressionQuality;
    FGrayscale := TCnJPEGImage(Source).FGrayscale;
    FPixelFormat := TCnJPEGImage(Source).FPixelFormat;
    FPerformance := TCnJPEGImage(Source).FPerformance;
    FProgressiveDisplay := TCnJPEGImage(Source).FProgressiveDisplay;
    FProgressiveEncoding := TCnJPEGImage(Source).FProgressiveEncoding;
    FScale := TCnJPEGImage(Source).FScale;
    FSmoothing := TCnJPEGImage(Source).FSmoothing;
    FTransparentColor := TCnJPEGImage(Source).FTransparentColor;
    FModified := TCnJPEGImage(Source).FModified;
    Changed(Self);
  end
  else if Source is TBitmap then
  begin
    NewJPEGData;
    CreateBitmap;
    FBitmap.Assign(Source);
    FBitmap.HandleType := bmDIB;
    FModified := True;
    Changed(Self);
  end
  else
    inherited Assign(Source);
end;

procedure TCnJPEGImage.Compress;
var
  Encoder: TCnJPEGEncoder;
begin
  if FBitmap = nil then Exit;

  // Detach from shared TCnJPEGData before writing, so Assign copies stay independent
  if (FData <> nil) and (FData.RefCount > 1) then
  begin
    FData.Release;
    FData := nil;
  end;

  if FData = nil then
    FData := TCnJPEGData.Create
  else
    FData.Data.Clear;

  Encoder := TCnJPEGEncoder.Create;
  try
    Encoder.Encode(FBitmap, FData.Data, FCompressionQuality,
      FGrayscale, FProgressiveEncoding);
    FData.ParseHeader;
  finally
    Encoder.Free;
  end;
  FModified := False;
end;

procedure TCnJPEGImage.DIBNeeded;
var
  Decoder: TCnJPEGDecoder;
  TempBmp: TBitmap;
  GrayBmp: TBitmap;
  I, X, Y: Integer;
  Success: Boolean;
  Pal: PLogPalette;
  SrcRow, DstRow: PByteArray;
begin
  if FBitmap <> nil then Exit;
  if FData = nil then
    raise ECnJPEGException.Create(SCnErrorNoJpegDataToDecode);

  TempBmp := nil;
  Decoder := nil;
  Success := False;
  try
    TempBmp := TBitmap.Create;
    TempBmp.HandleType := bmDIB;
    Decoder := TCnJPEGDecoder.Create;
    Decoder.Decode(FData.Data, TempBmp, FScale, FPerformance,
      FSmoothing, FProgressiveDisplay);

    // Convert to 8-bit grayscale if PixelFormat = jf8Bit
    if FPixelFormat = jf8Bit then
    begin
      GrayBmp := TBitmap.Create;
      try
        GrayBmp.HandleType := bmDIB;
        GrayBmp.PixelFormat := pf8Bit;
        GrayBmp.Width := TempBmp.Width;
        GrayBmp.Height := TempBmp.Height;

        // Set up 256-level grayscale palette
        GetMem(Pal, SizeOf(TLogPalette) + 255 * SizeOf(TPaletteEntry));
        try
          Pal.palVersion := $300;
          Pal.palNumEntries := 256;
          for I := 0 to 255 do
          begin
            Pal.palPalEntry[I].peRed := I;
            Pal.palPalEntry[I].peGreen := I;
            Pal.palPalEntry[I].peBlue := I;
            Pal.palPalEntry[I].peFlags := 0;
          end;
          GrayBmp.Palette := CreatePalette(Pal^);
        finally
          FreeMem(Pal);
        end;

        // Copy pixels: for grayscale JPEG, R=G=B=Y, take B channel directly
        // For color JPEG, convert RGB to grayscale: Y = 0.299R + 0.587G + 0.114B
        for Y := 0 to TempBmp.Height - 1 do
        begin
          SrcRow := TempBmp.ScanLine[Y];
          DstRow := GrayBmp.ScanLine[Y];
          for X := 0 to TempBmp.Width - 1 do
          begin
            if (FData <> nil) and FData.Grayscale then
              DstRow[X] := SrcRow[X * 3]
            else
              DstRow[X] := Byte(Round(0.299 * SrcRow[X * 3 + 2] +
                                      0.587 * SrcRow[X * 3 + 1] +
                                      0.114 * SrcRow[X * 3]));
          end;
        end;

        TempBmp.Free;
        TempBmp := GrayBmp;
        GrayBmp := nil;
      finally
        GrayBmp.Free;
      end;
    end;
    Success := True;
  finally
    Decoder.Free;
    if Success then
    begin
      FreeBitmap;
      FBitmap := TempBmp;
      TempBmp := nil;
    end;
    TempBmp.Free;
  end;
end;
procedure TCnJPEGImage.JPEGNeeded;
begin
  if (FData = nil) or FModified then
  begin
    if FBitmap = nil then
      DIBNeeded;
    Compress;
  end;
end;

procedure TCnJPEGImage.LoadFromClipboardFormat(AFormat: Word; AData: THandle;
  APalette: HPALETTE);
{$IFNDEF FPC}
var
  Ptr: Pointer;
  Size: Cardinal;
  Stream: TMemoryStream;
{$ENDIF}
begin
  {$IFNDEF FPC}
  if (AData = 0) or (CN_JPEG_CLIPBOARD_FORMAT = 0) then Exit;
  if AFormat <> CN_JPEG_CLIPBOARD_FORMAT then Exit;

  Ptr := GlobalLock(AData);
  if Ptr = nil then Exit;
  try
    Size := GlobalSize(AData);
    Stream := TMemoryStream.Create;
    try
      CnJPEGWriteExact(Stream, Ptr^, Size);
      Stream.Position := 0;
      LoadFromStream(Stream);
    finally
      Stream.Free;
    end;
  finally
    GlobalUnlock(AData);
  end;
  {$ENDIF}
end;

procedure TCnJPEGImage.SaveToClipboardFormat(var Format: Word; var Data: THandle;
  var APalette: HPALETTE);
{$IFNDEF FPC}
var
  Stream: TMemoryStream;
  Ptr: Pointer;
{$ENDIF}
begin
  {$IFNDEF FPC}
  Format := CN_JPEG_CLIPBOARD_FORMAT;
  Data := 0;
  APalette := 0;

  if GetEmpty then Exit;

  Stream := TMemoryStream.Create;
  try
    SaveToStream(Stream);
    Data := GlobalAlloc(GMEM_MOVEABLE or GMEM_DDESHARE, Stream.Size);
    if Data = 0 then
      raise ECnJPEGException.Create(SCnErrorCannotAllocateClipboardMemory);
    Ptr := GlobalLock(Data);
    if Ptr = nil then
    begin
      GlobalFree(Data);
      Data := 0;
      Exit;
    end;
    try
      System.Move(Stream.Memory^, Ptr^, Stream.Size);
    finally
      GlobalUnlock(Data);
    end;
  finally
    Stream.Free;
  end;
  {$ENDIF}
end;

procedure TCnJPEGImage.Clear;
begin
  FreeBitmap;
  if FData <> nil then
  begin
    FData.Release;
    FData := nil;
  end;
  FModified := False;
  Changed(Self);
end;

//============================================================================
// DFM 流支持
//============================================================================

procedure TCnJPEGImage.DefineProperties(Filer: TFiler);
begin
  inherited DefineProperties(Filer);
  Filer.DefineBinaryProperty('Data', ReadData, WriteData, True);
end;

procedure TCnJPEGImage.ReadData(Stream: TStream);
begin
  LoadFromStream(Stream);
end;

procedure TCnJPEGImage.WriteData(Stream: TStream);
begin
  SaveToStream(Stream);
end;

//============================================================================
// 注册/注销
//============================================================================

procedure RegisterCnJPEG;
begin
  CN_JPEG_CLIPBOARD_FORMAT := RegisterClipboardFormat('JPEG');
  TPicture.RegisterFileFormat('jpg', 'JPEG Image', TCnJPEGImage);
  TPicture.RegisterFileFormat('jpeg', 'JPEG Image', TCnJPEGImage);
end;

procedure UnregisterCnJPEG;
begin
  TPicture.UnregisterGraphicClass(TCnJPEGImage);
end;

initialization
  CnJPEGInitYCbCrTables;
  RegisterCnJPEG;

finalization
  UnregisterCnJPEG;

end.
