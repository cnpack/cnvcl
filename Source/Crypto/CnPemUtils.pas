{******************************************************************************}
{                                                                              }
{                       CnPack For Delphi/C++Builder                           }
{                     中国人自己的开放源码第三方开发包                         }
{                   (C)Copyright 2001-2027 CnPack 开发组                       }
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

unit CnPemUtils;
{* |<PRE>
================================================================================
* 软件名称：开发包基础库
* 单元名称：PEM 格式处理及对齐单元
* 单元作者：CnPack 开发组
* 备    注：本单元实现了 PEM 格式的读取与保存，包括加解密机制。
*           另外也实现了 PKCS1/PKCS5/PKCS7/ISO10126 等对齐处理机制。
*           注：不支持 PKCS12 规范的证书及密钥包装格式
* 开发平台：WinXP + Delphi 5.0
* 兼容测试：暂未进行
* 本 地 化：该单元无需本地化处理
* 修改记录：2026.10.24 V1.10
*               修正加载加密 PEM 段时未清空输出流导致解密结果与旧内容拼接的问题
*           2026.10.16 V1.9
*               默认摘要算法改为 SHA256；读取路径自动探测 MD5/SHA256 摘要；
*               ckeDES 保留兼容使用，文档标注其弱密钥风险
*           2026.04.05 V1.8
*               增强部分安全性
*           2026.03.24 V1.7
*               特定版本的编译器 TStringList 写 Stream 会带 BOM 且无法控制，换实现
*           2024.05.27 V1.6
*               增加六个 ISO10126 对齐的处理函数
*           2023.12.14 V1.5
*               增加 SaveMemoryToPemStream 函数但未完整测试
*           2022.03.09 V1.4
*               增加六个 PKCS5 对齐的处理函数
*           2021.05.14 V1.3
*               增加四个 PKCS7 对齐的处理函数
*           2020.03.27 V1.2
*               模拟 Openssl 实现 PEM 的加密写入，只支持部分加密算法与机制
*               目前写入兼容 des/3des/aes128/192/256 PKCS7 对齐，基于 Openssl 1.0.2g
*           2020.03.23 V1.1
*               模拟 Openssl 实现 PEM 的加密读取，只支持部分加密算法与机制
*               目前读取兼容 des/3des/aes128/192/256 PKCS7 对齐，基于 Openssl 1.0.2g
*           2020.03.18 V1.0
*               创建单元，从 CnRSA 中独立出来
================================================================================
|</PRE>}

interface

{$I CnPack.inc}

uses
  SysUtils, Classes, CnNative, CnRandom, CnKDF, CnBase64, CnAES, CnDES, CnSM4;

const
  CN_PKCS1_BLOCK_TYPE_PRIVATE_00       = 00;
  {* PKCS1 对齐时的块类型字段值一，默认应用于 RSA 的私钥加密或签名场合，但 RFC2313 不推荐使用}

  CN_PKCS1_BLOCK_TYPE_PRIVATE_FF       = 01;
  {* PKCS1 对齐时的块类型字段值二，默认应用于 RSA 的私钥加密或签名场合，RFC2313 推荐使用}

  CN_PKCS1_BLOCK_TYPE_PUBLIC_RANDOM    = 02;
  {* PKCS1 对齐时的块类型字段值三，默认应用于 RSA 的公钥加密场合}

  CN_PKCS1_PADDING_SIZE                = 11;
  {* PKCS1 的大小差值：一个前导 00、一个类型字节、至少 8 字节内容填充，一个填充后的 00 结尾}

  CN_PKCS5_BLOCK_SIZE                  = 8;
  {* PKCS5 的默认块大小}

  CN_PKCS7_BLOCK_SIZE                  = 16;
  {* PKCS7 的最大块大小（AES）}

type
  TCnKeyHashMethod = (ckhMd5, ckhSha256);
  {* PEM 格式支持的杂凑类型}

  TCnKeyEncryptMethod = (ckeNone, ckeDES, cke3DES, ckeAES128, ckeAES192, ckeAES256,
    ckeSM4);
  {* PEM 格式支持的加密类型。
     注意：ckeDES 仅 56 位密钥，强度不足易被暴力破解，仅为与旧版 openssl 兼容保留，
     新文件建议选用 AES 系列算法。}

// ======================= PEM 文件读写函数，支持加解密 ========================

function LoadPemFileToMemory(const FileName: string; const ExpectHead: string;
  const ExpectTail: string; MemoryStream: TMemoryStream; const Password: string = '';
  KeyHashMethod: TCnKeyHashMethod = ckhSha256): Boolean;
{* 从 PEM 格式编码的文件中验证指定头尾后读入实际内容并解密进行 Base64 解码。

   参数：
     const FileName: string               - 待读入的文件名
     const ExpectHead: string             - 期望的头部
     const ExpectTail: string             - 期望的尾部
     MemoryStream: TMemoryStream          - 输出的内存流
     const Password: string               - 如果文件被加密，需在此提供密码
     KeyHashMethod: TCnKeyHashMethod      - 文件加密使用的杂凑类型

   返回值：Boolean                        - 返回读入是否成功
}

function LoadPemStreamToMemory(Stream: TStream; const ExpectHead: string;
  const ExpectTail: string; MemoryStream: TMemoryStream; const Password: string = '';
  KeyHashMethod: TCnKeyHashMethod = ckhSha256): Boolean;
{* 从 PEM 格式编码的流中验证指定头尾后读入实际内容并解密进行 Base64 解码。

   参数：
     Stream: TStream                      - 待读入的流
     const ExpectHead: string             - 期望的头部
     const ExpectTail: string             - 期望的尾部
     MemoryStream: TMemoryStream          - 输出的内存流
     const Password: string               - 如果流被加密，需在此提供密码
     KeyHashMethod: TCnKeyHashMethod      - 流加密使用的杂凑类型

   返回值：Boolean                        - 返回读入是否成功
}

function SaveMemoryToPemFile(const FileName: string; const Head: string; const Tail: string;
  MemoryStream: TMemoryStream; KeyEncryptMethod: TCnKeyEncryptMethod = ckeNone;
  KeyHashMethod: TCnKeyHashMethod = ckhSha256; const Password: string = ''; Append: Boolean = False): Boolean;
{* 将流的内容进行 Base64 编码后加密分行并补上头尾再写入文件，Append 为 True 时表示追加。

   参数：
     const FileName: string                               - 待写入的目标文件名
     const Head: string                                   - 写入的头部
     const Tail: string                                   - 写入的尾部
     MemoryStream: TMemoryStream                          - 待写入的流内容
     KeyEncryptMethod: TCnKeyEncryptMethod                - 设置加密类型，默认不加密
     KeyHashMethod: TCnKeyHashMethod                      - 设置杂凑类型
     const Password: string                               - 设置密码，无需加密则传空
     Append: Boolean                                      - 是否以追加的方式写入

   返回值：Boolean                                        - 返回是否写入成功
}

function SaveMemoryToPemStream(Stream: TStream; const Head: string; const Tail: string;
  MemoryStream: TMemoryStream; KeyEncryptMethod: TCnKeyEncryptMethod = ckeNone;
  KeyHashMethod: TCnKeyHashMethod = ckhSha256; const Password: string = ''; Append: Boolean = False): Boolean;
{* 将流的内容进行 Base64 编码后加密分行并补上头尾再写入流，Append 为 True 时表示追加。

   参数：
     Stream: TStream                                      - 待写入的目标流
     const Head: string                                   - 写入的头部
     const Tail: string                                   - 写入的尾部
     MemoryStream: TMemoryStream                          - 待写入的流内容
     KeyEncryptMethod: TCnKeyEncryptMethod                - 设置加密类型，默认不加密
     KeyHashMethod: TCnKeyHashMethod                      - 设置杂凑类型，默认不杂凑
     const Password: string                               - 设置密码，无需加密则传空
     Append: Boolean                                      - 是否以追加的方式写入

   返回值：Boolean                                        - 返回是否写入成功
}

// ===================== PKCS1 / PKCS7 Padding 对齐处理函数 ====================

function AddPKCS1Padding(PaddingType: Integer; BlockSize: Integer; Data: Pointer;
  DataByteLen: Integer; OutStream: TStream): Boolean;
{* 将数据块补上填充内容写入 Stream 中，返回成功与否，内部会设置错误码。
   PaddingType 取 0、1、2，BlockLen 字节数如 128 等。格式形如
   EB = 00 || BT || PS || 00 || D
   其中 00 是前导规定字节，BT 是 1 字节的 PaddingType，0 1 2 分别代表 00 FF 随机，
   PS 是填充的多字节内容，再 00 是规定的结尾字节。

   参数：
     PaddingType: Integer                 - 对齐类型，取 0 1 2
     BlockSize: Integer                   - 对齐块的字节长度
     Data: Pointer                        - 待对齐数据块的地址
     DataByteLen: Integer                 - 待对齐数据块的字节长度
     OutStream: TStream                   - 输出流

   返回值：Boolean                        - 返回对齐内容是否增加成功
}

function RemovePKCS1Padding(InData: Pointer; InDataByteLen: Integer; OutBuf: Pointer;
  out OutByteLen: Integer): Boolean;
{* 去除数据块的 PKCS1 的 Padding，返回成功与否。OutBuf 所指区域的可用长度需调用者自行保证。
   如成功，OutLen 返回原文数据长度。

   参数：
     InData: Pointer                      - 待去除对齐的数据块的地址
     InDataByteLen: Integer               - 待去除对齐的数据块的字节长度
     OutBuf: Pointer                      - 输出的容纳去除内容的区域，其长度必须足够
     out OutByteLen: Integer              - 返回去除对齐后的数据长度

   返回值：Boolean                        - 返回对齐内容是否去除成功
}

function RemovePKCS1PaddingByType(InData: Pointer; InDataByteLen: Integer;
  ExpectedPaddingType: Integer; OutBuf: Pointer; OutBufByteLen: Integer;
  out OutByteLen: Integer): Boolean;
{* 严格按调用方指定的块类型去除 PKCS#1 v1.5 填充。输入格式必须完整符合
   EB = 00 || BT || PS || 00 || D。

   只接受类型 1（CN_PKCS1_BLOCK_TYPE_PRIVATE_FF）或类型 2
   （CN_PKCS1_BLOCK_TYPE_PUBLIC_RANDOM）。类型 1 的每个 PS 字节必须为 FF；
   类型 2 的每个 PS 字节必须非零；两种类型的 PS 均不得少于 8 字节。
   函数扫描完整输入块，并检查输出缓冲区容量，不自动接受输入中声明的其他块类型。

   注意：该函数通过 Boolean 返回填充有效性，本身不是隐式拒绝接口。对不可信网络密文
   不应把返回值、错误信息或处理时间直接暴露给远端调用者。

   参数：
     InData: Pointer                      - 完整 PKCS#1 v1.5 编码块的起始地址，不可为空
     InDataByteLen: Integer               - 完整编码块的总字节长度，最少为 11
     ExpectedPaddingType: Integer         - 期待的块类型，只能为上述类型 1 或类型 2
     OutBuf: Pointer                      - 接收去除填充后数据 D 的输出缓冲区，不可为空
     OutBufByteLen: Integer               - OutBuf 实际可写容量，单位为字节，不可为负数
     out OutByteLen: Integer              - 成功时返回 D 的字节长度；失败时固定返回 0

   返回值：Boolean                        - 块类型、PS、分隔符和输出容量全部有效时返回 True；
                                            任一检查失败均返回 False，且不复制输出数据
}

function GetPKCS7PaddingByteLength(OrignalByteLen: Integer; BlockSize: Integer): Integer;
{* 根据原始长度与块长度计算 PKCS7 对齐后的长度。

   参数：
     OrignalByteLen: Integer              - 原始数据字节长度
     BlockSize: Integer                   - PKCS7 块字节长度

   返回值：Integer                        - 返回 PKCS7 对齐后的总字节长度
}

procedure AddPKCS7Padding(Stream: TMemoryStream; BlockSize: Integer);
{* 给数据末尾加上 PKCS7 规定的填充“几个几”的填充数据。

   参数：
     Stream: TMemoryStream                - 待对齐的内存流内容，对齐内容将追加写入流尾部
     BlockSize: Integer                   - PKCS7 块字节长度

   返回值：（无）
}

function RemovePKCS7Padding(Stream: TMemoryStream): Boolean;
{* 去除 PKCS7 规定的末尾填充“几个几”的填充数据，返回去除是否成功。

   参数：
     Stream: TMemoryStream                - 待去除对齐的内存流

   返回值：Boolean                        - 返回去除是否成功
}

function StrAddPKCS7Padding(const Str: AnsiString; BlockSize: Integer): AnsiString;
{* 给字符串末尾加上 PKCS7 规定的填充“几个几”的填充数据。

   参数：
     const Str: AnsiString                - 待对齐的字符串
     BlockSize: Integer                   - PKCS7 块字节长度

   返回值：AnsiString                     - 返回对齐后的字符串
}

function StrRemovePKCS7Padding(const Str: AnsiString): AnsiString;
{* 去除 PKCS7 规定的字符串末尾填充“几个几”的填充数据。

   参数：
     const Str: AnsiString                - 待去除对齐的字符串

   返回值：AnsiString                     - 返回去除对齐后的字符串
}

procedure BytesAddPKCS7Padding(var Data: TBytes; BlockSize: Integer);
{* 给字节数组末尾加上 PKCS7 规定的填充“几个几”的填充数据。

   参数：
     var Data: TBytes                     - 待对齐的字节数组，对齐内容将追加在尾部
     BlockSize: Integer                   - PKCS7 块字节长度

   返回值：（无）
}

function BytesRemovePKCS7Padding(var Data: TBytes): Boolean;
{* 去除 PKCS7 规定的字节数组末尾填充“几个几”的填充数据，返回去除是否成功。

   参数：
     var Data: TBytes                     - 待去除对齐的字节数组

   返回值：Boolean                        - 返回去除是否成功
}

procedure AddPKCS5Padding(Stream: TMemoryStream);
{* 给数据末尾加上 PKCS5 规定的填充“几个几”的填充数据，遵循 PKCS7 规范但块大小固定为 8 字节。

   参数：
     Stream: TMemoryStream                - 待对齐的内存流，对齐内容将追加在尾部

   返回值：（无）
}

function RemovePKCS5Padding(Stream: TMemoryStream): Boolean;
{* 去除 PKCS7 规定的末尾填充“几个几”的填充数据，遵循 PKCS7 规范但块大小固定为 8 字节。
   返回去除是否成功。

   参数：
     Stream: TMemoryStream                - 待去除对齐的内存流

   返回值：Boolean                        - 返回去除是否成功
}

function StrAddPKCS5Padding(const Str: AnsiString): AnsiString;
{* 给字符串末尾加上 PKCS5 规定的填充“几个几”的填充数据，遵循 PKCS7 规范但块大小固定为 8 字节。

   参数：
     const Str: AnsiString                - 待对齐的字符串

   返回值：AnsiString                     - 返回对齐后的字符串
}

function StrRemovePKCS5Padding(const Str: AnsiString): AnsiString;
{* 去除 PKCS5 规定的字符串末尾填充“几个几”的填充数据，遵循 PKCS7 规范但块大小固定为 8 字节。

   参数：
     const Str: AnsiString                - 待去除对齐的字符串

   返回值：AnsiString                     - 返回去除对齐后的字符串
}

procedure BytesAddPKCS5Padding(var Data: TBytes);
{* 给字节数组末尾加上 PKCS5 规定的填充“几个几”的填充数据，遵循 PKCS7 规范但块大小固定为 8 字节。

   参数：
     var Data: TBytes                     - 待对齐的字节数组，对齐内容将追加在尾部

   返回值：（无）
}

function BytesRemovePKCS5Padding(var Data: TBytes): Boolean;
{* 去除 PKCS7 规定的字节数组末尾填充“几个几”的填充数据，遵循 PKCS7 规范但块大小固定为 8 字节。

   参数：
     var Data: TBytes                     - 待去除对齐的字节数组

   返回值：Boolean                        - 返回去除是否成功
}

function GetISO10126PaddingByteLength(OrignalByteLen: Integer; BlockSize: Integer): Integer;
{* 根据原始长度与块长度计算 ISO10126Padding 对齐后的长度。

   参数：
     OrignalByteLen: Integer              - 原始数据字节长度
     BlockSize: Integer                   - ISO10126 块字节长度

   返回值：Integer                        - 返回 PKCS7 对齐后的总字节长度
}

procedure AddISO10126Padding(Stream: TMemoryStream; BlockSize: Integer);
{* 给数据末尾加上 ISO10126Padding 规定的填充“零和几”的填充数据。

   参数：
     Stream: TMemoryStream                - 待对齐的内存流，对齐内容将追加在尾部
     BlockSize: Integer                   - ISO10126 块字节长度

   返回值：（无）
}

function RemoveISO10126Padding(Stream: TMemoryStream): Boolean;
{* 去除 ISO10126Padding 规定的末尾填充“零和几”的填充数据，返回去除是否成功。

   参数：
     Stream: TMemoryStream                - 待去除对齐的内存流

   返回值：Boolean                        - 返回去除是否成功
}

function StrAddISO10126Padding(const Str: AnsiString; BlockSize: Integer): AnsiString;
{* 给字符串末尾加上 ISO10126Padding 规定的填充“零和几”的填充数据。

   参数：
     const Str: AnsiString                - 待对齐的字符串
     BlockSize: Integer                   - ISO10126 块字节大小

   返回值：AnsiString                     - 返回对齐后的字符串
}

function StrRemoveISO10126Padding(const Str: AnsiString): AnsiString;
{* 去除 ISO10126Padding 规定的字符串末尾填充“零和几”的填充数据。

   参数：
     const Str: AnsiString                - 待去除对齐的字符串

   返回值：AnsiString                     - 返回去除对齐后的字符串
}

procedure BytesAddISO10126Padding(var Data: TBytes; BlockSize: Integer);
{* 给字节数组末尾加上 ISO10126Padding 规定的填充“零和几”的填充数据。

   参数：
     var Data: TBytes                     - 待对齐的字节数组，对齐内容将追加在尾部
     BlockSize: Integer                   - ISO10126 块字节长度

   返回值：（无）
}

function BytesRemoveISO10126Padding(var Data: TBytes): Boolean;
{* 去除 ISO10126Padding 规定的字节数组末尾填充“零和几”的填充数据，返回去除是否成功。

   参数：
     var Data: TBytes                     - 待去除对齐的字节数组

   返回值：Boolean                        - 返回去除是否成功
}

implementation

uses
  CnStrings;

const
  ENC_HEAD_PROCTYPE = 'Proc-Type:';
  ENC_HEAD_PROCTYPE_NUM = '4';
  ENC_HEAD_ENCRYPTED = 'ENCRYPTED';
  ENC_HEAD_DEK = 'DEK-Info:';

  ENC_TYPE_AES128 = 'AES-128';
  ENC_TYPE_AES192 = 'AES-192';
  ENC_TYPE_AES256 = 'AES-256';
  ENC_TYPE_DES    = 'DES';
  ENC_TYPE_3DES   = 'DES-EDE3';
  ENC_TYPE_SM4    = 'SM4';

  ENC_BLOCK_CBC   = 'CBC';

  ENC_TYPE_STRS: array[TCnKeyEncryptMethod] of string =
    ('', ENC_TYPE_DES, ENC_TYPE_3DES, ENC_TYPE_AES128, ENC_TYPE_AES192,
    ENC_TYPE_AES256, ENC_TYPE_SM4);

  ENC_TYPE_BLOCK_SIZE: array[TCnKeyEncryptMethod] of Byte =
    (0, 8, 8, 16, 16, 16, 16);

function Min(A, B: Integer): Integer;
begin
  if A < B then
    Result := A
  else
    Result := B;
end;

function AddPKCS1Padding(PaddingType, BlockSize: Integer; Data: Pointer;
  DataByteLen: Integer; OutStream: TStream): Boolean;
var
  I, F: Integer;
  B: Byte;
  RandBuf: TBytes;
begin
  Result := False;
  if (OutStream = nil) or (Data = nil) or (DataByteLen <= 0) then
    Exit;
  if (DataByteLen > 0) and (Data = nil) then
    Exit;

  // 不足以填充
  if DataByteLen > BlockSize - CN_PKCS1_PADDING_SIZE then
    Exit;

  B := 0;
  OutStream.Write(B, 1);       // 写前导字节 00
  B := PaddingType;
  F := BlockSize - DataByteLen - 3; // 3 表示一个前导 00、一个类型字节、一个填充后的 00 结尾

  OutStream.Write(B, 1);
  case PaddingType of
    CN_PKCS1_BLOCK_TYPE_PRIVATE_00:
      begin
        B := 0;
        for I := 1 to F do
          OutStream.Write(B, 1);
      end;
    CN_PKCS1_BLOCK_TYPE_PRIVATE_FF:
      begin
        B := $FF;
        for I := 1 to F do
          OutStream.Write(B, 1);
      end;
    CN_PKCS1_BLOCK_TYPE_PUBLIC_RANDOM:
      begin
        // 使用密码学安全随机数（CSPRNG）替代不安全的 Random/Randomize
        // 修复：原代码使用 LCG 伪随机数+时间种子，可预测，存在 Bleichenbacher 攻击风险
        if F > 0 then
        begin
          RandBuf := CnRandomBytes(F);  // 调用 CnRandomBytes 生成安全随机字节
          for I := 0 to F - 1 do
          begin
            if RandBuf[I] = 0 then
              RandBuf[I] := 1;  // 确保非零，符合 PKCS1 规范
          end;
          OutStream.Write(RandBuf[0], F);
        end;
      end;
  else
    Exit;
  end;

  B := 0;
  OutStream.Write(B, 1);
  if DataByteLen > 0 then
    OutStream.Write(Data^, DataByteLen);
  Result := True;
end;

function RemovePKCS1PaddingByType(InData: Pointer; InDataByteLen: Integer;
  ExpectedPaddingType: Integer; OutBuf: Pointer; OutBufByteLen: Integer;
  out OutByteLen: Integer): Boolean;
var
  P: PByteArray;
  I, Good, FoundSep, SepPos, BeforeSep, IsZero, Hit, BadPad, DataLen: Integer;
begin
  Result := False;
  OutByteLen := 0;
  if (InData = nil) or (OutBuf = nil) or (InDataByteLen < 11)
    or (OutBufByteLen < 0)
    or not (ExpectedPaddingType in [CN_PKCS1_BLOCK_TYPE_PRIVATE_FF,
      CN_PKCS1_BLOCK_TYPE_PUBLIC_RANDOM]) then
    Exit;

  P := PByteArray(InData);
  Good := Ord(P^[0] = 0) and Ord(P^[1] = ExpectedPaddingType);
  FoundSep := 0;
  SepPos := 0;
  BadPad := 0;

  // 对整个剩余块做单遍扫描。类型 1 的 PS 必须逐字节为 FF；类型 2 的
  // 第一个 00 是分隔符，因此在它之前的所有字节按定义均为非零。
  for I := 2 to InDataByteLen - 1 do
  begin
    BeforeSep := 1 - FoundSep;
    IsZero := Ord(P^[I] = 0);
    Hit := BeforeSep and IsZero;
    SepPos := SepPos + I * Hit;

    if ExpectedPaddingType = CN_PKCS1_BLOCK_TYPE_PRIVATE_FF then
      BadPad := BadPad or (BeforeSep and (1 - IsZero) and Ord(P^[I] <> $FF));

    FoundSep := FoundSep or Hit;
  end;

  Good := Good and FoundSep and Ord(BadPad = 0);
  Good := Good and Ord(SepPos >= 10); // 00 || BT || 至少 8 字节 PS || 00
  DataLen := InDataByteLen - SepPos - 1;
  Good := Good and Ord(DataLen >= 0) and Ord(DataLen <= OutBufByteLen);

  if Good = 1 then
  begin
    if DataLen > 0 then
      Move(P^[SepPos + 1], OutBuf^, DataLen);
    OutByteLen := DataLen;
    Result := True;
  end;
end;

function RemovePKCS1Padding(InData: Pointer; InDataByteLen: Integer; OutBuf: Pointer;
  out OutByteLen: Integer): Boolean;
var
  PaddingType: Integer;
begin
  Result := False;
  OutByteLen := 0;
  if (InData = nil) or (InDataByteLen < 2) then
    Exit;

  PaddingType := PByteArray(InData)^[1];
  Result := RemovePKCS1PaddingByType(InData, InDataByteLen, PaddingType,
    OutBuf, InDataByteLen, OutByteLen);
end;

function GetPKCS7PaddingByteLength(OrignalByteLen: Integer; BlockSize: Integer): Integer;
var
  R: Byte;
begin
  R := OrignalByteLen mod BlockSize;
  R := BlockSize - R;
  if R = 0 then
    R := R + BlockSize;
  Result := OrignalByteLen + R;
end;

procedure AddPKCS7Padding(Stream: TMemoryStream; BlockSize: Integer);
var
  R: Byte;
  Buf: array[0..255] of Byte;
begin
  R := Stream.Size mod BlockSize;
  R := BlockSize - R;
  if R = 0 then
    R := R + BlockSize;

  FillChar(Buf[0], R, R);
  Stream.Position := Stream.Size;
  Stream.Write(Buf[0], R);
end;

function RemovePKCS7Padding(Stream: TMemoryStream): Boolean;
var
  L, I: Byte;
  Len: Cardinal;
  Mem, PBuf: Pointer;
  Valid: Boolean;
begin
  Result := False;
  // 去掉 Stream 末尾的 9 个 9 这种 Padding
  if Stream.Size > 1 then
  begin
    Stream.Position := Stream.Size - 1;
    Stream.Read(L, 1);

    // 尺寸不靠谱，不干
    if (L < 1) or (L > CN_PKCS7_BLOCK_SIZE) or (Stream.Size < L) then
      Exit;

    // 验证所有填充字节都等于 L（防止 Padding Oracle 攻击）
    PBuf := Stream.Memory;
    Valid := True;
    for I := 1 to L do
    begin
      if PByte(TCnNativeUInt(PBuf) + Stream.Size - I)^ <> L then
        Valid := False;  // Constant-time: no Break, always scan all bytes
    end;

    if not Valid then
      Exit;

    Len := Stream.Size - L;
    Mem := GetMemory(Len);

    if Mem <> nil then
    begin
      Move(Stream.Memory^, Mem^, Len);
      Stream.Clear;
      Stream.Write(Mem^, Len);
      FreeMemory(Mem);
      Result := True;
    end;
  end;
end;

function StrAddPKCS7Padding(const Str: AnsiString; BlockSize: Integer): AnsiString;
var
  I, L: Integer;
  R: Byte;
begin
  L := Length(Str);
  R := L mod BlockSize;
  R := BlockSize - R;
  if R = 0 then
    R := R + BlockSize;

  SetLength(Result, L + R);
  if L > 0 then
    Move(Str[1], Result[1], L);

  for I := 1 to R do
    Result[L + I] := AnsiChar(R);
end;

function StrRemovePKCS7Padding(const Str: AnsiString): AnsiString;
var
  L: Integer;
  I, V: Byte;
  Valid: Boolean;
begin
  Result := Str;
  if Result = '' then
    Exit;

  L := Length(Result);
  V := Ord(Result[L]);  // 末是几表示加了几

  // 验证填充值合法性：PKCS7 填充值范围 1~16（块大小）
  if (V < 1) or (V > CN_PKCS7_BLOCK_SIZE) or (V > L) then
    Exit;

  // 验证所有填充字节都等于 V，防止 Padding Oracle 攻击
  // 修复：原代码只检查最后一个字节，未验证中间字节是否一致
  Valid := True;
  for I := 1 to V do
  begin
    if Ord(Result[L - I + 1]) <> V then
      Valid := False;  // Constant-time: no Break, always scan all bytes
  end;

  if Valid then
    Delete(Result, L - V + 1, V);
end;

procedure AddPKCS5Padding(Stream: TMemoryStream);
begin
  AddPKCS7Padding(Stream, CN_PKCS5_BLOCK_SIZE);
end;

function RemovePKCS5Padding(Stream: TMemoryStream): Boolean;
begin
  Result := RemovePKCS7Padding(Stream);
end;

function StrAddPKCS5Padding(const Str: AnsiString): AnsiString;
begin
  Result := StrAddPKCS7Padding(Str, CN_PKCS5_BLOCK_SIZE);
end;

function StrRemovePKCS5Padding(const Str: AnsiString): AnsiString;
begin
  Result := StrRemovePKCS7Padding(Str);
end;

procedure BytesAddPKCS7Padding(var Data: TBytes; BlockSize: Integer);
var
  R: Byte;
  L, I: Integer;
begin
  L := Length(Data);
  R := L mod BlockSize;
  R := BlockSize - R;
  if R = 0 then
    R := R + BlockSize;

  SetLength(Data, L + R);
  for I := 0 to R - 1 do
    Data[L + I] := R;
end;

function BytesRemovePKCS7Padding(var Data: TBytes): Boolean;
var
  L, I, V, Diff: Integer;
begin
  Result := False;
  L := Length(Data);
  if L = 0 then
    Exit;

  V := Ord(Data[L - 1]);  // 末是几表示加了几个字节

  // 验证填充值合法性：PKCS7 填充值范围 1~16（块大小）
  if (V < 1) or (V > CN_PKCS7_BLOCK_SIZE) or (V > L) then
    Exit;

  // 验证所有填充字节都等于 V。
  // 恒定时间实现：固定扫描全部 V 个填充字节，差异按位 OR 累加，
  // 不因首个失配字节提前退出，避免耗时依赖失配位置而被用于 Padding Oracle 计时侧信道。
  Diff := 0;
  for I := 1 to V do
    Diff := Diff or (Ord(Data[L - I]) xor V);

  if Diff = 0 then
  begin
    SetLength(Data, L - V);
    Result := True;
  end;
end;

procedure BytesAddPKCS5Padding(var Data: TBytes);
begin
  BytesAddPKCS7Padding(Data, CN_PKCS5_BLOCK_SIZE);
end;

function BytesRemovePKCS5Padding(var Data: TBytes): Boolean;
begin
  Result := BytesRemovePKCS7Padding(Data);
end;

function GetISO10126PaddingByteLength(OrignalByteLen: Integer; BlockSize: Integer): Integer;
begin
  Result := GetPKCS7PaddingByteLength(OrignalByteLen, BlockSize); // 行为等同，可直接调用
end;

procedure AddISO10126Padding(Stream: TMemoryStream; BlockSize: Integer);
var
  R: Byte;
  RandBuf: TBytes;
begin
  R := Stream.Size mod BlockSize;
  R := BlockSize - R;
  if R = 0 then
    R := R + BlockSize;

  // ISO10126 除末字节外的填充字节为随机数据，末字节记录填充长度
  RandBuf := CnRandomBytes(R);    // 生成安全随机字节
  RandBuf[R - 1] := R;            // 最后一个字节记录填充长度
  Stream.Position := Stream.Size;
  Stream.Write(RandBuf[0], R);
end;

function RemoveISO10126Padding(Stream: TMemoryStream): Boolean;
var
  L: Byte;
begin
  Result := False;
  if Stream.Size < 1 then
    Exit;

  Stream.Position := Stream.Size - 1;
  Stream.Read(L, 1);

  // ISO10126 只以末字节记录长度，前面的填充字节是任意数据，不可按 PKCS7 校验
  if (L < 1) or (L > CN_PKCS7_BLOCK_SIZE) or (Stream.Size < L) then
    Exit;

  Stream.Size := Stream.Size - L;
  Stream.Position := Stream.Size;
  Result := True;
end;

function StrAddISO10126Padding(const Str: AnsiString; BlockSize: Integer): AnsiString;
var
  L: Integer;
  R: Byte;
  RandBuf: TBytes;
begin
  L := Length(Str);
  R := L mod BlockSize;
  R := BlockSize - R;
  if R = 0 then
    R := R + BlockSize;

  // 与流版本一致：填充字节随机，末字节为长度
  RandBuf := CnRandomBytes(R);
  RandBuf[R - 1] := R;

  SetLength(Result, L + R);
  if L > 0 then
    Move(Str[1], Result[1], L);
  Move(RandBuf[0], Result[L + 1], R);
end;

function StrRemoveISO10126Padding(const Str: AnsiString): AnsiString;
var
  L: Integer;
  V: Byte;
begin
  Result := Str;
  if Result = '' then
    Exit;

  L := Length(Result);
  V := Ord(Result[L]);
  if (V < 1) or (V > CN_PKCS7_BLOCK_SIZE) or (V > L) then
    Exit;

  // ISO10126 前面的填充字节是随机数据，只按末字节长度去除
  Delete(Result, L - V + 1, V);
end;

procedure BytesAddISO10126Padding(var Data: TBytes; BlockSize: Integer);
var
  R: Byte;
  L: Integer;
  RandBuf: TBytes;
begin
  L := Length(Data);
  R := L mod BlockSize;
  R := BlockSize - R;
  if R = 0 then
    R := R + BlockSize;

  RandBuf := CnRandomBytes(R);
  RandBuf[R - 1] := R;

  SetLength(Data, L + R);
  Move(RandBuf[0], Data[L], R);
end;

function BytesRemoveISO10126Padding(var Data: TBytes): Boolean;
var
  L, V: Integer;
begin
  Result := False;
  L := Length(Data);
  if L = 0 then
    Exit;

  V := Ord(Data[L - 1]);
  if (V < 1) or (V > CN_PKCS7_BLOCK_SIZE) or (V > L) then
    Exit;

  SetLength(Data, L - V);
  Result := True;
end;

function EncryptPemStream(KeyHash: TCnKeyHashMethod; KeyEncrypt: TCnKeyEncryptMethod;
  Stream: TStream; const Password: string; out EncryptedHead: string): Boolean;
const
  CRLF = #13#10;
var
  ES: TMemoryStream;
  Keys: array[0..31] of Byte; // 最长的 Key 也只有 32 字节
  IvStr: AnsiString;
  HexIv: string;
  AESKey128: TCnAESKey128;
  AESKey192: TCnAESKey192;
  AESKey256: TCnAESKey256;
  AesIv: TCnAESIv;
  DesKey: TCnDESKey;
  Des3Key: TCn3DESKey;
  DesIv: TCnDESIv;
  Sm4Key: TCnSM4Key;
  Sm4Iv: TCnSM4Iv;
begin
  Result := False;

  // 流加密
  if (KeyEncrypt = ckeNone) or (Password = '') then
    Exit;

  // 生成随机 Iv
  SetLength(IvStr, ENC_TYPE_BLOCK_SIZE[KeyEncrypt]);
  if not CnRandomFillBytes(@(IvStr[1]), ENC_TYPE_BLOCK_SIZE[KeyEncrypt]) then
    raise ECnRandomAPIError.Create(SCnErrorNoSecureRandom);
  HexIv := DataToHex(@(IvStr[1]), ENC_TYPE_BLOCK_SIZE[KeyEncrypt], True); // 要求大写

  EncryptedHead := ENC_HEAD_PROCTYPE + ' ' +  ENC_HEAD_PROCTYPE_NUM + ',' + ENC_HEAD_ENCRYPTED + CRLF;
  EncryptedHead := EncryptedHead + ENC_HEAD_DEK + ' ' + ENC_TYPE_STRS[KeyEncrypt]
    + '-' + ENC_BLOCK_CBC + ',' + HexIv + CRLF;

  ES := TMemoryStream.Create;
  Stream.Position := 0;

  try
    if KeyHash = ckhMd5 then
    begin
      if not CnGetDeriveKey(AnsiString(Password), IvStr, @Keys[0], SizeOf(Keys)) then
        Exit;
    end
    else if KeyHash = ckhSha256 then
    begin
      if not CnGetDeriveKey(AnsiString(Password), IvStr, @Keys[0], SizeOf(Keys), ckdSha256) then
        Exit;
    end
    else
      Exit;

    case KeyEncrypt of
      ckeDES:
        begin
          Move(Keys[0], DesKey[0], SizeOf(TCnDESKey));
          Move(IvStr[1], DesIv[0], SizeOf(TCnDESIv));

          DESEncryptStreamCBC(Stream, Stream.Size, DesKey, DesIv, ES);
          Result := True;
        end;
      cke3DES:
        begin
          Move(Keys[0], Des3Key[0], SizeOf(TCn3DESKey));
          Move(IvStr[1], DesIv[0], SizeOf(TCn3DESIv));

          TripleDESEncryptStreamCBC(Stream, Stream.Size, Des3Key, DesIv, ES);
          Result := True;
        end;
      ckeAES128:
        begin
          Move(Keys[0], AESKey128[0], SizeOf(TCnAESKey128));
          Move(IvStr[1], AesIv[0], SizeOf(TCnAESBuffer));

          EncryptAES128StreamCBC(Stream, Stream.Size, AESKey128, AesIv, ES);
          Result := True;
        end;
      ckeAES192:
        begin
          Move(Keys[0], AESKey192[0], SizeOf(TCnAESKey192));
          Move(IvStr[1], AesIv[0], SizeOf(TCnAESBuffer));

          EncryptAES192StreamCBC(Stream, Stream.Size, AESKey192, AesIv, ES);
          Result := True;
        end;
      ckeAES256:
        begin
          Move(Keys[0], AESKey256[0], SizeOf(TCnAESKey256));
          Move(IvStr[1], AesIv[0], SizeOf(TCnAESBuffer));

          EncryptAES256StreamCBC(Stream, Stream.Size, AESKey256, AesIv, ES);
          Result := True;
        end;
      ckeSM4:
        begin
          Move(Keys[0], Sm4Key[0], SizeOf(TCnSM4Key));
          Move(IvStr[1], Sm4Iv[0], SizeOf(TCnSM4Iv));

          SM4EncryptStreamCBC(Stream, Stream.Size, Sm4Key, Sm4Iv, ES);
          Result := True;
        end;
    end;
  finally
    if ES.Size > 0 then
    begin
      // ES 写回 Stream
      Stream.Size := 0;
      Stream.Position := 0;
      ES.SaveToStream(Stream);
      Stream.Position := 0;
    end;
    ES.Free;
    MemorySafeZero(@Keys[0], SizeOf(Keys));
    MemorySafeZero(@AESKey128[0], SizeOf(TCnAESKey128));
    MemorySafeZero(@AESKey192[0], SizeOf(TCnAESKey192));
    MemorySafeZero(@AESKey256[0], SizeOf(TCnAESKey256));
    MemorySafeZero(@DesKey[0], SizeOf(TCnDESKey));
    MemorySafeZero(@Des3Key[0], SizeOf(TCn3DESKey));
    MemorySafeZero(@Sm4Key[0], SizeOf(TCnSM4Key));
  end;
end;

// 拿加密算法、块运算、初始化向量，密码来解开 Base64 编码的 S，再写入 Stream 内
function DecryptPemString(const S, M1, M2, HexIv, Password: string; Stream: TMemoryStream;
  KeyHash: TCnKeyHashMethod): Boolean;
var
  DS: TMemoryStream;
  Keys: array[0..31] of Byte; // 最长的 Key 也只是 32 字节
  AESKey128: TCnAESKey128;
  AESKey192: TCnAESKey192;
  AESKey256: TCnAESKey256;
  IvStr: AnsiString;
  AesIv: TCnAESIv;
  DesKey: TCnDESKey;
  Des3Key: TCn3DESKey;
  DesIv: TCnDESIv;
  Sm4Key: TCnSM4Key;
  Sm4Iv: TCnSM4Iv;
  TryHash: TCnKeyHashMethod;
  TryIndex: Integer;
begin
  Result := False;
  DS := nil;

  if (M1 = '') or (M2 = '') or (HexIv = '') or (Password = '') then
    Exit;

  try
    DS := TMemoryStream.Create;
    if ECN_BASE64_OK <> Base64Decode(S, DS, False) then
      Exit;

    SetLength(IvStr, HexToData(HexIv));
    if Length(IvStr) > 0 then
      HexToData(HexIv, @IvStr[1]);

    // DEK-Info 头部不记录摘要算法，先按调用方指定的摘要派生密钥尝试解密，
    // PKCS7 补位验证失败后自动换另一种摘要重试。这样 openssl 1.x/LibreSSL
    // 默认 MD5 与 3.x 默认 SHA256 加密的文件均无需显式指定即可读取。
    for TryIndex := 0 to 1 do
    begin
      if TryIndex = 0 then
        TryHash := KeyHash
      else if KeyHash = ckhMd5 then
        TryHash := ckhSha256
      else
        TryHash := ckhMd5;

      FillChar(Keys[0], SizeOf(Keys), 0);
      if TryHash = ckhMd5 then
      begin
        if not CnGetDeriveKey(AnsiString(Password), IvStr, @Keys[0], SizeOf(Keys)) then
          Continue;
      end
      else
      begin
        if not CnGetDeriveKey(AnsiString(Password), IvStr, @Keys[0], SizeOf(Keys),
          ckdSha256) then
          Continue;
      end;

      FillChar(AesIv[0], SizeOf(TCnAESBuffer), 0);
      FillChar(DesIv[0], SizeOf(TCnDESIv), 0);
      FillChar(Sm4Iv[0], SizeOf(TCnSM4Iv), 0);

      DS.Position := 0;
      if TryIndex > 0 then
      begin
        // 清掉上一次失败尝试写入的数据再重试
        Stream.Size := 0;
        Stream.Position := 0;
      end;

      // DS 里是密文，要拆到 Stream 里
      if (M1 = ENC_TYPE_AES256) and (M2 = ENC_BLOCK_CBC) then
      begin
        // 解开 AES-256-CBC 加密的流
        Move(Keys[0], AESKey256[0], SizeOf(TCnAESKey256));
        Move(IvStr[1], AesIv[0], Min(SizeOf(TCnAESBuffer), Length(IvStr)));

        DecryptAES256StreamCBC(DS, DS.Size, AESKey256, AesIv, Stream);
        Result := RemovePKCS7Padding(Stream);
      end
      else if (M1 = ENC_TYPE_AES192) and (M2 = ENC_BLOCK_CBC) then
      begin
        // 解开 AES-192-CBC 加密的流
        Move(Keys[0], AESKey192[0], SizeOf(TCnAESKey192));
        Move(IvStr[1], AesIv[0], Min(SizeOf(TCnAESBuffer), Length(IvStr)));

        DecryptAES192StreamCBC(DS, DS.Size, AESKey192, AesIv, Stream);
        Result := RemovePKCS7Padding(Stream);
      end
      else if (M1 = ENC_TYPE_AES128) and (M2 = ENC_BLOCK_CBC) then
      begin
        // 解开 AES-128-CBC 加密的流
        Move(Keys[0], AESKey128[0], SizeOf(TCnAESKey128));
        Move(IvStr[1], AesIv[0], Min(SizeOf(TCnAESBuffer), Length(IvStr)));

        DecryptAES128StreamCBC(DS, DS.Size, AESKey128, AesIv, Stream);
        Result := RemovePKCS7Padding(Stream);
      end
      else if (M1 = ENC_TYPE_DES) and (M2 = ENC_BLOCK_CBC) then
      begin
        // 解开 DES-CBC 加密的流
        Move(Keys[0], DesKey[0], SizeOf(TCnDESKey));
        Move(IvStr[1], DesIv[0], Min(SizeOf(TCnDESIv), Length(IvStr)));

        DESDecryptStreamCBC(DS, DS.Size, DesKey, DesIv, Stream);
        Result := RemovePKCS7Padding(Stream);
      end
      else if (M1 = ENC_TYPE_3DES) and (M2 = ENC_BLOCK_CBC) then
      begin
        // 解开 3DES-CBC 加密的流
        Move(Keys[0], Des3Key[0], SizeOf(TCn3DESKey));
        Move(IvStr[1], DesIv[0], Min(SizeOf(TCn3DESIv), Length(IvStr)));

        TripleDESDecryptStreamCBC(DS, DS.Size, Des3Key, DesIv, Stream);
        Result := RemovePKCS7Padding(Stream);
      end
      else if (M1 = ENC_TYPE_SM4) and (M2 = ENC_BLOCK_CBC) then
      begin
        // 解开 SM4-CBC 加密的流
        Move(Keys[0], Sm4Key[0], SizeOf(TCnSM4Key));
        Move(IvStr[1], Sm4Iv[0], Min(SizeOf(TCnSM4Iv), Length(IvStr)));

        SM4DecryptStreamCBC(DS, DS.Size, Sm4Key, Sm4Iv, Stream);
        Result := RemovePKCS7Padding(Stream);
      end;

      if Result then
        Break;
    end;
  finally
    DS.Free;
    MemorySafeZero(@Keys[0], SizeOf(Keys));
    MemorySafeZero(@AESKey128[0], SizeOf(TCnAESKey128));
    MemorySafeZero(@AESKey192[0], SizeOf(TCnAESKey192));
    MemorySafeZero(@AESKey256[0], SizeOf(TCnAESKey256));
    MemorySafeZero(@DesKey[0], SizeOf(TCnDESKey));
    MemorySafeZero(@Des3Key[0], SizeOf(TCn3DESKey));
    MemorySafeZero(@Sm4Key[0], SizeOf(TCnSM4Key));
  end;
end;

function LoadPemStreamToMemory(Stream: TStream; const ExpectHead, ExpectTail: string;
  MemoryStream: TMemoryStream; const Password: string; KeyHashMethod: TCnKeyHashMethod): Boolean;
var
  I, J, HeadIndex, TailIndex: Integer;
  S, L1, L2, M1, M2, M3: string;
  Sl: TStringList;
begin
  Result := False;

  if (Stream <> nil) and (Stream.Size > 0) and (ExpectHead <> '') and (ExpectTail <> '') then
  begin
    Sl := TStringList.Create;
    try
      try
        Sl.LoadFromStream(Stream);
      except
        Exit;  // 编码混乱导致异常则捕捉并返回错误
      end;

      if Sl.Count > 2 then
      begin
        HeadIndex := -1;
        for I := 0 to Sl.Count - 1 do
        begin
          if Trim(Sl[I]) = ExpectHead then
          begin
            HeadIndex := I;
            Break;
          end;
        end;

        if HeadIndex < 0 then
          Exit;

        if HeadIndex > 0 then
          for I := 0 to HeadIndex - 1 do
            Sl.Delete(0);

        // 找到头了，现在找尾巴
        TailIndex := -1;
        for I := 0 to Sl.Count - 1 do
        begin
          if Trim(Sl[I]) = ExpectTail then
          begin
            TailIndex := I;
            Break;
          end;
        end;

        if TailIndex > 0 then // 找到了尾巴，删掉尾巴后面的东西
        begin
          if TailIndex < Sl.Count - 1 then
            for I := Sl.Count - 1 downto TailIndex + 1 do
              Sl.Delete(Sl.Count - 1);
        end
        else
          Exit;

        if Sl.Count < 2 then  // 没内容，退出
          Exit;

        // 头尾验证通过，读前两行判断是否加密
        L1 := Sl[1];
        if Pos(ENC_HEAD_PROCTYPE, L1) = 1 then // 是加密的
        begin
          Delete(L1, 1, Length(ENC_HEAD_PROCTYPE));
          I := Pos(',', L1);
          if I <= 1 then
            Exit;

          if Trim(Copy(L1, 1, I - 1)) <> ENC_HEAD_PROCTYPE_NUM then
            Exit;

          if Trim(Copy(L1, I + 1, MaxInt)) <> ENC_HEAD_ENCRYPTED then
            Exit;

          // ProcType: 4,ENCRYPTED 判断通过

          L2 := Sl[2];
          if Pos(ENC_HEAD_DEK, L2) <> 1 then
            Exit;

          Delete(L2, 1, Length(ENC_HEAD_DEK));
          I := Pos(',', L2);
          if I <= 1 then
            Exit;

          M1 := Trim(Copy(L2, 1, I - 1)); // 得到 AES256-CBC 这种
          M3 := UpperCase(Trim(Copy(L2, I + 1, MaxInt)));  // 得到加密时使用的初始化向量
          I := Pos('-', M1);
          if I <= 1 then
            Exit;
          J := Pos('-', Copy(M1, I + 1, MaxInt));
          if J > 0 then
            I := I + J; // AES-256-CBC

          M2 := UpperCase(Trim(Copy(M1, I + 1, MaxInt)));  // 得到块模式，如 ECB 或 CBC 等
          M1 := UpperCase(Trim(Copy(M1, 1, I - 1)));       // 得到加密算法，如 DES 或 AES 等

          // 头尾和这两行全删掉
          Sl.Delete(Sl.Count - 1);
          Sl.Delete(0);
          Sl.Delete(0);
          Sl.Delete(0);

          S := '';
          for I := 0 to Sl.Count - 1 do
            S := S + Sl[I];

          S := Trim(S);
          if not Base64IsStrictText(S) then
            Exit;

          // 输出流先清空再解密写入，否则复用同一 MemoryStream 连续加载多段时
          // 解密结果会拼接在旧内容之后（与下方未加密分支的 Clear 行为保持一致）
          MemoryStream.Clear;
          Result := DecryptPemString(S, M1, M2, M3, Password, MemoryStream, KeyHashMethod);
        end
        else // 未加密的，拼凑成 Base64 后解密
        begin
          Sl.Delete(Sl.Count - 1);
          Sl.Delete(0);
          S := '';
          for I := 0 to Sl.Count - 1 do
            S := S + Sl[I];

          S := Trim(S);

          // To De Base64 S
          MemoryStream.Clear;
          if not Base64IsStrictText(S) then
            Exit;

          Result := (ECN_BASE64_OK = Base64Decode(S, MemoryStream, False));
        end;
      end;
    finally
      Sl.Free;
    end;
  end;
end;

function LoadPemFileToMemory(const FileName, ExpectHead, ExpectTail: string;
  MemoryStream: TMemoryStream; const Password: string; KeyHashMethod: TCnKeyHashMethod): Boolean;
var
  Stream: TStream;
begin
  Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    Result := LoadPemStreamToMemory(Stream, ExpectHead, ExpectTail, MemoryStream, Password, KeyHashMethod);
  finally
    Stream.Free;
  end;
end;

procedure SplitStringToList(const S: string; List: TCnAnsiStrings);
const
  LINE_WIDTH = 64;
var
  C, R: AnsiString;
begin
  if List = nil then
    Exit;

  List.Clear;
  if S <> '' then
  begin
    R := AnsiString(S);
    while R <> '' do
    begin
      C := Copy(R, 1, LINE_WIDTH);
      Delete(R, 1, LINE_WIDTH);
      List.Add(C);
    end;
  end;
end;

function SaveMemoryToPemFile(const FileName, Head, Tail: string;
  MemoryStream: TMemoryStream; KeyEncryptMethod: TCnKeyEncryptMethod;
  KeyHashMethod: TCnKeyHashMethod; const Password: string; Append: Boolean): Boolean;
var
  S, EH: string;
  List, Sl: TCnAnsiStringList;
begin
  Result := False;
  if (MemoryStream <> nil) and (MemoryStream.Size <> 0) then
  begin
    MemoryStream.Position := 0;

    if (KeyEncryptMethod <> ckeNone) and (Password <> '') then
    begin
      // 给 MemoryStream 对齐
      AddPKCS7Padding(MemoryStream, ENC_TYPE_BLOCK_SIZE[KeyEncryptMethod]);

      // 再加密
      if not EncryptPemStream(KeyHashMethod, KeyEncryptMethod, MemoryStream, Password, EH) then
        Exit;
    end;

    if ECN_BASE64_OK = Base64Encode(MemoryStream, S) then
    begin
      List := TCnAnsiStringList.Create;
      try
        SplitStringToList(S, List);

        List.Insert(0, AnsiString(Head));  // 普通头
        if EH <> '' then                   // 加密头
          List.Insert(1, AnsiString(EH));
        List.Add(AnsiString(Tail));        // 普通尾

        if Append and FileExists(FileName) then
        begin
          Sl := TCnAnsiStringList.Create;
          try
            Sl.LoadFromFile(AnsiString(FileName));
            Sl.AddStrings(List);
            Sl.SaveToFile(AnsiString(FileName));
          finally
            Sl.Free;
          end;
        end
        else
          List.SaveToFile(AnsiString(FileName));

        Result := True;
      finally
        List.Free;
      end;
    end;
  end;
end;

function SaveMemoryToPemStream(Stream: TStream; const Head, Tail: string;
  MemoryStream: TMemoryStream; KeyEncryptMethod: TCnKeyEncryptMethod;
  KeyHashMethod: TCnKeyHashMethod; const Password: string; Append: Boolean): Boolean;
var
  S, EH: string;
  List: TCnAnsiStringList;
begin
  Result := False;
  if (MemoryStream <> nil) and (MemoryStream.Size <> 0) then
  begin
    MemoryStream.Position := 0;

    if (KeyEncryptMethod <> ckeNone) and (Password <> '') then
    begin
      // 给 MemoryStream 对齐
      AddPKCS7Padding(MemoryStream, ENC_TYPE_BLOCK_SIZE[KeyEncryptMethod]);

      // 再加密
      if not EncryptPemStream(KeyHashMethod, KeyEncryptMethod, MemoryStream, Password, EH) then
        Exit;
    end;

    if ECN_BASE64_OK = Base64Encode(MemoryStream, S) then
    begin
      List := TCnAnsiStringList.Create;
      try
        SplitStringToList(S, List);

        List.Insert(0, AnsiString(Head));  // 普通头
        if EH <> '' then                   // 加密头
          List.Insert(1, AnsiString(EH));
        List.Add(AnsiString(Tail));        // 普通尾

        if not Append then
          Stream.Size := 0;

        List.SaveToStream(Stream);

        Result := True;
      finally
        List.Free;
      end;
    end;
  end;
end;

end.
