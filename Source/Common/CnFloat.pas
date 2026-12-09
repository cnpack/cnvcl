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

unit CnFloat;
{* |<PRE>
================================================================================
* 软件名称：开发包基础库
* 单元名称：浮点数解析与转换单元
* 单元作者：王乾元(wqyfavor@163.com)
* 备    注：该单元实现了单精度、双精度、扩展精度浮点数的解析与转换。
*
*           注意 Extended 的长度随平台变化：Delphi 下 Win32 是 10 字节，macOS/Linux x64 是 16 字节，
*           Win64 和 ARM 是 8 字节；FPC 下 Linux x64 是 16 字节，macOS x64 是 10 字节，Win64 和 ARM 也是 8 字节。
*           16 字节的扩展精度并非 IEEE 754-2008 中规定的 Quadruple 格式，只是前 10 字节有效，
*           内部结构同 Win32 下的扩展 10 字节，后 6 字节是填充。
*           本单元对 Extended 的解析、拼装和判断（ExtractFloatExtended、CombineFloatExtended、ExtendedIsNan 等）
*           都按上面的格式来，Extended 确实是四倍精度的平台（例如 FPC 的 aarch64 Linux）上不能用，
*           也没有编译期的检查。
*
* 开发平台：WinXP + Delphi 2009
* 兼容测试：Delphi 2007，且 Extended 或以上只支持小端模式
* 本 地 化：该单元中的字符串均符合本地化处理方式
* 修改记录：2026.10.14
*               加入 Single、Double 与 Extended 的无穷大与 NaN 构造函数，兼容 Delphi 5 等
*               Math 单元没有 Infinity 常量的版本
*               10 字节扩展精度浮点数结构 TCnExtendedRec10 由实现段移到接口段并公开，
*               供 CnBigDecimal 等单元共用
*           2023.01.13
*               兼容处理 Win64 下 Extended 是 8 字节 Double 而不是 10 字节扩展精度的问题
*               兼容处理 MacOS64/Linux64 下的 16 字节 Extended（只截断处理前 10 字节）
*           2022.02.17
*               增加 FPC 的编译支持，待测试
*           2021.09.05
*               加入三个将浮点数转换为 UInt64（不支持 UInt64 的以 Int64 代替）的函数
*           2020.11.11
*               加入三个将 UInt64（不支持 UInt64 的以 Int64 代替）转换为浮点数的函数
*           2020.06.24
*               加入六个浮点数解开与拼凑的函数
*           2009.1.12
*               创建单元
================================================================================
|</PRE>}

interface

{$I CnPack.inc}

uses
  SysUtils, Classes, SysConst, {$IFDEF MSWINDOWS} Windows, {$ENDIF} CnNative;

{
  IEEE 754 规定的三种浮点格式，有效数在低位 0：

  单精度 Single             1 符号位 S，8 位指数 E，23 位有效数 M （隐含第 24 位的 1），共 4 字节 32 位
  双精度 Double             1 符号位 S，11 位指数 E，52 位有效数 M（隐含第 53 位的 1），共 8 字节 64 位
  扩展双精度 Extended       1 符号位 S，15 位指数 E，64 位有效数 M（第 64 位显式 1），共 10 字节 80 位

  IEEE 754-2008 加了
  四倍精度 Quadruple        1 符号位 S，15 位指数 E，112 位有效数 M，共 16 字节 128 位
  八倍精度 Octuple          1 符号位 S，19 位指数 E，236 位有效数 M，共 32 字节 256 位

  其中，符号位 S，0 表示正，1 表示负；E 要减去 127/1023/16383/16383 才是真正指数
        M: 规范化单/双精度的二进制 M 的高位加个 1. 代表有效数，扩展的无需加，自身有 1.
           最终值：有效数（二进制 1.xxxx 的形式）乘以 2 的 E 次方（注意不是 10 的 E 次方！）

  （S 符号位、X 指数、M 有效数字但不代表真实值，因为正规化过了并且可能有隐含小数点）

  格式          字节 1    字节 2    字节 3    字节 4    ...  字节 n（每个字节的右边低位是 0）

  单精度 4      SXXXXXXX  XMMMMMMM  MMMMMMMM  MMMMMMMM
      例：      01000110  00011100  01000000  00000000
                   4   6     1   C     4   0     0   0     （内存因为大小端，可能有全局倒序）浮点数实际值 10000
         分为： 0 10001100 00111000100000000000000
         S：0、X：140（要减去 127 得到真实的 13）、M：原始值 1C4000
         高位加 1 和小数点，得到 100111000100000000000000 为实际有效数字，真实值则是 1.001110001
         浮点数实际值：1.001110001 左移 13 位，得到十六进制 2710.00，小数点后全 0，折算成十进制 10000 符合实际结果

  双精度 8      SXXXXXXX  XXXXMMMM  MMMMMMMM  MMMMMMMM  ...  MMMMMMMM
      例：      01000000  11000011  10001000  0000000000000000000000000000000000000000
                   4   0     C   3     8   8     0   0     （内存因为大小端，可能有全局倒序）浮点数实际值 10000
         分为： 0 10000001100 0011100010000000000000000000000000000000000000000000
         S：0、X：1036（要减去 1023 得到真实的 13）、M：原始值 3 88 00 00 00 00 00
         高位加 1 和小数点得到二进制 10011100010000000000000000000000000000000000000000000 为实际有效数字，真实值则是 1.001110001
         浮点数实际值：1.001110001 左移 13 位，得到十六进制 2710.00，小数点后全 0，折算成十进制 10000 符合实际结果

  扩展双精度 10 SXXXXXXX  XXXXXXXX  1MMMMMMM  MMMMMMMM  ...  MMMMMMMM  // 注意它的有效数字包括了 1，其余都省略了 1
      例：      01000000  00001100  10011100  01000000  ...
                   4   0     0   C     9   C     4   0     （内存因为大小端，可能有全局倒序）浮点数实际值 10000
         分为： 0 100000000001100 1001110000100000 ...
         S：0、X：16396（要减去 16383 得到真实的 13）、M：原始值 9C 40 00 ...
         高位不用额外加 1，只要加小数点得到二进制 10011100 01000000 ... 为实际有效数字，真实值则是 1.001110001
         浮点数实际值：1.001110001 左移 13 位，得到十六进制 2710.00，小数点后全 0，折算成十进制 10000 符合实际结果

  四倍精度 16   SXXXXXXX  XXXXXXXX  MMMMMMMM  MMMMMMMM  ...  MMMMMMMM
  八倍精度 32   SXXXXXXX  XXXXXXXX  XXXXMMMM  MMMMMMMM  ...  MMMMMMMM

  注意：Little Endian 机器上，字节 1 到 n 还会来个倒序。本单元均已倒序处理

  0：全 0
  -0：全 0 但符号位为 1
  正负无穷大：指数全 1，有效数全 0（扩展双精度 10 字节，有效数字的最高位需 1），符号 0 或 1
}

type
  TCnQuadruple = packed record
  {* Delphi 中无四倍精度类型，用结构及其指针代替}
    Lo: TUInt64;
    Hi0: Cardinal;
    case Boolean of
      True:  (Hi1: Cardinal);
      False: (W0, W1: Word);   // 小端机器上，符号和指数都在这个 W1 里
  end;
  PCnQuadruple = ^TCnQuadruple;
  {* 指向四倍精度结构的指针}

  TCnOctuple = packed record
  {* Delphi 中无八倍精度类型，用两个 Int64 及其指针代替，暂无处理函数}
    F0: Int64;
    F1: Int64;
    F2: Int64;
    F3: Int64;
  end;
  PCnOctuple = ^TCnOctuple;
  {* 指向八倍精度结构的指针}

  TCnExtendedRec10 = packed record
  {* 10 字节扩展精度浮点数的内存布局，即 Win32 与 macOS/Linux x86 平台上 Extended 的实际
     格式，也用于截取 16 字节 Extended 的前 10 字节。小端下尾数在低 8 字节，符号位与
     15 位指数域都在 ExpSign 里；大端下布局不同，不适用本结构。}
    Mantissa: TUInt64;
    {* 8 字节尾数，最高位 63 是显式的整数位}
    ExpSign: Word;
    {* 低 15 位为指数域，最高位为符号位}
  end;
  PCnExtendedRec10 = ^TCnExtendedRec10;
  {* 指向 10 字节扩展精度浮点数结构的指针}

  ECnFloatSizeError = class(Exception);
  {* 浮点数长度异常}

  ECnFloatRangeError = class(Exception);
  {* 浮点数范围异常}

  ECnFloatFormatError = class(Exception);
  {* 浮点数文本格式错误异常}

const
  CN_EXTENDED_SIZE_8  =          8;
  {* Extended 为 8 字节 Double 的平台（Win64、ARM）上 Extended 类型的长度}

  CN_EXTENDED_SIZE_10 =          10;
  {* Extended 为 10 字节的平台（Win32、FPC 的 macOS x64）上 Extended 类型的长度}

  CN_EXTENDED_SIZE_16 =          16;
  {* Extended 为 16 字节的平台（Delphi 的 macOS/Linux x64、FPC 的 Linux x64）上 Extended 类型的长度}

  CN_SIGN_SINGLE_MASK =          $80000000;
  {* 单精度浮点数的符号位掩码}

  CN_SIGN_DOUBLE_MASK =          $8000000000000000;
  {* 双精度浮点数的符号位掩码}

  CN_SIGN_EXTENDED_MASK =        $8000;
  {* 扩展精度浮点数的符号位掩码，已经刨去了 8 字节有效数字}

  CN_SIGN_QUADRUPLE_MASK =       $80000000;
  {* 四倍精度浮点数的符号位掩码，只针对前四字节，刨去了后面所有内容}

  CN_EXPONENT_SINGLE_MASK =      $7F800000;
  {* 单精度浮点数的指数掩码，还要右移 23 位}

  CN_EXPONENT_DOUBLE_MASK =      $7FF0000000000000;
  {* 双精度浮点数的指数掩码，还要右移 52 位}

  CN_EXPONENT_EXTENDED_MASK =    $7FFF;
  {* 扩展精度浮点数的指数掩码，刨去了 8 字节有效数字}

  CN_EXPONENT_QUADRUPLE_MASK =   $7FFF;
  {* 四倍精度浮点数的指数掩码，刨去了 14 字节有效数字}

  CN_SIGNIFICAND_SINGLE_MASK =   $007FFFFF;
  {* 单精度浮点数的有效数字掩码，低 23 位}

  CN_SIGNIFICAND_DOUBLE_MASK =   $000FFFFFFFFFFFFF;
  {* 双精度浮点数的有效数字掩码，低 52 位}

  CN_SIGNIFICAND_EXTENDED_MASK = $FFFFFFFFFFFFFFFF;
  {* 扩展精度浮点数的有效数字掩码，低 64 位，其实就是全部 8 字节整}

  CN_SIGNIFICAND_QUADRUPLE_MASK = $FFFF;
  {* 四倍精度浮点数的有效数字掩码，只针对前四字节，还有加上后面所有内容}

  CN_SINGLE_NAN_QUIET_MASK = $00400000;
  {* 单精度 NaN 的静默位，即尾数域的最高位。该位为 1 表示是静默 NaN，参与运算时
     只把 NaN 传播下去而不触发无效操作异常；该位为 0 则是信号 NaN，部分平台会报异常}

  CN_DOUBLE_NAN_QUIET_MASK = $0008000000000000;
  {* 双精度 NaN 的静默位，即尾数域的最高位，含义同单精度}

  CN_EXTENDED_NAN_QUIET_MASK = $4000000000000000;
  {* 80 位扩展精度 NaN 的静默位，即尾数域的次高位，其最高位是固定的显式整数位}

  CN_SINGLE_SIGNIFICAND_BITLENGTH         = 23;
  {* 单精度浮点数的有效数字位长度}

  CN_DOUBLE_SIGNIFICAND_BITLENGTH         = 52;
  {* 双精度浮点数的有效数字位长度}

  CN_EXTENDED_SIGNIFICAND_BITLENGTH       = 63;
  {* 扩展精度浮点数的有效数字位长度}

  CN_EXPONENT_OFFSET_SINGLE               = 127;
  {* 单精度浮点数的指数偏移值，实际指数值要加上该值才能存入单精度浮点数的指数区}

  CN_EXPONENT_OFFSET_DOUBLE               = 1023;
  {* 双精度浮点数的指数偏移值，实际指数值要加上该值才能存入双精度浮点数的指数区}

  CN_EXPONENT_OFFSET_EXTENDED             = 16383;
  {* 扩展精度浮点数的指数偏移值，实际指数值要加上该值才能存入扩展精度浮点数的指数区，10 和 16 字节扩展精度浮点数均为该值}

  // 仨 Max 均不包括指数全 1 的情形（那是正负无穷大）
  CN_SINGLE_MIN_EXPONENT                  = -127;
  {* 单精度浮点数的最小指数}

  CN_SINGLE_MAX_EXPONENT                  = 127;
  {* 单精度浮点数的最大指数}

  CN_DOUBLE_MIN_EXPONENT                  = -1023;
  {* 双精度浮点数的最小指数}

  CN_DOUBLE_MAX_EXPONENT                  = 1023;
  {* 双精度浮点数的最大指数}

  CN_EXTENDED_MIN_EXPONENT                = -16383;
  {* 扩展精度浮点数的最小指数}

  CN_EXTENDED_MAX_EXPONENT                = 16383;
  {* 扩展精度浮点数的最大指数}

  CN_SINGLE_MIN_NORMAL_EXPONENT           = CN_SINGLE_MIN_EXPONENT + 1;
  {* 单精度浮点数的最小规格化指数。非规格化数的指数也按约定取该值}

  CN_DOUBLE_MIN_NORMAL_EXPONENT           = CN_DOUBLE_MIN_EXPONENT + 1;
  {* 双精度浮点数的最小规格化指数。非规格化数的指数也按约定取该值}

  CN_EXTENDED_MIN_NORMAL_EXPONENT         = CN_EXTENDED_MIN_EXPONENT + 1;
  {* 扩展精度浮点数的最小规格化指数。非规格化数的指数也按约定取该值}

procedure ExtractFloatSingle(Value: Single; out SignNegative: Boolean;
  out Exponent: Integer; out Mantissa: Cardinal);
{* 从单精度浮点数中解出符号位、指数、添加了最高位 1 并去除了小数点的完整有效数字。
   重要约定：真值 = (-1)^符号位 × 有效数字 × 2^(指数 - 23)，对全部有限单精度值成立。
   规格化数的有效数字共 24 位且第 23 位为隐含前导 1，此时指数为浮点值中解出来的原始指数。
   非规格化数（含零）没有隐含前导 1，有效数字就是裸小数，指数取最小规格化指数 -126，
   上述公式仍然精确成立。
   无穷与非数不在约定范围内。

   参数：
     Value: Single                        - 待解开的单精度浮点数
     out SignNegative: Boolean            - 符号位，True 为负
     out Exponent: Integer                - 指数
     out Mantissa: Cardinal               - 有效数字

   返回值：（无）
}

procedure ExtractFloatDouble(Value: Double; out SignNegative: Boolean;
  out Exponent: Integer; out Mantissa: TUInt64);
{* 从双精度浮点数中解出符号位、指数、添加了最高位 1 并去除了小数点的完整有效数字。
   重要约定：值 = (-1)^符号位 × 有效数字 × 2^(指数 - 52)，对全部有限双精度值成立。
   规格化数的有效数字共 53 位且第 52 位为隐含前导 1，此时指数为浮点值中解出来的原始指数。
   非规格化数（含零）没有隐含前导 1，有效数字就是裸小数，指数取最小规格化指数 -1022，
   上述公式仍然精确成立。
   无穷与非数不在约定范围内。

   参数：
     Value: Double                        - 待解开的双精度浮点数
     out SignNegative: Boolean            - 符号位，True 为负
     out Exponent: Integer                - 指数
     out Mantissa: TUInt64                - 有效数字

   返回值：（无）
}

procedure ExtractFloatExtended(Value: Extended; out SignNegative: Boolean;
  out Exponent: Integer; out Mantissa: TUInt64); overload;
{* 从扩展精度浮点数中解出符号位、指数、去除了小数点的完整有效数字，支持 8 字节、10 字节、
   以及 16 字节截断为 10 字节的 Extended 格式。该函数实现依赖平台的 Extended 尺寸。
   注意：指数为真实指数；规格化数的有效数字共 64 位，最高位 63 位是自带的整数位。
   非规格化数（指数域为 0）没有整数位，指数取最小规格化指数 -16382，
   使统一公式 值 = 有效数字 * 2^(指数 - 63) 仍然精确成立，与 Single/Double 版一致。
   8 字节平台上 Extended 实为 Double，结果按 ExtractFloatDouble 的约定给出：有效数字共 53 位，
   最高位 52 位是补上去的前导 1，非规格化数的指数取 -1022，公式是 值 = 有效数字 * 2^(指数 - 52)。
   调用方要自己按 SizeOf(Extended) 分辨是哪一种约定。无穷与非数不在约定范围内。

   参数：
     Value: Extended                      - 待解开的扩展精度浮点数
     out SignNegative: Boolean            - 符号位，True 为负
     out Exponent: Integer                - 指数
     out Mantissa: TUInt64                - 有效数字

   返回值：（无）
}

procedure ExtractFloatExtended(ValueAddr: Pointer; ExtendedSize: Integer;
  out SignNegative: Boolean; out Exponent: Integer; out Mantissa: TUInt64); overload;
{* 从不定长度的扩展精度浮点数所在地址中解出符号位、指数、去除了小数点的完整有效数字，支持 8 字节、10 字节、
   以及 16 字节截断为 10 字节的 Extended 格式。该函数实现与本平台的 Extended 尺寸无关。
   注意：指数为真实指数；规格化数的有效数字共 64 位，最高位 63 位是自带的整数位。
   非规格化数（指数域为 0）没有整数位，指数取最小规格化指数 -16382，与 Single/Double 版一致。
   ExtendedSize 为 8 时结果按 ExtractFloatDouble 的约定给出：有效数字共 53 位，最高位 52 位是
   补上去的前导 1，非规格化数的指数取 -1022，公式是 值 = 有效数字 * 2^(指数 - 52)。
   无穷与非数不在约定范围内。

   参数：
     ValueAddr: Pointer                   - 待解开的扩展精度浮点数所在地址
     ExtendedSize: Integer                - 该扩展精度的大小，只支持 8、10、16 三个值
     out SignNegative: Boolean            - 符号位，True 为负
     out Exponent: Integer                - 指数
     out Mantissa: TUInt64                - 有效数字

   返回值：（无）
}

procedure ExtractFloatQuadruple(Value: Extended; out SignNegative: Boolean;
  out Exponent: Integer; out MantissaLo: TUInt64; out MantissaHi: TUInt64);
{* 从十六字节精度浮点数中解出符号位、指数、去除了小数点的完整有效数字，只在 Extended 为 16 字节
   且格式是 IEEE 754-2008 里的四倍精度浮点时有效（目前 Delphi 不支持该格式）
   注意：指数为真实指数；有效数字 112 位，分为高低两部分，其中原始的为 0~110 位，第 111 位为补上去的 1。

   参数：
     Value: Extended                      - 待解开的十六字节精度浮点数
     out SignNegative: Boolean            - 符号位，True 为负
     out Exponent: Integer                - 指数
     out MantissaLo: TUInt64              - 有效数字低 64 位
     out MantissaHi: TUInt64              - 有效数字高 64 位

   返回值：（无）
}

procedure CombineFloatSingle(SignNegative: Boolean; Exponent: Integer;
  Mantissa: Cardinal; var Value: Single);
{* 把符号位、指数、有效数字拼成单精度浮点数，与 ExtractFloatSingle 互为逆操作。
   重要约定：生成的真值 = (-1)^符号位 × 有效数字 × 2^(指数 - 23)。
   有效数字共 24 位且第 23 位为 1 时表示规格化数（该位即隐含前导 1，写入时去除）；
   第 23 位为 0 时表示非规格化数，整个有效数字就是小数部分。这时真值只由有效数字决定，
   按上面的公式指数必须是 -126，取别的值得不到公式给出的真值，因此抛 ECnFloatRangeError。
   有效数字为 0 时结果为带符号零，与指数无关。
   在以上约定下，Combine(Extract(V)) 对全部有限单精度值便精确成立。
   规格化形态的指数范围是 -149 到 127（-149 = 最小规格化指数 - 23）。指数低于 -126 时真值落在
   非规格化区间，尾数右移后写进小数域，移出去的位必须都是 0。
   无法精确表示时抛 ECnFloatRangeError：有效数字超过 24 位（第 24 位及以上必须是 0）；
   指数超出 -149 到 127 的范围；规格化形态的值按指数算出来下溢（移出去的位里有 1）。

   参数：
     SignNegative: Boolean                - 符号位，True 为负
     Exponent: Integer                    - 指数
     Mantissa: Cardinal                   - 有效数字，第 24 位及以上必须是 0
     var Value: Single                    - 返回组合的单精度浮点数

   返回值：（无）
}

procedure CombineFloatDouble(SignNegative: Boolean; Exponent: Integer;
  Mantissa: TUInt64; var Value: Double);
{* 把符号位、指数、有效数字拼成双精度浮点数，与 ExtractFloatDouble 互为逆操作。
   重要约定：生成的真值 = (-1)^符号位 × 有效数字 × 2^(指数 - 52)。
   有效数字共 53 位且第 52 位为 1 时表示规格化数（该位即隐含前导 1，写入时去除）；
   第 52 位为 0 时表示非规格化数，整个有效数字就是小数部分。这时真值只由有效数字决定，
   按上面的公式指数必须是 -1022，取别的值得不到公式给出的真值，因此抛 ECnFloatRangeError。
   有效数字为 0 时结果为带符号零，与指数无关。
   在以上约定下，Combine(Extract(V)) 对全部有限双精度值便精确成立。
   规格化形态的指数范围是 -1074 到 1023（-1074 = 最小规格化指数 - 52）。指数低于 -1022 时真值落在
   非规格化区间，尾数右移后写进小数域，移出去的位必须都是 0。
   无法精确表示时抛 ECnFloatRangeError：有效数字超过 53 位（第 53 位及以上必须是 0）；
   指数超出 -1074 到 1023 的范围；规格化形态的值按指数算出来下溢（移出去的位里有 1）。

   参数：
     SignNegative: Boolean                - 符号位，True 为负
     Exponent: Integer                    - 指数
     Mantissa: TUInt64                    - 有效数字，第 53 位及以上必须是 0
     var Value: Double                    - 返回组合的双精度浮点数

   返回值：（无）
}

procedure CombineFloatExtended(SignNegative: Boolean; Exponent: Integer;
  Mantissa: TUInt64; var Value: Extended); overload;
{* 把符号位、指数、有效数字拼成扩展精度浮点数，与 ExtractFloatExtended 互为逆操作，支持 10 字节、
   以及 16 字节截断为 10 字节的 Extended 格式。该函数实现依赖平台的 Extended 尺寸。
   重要约定：10 与 16 字节时生成的真值 = (-1)^符号位 × 有效数字 × 2^(指数 - 63)。
   有效数字最高位为 1 时表示规格化数；最高位为 0 时表示非规格化数，尾数原样写入指数域为 0 的格式。
   这时真值只由有效数字决定，按上面的公式指数必须是 -16382，取别的值抛 ECnFloatRangeError。
   有效数字为 0 时结果为带符号零，与指数无关。
   在以上约定下，Combine(Extract(V)) 对全部有限的扩展精度值均精确成立。
   规格化形态的指数范围是 -16445 到 16383（-16445 = 最小规格化指数 - 63）。指数低于 -16382 时真值
   落在非规格化区间，尾数右移后写进指数域为 0 的格式，移出去的位必须都是 0。
   无法精确表示时抛 ECnFloatRangeError：指数超出 -16445 到 16383 的范围；非规格化数的指数
   不是 -16382；规格化形态的值按指数算出来下溢（移出去的位里有 1）。
   8 字节平台上 Extended 实为 Double，指数与有效数字按 CombineFloatDouble 的约定解释
   （真值 = 有效数字 × 2^(指数 - 52)，非规格化数的指数取 -1022）。

   参数：
     SignNegative: Boolean                - 符号位，True 为负
     Exponent: Integer                    - 指数
     Mantissa: TUInt64                    - 有效数字，最高位是显式的整数位
     var Value: Extended                  - 返回组合的扩展精度浮点数

   返回值：（无）
}

procedure CombineFloatExtended(SignNegative: Boolean; Exponent: Integer;
  Mantissa: TUInt64; ValueAddr: Pointer; ExtendedSize: Integer); overload;
{* 把符号位、指数、有效数字拼成扩展精度浮点数，与 ExtractFloatExtended 互为逆操作，支持 10 字节、
   以及 16 字节截断为 10 字节的 Extended 格式。该函数实现与本平台的 Extended 尺寸无关。
   重要约定：10 与 16 字节时生成的真值 = (-1)^符号位 × 有效数字 × 2^(指数 - 63)。
   有效数字最高位为 1 时表示规格化数；最高位为 0 时表示非规格化数，尾数原样写入指数域为 0 的格式。
   这时真值只由有效数字决定，按上面的公式指数必须是 -16382，取别的值抛 ECnFloatRangeError。
   有效数字为 0 时结果为带符号零，与指数无关。
   在以上约定下，Combine(Extract(V)) 对全部有限的扩展精度值均精确成立。
   规格化形态的指数范围是 -16445 到 16383（-16445 = 最小规格化指数 - 63）。指数低于 -16382 时真值
   落在非规格化区间，尾数右移后写进指数域为 0 的格式，移出去的位必须都是 0。
   无法精确表示时抛 ECnFloatRangeError：指数超出 -16445 到 16383 的范围；非规格化数的指数
   不是 -16382；规格化形态的值按指数算出来下溢（移出去的位里有 1）。
   ExtendedSize 为 8 时按 CombineFloatDouble 的约定解释：真值 = 有效数字 × 2^(指数 - 52)，
   非规格化数的指数取 -1022，指数范围是 -1074 到 1023。

   参数：
     SignNegative: Boolean                - 符号位，True 为负
     Exponent: Integer                    - 指数
     Mantissa: TUInt64                    - 有效数字，最高位是显式的整数位
     ValueAddr: Pointer                   - 容纳组合的扩展精度浮点数的地址
     ExtendedSize: Integer                - 该扩展精度的大小，只支持 8、10、16 三个值

   返回值：（无）
}

procedure CombineFloatQuadruple(SignNegative: Boolean; Exponent: Integer;
  MantissaLo: TUInt64; MantissaHi: TUInt64; var Value: Extended);
{* 把符号位、指数、有效数字拼成四倍精度浮点数，只在 Extended 为 16 字节
   且格式是 IEEE 754-2008 里的四倍精度浮点时有效（目前 Delphi 不支持该格式）。
   要求有效数字为正规化的，也即共 112 位且最高位为 1。
   指数需要在依赖平台尺寸的扩展精度合法范围内，否则抛异常。

   参数：
     SignNegative: Boolean                - 符号位，True 为负
     Exponent: Integer                    - 指数
     MantissaLo: TUInt64                  - 有效数字低 64 位，64 位全有效
     MantissaHi: TUInt64                  - 有效数字高 64 位，仅低 48 位有效
     var Value: Extended                  - 返回组合的十六字节精度浮点数

   返回值：（无）
}

function UInt64ToSingle(U: TUInt64): Single;
{* 把用 Int64 有符号整型模拟的 64 位无符号整型赋值给 Single，仨函数实现相同。

   参数：
     U: TUInt64                           - 待赋值的 64 位无符号整型值

   返回值：Single                         - 返回的单精度浮点数
}

function UInt64ToDouble(U: TUInt64): Double;
{* 把用 Int64 有符号整型模拟的 64 位无符号整型赋值给 Double，仨函数实现相同。

   参数：
     U: TUInt64                           - 待赋值的 64 位无符号整型值

   返回值：Double                         - 返回的双精度浮点数
}

function UInt64ToExtended(U: TUInt64): Extended;
{* 把用 Int64 有符号整型模拟的 64 位无符号整型赋值给 Extended，仨函数实现相同。

   参数：
     U: TUInt64                           - 待赋值的 64 位无符号整型值

   返回值：Extended                       - 返回的扩展精度浮点数
}

function SingleToUInt64(F: Single): TUInt64;
{* 把 Single 赋值给用 Int64 有符号整型模拟的 64 位无符号整型，仨函数实现相同。

   参数：
     F: Single                            - 待赋值的单精度浮点数

   返回值：TUInt64                        - 返回的 64 位无符号整型值
}

function DoubleToUInt64(F: Double): TUInt64;
{* 把 Double 赋值给用 Int64 有符号整型模拟的 64 位无符号整型，仨函数实现相同。

   参数：
     F: Double                            - 待赋值的双精度浮点数

   返回值：TUInt64                        - 返回的 64 位无符号整型值
}

function ExtendedToUInt64(F: Extended): TUInt64;
{* 把 Extended 赋值给用 Int64 有符号整型模拟的 64 位无符号整型，仨函数实现相同。

   参数：
     F: Extended                          - 待赋值的扩展精度浮点数

   返回值：TUInt64                        - 返回的 64 位无符号整型值
}

function SingleInfinity(Negative: Boolean = False): Single;
{* 构造单精度浮点数的正或负无穷大。老版本 Delphi（如 Delphi 5）的 Math 单元并没有
   Infinity 与 NegInfinity 常量，而用 1.0 / 0.0 的方式又会触发无效操作检测并抛出
   EInvalidOp 异常，因此直接按 IEEE 754 的位模式构造：指数域全 1、尾数域全 0，
   符号位为 1 时得到负无穷。判定请用同单元的 SingleIsInfinite。

   参数：
     Negative: Boolean                    - 是否取负无穷，False 为正无穷

   返回值：Single                         - 返回构造出的正或负无穷大
}

function DoubleInfinity(Negative: Boolean = False): Double;
{* 构造双精度浮点数的正或负无穷大，按 IEEE 754 的位模式构造：指数域全 1、尾数域全 0。
   判定请用同单元的 DoubleIsInfinite。

   参数：
     Negative: Boolean                    - 是否取负无穷，False 为正无穷

   返回值：Double                         - 返回构造出的正或负无穷大
}

function ExtendedInfinity(Negative: Boolean = False): Extended;
{* 构造扩展精度浮点数的正或负无穷大。Win32 与 macOS/Linux x86 平台上 Extended 是
   10 字节扩展精度（macOS/Linux x86_64 的 16 字节格式截取前 10 字节），其无穷大是
   指数域全 1、尾数的显式整数位为 1、其余尾数位为 0；Win64 与 ARM 平台上 Extended 实为
   8 字节 Double，按双精度构造。判定请用同单元的 ExtendedIsInfinite。

   参数：
     Negative: Boolean                    - 是否取负无穷，False 为正无穷

   返回值：Extended                       - 返回构造出的正或负无穷大
}

function SingleNan: Single;
{* 构造单精度浮点数的静默 NaN（Quiet NaN），即指数域全 1、尾数域最高位的
   静默位为 1、其余尾数位为 0。请用同单元的 SingleIsNan 判定，不要用 S = S 之类的
   比较判断，部分平台会因此触发无效操作异常。

   参数：（无）

   返回值：Single                         - 返回构造出的静默 NaN
}

function DoubleNan: Double;
{* 构造双精度浮点数的静默 NaN（Quiet NaN），即指数域全 1、尾数域最高位的
   静默位为 1、其余尾数位为 0。请用同单元的 DoubleIsNan 判定。

   参数：（无）

   返回值：Double                         - 返回构造出的静默 NaN
}

function ExtendedNan: Extended;
{* 构造扩展精度浮点数的静默 NaN。10 字节与 16 字节平台上是指数域全 1、尾数的
   显式整数位和静默位（次高位）为 1、其余尾数位为 0；Win64 与 ARM 平台上 Extended
   实为 8 字节 Double，按双精度构造。请用同单元的 ExtendedIsNan 判定。

   参数：（无）

   返回值：Extended                       - 返回构造出的静默 NaN
}

function SingleIsInfinite(AValue: Single): Boolean;
{* 单精度浮点数是否无穷大。

   参数：
     AValue: Single                       - 待判断的单精度浮点数

   返回值：Boolean                        - 返回是否无穷大
}

function DoubleIsInfinite(AValue: Double): Boolean;
{* 双精度浮点数是否无穷大。

   参数：
     AValue: Double                       - 待判断的双精度浮点数

   返回值：Boolean                        - 返回是否无穷大
}

function ExtendedIsInfinite(AValue: Extended): Boolean;
{* 扩展精度浮点数是否无穷大。

   参数：
     AValue: Extended                     - 待判断的扩展精度浮点数

   返回值：Boolean                        - 返回是否无穷大
}

function SingleIsNan(AValue: Single): Boolean;
{* 单精度浮点数是否非实数。

   参数：
     AValue: Single                       - 待判断的单精度浮点数

   返回值：Boolean                        - 返回是否非实数
}

function DoubleIsNan(AValue: Double): Boolean;
{* 双精度浮点数是否非实数。

   参数：
     AValue: Double                       - 待判断的双精度浮点数

   返回值：Boolean                        - 返回是否非实数
}

function ExtendedIsNan(AValue: Extended): Boolean;
{* 扩展精度浮点数是否非实数。
   10 与 16 字节时只认指数域全 1、且尾数去掉显式整数位后还有非零位的编码，
   静默 NaN 和信号 NaN 都算。整数位为 0 的 unnormal 和伪无穷不算 NaN，
   这类编码本身是非法的，不能参与运算；CombineFloatExtended 不会生成它们。

   参数：
     AValue: Extended                     - 待判断的扩展精度浮点数

   返回值：Boolean                        - 返回是否非实数
}

function ExtendedToStr(AValue: Extended): string;
{* 将扩展精度浮点数转换为不变格式字符串，支持其最大的精度。
   Delphi 默认 15 位小数，本函数增大到 18，也即支持 1234567899876543.21。
   返回结果固定使用 '.' 作为小数点，不受当前区域设置影响。

   参数：
     AValue: Extended                     - 待转换的扩展精度浮点数

   返回值：string                         - 返回转换结果
}

function StrToExtended(const S: string): Extended;
{* 将不变格式的浮点数字符串转换为扩展精度浮点数，是 ExtendedToStr 的逆操作。
   输入格式使用固定的 '.' 作为小数点，不受当前区域设置影响；不接受
   区域设置使用的逗号小数点。写法：可选的正负号、至少一位数字、可选的小数点
   （"1."、".5" 都可以）、可选的指数（e 或 E，可带正负号）；不允许空白和别的字符。
   另外接受 Nan、Inf（不分大小写，可以带正负号），对应 ExtendedToStr 的输出。
   转换要求输入被完整消费，格式非法时引发 ECnFloatFormatError 异常；值的绝对值
   超出 Extended 的范围时引发 ECnFloatRangeError 异常。小到连最小非规格化数的
   一半都不到的值返回带符号零。

   参数：
     S: string                            - 待转换的不变格式浮点数字符串

   返回值：Extended                       - 返回转换结果
}

implementation

const
  UINT64_EXTENDED_EXP_MAX = $4040; // UINT64 最大整数对应 Extended 浮点的最大指数

  // StrToExtended 判断上溢用。值的十进制指数（最高位数字所在的位置）大于上界的一定上溢；
  // 等于上界时要拿前 25 位有效数字和判定线比：判定线是最大有限值再加半个最低位，达到它就舍入成无穷
  CN_EXTENDED_MAX_DECIMAL_EXPONENT = 4932;     // 10/16 字节 Extended，最大约 1.19e4932
  CN_EXTENDED_MIN_DECIMAL_EXPONENT = -4951;   // 最小非规格化数约 3.6e-4951
  CN_DOUBLE_MAX_DECIMAL_EXPONENT = 308;       // 8 字节 Extended，最大约 1.80e308
  CN_DOUBLE_MIN_DECIMAL_EXPONENT = -324;      // 最小非规格化数约 4.9e-324
  // 判定线 (2^65 - 1) * 2^16319 与 (2^54 - 1) * 2^970 的前 25 位有效数字
  SCN_EXTENDED_OVERFLOW_DIGITS = '1189731495357231765053511';
  SCN_DOUBLE_OVERFLOW_DIGITS = '1797693134862315807937289';

resourcestring
  SCnErrorExtendedSizeFmt = 'Extended Size Error %d';
  SCnErrorExtendedInvalidFormat = 'Invalid Invariant Extended Value';
  SCnErrorFloatExponentFmt = 'Invalid Exponent %d';
  SCnErrorExtendedOutOfRange = 'Extended Value Out of Range';

procedure ExtractFloatSingle(Value: Single; out SignNegative: Boolean;
  out Exponent: Integer; out Mantissa: Cardinal);
begin
  SignNegative := (PCardinal(@Value)^ and CN_SIGN_SINGLE_MASK) <> 0;
  Exponent := ((PCardinal(@Value)^ and CN_EXPONENT_SINGLE_MASK) shr 23) - CN_EXPONENT_OFFSET_SINGLE;
  Mantissa := PCardinal(@Value)^ and CN_SIGNIFICAND_SINGLE_MASK;
  if Exponent > -CN_EXPONENT_OFFSET_SINGLE then
    Mantissa := Mantissa or (1 shl CN_SINGLE_SIGNIFICAND_BITLENGTH) // 规格化，高位再加个 1
  else
    // 非规格化数没有隐含前导 1，指数取最小规格化指数，使统一公式
    // 值 = 有效数字 * 2^(指数 - 23) 仍然精确成立
    Exponent := CN_SINGLE_MIN_NORMAL_EXPONENT;
end;

procedure ExtractFloatDouble(Value: Double; out SignNegative: Boolean;
  out Exponent: Integer; out Mantissa: TUInt64);
begin
  SignNegative := (PUInt64(@Value)^ and CN_SIGN_DOUBLE_MASK) <> 0;
  Exponent := ((PUInt64(@Value)^ and CN_EXPONENT_DOUBLE_MASK) shr 52) - CN_EXPONENT_OFFSET_DOUBLE;
  Mantissa := PUInt64(@Value)^ and CN_SIGNIFICAND_DOUBLE_MASK;
  if Exponent > -CN_EXPONENT_OFFSET_DOUBLE then
    Mantissa := Mantissa or (TUInt64(1) shl CN_DOUBLE_SIGNIFICAND_BITLENGTH) // 规格化，高位再加个 1
  else
    // 非规格化数没有隐含前导 1，指数取最小规格化指数，使统一公式
    // 值 = 有效数字 * 2^(指数 - 52) 仍然精确成立
    Exponent := CN_DOUBLE_MIN_NORMAL_EXPONENT;
end;

procedure ExtractFloatExtended(Value: Extended; out SignNegative: Boolean;
  out Exponent: Integer; out Mantissa: TUInt64);
begin
  if (SizeOf(Extended) = CN_EXTENDED_SIZE_10) or (SizeOf(Extended) = CN_EXTENDED_SIZE_16) then
  begin
    SignNegative := (PCnExtendedRec10(@Value)^.ExpSign and CN_SIGN_EXTENDED_MASK) <> 0;
    // 先取指数域原值，指数域为 0 的次正规数取最小规格化指数，
    // 使 值 = 有效数字 * 2^(指数 - 63) 对次正规数也精确成立（原先按 -16383
    // 解出导致所有次正规输入被减半），与 ExtractFloatSingle/Double 保持一致
    Exponent := PCnExtendedRec10(@Value)^.ExpSign and CN_EXPONENT_EXTENDED_MASK;
    if Exponent = 0 then
      Exponent := CN_EXTENDED_MIN_NORMAL_EXPONENT
    else
      Dec(Exponent, CN_EXPONENT_OFFSET_EXTENDED);
    Mantissa := PCnExtendedRec10(@Value)^.Mantissa; // 有 1，不用加了
  end
  else if SizeOf(Extended) = CN_EXTENDED_SIZE_8 then
    ExtractFloatDouble(Value, SignNegative, Exponent, Mantissa)
  else
    raise ECnFloatSizeError.CreateFmt(SCnErrorExtendedSizeFmt, [SizeOf(Extended)]);
end;

procedure ExtractFloatExtended(ValueAddr: Pointer; ExtendedSize: Integer;
  out SignNegative: Boolean; out Exponent: Integer; out Mantissa: TUInt64);
var
  D: Double;
begin
  if (ExtendedSize = CN_EXTENDED_SIZE_10) or (ExtendedSize = CN_EXTENDED_SIZE_16) then
  begin
    SignNegative := (PCnExtendedRec10(ValueAddr)^.ExpSign and CN_SIGN_EXTENDED_MASK) <> 0;
    // 次正规数的指数修正，同上一重载
    Exponent := PCnExtendedRec10(ValueAddr)^.ExpSign and CN_EXPONENT_EXTENDED_MASK;
    if Exponent = 0 then
      Exponent := CN_EXTENDED_MIN_NORMAL_EXPONENT
    else
      Dec(Exponent, CN_EXPONENT_OFFSET_EXTENDED);
    Mantissa := PCnExtendedRec10(ValueAddr)^.Mantissa; // 有 1，不用加了
  end
  else if ExtendedSize = CN_EXTENDED_SIZE_8 then
  begin
    Move(ValueAddr^, D, SizeOf(Double));
    ExtractFloatDouble(D, SignNegative, Exponent, Mantissa);
  end
  else
    raise ECnFloatSizeError.CreateFmt(SCnErrorExtendedSizeFmt, [ExtendedSize]);
end;

procedure ExtractFloatQuadruple(Value: Extended; out SignNegative: Boolean;
  out Exponent: Integer; out MantissaLo, MantissaHi: TUInt64);
begin
  if SizeOf(Extended) <> CN_EXTENDED_SIZE_16 then
    raise ECnFloatSizeError.CreateFmt(SCnErrorExtendedSizeFmt, [SizeOf(Extended)]);

  SignNegative := (PCnQuadruple(@Value)^.W1 and (CN_SIGN_QUADRUPLE_MASK shr 16)) <> 0;
  Exponent := (PCnQuadruple(@Value)^.W1 and CN_EXPONENT_QUADRUPLE_MASK) - CN_EXPONENT_OFFSET_EXTENDED;

  // Extract 16 Bytes to Mantissas
  MantissaLo := PCnQuadruple(@Value)^.Lo;
  MantissaHi := TUInt64(PCnQuadruple(@Value)^.Hi0) or (TUInt64(PCnQuadruple(@Value)^.W0) shl 32) or (TUInt64(1) shl 48); // 高位再加个 1
end;

procedure CombineFloatSingle(SignNegative: Boolean; Exponent: Integer;
  Mantissa: Cardinal; var Value: Single);
var
  Frac: Cardinal;
  Shift: Integer;
begin
  // 零与指数无关
  if Mantissa = 0 then
  begin
    PCardinal(@Value)^ := 0;
    if SignNegative then
      PCardinal(@Value)^ := CN_SIGN_SINGLE_MASK;
    Exit;
  end;

  // 规格化形态的指数最低到 CN_SINGLE_MIN_NORMAL_EXPONENT - CN_SINGLE_SIGNIFICAND_BITLENGTH（-149），
  // 那时尾数右移 23 位正好是最小非规格化数。原先预检到 -127 就拒绝，-128 以下能精确表示的值也报错
  if (Exponent < CN_SINGLE_MIN_NORMAL_EXPONENT - CN_SINGLE_SIGNIFICAND_BITLENGTH) or
    (Exponent > CN_SINGLE_MAX_EXPONENT) then
    raise ECnFloatRangeError.CreateFmt(SCnErrorFloatExponentFmt, [Exponent]);

  // 尾数超宽：原先第 23 位是 1 时只取低 24 位，高位被静默丢掉，指数取最大值时也不报上溢
  if Mantissa >= Cardinal(1 shl (CN_SINGLE_SIGNIFICAND_BITLENGTH + 1)) then
    raise ECnFloatRangeError.CreateFmt(SCnErrorFloatExponentFmt, [Exponent]);

  if (Mantissa and Cardinal(1 shl CN_SINGLE_SIGNIFICAND_BITLENGTH)) = 0 then
  begin
    // 非规格化数：无隐含前导 1，整个有效数字就是小数部分，指数域为 0。
    // 这时真值只由有效数字决定，指数必须是最小规格化指数（原先不检查，传什么都被忽略）
    if Exponent <> CN_SINGLE_MIN_NORMAL_EXPONENT then
      raise ECnFloatRangeError.CreateFmt(SCnErrorFloatExponentFmt, [Exponent]);
    PCardinal(@Value)^ := Mantissa;
  end
  else if Exponent >= CN_SINGLE_MIN_NORMAL_EXPONENT then
  begin
    // 规格化数：去掉第 23 位的隐含前导 1 后作为小数域，指数域为 Exponent + 127
    PCardinal(@Value)^ := (Mantissa and CN_SIGNIFICAND_SINGLE_MASK)
      or (Cardinal(Exponent + CN_EXPONENT_OFFSET_SINGLE) shl 23);
  end
  else
  begin
    // 尾数呈规格化形态但指数低于最小规格化指数，真值落在非规格化区间：
    // 右移变成小数部分，不能整除说明无法精确表示
    Shift := CN_SINGLE_MIN_NORMAL_EXPONENT - Exponent;
    if Shift > CN_SINGLE_SIGNIFICAND_BITLENGTH then    // 原先是 >=，把正好移成最小非规格化数的也拒绝了
      raise ECnFloatRangeError.CreateFmt(SCnErrorFloatExponentFmt, [Exponent]);
    Frac := Mantissa shr Shift;
    if (Mantissa and ((Cardinal(1) shl Shift) - 1)) <> 0 then
      raise ECnFloatRangeError.CreateFmt(SCnErrorFloatExponentFmt, [Exponent]);
    if Frac > CN_SIGNIFICAND_SINGLE_MASK then
      raise ECnFloatRangeError.CreateFmt(SCnErrorFloatExponentFmt, [Exponent]);
    PCardinal(@Value)^ := Frac;
  end;

  if SignNegative then
    PCardinal(@Value)^ := PCardinal(@Value)^ or CN_SIGN_SINGLE_MASK
  else
    PCardinal(@Value)^ := PCardinal(@Value)^ and not CN_SIGN_SINGLE_MASK;
end;

procedure CombineFloatDouble(SignNegative: Boolean; Exponent: Integer;
  Mantissa: TUInt64; var Value: Double);
var
  Frac: TUInt64;
  Shift: Integer;
begin
  // 零与指数无关
  if Mantissa = 0 then
  begin
    PUInt64(@Value)^ := 0;
    if SignNegative then
    begin
{$IFDEF SUPPORT_UINT64}
      PUInt64(@Value)^ := TUInt64(CN_SIGN_DOUBLE_MASK);
{$ELSE}
      PUInt64(@Value)^ := CN_SIGN_DOUBLE_MASK;
{$ENDIF}
    end;
    Exit;
  end;

  // 规格化形态的指数最低到 CN_DOUBLE_MIN_NORMAL_EXPONENT - CN_DOUBLE_SIGNIFICAND_BITLENGTH（-1074），
  // 那时尾数右移 52 位正好是最小非规格化数。原先预检到 -1023 就拒绝，-1024 以下能精确表示的值也报错
  if (Exponent < CN_DOUBLE_MIN_NORMAL_EXPONENT - CN_DOUBLE_SIGNIFICAND_BITLENGTH) or
    (Exponent > CN_DOUBLE_MAX_EXPONENT) then
    raise ECnFloatRangeError.CreateFmt(SCnErrorFloatExponentFmt, [Exponent]);

  // 尾数超宽：原先第 52 位是 1 时只取低 53 位，高位被静默丢掉，指数取最大值时也不报上溢
  if Mantissa >= (TUInt64(1) shl (CN_DOUBLE_SIGNIFICAND_BITLENGTH + 1)) then
    raise ECnFloatRangeError.CreateFmt(SCnErrorFloatExponentFmt, [Exponent]);

  if (Mantissa and (TUInt64(1) shl CN_DOUBLE_SIGNIFICAND_BITLENGTH)) = 0 then
  begin
    // 非规格化数：无隐含前导 1，整个有效数字就是小数部分，指数域为 0。
    // 这时真值只由有效数字决定，指数必须是最小规格化指数（原先不检查，传什么都被忽略）
    if Exponent <> CN_DOUBLE_MIN_NORMAL_EXPONENT then
      raise ECnFloatRangeError.CreateFmt(SCnErrorFloatExponentFmt, [Exponent]);
    PUInt64(@Value)^ := Mantissa;
  end
  else if Exponent >= CN_DOUBLE_MIN_NORMAL_EXPONENT then
  begin
    // 规格化数：去掉第 52 位的隐含前导 1 后作为小数域，指数域为 Exponent + 1023
    PUInt64(@Value)^ := (Mantissa and CN_SIGNIFICAND_DOUBLE_MASK)
      or (TUInt64(Exponent + CN_EXPONENT_OFFSET_DOUBLE) shl 52);
  end
  else
  begin
    // 尾数呈规格化形态但指数低于最小规格化指数，真值落在非规格化区间：
    // 右移变成小数部分，不能整除说明无法精确表示
    Shift := CN_DOUBLE_MIN_NORMAL_EXPONENT - Exponent;
    if Shift > CN_DOUBLE_SIGNIFICAND_BITLENGTH then    // 原先是 >=，把正好移成最小非规格化数的也拒绝了
      raise ECnFloatRangeError.CreateFmt(SCnErrorFloatExponentFmt, [Exponent]);
    Frac := Mantissa shr Shift;
    if (Mantissa and ((TUInt64(1) shl Shift) - 1)) <> 0 then
      raise ECnFloatRangeError.CreateFmt(SCnErrorFloatExponentFmt, [Exponent]);
    if Frac > CN_SIGNIFICAND_DOUBLE_MASK then
      raise ECnFloatRangeError.CreateFmt(SCnErrorFloatExponentFmt, [Exponent]);
    PUInt64(@Value)^ := Frac;
  end;

  if SignNegative then
    PUInt64(@Value)^ := PUInt64(@Value)^ or CN_SIGN_DOUBLE_MASK
  else
    PUInt64(@Value)^ := PUInt64(@Value)^ and not CN_SIGN_DOUBLE_MASK;
end;

{$HINTS OFF}

// 把符号位、指数、有效数字写进一个 10 字节的扩展精度浮点数，约定与 CombineFloatSingle/Double 一致：
// 值 = (-1)^符号位 × 有效数字 × 2^(指数 - 63)，Combine(Extract(V)) 对全部有限值成立。
// 16 字节格式的填充部分由调用方清零。先检查后写，出错时 Dst 不变
procedure InternalCombineExtended10(SignNegative: Boolean; Exponent: Integer;
  Mantissa: TUInt64; Dst: PCnExtendedRec10);
var
  Shift: Integer;
begin
  // 零与指数无关
  if Mantissa = 0 then
  begin
    Dst^.Mantissa := 0;
    Dst^.ExpSign := 0;
    if SignNegative then
      Dst^.ExpSign := CN_SIGN_EXTENDED_MASK;
    Exit;
  end;

  // 规格化形态的指数最低到 CN_EXTENDED_MIN_NORMAL_EXPONENT - CN_EXTENDED_SIGNIFICAND_BITLENGTH（-16445），
  // 那时尾数右移 63 位正好是最小非规格化数。原先预检到 -16383 就拒绝，-16384 以下能精确表示的值也报错
  if (Exponent < CN_EXTENDED_MIN_NORMAL_EXPONENT - CN_EXTENDED_SIGNIFICAND_BITLENGTH) or
    (Exponent > CN_EXTENDED_MAX_EXPONENT) then
    raise ECnFloatRangeError.CreateFmt(SCnErrorFloatExponentFmt, [Exponent]);

  if (Mantissa and TUInt64($8000000000000000)) = 0 then
  begin
    // 非规格化数：尾数原样写入，指数域为 0。原先最高位为 0 时不检查，指数加 16383 后照写，
    // 得到的是整数位为 0 的非法编码（参与运算时成为 NaN 或引发无效操作异常）。按约定这时
    // 真值只由有效数字决定，指数必须是最小规格化指数
    if Exponent <> CN_EXTENDED_MIN_NORMAL_EXPONENT then
      raise ECnFloatRangeError.CreateFmt(SCnErrorFloatExponentFmt, [Exponent]);
    Exponent := 0;
  end
  else if Exponent >= CN_EXTENDED_MIN_NORMAL_EXPONENT then
    Inc(Exponent, CN_EXPONENT_OFFSET_EXTENDED)      // 规格化数
  else
  begin
    // 规格化形态但指数低于最小规格化指数：真值落在非规格化区间，右移之后写进指数域为 0 的格式，
    // 移出去的位必须都是 0。原先指数是 -16383 时直接把指数域写成 0，硬件按 -16382 解释，值翻了一倍
    Shift := CN_EXTENDED_MIN_NORMAL_EXPONENT - Exponent;
    if Shift >= 64 then
      raise ECnFloatRangeError.CreateFmt(SCnErrorFloatExponentFmt, [Exponent]);
    if (Mantissa and ((TUInt64(1) shl Shift) - 1)) <> 0 then
      raise ECnFloatRangeError.CreateFmt(SCnErrorFloatExponentFmt, [Exponent]);
    Mantissa := Mantissa shr Shift;
    Exponent := 0;
  end;

  Dst^.Mantissa := Mantissa;
  Dst^.ExpSign := Exponent and CN_EXPONENT_EXTENDED_MASK;
  if SignNegative then
    Dst^.ExpSign := Dst^.ExpSign or CN_SIGN_EXTENDED_MASK;
end;

procedure CombineFloatExtended(SignNegative: Boolean; Exponent: Integer;
  Mantissa: TUInt64; var Value: Extended);
var
  D: Double;
  R: TCnExtendedRec10;
begin
  if (SizeOf(Extended) = CN_EXTENDED_SIZE_10) or (SizeOf(Extended) = CN_EXTENDED_SIZE_16) then
  begin
    InternalCombineExtended10(SignNegative, Exponent, Mantissa, PCnExtendedRec10(@R));
    if SizeOf(Extended) = CN_EXTENDED_SIZE_16 then
      FillChar(Value, SizeOf(Extended), 0);         // 16 字节格式的填充部分清零
    PCnExtendedRec10(@Value)^ := R;
  end
  else if SizeOf(Extended) = CN_EXTENDED_SIZE_8 then
  begin
    CombineFloatDouble(SignNegative, Exponent, Mantissa, D);
    Value := D;
  end
  else
    raise ECnFloatSizeError.CreateFmt(SCnErrorExtendedSizeFmt, [SizeOf(Extended)]);
end;

procedure CombineFloatExtended(SignNegative: Boolean; Exponent: Integer;
  Mantissa: TUInt64; ValueAddr: Pointer; ExtendedSize: Integer);
var
  D: Double;
  R: TCnExtendedRec10;
begin
  if (ExtendedSize = CN_EXTENDED_SIZE_10) or (ExtendedSize = CN_EXTENDED_SIZE_16) then
  begin
    InternalCombineExtended10(SignNegative, Exponent, Mantissa, PCnExtendedRec10(@R));
    if ExtendedSize = CN_EXTENDED_SIZE_16 then
      FillChar(ValueAddr^, ExtendedSize, 0);        // 16 字节格式的填充部分清零
    PCnExtendedRec10(ValueAddr)^ := R;
  end
  else if ExtendedSize = CN_EXTENDED_SIZE_8 then
  begin
    CombineFloatDouble(SignNegative, Exponent, Mantissa, D);
    Move(D, ValueAddr^, SizeOf(Double));
  end
  else
    raise ECnFloatSizeError.CreateFmt(SCnErrorExtendedSizeFmt, [ExtendedSize]);
end;

{$HINTS ON}

procedure CombineFloatQuadruple(SignNegative: Boolean; Exponent: Integer;
  MantissaLo, MantissaHi: TUInt64; var Value: Extended);
begin
  if SizeOf(Extended) <> CN_EXTENDED_SIZE_16 then
    raise ECnFloatSizeError.CreateFmt(SCnErrorExtendedSizeFmt, [SizeOf(Extended)]);

  if (Exponent < CN_EXTENDED_MIN_EXPONENT) or (Exponent > CN_EXTENDED_MAX_EXPONENT) then
    raise ECnFloatRangeError.CreateFmt(SCnErrorFloatExponentFmt, [Exponent]);

  MantissaHi := MantissaHi and not (TUInt64(1) shl 48); // 去掉 112 位上的 1，如果有的话
  PCnQuadruple(@Value)^.Lo := MantissaLo;
  PCnQuadruple(@Value)^.Hi0 := Cardinal(MantissaHi and $FFFFFFFF);
  PCnQuadruple(@Value)^.Hi1 := (MantissaHi shr 32) and CN_SIGNIFICAND_QUADRUPLE_MASK;

  Inc(Exponent, CN_EXPONENT_OFFSET_EXTENDED);
  PCnQuadruple(@Value)^.W1 := Exponent and CN_EXPONENT_QUADRUPLE_MASK;
  if SignNegative then
    PCnQuadruple(@Value)^.Hi1 := PCnQuadruple(@Value)^.Hi1 or CN_SIGN_QUADRUPLE_MASK
  else
    PCnQuadruple(@Value)^.Hi1 := PCnQuadruple(@Value)^.Hi1 and not CN_SIGN_QUADRUPLE_MASK;
end;

// 将 UInt64 设为浮点数
function UFloat(U: TUInt64): Extended;
var
  L, H: Cardinal;
begin
  // 不直接写 Result := U：各编译器的 UInt64 转浮点结果不一致，老 Delphi 有缺陷，
  // FPC 在 x86_64 上对 2^63 以上的值是截断而不是舍入。高 32 位、低 32 位分开算，
  // 每一步都不丢位，最后一步才舍入一次
  H := Int64Rec(U).Hi;
  L := Int64Rec(U).Lo;
  Result := Int64(H) * Int64(CN_MAX_UINT16 + 1); // 拆开两步乘
  Result := Result * (CN_MAX_UINT16 + 1);
  Result := Result + L;
end;

function UInt64ToSingle(U: TUInt64): Single;
begin
  Result := UFloat(U);
end;

function UInt64ToDouble(U: TUInt64): Double;
begin
  Result := UFloat(U);
end;

function UInt64ToExtended(U: TUInt64): Extended;
begin
  Result := UFloat(U);
end;

// 普通 Trunc 浮点数最大只能返回 Int64，本函数返回最大 UInt64
function UTrunc(F: Extended): TUInt64;
var
  T, L: Integer;
  SignNeg: Boolean;
  Exponent: Integer;
  Mantissa: TUInt64;
begin
  // 得到真实指数与 1 开头的有效数字（小数点在 1 后）
  ExtractFloatExtended(F, SignNeg, Exponent, Mantissa);
  if SignNeg and (Mantissa <> 0) then
    raise ERangeError.Create(SRangeError); // 有效负数不支持

  if (Mantissa = 0) and SignNeg then       // 如果是负 0 则变成正 0
    SignNeg := False;

  if SizeOf(Extended) = CN_EXTENDED_SIZE_8 then
    L := CN_DOUBLE_SIGNIFICAND_BITLENGTH
  else
    L := CN_EXTENDED_SIGNIFICAND_BITLENGTH;

  // 真实值等于 Mantissa 乘以 2 的 Exponent - L 次方，Mantissa 共 L + 1 位有效数字。
  // 指数小于 0 时真实值小于 1，截断为 0，注意此时右移量会达到 L 以上，不能真的去移位
  if Exponent < 0 then
  begin
    Result := 0;
    Exit;
  end;

  if Exponent < L then
  begin
    // 小数点往左移 T 位，丢掉小数部分即得整数部分，T 在 0 到 L 之间，不会达到 64
    T := L - Exponent;
    Result := Mantissa shr T;
  end
  else
  begin
    // 小数点往右移，也就是要左移。8 字节 Extended 时指数最大 1023，远大于 L 的 52，必须支持
    T := Exponent - L;                     // 左移位数，可能为 0
    if T = 0 then
    begin
      Result := Mantissa;
      Exit;
    end;

    if T >= 64 then
      raise ERangeError.Create(SRangeError); // Exponent 太大

    // 左移前先检查最高 T 位，不为 0 说明结果放不进 UInt64
    if (Mantissa shr (64 - T)) <> 0 then
      raise ERangeError.Create(SRangeError); // Exponent 太大

    Result := Mantissa shl T;
  end;
end;

function SingleToUInt64(F: Single): TUInt64;
begin
  Result := UTrunc(F);
end;

function DoubleToUInt64(F: Double): TUInt64;
begin
  Result := UTrunc(F);
end;

function ExtendedToUInt64(F: Extended): TUInt64;
begin
  Result := UTrunc(F);
end;

function SingleInfinity(Negative: Boolean = False): Single;
begin
  PCardinal(@Result)^ := CN_EXPONENT_SINGLE_MASK; // 指数域全 1、尾数域全 0
  if Negative then
    PCardinal(@Result)^ := PCardinal(@Result)^ or CN_SIGN_SINGLE_MASK;
end;

function DoubleInfinity(Negative: Boolean = False): Double;
begin
  PUInt64(@Result)^ := CN_EXPONENT_DOUBLE_MASK; // 指数域全 1、尾数域全 0
  if Negative then
    PUInt64(@Result)^ := PUInt64(@Result)^ or CN_SIGN_DOUBLE_MASK;
end;

{$HINTS OFF}
{$WARNINGS OFF}

function ExtendedInfinity(Negative: Boolean = False): Extended;
var
  P: PCnExtendedRec10;
begin
  if SizeOf(Extended) = CN_EXTENDED_SIZE_8 then
  begin
    // Win64 与 ARM 平台上 Extended 实为 8 字节 Double
    PDouble(@Result)^ := DoubleInfinity(Negative);
  end
  else
  begin
    if SizeOf(Extended) = CN_EXTENDED_SIZE_16 then
      FillChar(Result, SizeOf(Extended), 0);  // 16 字节格式的低 6 字节是填充，必须先清零

    P := PCnExtendedRec10(@Result);
    P.Mantissa := TUInt64($8000000000000000); // 尾数最高位是显式整数位，x87 的无穷大要求它是 1
    P.ExpSign := CN_EXPONENT_EXTENDED_MASK;   // 指数域全 1
    if Negative then
      P.ExpSign := P.ExpSign or CN_SIGN_EXTENDED_MASK;
  end;
end;

function SingleNan: Single;
begin
  PCardinal(@Result)^ := CN_EXPONENT_SINGLE_MASK or CN_SINGLE_NAN_QUIET_MASK;
end;

function DoubleNan: Double;
begin
  PUInt64(@Result)^ := CN_EXPONENT_DOUBLE_MASK or CN_DOUBLE_NAN_QUIET_MASK;
end;

function ExtendedNan: Extended;
var
  P: PCnExtendedRec10;
begin
  if SizeOf(Extended) = CN_EXTENDED_SIZE_8 then
    PDouble(@Result)^ := DoubleNan
  else
  begin
    if SizeOf(Extended) = CN_EXTENDED_SIZE_16 then
      FillChar(Result, SizeOf(Extended), 0);

    P := PCnExtendedRec10(@Result);
    P.Mantissa := TUInt64($8000000000000000); // 显式整数位
    P.Mantissa := P.Mantissa or CN_EXTENDED_NAN_QUIET_MASK;
    P.ExpSign := CN_EXPONENT_EXTENDED_MASK;
  end;
end;

{$WARNINGS ON}
{$HINTS ON}

function SingleIsInfinite(AValue: Single): Boolean;
begin
  Result := ((PCardinal(@AValue)^ and $7F800000) = $7F800000) and
            ((PCardinal(@AValue)^ and $007FFFFF) = $00000000);
end;

function DoubleIsInfinite(AValue: Double): Boolean;
begin
  Result := ((PUInt64(@AValue)^ and $7FF0000000000000) = $7FF0000000000000) and
            ((PUInt64(@AValue)^ and $000FFFFFFFFFFFFF) = $0000000000000000);
end;

function ExtendedIsInfinite(AValue: Extended): Boolean;
begin
  if (SizeOf(Extended) = CN_EXTENDED_SIZE_10) or (SizeOf(Extended) = CN_EXTENDED_SIZE_16) then
    Result := ((PCnExtendedRec10(@AValue)^.ExpSign and $7FFF) = $7FFF) and
              ((PCnExtendedRec10(@AValue)^.Mantissa) = TUInt64($8000000000000000))
  else if SizeOf(Extended) = CN_EXTENDED_SIZE_8 then
    Result := DoubleIsInfinite(AValue)
  else
    raise ECnFloatSizeError.CreateFmt(SCnErrorExtendedSizeFmt, [SizeOf(Extended)]);
end;

function SingleIsNan(AValue: Single): Boolean;
begin
  Result := ((PCardinal(@AValue)^ and $7F800000)  = $7F800000) and
            ((PCardinal(@AValue)^ and $007FFFFF) <> $00000000);
end;

function DoubleIsNan(AValue: Double): Boolean;
begin
  Result := ((PUInt64(@AValue)^ and $7FF0000000000000)  = $7FF0000000000000) and
            ((PUInt64(@AValue)^ and $000FFFFFFFFFFFFF) <> $0000000000000000);
end;

function ExtendedIsNan(AValue: Extended): Boolean;
begin
  if (SizeOf(Extended) = CN_EXTENDED_SIZE_10) or (SizeOf(Extended) = CN_EXTENDED_SIZE_16) then
    Result := ((PCnExtendedRec10(@AValue)^.ExpSign and $7FFF)  = $7FFF) and
              ((PCnExtendedRec10(@AValue)^.Mantissa and $7FFFFFFFFFFFFFFF) <> 0)
  else if SizeOf(Extended) = CN_EXTENDED_SIZE_8 then
    Result := DoubleIsNan(AValue)
  else
    raise ECnFloatSizeError.CreateFmt(SCnErrorExtendedSizeFmt, [SizeOf(Extended)]);
end;

function ExtendedToStr(AValue: Extended): string;
var
  Buffer: array[0..63] of Char;
  I, L: Integer;
  LDecimalSeparator: Char;
begin
  L := FloatToText(Buffer, AValue, {$IFNDEF FPC} fvExtended, {$ENDIF}
    ffGeneral, 18, 0); // 内部限制了最大 18
  SetString(Result, Buffer, L);

  // FloatToText 在 Delphi 5/6/7 和 FPC 中均可能使用当前区域设置的
  // DecimalSeparator。这里仅规范化返回文本，不修改全局设置，避免影响其他线程。
{$IFDEF FPC}
  // FPC 3.2.2 下 DefaultFormatSettings 和 FormatSettings 是同一块内存，FloatToText 用的就是
  // 这里的设置。将来的版本如果两者不再是同一份数据，这里要改成读当前线程的设置
  LDecimalSeparator := DefaultFormatSettings.DecimalSeparator;
{$ELSE}
  {$IFDEF SUPPORT_GLOBAL_FORMAT_SETTINGS}
  LDecimalSeparator := FormatSettings.DecimalSeparator;
  {$ELSE}
  LDecimalSeparator := DecimalSeparator;
  {$ENDIF}
{$ENDIF}
  if LDecimalSeparator <> '.' then
    for I := 1 to Length(Result) do
      if Result[I] = LDecimalSeparator then
        Result[I] := '.';
end;

// 按不变规则检查十进制浮点文本的语法：可选的正负号、至少一位数字、可选的小数点和小数部分
// （"1."、".5" 都可以）、可选的指数（e 或 E，可带正负号，至少一位数字）。不允许空白和别的字符。
// 语法合法时返回 True，并给出：
//   Neg     - 是否带负号
//   DecExp  - 最高位数字的十进制指数，|值| 在 10^DecExp 到 10^(DecExp + 1) 之间
//   Digits  - 前 25 位有效数字，不足 25 位补 0；全是 0 时是空串
function InternalParseFloatText(const S: string; out Neg: Boolean;
  out DecExp: Integer; out Digits: string): Boolean;
var
  I, L, IntDigits, Lead, N, ExpVal: Integer;
  HasDigit, ExpNeg: Boolean;

  procedure AddDigit(C: Char);
  begin
    // 开头的 0 不是有效数字，只记个数
    if (N = 0) and (C = '0') then
      Inc(Lead)
    else if N < 25 then
    begin
      Digits := Digits + C;
      Inc(N);
    end;
  end;

begin
  Result := False;
  Neg := False;
  DecExp := 0;
  Digits := '';
  Lead := 0;
  N := 0;
  L := Length(S);
  I := 1;
  if (I <= L) and ((S[I] = '+') or (S[I] = '-')) then
  begin
    Neg := S[I] = '-';
    Inc(I);
  end;

  // 整数部分和小数部分
  IntDigits := 0;
  HasDigit := False;
  while (I <= L) and (S[I] >= '0') and (S[I] <= '9') do
  begin
    AddDigit(S[I]);
    Inc(I);
    Inc(IntDigits);
    HasDigit := True;
  end;
  if (I <= L) and (S[I] = '.') then
  begin
    Inc(I);
    while (I <= L) and (S[I] >= '0') and (S[I] <= '9') do
    begin
      AddDigit(S[I]);
      Inc(I);
      HasDigit := True;
    end;
  end;
  if not HasDigit then
    Exit;

  // 指数
  ExpVal := 0;
  if (I <= L) and ((S[I] = 'e') or (S[I] = 'E')) then
  begin
    Inc(I);
    ExpNeg := False;
    if (I <= L) and ((S[I] = '+') or (S[I] = '-')) then
    begin
      ExpNeg := S[I] = '-';
      Inc(I);
    end;
    if (I > L) or (S[I] < '0') or (S[I] > '9') then
      Exit;
    while (I <= L) and (S[I] >= '0') and (S[I] <= '9') do
    begin
      if ExpVal < 1000000 then             // 指数很大时只分得出量级，夹住即可
        ExpVal := ExpVal * 10 + (Ord(S[I]) - Ord('0'));
      Inc(I);
    end;
    if ExpNeg then
      ExpVal := -ExpVal;
  end;
  if I <= L then
    Exit;                                  // 还有没消费的字符

  if N > 0 then
  begin
    DecExp := IntDigits - Lead + ExpVal - 1;
    while N < 25 do
    begin
      Digits := Digits + '0';
      Inc(N);
    end;
  end;
  Result := True;
end;

function StrToExtended(const S: string): Extended;
var
  MaxDecExp, MinDecExp, DecExp, E: Integer;
  Neg: Boolean;
  Digits, MaxDigits, T: string;
begin
  // 原先只调 Val、看它返回的错误位置，格式检查全靠编译器的 RTL：FPC 下 "."、"e5" 都能通过并得到 0，
  // "1e+" 得到 1；溢出的串更乱，有的返回 0，有的返回无穷大，有的给乱值。现在转换之前自己检查语法
  if not InternalParseFloatText(S, Neg, DecExp, Digits) then
  begin
    // 不是数：再看是不是 NaN、Inf，对应 ExtendedToStr 的输出，不分大小写，可以带正负号
    T := UpperCase(S);
    Neg := False;
    if (Length(T) > 1) and ((T[1] = '+') or (T[1] = '-')) then
    begin
      Neg := T[1] = '-';
      Delete(T, 1, 1);
    end;
    if T = 'NAN' then
      Result := ExtendedNan
    else if T = 'INF' then
      Result := ExtendedInfinity(Neg)
    else
      raise ECnFloatFormatError.Create(SCnErrorExtendedInvalidFormat);
    if Neg and (T = 'NAN') then
      Result := -Result;
    Exit;
  end;

  if SizeOf(Extended) = CN_EXTENDED_SIZE_8 then
  begin
    MaxDecExp := CN_DOUBLE_MAX_DECIMAL_EXPONENT;
    MinDecExp := CN_DOUBLE_MIN_DECIMAL_EXPONENT;
    MaxDigits := SCN_DOUBLE_OVERFLOW_DIGITS;
  end
  else
  begin
    MaxDecExp := CN_EXTENDED_MAX_DECIMAL_EXPONENT;
    MinDecExp := CN_EXTENDED_MIN_DECIMAL_EXPONENT;
    MaxDigits := SCN_EXTENDED_OVERFLOW_DIGITS;
  end;

  if Digits = '' then
    Result := 0                                  // 全是 0
  else
  begin
    // 上溢：Val 对超出范围的串行为不一致，所以先按数量级挡住。量级落在最高一档
    // （10^MaxDecExp 到 10^(MaxDecExp + 1)）时，拿前 25 位有效数字和判定线比
    if (DecExp > MaxDecExp) or ((DecExp = MaxDecExp) and (Digits >= MaxDigits)) then
      raise ECnFloatRangeError.Create(SCnErrorExtendedOutOfRange);

    // 连最小非规格化数的一半都不到的，结果是零；其余的交给 Val，它自己会处理正负号
    if DecExp >= MinDecExp then
    begin
      Val(S, Result, E);
      if E <> 0 then
        raise ECnFloatFormatError.Create(SCnErrorExtendedInvalidFormat);
      if ExtendedIsInfinite(Result) or ExtendedIsNan(Result) then
        raise ECnFloatRangeError.Create(SCnErrorExtendedOutOfRange);
      Exit;
    end;
    Result := 0;
  end;
  if Neg then
    Result := -Result;                           // 带符号零
end;

end.
