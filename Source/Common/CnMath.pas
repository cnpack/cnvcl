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

unit CnMath;
{* |<PRE>
================================================================================
* 软件名称：开发包基础库
* 单元名称：数学计算的算法单元
* 单元作者：CnPack 开发组
* 备    注：本单元实现了一些数学函数，少部分目的在于脱离 Math 库，运行效率较官方实现可能略低。
*           另一方面补充一些 Math 库中未实现的内容。
* 开发平台：Win 7 + Delphi 5.0
* 兼容测试：暂未进行
* 本 地 化：该单元无需本地化处理
* 修改记录：2026.11.07 V1.4
*               BigDecimalArcSin/ArcCos/ArcTan 末结果统一舍入到 Precision；
*               ArcSin/ArcCos 在 |x|>0.5 时改用半角公式，消除近 ±1 的精度损失
*               BigDecimalSin/Cos 的 π 精度改为按 |Num| 的整数位数动态追加，
*               修复大参数范围规约时 π 位数不足导致的静默错误；不新增过大参数异常
*               修复 FloatToHex 处理 NaN 和无穷大时整数部分循环无法终止的问题：
*               Int(±Inf)=±Inf、Int(NaN)=NaN 使 A 不再变化，现改为抛出 ERangeError
*           2026.10.20 V1.3
*               NormalizeAngle 减掉 2π·k 时 k 由 CnFloor 的 Int64 结果提供，
*               但 2π 与乘积的舍入误差仍约为 |Angle| 的一个 ulp，角度一大便会
*               淹没余数。现按机器精度推算出浮点快速路径的角度上限，超过后自动
*               改用 BigDecimalReduceToTwoPi 高精度取模，使结果精确到 Extended
*               满精度；角度绝对值超过 CN_NORMALIZE_ANGLE_MAX 时抛异常
*           2026.10.17 V1.2
*               修复 FloatSqrt/FloatLogN 输入 +Inf/NaN 时的死循环与未处理 EInvalidOp 问题：
*               +Inf 按 IEEE 754 语义返回 +Inf，NaN 抛范围异常；Int64Sqrt/FloatSqrt
*               牛顿迭代补 CN_SQRT_MAX_ITERATIONS 上限
*               修复 BigDecimalSin/Cos 范围规约循环减法迭代次数与 |X| 成正比导致大参数挂死的问题，
*               改为 BigDecimalReduceToTwoPi 二倍序列贪心相减，O(log(X/2π)) 精确归约
*           2026.01.21 V1.1
*               加入高精度正弦余弦等的计算
*           2021.12.08 V1.0
*               创建单元
================================================================================
|</PRE>}

interface

{$I CnPack.inc}

uses
  SysUtils, Classes, CnNative, CnBigDecimal, CnComplex;

const
  CN_PI = 3.1415926535897932384626;
  {* 圆周率的浮点值}

  CN_LN_2 = 0.69314718055994530941723;
  {* 2 的自然对数的浮点值}

  CN_FLOAT_DEFAULT_DIGIT = 10;
  {* 默认的浮点运算位数}

  CN_NORMALIZE_ANGLE_GAP = 0.000000001;
  {* NormalizeAngle 归一化结果可容忍的绝对误差，单位弧度。角度绝对值大到使浮点
     直接相减的抵消误差超过该值时，自动改用 BigDecimal 高精度规约}

  CN_NORMALIZE_ANGLE_MAX = 1E300;
  {* NormalizeAngle 可处理的角度绝对值上限，超过则抛异常，避免为天文数字构造
     超大位数的 π 与超大规约序列}

type
  ECnMathException = class(Exception);
  {* 数学计算相关异常}

function CnAbs(F: Extended): Extended; {$IFDEF SUPPORT_INLINE} inline; {$ENDIF}
{* 计算浮点数的绝对值。

   参数：
     F: Extended                          - 待计算的浮点数

   返回值：Extended                       - 返回的绝对值
}

function CnFloor(F: Extended): Int64; {$IFDEF SUPPORT_INLINE} inline; {$ENDIF}
{* 浮点数向数轴负方向取整。

   参数：
     F: Extended                          - 待取整的浮点数

   返回值：Integer                        - 返回的取整值
}

function CnCeil(F: Extended): Int64; {$IFDEF SUPPORT_INLINE} inline; {$ENDIF}
{* 浮点数向数轴正方向取整。

   参数：
     F: Extended                          - 待取整的浮点数

   返回值：Integer                        - 返回的取整值
}

function CnIntPower(X: Extended; I: Integer): Extended;
{* 浮点数求整数次幂。

   参数：
     Base: Extended                       - 待求幂的底数
     I: Integer                           - 幂指数

   返回值：Extended                       - 返回的幂值
}

function CnPower(Base, Exponent: Extended): Extended;
{* 浮点数求幂。

   参数：
     Base: Extended                       - 待求幂的底数
     Exponent: Extended                   - 幂指数

   返回值：Extended                       - 返回的幂值
}

{
  计算连分数：
                  A1
  B0 +  ----------------------
                     A2
        B1 + -----------------
                       A3
             B2 + ------------
                            An
                  B3 + ... ---
                            Bn
}
function Int64ContinuedFraction(A, B: TInt64s): Extended;
{* 计算连分数的值。连分数表示形式如下，注意 A B 要求长度一致，且 A[0] 的值会被忽略。
   A 和 B 必须是相同大小的数组，实际使用的分子为 A[1] 到尾，分母为 B0 到尾巴。
   如果数组长度为 0，函数返回 0，如果数组长度为 1，函数返回 B[0]
   数组长度至少为 2 才会进行连分数计算。

                  A1
   B0 + ----------------------
                     A2
        B1 + -----------------
                       A3
             B2 + ------------
                            An
                  B3 + ... ---
                            Bn

   参数：
     A: TInt64s                           - 分子数组，A[0] 被忽略，A[1] 对应 A1，A[n] 对应 An
     B: TInt64s                           - 分母数组，B[0] 对应 B0，B[1] 对应 B1，...，B[n] 对应 Bn

   返回值：Extended                       - 返回连分数值
}

function Int64Sqrt(N: Int64): Extended;
{* 计算 Int64 的平方根，使用牛顿迭代 Xn+1 = (Xn + N/Xn)/2

   参数：
     N: Int64                             - 待计算平方根的整数

   返回值：Extended                       - 返回平方根
}

function FloatSqrt(F: Extended): Extended;
{* 计算扩展精度浮点数的平方根，使用牛顿迭代 Xn+1 = (Xn + N/Xn)/2
   正无穷大得正无穷大，NaN 、负数（含负无穷大）抛异常。

   参数：
     F: Extended                          - 待计算平方根的浮点数

   返回值：Extended                       - 返回平方根
}

function Int64LogN(N: Int64): Extended;
{* 计算 Int64 的自然对数，使用反双曲函数展开。

   参数：
     N: Int64                             - 待计算自然对数的整数

   返回值：Extended                       - 返回自然对数
}

function FloatLogN(F: Extended): Extended;
{* 计算扩展精度浮点数的自然对数，使用反双曲函数展开。
   正无穷大得正无穷大，NaN、0 及负数（含负无穷大）抛异常。

   参数：
     F: Extended                          - 待计算自然对数的浮点数

   返回值：Extended                       - 返回自然对数
}

function Int64Log10(N: Int64): Extended;
{* 计算 Int64 的常用对数，直接使用自然对数换算。

   参数：
     N: Int64                             - 待计算常用对数的整数

   返回值：Extended                       - 返回常用对数
}

function FloatLog10(F: Extended): Extended;
{* 计算扩展精度浮点数的常用对数，直接使用自然对数换算。

   参数：
     F: Extended                          - 待计算常用对数的浮点数

   返回值：Extended                       - 返回常用对数
}

function Int64Log2(N: Int64): Extended;
{* 计算 Int64 的 2 为底的对数，直接使用自然对数换算。

   参数：
     N: Int64                             - 待计算的 2 为底的对数的整数

   返回值：Extended                       - 返回 2 为底的对数
}

function FloatLog2(F: Extended): Extended;
{* 计算扩展精度浮点数的 2 为底的对数，直接使用自然对数换算。

   参数：
     F: Extended                          - 待计算的 2 为底的对数的浮点数

   返回值：Extended                       - 返回 2 为底的对数
}

function FloatGaussLegendrePi(RoundCount: Integer = 3): string;
{* 扩展精度范围内用高斯勒让德公式计算 Pi，3 轮便已抵达扩展精度极限。

   参数：
     RoundCount: Integer                  - 计算轮数

   返回值：string                         - 返回的 Pi 值字符串
}

function GaussLegendrePi(RoundCount: Integer = 8): string; overload;
{* 大浮点数用高斯勒让德公式计算 Pi，8 次迭代精度就到了 100 多位，12 轮耗时 5 秒。

   参数：
     RoundCount: Integer                  - 计算轮数

   返回值：string                         - 返回的 Pi 值字符串
}

function GaussLegendrePi(Res: TCnBigDecimal; RoundCount: Integer = 8): Boolean; overload;
{* 大浮点数用高斯勒让德公式计算 Pi，8 次迭代精度就到了 100 多位，12 轮耗时 5 秒。

   参数：
     Res: TCnBigDecimal                   - 返回的 Pi 值
     RoundCount: Integer                  - 计算轮数

   返回值：Boolean                        - 返回计算是否成功
}

function XavierGourdonEuler(BlockSize: Integer = 1000): string;
{* 用 Xavier Gourdon 法计算欧拉常数 e 的值，参数为计算轮数。

   参数：
     BlockSize: Integer                   - 计算轮数

   返回值：string                         - 返回的 e 值字符串
}

function FloatAlmostZero(F: Extended; AbsGap: Extended = 0.0): Boolean; {$IFDEF SUPPORT_INLINE} inline; {$ENDIF}
{* 判断一浮点数是否离 0 足够近。

   参数：
     F: Extended                          - 待判断的浮点数
     AbsGap: Extended                     - 近的距离，默认传 0.0，内部使用极小常量判断

   返回值：Boolean                        - 是否离 0 足够近
}

function FloatEqual(A: Extended; B: Extended; AbsGap: Extended = 0.0): Boolean; {$IFDEF SUPPORT_INLINE} inline; {$ENDIF}
{* 封装的两个浮点数是否相等的判断。

   参数：
     A: Extended                          - 待判断的浮点数一
     B: Extended                          - 待判断的浮点数二
     AbsGap: Extended                     - 相等的距离，默认传 0.0，内部使用极小常量判断

   返回值：Boolean                        - 返回是否近似相等
}

function NormalizeAngle(Angle: Extended): Extended;
{* 将角度变至 [0, 2π) 范围内，也即归一化。
   注意：角度绝对值不超过内部推算的浮点上限（80 位 Extended 下约 4.6E9，Extended
   等同 Double 的平台下约 2.3E6）时走快速的浮点相减，超过后浮点相减的抵消误差
   会大于 CN_NORMALIZE_ANGLE_GAP，自动改用 BigDecimal 高精度取模，使结果仍然
   精确到 Extended 的满精度。角度绝对值超过 CN_NORMALIZE_ANGLE_MAX 时抛异常。

   参数：
     Angle: Extended                      - 待归一化的角度值

   返回值：Extended                       - 返回归一化后的角度
}

function FloatToHex(Value: Extended; MaxDigit: Integer = CN_FLOAT_DEFAULT_DIGIT): string;
{* 浮点数转换为十六进制字符串，包括整数部分与小数部分，MaxDigit 指明除不尽时最多保留小数点后多少位。
   注意：NaN 和正负无穷大无法用十六进制表示，遇到时抛出 ERangeError 异常。

   参数：
     Value: Extended                      - 待转换的浮点数
     MaxDigit: Integer                    - 指明除不尽时最多保留小数点后多少位

   返回值：string                         - 返回表示该浮点数的十六进制字符串
}

function HexToFloat(const Hex: string): Extended;
{* 十六进制字符串转换成浮点数，支持带小数点的小数。

   参数：
     const Hex: string                    - 待转换的十六进制字符串，支持带小数点

   返回值：Extended                       - 返回的浮点数
}

function CnIntAbs(N: Integer): Integer;
{* 计算整数的绝对值。
   注意：N 为 Low(Integer) 时无法在 Integer 内表示其绝对值，抛出 ERangeError 异常。

   参数：
     N: Integer                           - 待计算绝对值的整数

   返回值：Integer                        - 返回绝对值
}

function CnInt64Abs(N: Int64): Int64;
{* 计算 Int64 的绝对值。
   注意：N 为 Low(Int64) 时无法在 Integer 内表示其绝对值，抛出 ERangeError 异常。

   参数：
     N: Int64                             - 待计算绝对值的整数

   返回值：Integer                        - 返回绝对值
}

function CnInt64IsPerfectSquare(N: Int64): Boolean;
{* 判断整数 N 是否是完全平方数，也就是是否是某整数的平方。

   参数：
     N: Int64                             - 待判断的 64 位有符号整数

   返回值：Boolean                        - 返回是否完全平方数
}

function CnInt64IsPerfectPower(N: Int64): Boolean;
{* 判断整数 N 是否是完全幂，也就是是否是某整数的整数次幂，要求 N >= 0。

   参数：
     N: Int64                             - 待判断的 64 位有符号整数

   返回值：Boolean                        - 返回是否完全幂
}

function FastInverseSqrt(X: Single): Single;
{* 快速计算开根号的倒数。

   参数：
     X: Single                            - 待计算的单精度浮点数

   返回值：Single                         - 返回计算结果
}

function FastSqrt(N: Cardinal): Cardinal;
{* 逐位确定法快速计算整数的平方根的整数部分。

   参数：
     N: Cardinal                          - 待计算的整数

   返回值：Cardinal                       - 返回平方根的整数部分
}

function FastSqrt64(N: Int64): Int64;
{* 逐位确定法快速计算整数的平方根的整数部分。

   参数：
     N: Int64                             - 待计算的整数

   返回值：Int64                          - 返回平方根的整数部分
}

function BigDecimalEulerExp(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer = 0): Boolean;
{* 用大浮点数计算 e 的 Num 次方，精度由 Precision 控制。

   参数：
     Res: TCnBigDecimal                   - 容纳返回的计算结果
     Num: TCnBigDecimal                   - 指数
     Precision: Integer                   - 精度，也即小数点后的位数，如传 0 则使用默认设置

   返回值：Boolean                        - 返回计算是否成功
}

function BigDecimalLn(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer = 0): Boolean;
{* 用大浮点数计算 Num 的自然对数，精度由 Precision 控制。

   参数：
     Res: TCnBigDecimal                   - 容纳返回的计算结果
     Num: TCnBigDecimal                   - 底数
     Precision: Integer                   - 精度，也即小数点后的位数，如传 0 则使用默认设置

   返回值：Boolean                        - 返回计算是否成功
}

function BigDecimalSin(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer = 0): Boolean;
{* 用大浮点数计算 Num 弧度的正弦值，精度由 Precision 控制。
   内部会按 |Num| 的整数位数自动提高 π 的计算精度，大参数不会因 π 位数
   不足而静默失真。

   参数：
     Res: TCnBigDecimal                   - 容纳返回的计算结果
     Num: TCnBigDecimal                   - 弧度数
     Precision: Integer                   - 精度，也即小数点后的位数，如传 0 则使用默认设置

   返回值：Boolean                        - 返回计算是否成功
}

function BigDecimalCos(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer = 0): Boolean;
{* 用大浮点数计算 Num 弧度的余弦值，精度由 Precision 控制。
   内部会按 |Num| 的整数位数自动提高 π 的计算精度，大参数不会因 π 位数
   不足而静默失真。

   参数：
     Res: TCnBigDecimal                   - 容纳返回的计算结果
     Num: TCnBigDecimal                   - 弧度数
     Precision: Integer                   - 精度，也即小数点后的位数，如传 0 则使用默认设置

   返回值：Boolean                        - 返回计算是否成功
}

function BigDecimalArcSin(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer = 0): Boolean;
{* 用大浮点数计算 Num 的反正弦值，精度由 Precision 控制。
   结果会舍入到 Precision 位小数；|Num| 接近 1 时采用半角公式，
   避免 1 - Num^2 的有效数字损失。

   参数：
     Res: TCnBigDecimal                   - 容纳返回的计算结果
     Num: TCnBigDecimal                   - 正弦值，定义域 [-1, 1]
     Precision: Integer                   - 精度，也即小数点后的位数，如传 0 则使用默认设置

   返回值：Boolean                        - 返回计算是否成功
}

function BigDecimalArcCos(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer = 0): Boolean;
{* 用大浮点数计算 Num 的反余弦值，精度由 Precision 控制。
   结果会舍入到 Precision 位小数；|Num| 接近 1 时采用半角公式，
   避免 π/2 - ArcSin(Num) 的灾难性抵消。

   参数：
     Res: TCnBigDecimal                   - 容纳返回的计算结果
     Num: TCnBigDecimal                   - 余弦值，定义域 [-1, 1]
     Precision: Integer                   - 精度，也即小数点后的位数，如传 0 则使用默认设置

   返回值：Boolean                        - 返回计算是否成功
}

function BigDecimalArcTan(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer = 0): Boolean;
{* 用大浮点数计算 Num 的反正切值，精度由 Precision 控制，也即结果会舍入到 Precision 位小数。

   参数：
     Res: TCnBigDecimal                   - 容纳返回的计算结果
     Num: TCnBigDecimal                   - 弧度数
     Precision: Integer                   - 精度，也即小数点后的位数，如传 0 则使用默认设置

   返回值：Boolean                        - 返回计算是否成功
}

function BigDecimalHyperbolicSin(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer = 0): Boolean;
{* 用大浮点数计算 Num 的双曲正弦值，精度由 Precision 控制。

   参数：
     Res: TCnBigDecimal                   - 容纳返回的计算结果
     Num: TCnBigDecimal                   - 弧度数
     Precision: Integer                   - 精度，也即小数点后的位数，如传 0 则使用默认设置

   返回值：Boolean                        - 返回计算是否成功
}

function BigDecimalHyperbolicCos(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer = 0): Boolean;
{* 用大浮点数计算 Num 的双曲余弦值，精度由 Precision 控制。

   参数：
     Res: TCnBigDecimal                   - 容纳返回的计算结果
     Num: TCnBigDecimal                   - 弧度数
     Precision: Integer                   - 精度，也即小数点后的位数，如传 0 则使用默认设置

   返回值：Boolean                        - 返回计算是否成功
}

function BigComplexDecimalEulerExp(Res, Num: TCnBigComplexDecimal;
  Precision: Integer = 0): Boolean;
{* 用大浮点复数计算 e 的 Num 复数次方，实部和虚部的精度由 Precision 控制。

   参数：
     Res: TCnBigComplexDecimal            - 容纳返回的计算结果
     Num: TCnBigComplexDecimal            - 指数
     Precision: Integer                   - 精度，也即小数点后的位数，如传 0 则使用默认设置

   返回值：Boolean                        - 返回计算是否成功
}

function BigComplexDecimalLn(Res, Num: TCnBigComplexDecimal;
  Precision: Integer = 0): Boolean;
{* 用大浮点复数计算 Num 的自然对数，实部和虚部的精度由 Precision 控制。

   参数：
     Res: TCnBigComplexDecimal            - 容纳返回的计算结果
     Num: TCnBigComplexDecimal            - 指数
     Precision: Integer                   - 精度，也即小数点后的位数，如传 0 则使用默认设置

   返回值：Boolean                        - 返回计算是否成功
}

function BigComplexDecimalSin(Res, Num: TCnBigComplexDecimal;
  Precision: Integer = 0): Boolean;
{* 用大浮点复数计算 Num 的复数正弦值，精度由 Precision 控制。

   参数：
     Res: TCnBigComplexDecimal            - 容纳返回的计算结果
     Num: TCnBigComplexDecimal            - 弧度数
     Precision: Integer                   - 精度，也即小数点后的位数，如传 0 则使用默认设置

   返回值：Boolean                        - 返回计算是否成功
}

function BigComplexDecimalCos(Res, Num: TCnBigComplexDecimal;
  Precision: Integer = 0): Boolean;
{* 用大浮点复数计算 Num 的复数余弦值，精度由 Precision 控制。

   参数：
     Res: TCnBigComplexDecimal            - 容纳返回的计算结果
     Num: TCnBigComplexDecimal            - 弧度数
     Precision: Integer                   - 精度，也即小数点后的位数，如传 0 则使用默认设置

   返回值：Boolean                        - 返回计算是否成功
}

implementation

uses
  CnFloat;

const
  SCN_FLOAT_GAP = 0.000001;         // 普通浮点判断
  SCN_EXTEND_GAP = 0.00000000001;   // 本单元中的迭代计算差值
  SCN_LOGN_TO_LOG2 = 1.4426950408889634073599246810019;
  SCN_LOGN_TO_LOG10 = 0.43429448190325182765112891891661;

  CN_TAYLOR_MAX_ITERATIONS = 10000;
  {* 泰勒级数最大迭代次数，防止死循环}

  CN_SQRT_MAX_ITERATIONS = 100;
  {* 牛顿迭代求平方根的最大迭代次数，防止死循环。归约到 [1,4) 后每轮有效
     位数翻倍，约 8 轮即达 Extended 满精度，100 为纯保险上限。 }

  CN_NORMALIZE_ANGLE_EXTRA_DIGITS = 30;
  {* 高精度规约时 π 在角度整数位数之外额外保留的位数，保证余数不至于失真 }

resourcestring
  SCnErrorMathSqrtRange = 'Sqrt Range Error.';
  SCnErrorMathLogRange = 'Log Range Error.';
  SCnErrorMathFloatToHexRange = 'FloatToHex Range Error.';
  SCnErrorMathFractionError = 'Error Length for Continue Fraction';
  SCnErrorMathHexCharFmt = 'Error: Not a Hex PChar: %c';
  SCnErrorExpTaylorSeriesDidNotConverge = 'Exp: Taylor Series did Not Converge';
  SCnErrorLnInvalidInput = 'Ln: Invalid Input';
  SCnErrorSinTaylorSeriesDidNotConverge = 'Sin: Taylor Series did Not Converge';
  SCnErrorCosTaylorSeriesDidNotConverge = 'Cos: Taylor Series did Not Converge';
  SCnErrorNormalizeAngleRange = 'Normalize Angle Range Error.';
  SCnErrorMathAbsRange = 'Abs Range Error.';
  SCnErrorArcTanTaylorSeriesNotConverge = 'ArcTan: Taylor Series Not Converge';

var
  FLocalBigDecimalPool: TCnBigDecimalPool = nil;

  FNormalizeAngleFloatLimit: Extended = 0.0;
  {* NormalizeAngle 浮点快速路径的角度绝对值上限，由机器精度推出，0 表示尚未计算 }

function CnAbs(F: Extended): Extended;
begin
  if F < 0 then
    Result := -F
  else
    Result := F;
end;

function CnFloor(F: Extended): Int64;
begin
  Result := Trunc(F);
  if Frac(F) < 0 then
    Dec(Result);
end;

function CnCeil(F: Extended): Int64;
begin
  Result := Trunc(F);
  if Frac(F) > 0 then
    Inc(Result);
end;

function CnIntPower(X: Extended; I: Integer): Extended;
var
  Y: Integer;
begin
  Y := CnIntAbs(I);
  Result := 1.0;
  while Y > 0 do
  begin
    while not Odd(Y) do
    begin
      Y := Y shr 1;
      X := X * X
    end;
    Dec(Y);
    Result := Result * X;
  end;

  if I < 0 then
    Result := 1.0 / Result;
end;

function CnPower(Base, Exponent: Extended): Extended;
begin
  if Exponent = 0.0 then
    Result := 1.0               { n**0 = 1 }
  else if (Base = 0.0) and (Exponent > 0.0) then
    Result := 0.0               { 0**n = 0, n > 0 }
  else if (Frac(Exponent) = 0.0) and (CnAbs(Exponent) <= MaxInt) then
    Result := CnIntPower(Base, Integer(Trunc(Exponent)))
  else
    Result := Exp(Exponent * Ln(Base))
end;

function Int64ContinuedFraction(A, B: TInt64s): Extended;
var
  I, N: Integer;
  T: Extended;
begin
  if Length(A) = 0 then
  begin
    Result := 0;
    Exit;
  end;

  if Length(A) <> Length(B) then
    raise ECnMathException.Create(SCnErrorMathFractionError);

  // 实际下标范围是 0..N
  N := Length(A) - 1;

  // 如果只有 B0，直接返回
  if N = 0 then
  begin
    Result := B[0];
    Exit;
  end;

  // 从最内层开始计算：T = A[N] / B[N]
  T := A[N] / B[N];

  // 从第 N-1 项向前迭代计算：T = A[I] / (B[I] + T)
  for I := N - 1 downto 1 do
    T := A[I] / (B[I] + T);

  Result := B[0] + T;
end;

{$HINTS OFF}

function Int64Sqrt(N: Int64): Extended;
var
  X0: Extended;
  J: Integer;
begin
  if N < 0 then
    raise ERangeError.Create(SCnErrorMathSqrtRange);

  Result := 0;
  if (N = 0) or (N = 1) then
  begin
    Result := N;
    Exit;
  end;

  X0 := N;
  for J := 1 to CN_SQRT_MAX_ITERATIONS do
  begin
    Result := (X0 + N/X0) / 2;

    if CnAbs(Result - X0) < SCN_EXTEND_GAP then
      Break;
    X0 := Result;
  end;
end;

function FloatSqrt(F: Extended): Extended;
var
  X0, G, E: Extended;
  J: Integer;
begin
  if ExtendedIsNan(F) or (F < 0) then
    raise ERangeError.Create(SCnErrorMathSqrtRange);

  // +Inf 按 IEEE 754 语义直接返回：sqrt(+Inf) = +Inf（NaN 已在入口抛异常）。
  // 必须在归一化与牛顿迭代之前拦截，否则 +Inf 使归约循环永不终止。
  if ExtendedIsInfinite(F) then
  begin
    Result := F;
    Exit;
  end;

  Result := 0;
  if (F = 0) or (F = 1) then
  begin
    Result := F;
    Exit;
  end;

  { 先归约到 [1,4)，把 4 的整数次幂提出来放到 E 上。
    初值取被开方数本身（X0 := F）对 F 远小于 1 是灾难性的：首步给出
    (F + 1)/2 ≈ 0.5，之后牛顿迭代一路减半，而原来的判据是绝对的
    CnAbs(Result - X0) < SCN_EXTEND_GAP，会在减到 1e-11 量级时就提前触发。
    于是相对精度只有 SCN_EXTEND_GAP / sqrt(F)，sqrt(1e-30) 会返回 7.27e-12。

    这里乘 4 而不是乘 2，好处是任意 F 都能归约到 [1,4)，指数还原时
    sqrt(F) = sqrt(G) * 2^E，E 总是整数，不需要额外处理奇偶。
    归约后牛顿迭代从 1 或 2 起步，几次就到满精度。 }
  G := F;
  E := 0;
  while G < 1 do
  begin
    G := G * 4;
    E := E - 1;
  end;
  while G >= 4 do
  begin
    G := G / 4;
    E := E + 1;
  end;

  // 牛顿迭代求 G 的平方根，收敛判据改为相对的
  X0 := G;
  for J := 1 to CN_SQRT_MAX_ITERATIONS do
  begin
    Result := (X0 + G/X0) / 2;

    if CnAbs(Result - X0) <= CnAbs(Result) * SCN_EXTEND_GAP then
      Break;
    X0 := Result;
  end;

  // 把指数还原回去。这里不用 Math 库的 Power，免得为它多引一个单元
  for J := 1 to Trunc(E) do
    Result := Result * 2;
  for J := 1 to Trunc(-E) do
    Result := Result / 2;
end;

{$HINTS ON}

function Int64LogN(N: Int64): Extended;
var
  I, K, Den: Integer;
  F: Extended;
  Z, D: Extended;
begin
  if N <= 0 then
    raise ERangeError.Create(SCnErrorMathLogRange);

  Result := 0;
  if N = 1 then
    Exit;

  { 下面的 atanh 级数只在 |z| << 1（也就是 N 接近 1）时收敛快。
    整数 N 一大起来，z = (N-1)/(N+1) 就趋近 1，级数发散，
    而收敛判据测的是 |D|，D 永远等不到 SCN_EXTEND_GAP，于是成了死循环：
    实测 Int64LogN(2^20) 要 56 毫秒（660 万次迭代），
    Int64LogN(1e8) 要 5.2 秒，Int64LogN(1e10) 起 20 秒不返回。

    所以先把 N 归约到 [1,2)，把 2 的整数次幂提出来放到 K 上，
    级数里始终只有 |z| <= 1/3，最多 17 项就到满精度。
    迭代次数也用 CN_TAYLOR_MAX_ITERATIONS 卡住，不再有无上限的 while True。 }
  F := N;
  K := 0;
  while F >= 2 do
  begin
    F := F / 2;
    Inc(K);
  end;

  //           [ z-1   1 (z-1)^3   1 (z-1)^5        ]
  // lnf = 2 * | --- + - ------- + - ------- + .... |
  //           [ z+1   3 (z+1)^3   5 (z+1)^5        ]

  Z := (F - 1) / (F + 1);
  D := Z;
  Z := Z * Z;
  Den := 1;

  for I := 1 to CN_TAYLOR_MAX_ITERATIONS do
  begin
    Result := Result + D / Den;

    D := D * Z;
    // 判据测的是「本项」而不是未除的幂 D，并按 1e-18 卡，
    // 这样才能吃满 Extended 的 19 位有效数字
    if CnAbs(D / Den) < 1e-18 then
      Break;
    Inc(Den, 2);
  end;
  Result := Result * 2;

  // 归约时 N = F * 2^K，所以 lnN = lnF + K * ln2
  Result := Result + K * CN_LN_2;
end;

function FloatLogN(F: Extended): Extended;
var
  I, K, Den: Integer;
  Z, D, G: Extended;
begin
  if ExtendedIsNan(F) or (F <= 0) then
    raise ERangeError.Create(SCnErrorMathLogRange);

  // +Inf 按 IEEE 754 语义直接返回：ln(+Inf) = +Inf（NaN 已在入口抛异常）。
  // 必须在归约循环之前拦截，否则 +Inf 使归约循环永不终止。
  if ExtendedIsInfinite(F) then
  begin
    Result := F;
    Exit;
  end;

  Result := 0;
  if F = 1 then
    Exit;

  { 与 Int64LogN 同样的理由，必须先归约到 [1,2)，否则大 F 直接死循环。
    0 < F < 1 的情况靠反复乘 2 把 K 取负来覆盖。 }
  G := F;
  K := 0;
  while G >= 2 do
  begin
    G := G / 2;
    Inc(K);
  end;
  while G < 1 do
  begin
    G := G * 2;
    Dec(K);
  end;

  //           [ z-1   1 (z-1)^3   1 (z-1)^5        ]
  // lng = 2 * | --- + - ------- + - ------- + .... |
  //           [ z+1   3 (z+1)^3   5 (z+1)^5        ]

  Z := (G - 1) / (G + 1);
  D := Z;
  Z := Z * Z;
  Den := 1;

  for I := 1 to CN_TAYLOR_MAX_ITERATIONS do
  begin
    Result := Result + D / Den;

    D := D * Z;
    if CnAbs(D / Den) < 1e-18 then
      Break;
    Inc(Den, 2);
  end;
  Result := Result * 2;

  // 归约时 F = G * 2^K，所以 lnF = lng + K * ln2
  Result := Result + K * CN_LN_2;
end;

function Int64Log10(N: Int64): Extended;
begin
  Result := Int64LogN(N) * SCN_LOGN_TO_LOG10;
end;

function FloatLog10(F: Extended): Extended;
begin
  Result := FloatLogN(F) * SCN_LOGN_TO_LOG10;
end;

function Int64Log2(N: Int64): Extended;
begin
  Result := Int64LogN(N) * SCN_LOGN_TO_LOG2;
end;

function FloatLog2(F: Extended): Extended;
begin
  Result := FloatLogN(F) * SCN_LOGN_TO_LOG2;
end;

function FloatGaussLegendrePi(RoundCount: Integer): string;
var
  I: Integer;
  A0, B0, T0, P0: Extended;
  A1, B1, T1, P1: Extended;
  Res: Extended;
begin
  A0 := 1;
  B0 := Sqrt(2) / 2;
  T0 := 0.25;
  P0 := 1;
  Res := 0;

  for I := 1 to RoundCount do
  begin
    A1 := (A0 + B0) / 2;
    B1 := Sqrt(A0 * B0);
    T1 := T0 - P0 * (A0 - A1) * (A0 - A1);
    P1 := P0 * 2;

    Res := (A1 + B1) * (A1 + B1) / (T1 * 4);

    A0 := A1;
    B0 := B1;
    T0 := T1;
    P0 := P1;
  end;

  Result := ExtendedToStr(Res);
end;

function GaussLegendrePi(RoundCount: Integer = 8): string;
var
  R: TCnBigDecimal;
begin
  R := FLocalBigDecimalPool.Obtain;
  try
    if GaussLegendrePi(R, RoundCount) then
      Result := R.ToString;
  finally
    FLocalBigDecimalPool.Recycle(R);
  end;
end;

function GaussLegendrePi(Res: TCnBigDecimal; RoundCount: Integer): Boolean;
var
  I, P: Integer;
  A0, B0, T0, P0: TCnBigDecimal;
  A1, B1, T1, P1: TCnBigDecimal;
  X1, X2: TCnBigDecimal;
begin
  Result := False;
  if (Res = nil) or (RoundCount < 1) then
    Exit;

  A0 := nil;
  B0 := nil;
  T0 := nil;
  P0 := nil;

  A1 := nil;
  B1 := nil;
  T1 := nil;
  P1 := nil;

  X1 := nil;
  X2 := nil;

  try
    A0 := FLocalBigDecimalPool.Obtain;
    B0 := FLocalBigDecimalPool.Obtain;
    T0 := FLocalBigDecimalPool.Obtain;
    P0 := FLocalBigDecimalPool.Obtain;

    A1 := FLocalBigDecimalPool.Obtain;
    B1 := FLocalBigDecimalPool.Obtain;
    T1 := FLocalBigDecimalPool.Obtain;
    P1 := FLocalBigDecimalPool.Obtain;

    // 临时变量
    X1 := FLocalBigDecimalPool.Obtain;
    X1.SetWord(2);
    X2 := FLocalBigDecimalPool.Obtain;

    P := 1 shl RoundCount;  // 根据 Round 数量提前确定精度
    if P < 16 then
      P := 16;

    A0.SetOne;
    B0.SetWord(2);
    BigDecimalSqrt(B0, B0, P);
    BigDecimalDiv(B0, B0, X1, P);
    T0.SetExtended(0.25);
    P0.SetOne;

    Res.SetZero;
    for I := 1 to RoundCount do
    begin
      // A1 := (A0 + B0) / 2;
      BigDecimalAdd(A1, A0, B0);
      BigDecimalDiv(A1, A1, X1, P);

      // B1 := Sqrt(A0 * B0);
      BigDecimalMul(B1, A0, B0);
      BigDecimalSqrt(B1, B1, P);

      // T1 := T0 - P0 * (A0 - A1) * (A0 - A1);
      BigDecimalSub(T1, A0, A1);
      BigDecimalMul(T1, T1, T1);
      BigDecimalMul(T1, T1, P0);
      BigDecimalSub(T1, T0, T1);

      // P1 := P0 * 2;
      BigDecimalAdd(P1, P0, P0);

      // Res := (A1 + B1) * (A1 + B1) / (T1 * 4);
      BigDecimalAdd(Res, A1, B1);
      BigDecimalMul(Res, Res, Res);
      BigDecimalAdd(X2, T1, T1);
      BigDecimalAdd(X2, X2, X2);

      BigDecimalDiv(Res, Res, X2, P);

      // 准备下一轮迭代
      BigDecimalCopy(A0, A1);
      BigDecimalCopy(B0, B1);
      BigDecimalCopy(T0, T1);
      BigDecimalCopy(P0, P1);
    end;

    Result := True;
  finally
    FLocalBigDecimalPool.Recycle(X1);
    FLocalBigDecimalPool.Recycle(X2);

    FLocalBigDecimalPool.Recycle(A1);
    FLocalBigDecimalPool.Recycle(B1);
    FLocalBigDecimalPool.Recycle(T1);
    FLocalBigDecimalPool.Recycle(P1);

    FLocalBigDecimalPool.Recycle(A0);
    FLocalBigDecimalPool.Recycle(B0);
    FLocalBigDecimalPool.Recycle(T0);
    FLocalBigDecimalPool.Recycle(P0);
  end;
end;

function XavierGourdonEuler(BlockSize: Integer): string;
var
  N, M, X: Integer;
  A: array of Integer;
begin
  Result := '';
  if BlockSize <= 1 then
    Exit;

  SetLength(A, BlockSize);
  N := BlockSize;
  M := BlockSize;
  Dec(N);
  A[0] := 0;
  while N <> 0 do
  begin
    A[N] := 1;
    Dec(N);
  end;
  A[1] := 2;
  X := 65536; // X 竟然随便是几甚至没初始化貌似都行？

  while M > 9 do
  begin
    N := M;
    Dec(M);
    Dec(N);
    while N <> 0 do
    begin
      A[N] := X mod N;
      X := 10 * A[N - 1] + X div N;
      Dec(N);
    end;

    Result := Result + IntToStr(X);
  end;

  if Length(Result) > 2 then
    Insert('.', Result, 2);
end;

function FloatAlmostZero(F: Extended; AbsGap: Extended): Boolean;
{$IFDEF SUPPORT_INLINE}
const
  SCN_FLOAT_GAP = 0.000001; // inline 不能使用外边的常量
{$ENDIF}
begin
  if AbsGap = 0.0 then
    AbsGap := SCN_FLOAT_GAP;
  Result := CnAbs(F) < AbsGap;
end;

function FloatEqual(A: Extended; B: Extended; AbsGap: Extended): Boolean;
begin
  Result := FloatAlmostZero(A - B, AbsGap);
end;

function InternalNormalizeAngleBigDecimal(Angle: Extended; var Res: Extended): Boolean; forward;
{* 用 BigDecimal 把大角度精确规约到 [0, 2π)，成功返回 True，Res 为规约结果 }

function GetFloatMachineEpsilon: Extended;
{* 求浮点机器精度，也即 1.0 处一个 ulp 的相对大小。80 位 Extended 为 2^-63，
   Extended 等同 Double 的平台为 2^-52，用来估计浮点运算的误差量级。 }
var
  E: Extended;
begin
  E := 1.0;
  while 1.0 + E > 1.0 do
    E := E * 0.5;

  // 退出循环时 1.0 + E 已舍入成 1.0，故 E 是半个 ulp，两倍才是机器精度
  Result := E * 2.0;
end;

function GetNormalizeAngleFloatLimit: Extended;
{* NormalizeAngle 浮点快速路径的角度绝对值上限。快速路径的结果误差来自 2π 与
   乘积的舍入，约为 2·|Angle|·Eps，令其不超过 CN_NORMALIZE_ANGLE_GAP 即得此上限。
   80 位 Extended 下约为 4.6E9，Extended 等同 Double 的平台下约为 2.3E6。 }
begin
  if FNormalizeAngleFloatLimit = 0.0 then
    FNormalizeAngleFloatLimit := CN_NORMALIZE_ANGLE_GAP /
      (2.0 * GetFloatMachineEpsilon);

  Result := FNormalizeAngleFloatLimit;
end;

function NormalizeAngle(Angle: Extended): Extended;
var
  R: Extended;
begin
  Result := Angle;
  if CnAbs(Result) > CN_NORMALIZE_ANGLE_MAX then
    raise ECnMathException.Create(SCnErrorNormalizeAngleRange);

  if CnAbs(Result) > GetNormalizeAngleFloatLimit then
  begin
    // 浮点相减的抵消误差已超出容差，改用 BigDecimal 精确取模
    if InternalNormalizeAngleBigDecimal(Result, R) then
    begin
      Result := R;
      Exit;
    end;
    // 高精度路径万一失败，退回浮点路径，保证总有结果返回
  end;

  Result := Result - 2 * CN_PI * CnFloor(Result / (2 * CN_PI));
  if Result < 0 then
    Result := Result + 2 * CN_PI;
end;

function FloatToHex(Value: Extended; MaxDigit: Integer): string;
var
  A, B: Extended;
  S: string;
  Neg: Boolean;
  R, C: Integer;
begin
  // NaN 和正负无穷大无法用十六进制表示，且 Int(±Inf)=±Inf、Int(NaN)=NaN，
  // 会使下面整数部分的循环永不结束，故先做防护
  if ExtendedIsNan(Value) or ExtendedIsInfinite(Value) then
    raise ERangeError.Create(SCnErrorMathFloatToHexRange);

  A := Int(Value);
  B := Frac(Value);

  Neg := Value < 0;
  if Neg then
  begin
    A := -A;
    B := -B;
  end;

  Result := '';
  while not FloatAlmostZero(A) do
  begin
    // 求 A 除以 16 的余数
    R := Trunc(A - Int(A / 16.0) * 16);

    // 将余数转换为十六进制字符并添加到字符串
    Result := IntToHex(R, 1) + Result;

    // 整数部分除以 16
    A := Int(A / 16);
  end;

  C := 0;
  S := '.';
  while (CnAbs(B) >= SCN_EXTEND_GAP) and (C < MaxDigit) do
  begin
    B := B * 16;               // 乘以 16 取整数部分
    R := Trunc(B);
    S := S + IntToHex(R, 1);

    B := B - R;
    Inc(C);
  end;

  if Result = '' then
    Result := '0';
  if Neg then
    Result := '-' + Result;

  if S <> '.' then
    Result := Result + S;
end;

function HexToFloat(const Hex: string): Extended;
var
  I: Integer;
  S: string;
  Neg: Boolean;

  function HexIntegerToFloat(Hex: PChar; CharLen: Integer): Extended;
  var
    I: Integer;
    C: Char;
  begin
    Result := 0;
    for I := 0 to CharLen - 1 do
    begin
      C := Hex[I];
      if (C >= '0') and (C <= '9') then
        Result := Result * 16 + Ord(C) - Ord('0')
      else if (C >= 'A') and (C <= 'F') then
        Result := Result * 16 + Ord(C) - Ord('A') + 10
      else if (C >= 'a') and (C <= 'f') then
        Result := Result * 16 + Ord(C) - Ord('a') + 10
      else
        raise ECnMathException.CreateFmt(SCnErrorMathHexCharFmt, [C]);
    end;
  end;

  function HexDecimalToFloat(Hex: PChar; CharLen: Integer): Extended;
  var
    I: Integer;
    C: Char;
    R: Extended;
  begin
    Result := 0;
    R := 1;
    for I := 0 to CharLen - 1 do
    begin
      C := Hex[I];
      R := R / 16;
      if (C >= '0') and (C <= '9') then
        Result := Result + (Ord(C) - Ord('0')) * R
      else if (C >= 'A') and (C <= 'F') then
        Result := Result + (Ord(C) - Ord('A') + 10) * R
      else if (C >= 'a') and (C <= 'f') then
        Result := Result + (Ord(C) - Ord('a') + 10) * R
      else
        raise ECnMathException.CreateFmt(SCnErrorMathHexCharFmt, [C]);
    end;
  end;

begin
  I := Pos('.', Hex);
  if I > 0 then
    S := Copy(Hex, 1, I - 1)
  else
    S := Hex;

  Neg := False;
  if (Length(S) > 0) and (S[1] = '-') then
  begin
    Delete(S, 1, 1);
    Neg := True;
  end;

  // 整数部分转换成值
  Result := HexIntegerToFloat(PChar(S), Length(S));

  if I > 0 then
  begin
    S := Copy(Hex, I + 1, MaxInt);

    // 把小数部分转换成值
    Result := Result + HexDecimalToFloat(PChar(S), Length(S));
  end;

  if Neg then
    Result := -Result;
end;

function CnIntAbs(N: Integer): Integer;
begin
  if N = Low(Integer) then
    raise ERangeError.Create(SCnErrorMathAbsRange)
  else if N < 0 then
    Result := -N
  else
    Result := N;
end;

function CnInt64Abs(N: Int64): Int64;
begin
  if N = Low(Int64) then
    raise ERangeError.Create(SCnErrorMathAbsRange)
  else if N < 0 then
    Result := -N
  else
    Result := N;
end;

function CnInt64IsPerfectSquare(N: Int64): Boolean;
var
  X, Y: Int64;
begin
  Result := False;
  if N < 0 then Exit;
  if N <= 1 then
  begin
    Result := True;
    Exit; // 0 和 1 特殊处理
  end;

  X := N;
  repeat
    Y := (X + N div X) shr 1;
    if Y >= X then
      Break;
    X := Y;
  until False;

  Result := (X * X = N);
end;

function CnInt64IsPerfectPower(N: Int64): Boolean;
var
  LG2, I: Integer;
  A, M: Int64;
begin
  Result := False;
  if (N < 0) or (N = 2) or (N = 3) then
    Exit;

  if (N = 0) or (N = 1) then
  begin
    Result := True;
    Exit;
  end;

  LG2 := GetUInt64HighBits(N); // 比 LOG2(N) 略大
  for I := 2 to LG2 do
  begin
    // 求 N 的 I 次方根的整数部分
    A := Trunc(CnPower(N, 1.0 / I));
    // 整数部分再求幂
    M := Int64NonNegativePower(A, I);

    // 判断是否相等
    if M = N then
    begin
      Result := True;
      Exit;
    end
    else // 如果整数部分偏小，譬如 9682651996416 的 1/8 次方，Power 函数可能返回 41.999 这种，Trunc 会判断错误，再加一再幂一下
    begin
      Inc(A);
      M := Int64NonNegativePower(A, I);
      if M = N then
      begin
        Result := True;
        Exit;
      end;
    end;
  end;
end;

// 快速计算开根号的倒数
function FastInverseSqrt(X: Single): Single;
type
  PCnInteger = ^Integer;
  PCnSingle = ^Single;
var
  xHalf: Single;
  I: Integer;
begin
  xHalf := 0.5 * X;
  I := (PCnInteger(@X))^;
  I := $5F375A86 - (I shr 1);
  X := (PCnSingle(@I))^;
  X := X *(1.5 - xHalf * X * X);
  X := X *(1.5 - xHalf * X * X);
  Result := X;
end;

// 逐位确定法快速计算整数的平方根的整数部分
function FastSqrt(N: Cardinal): Cardinal;
var
  T, B: Cardinal;
  Sft: Cardinal;
begin
  Result := 0;
  B := $8000;
  Sft := 15;
  repeat
    T := ((Result shl 1)+ B) shl Sft;
    Dec(Sft);
    if N >= T then
    begin
      Result := Result + B;
      N := N - T;
    end;
    B := B shr 1;
  until B = 0;
end;

// 逐位确定法快速计算整数的平方根的整数部分
function FastSqrt64(N: Int64): Int64;
var
  T, B: Int64;
  Sft: Int64;
begin
  Result := 0;
  B := $80000000;
  Sft := 31;
  repeat
    T := ((Result shl 1)+ B) shl Sft;
    Dec(Sft);
    if N >= T then
    begin
      Result := Result + B;
      N := N - T;
    end;
    B := B shr 1;
  until B = 0;
end;

function BigDecimalEulerExp(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer): Boolean;
{
  计算 e^x（实数）
  使用泰勒级数：e^x = 1 + x + x^2/2! + x^3/3! + ...

  算法优化：
  1. 范围归约：如果 |x| > 1，先计算 e^(x/2^k)，再平方 k 次
  2. 泰勒级数：对于 |x| < 1，级数收敛快
}
var
  I, K, TargetPrecision: Integer;
  X, Term, Sum, Factorial, Gap: TCnBigDecimal;
  Neg: Boolean;
begin
  if Precision <= 0 then
    Precision := CN_BIG_DECIMAL_DEFAULT_PRECISION;

  // 特殊情况
  if Num.IsZero then
  begin
    Res.SetOne;
    Result := True;
    Exit;
  end;

  X := FLocalBigDecimalPool.Obtain;
  Term := FLocalBigDecimalPool.Obtain;
  Sum := FLocalBigDecimalPool.Obtain;
  Factorial := FLocalBigDecimalPool.Obtain;
  Gap := FLocalBigDecimalPool.Obtain;

  try
    BigDecimalCopy(X, Num);
    Neg := X.IsNegative;
    if Neg then
      X.Negate;

    // 范围归约：如果 x > 1，先除以 2^k 使其 < 1
    K := 0;
    while BigDecimalCompare(X, CnBigDecimalOne) > 0 do
    begin
      X.DivWord(2, Precision + 10);  // 除以 2，保留额外精度
      Inc(K);
    end;

    // 计算收敛阈值
    Gap.SetOne;
    Gap.Scale := Precision + 5;  // 10^-(Precision+5)

    // 泰勒级数：e^x = 1 + x + x^2/2! + x^3/3! + ...
    Sum.SetOne;           // S? = 1
    Term.SetOne;          // T? = 1
    Factorial.SetOne;     // 0! = 1

    I := 1;
    TargetPrecision := Precision + 10;  // 内部计算保留额外精度

    while I <= CN_TAYLOR_MAX_ITERATIONS do
    begin
      // Term := Term * X / I
      BigDecimalMul(Term, Term, X, TargetPrecision);
      Factorial.SetWord(I);
      BigDecimalDiv(Term, Term, Factorial, TargetPrecision);

      // Sum := Sum + Term
      BigDecimalAdd(Sum, Sum, Term);

      // 检查收敛：如果 |Term| < Gap，停止
      if BigDecimalCompare(Term, Gap) < 0 then
        Break;

      Inc(I);
    end;

    if I > CN_TAYLOR_MAX_ITERATIONS then
      raise ECnBigDecimalException.Create(SCnErrorExpTaylorSeriesDidNotConverge);

    // 如果做了范围归约，需要平方 k 次：(e^(x/2^k))^(2^k) = e^x
    for I := 1 to K do
      BigDecimalMul(Sum, Sum, Sum, TargetPrecision);

    // 如果原始输入是负数：e^(-x) = 1 / e^x
    if Neg then
    begin
      Res.SetOne;
      BigDecimalDiv(Res, Res, Sum, Precision);
    end
    else
    begin
      BigDecimalCopy(Res, Sum);
      Res.RoundTo(Precision);
    end;

    Result := True;
  finally
    FLocalBigDecimalPool.Recycle(X);
    FLocalBigDecimalPool.Recycle(Term);
    FLocalBigDecimalPool.Recycle(Sum);
    FLocalBigDecimalPool.Recycle(Factorial);
    FLocalBigDecimalPool.Recycle(Gap);
  end;
end;

function BigDecimalLn(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer): Boolean;
var
  I, K, TargetPrecision, TermNum: Integer;
  X, Term, Sum, Gap, One, Two, U, USqr, Tmp, Tmp2: TCnBigDecimal;
  IsInverted: Boolean;
begin
  if Precision <= 0 then
    Precision := CN_BIG_DECIMAL_DEFAULT_PRECISION;

  if (Num.IsNegative) or (Num.IsZero) then
    raise ECnBigDecimalException.Create(SCnErrorLnInvalidInput);

  if Num.IsOne then
  begin
    Res.SetZero;
    Result := True;
    Exit;
  end;

  X := FLocalBigDecimalPool.Obtain;
  Term := FLocalBigDecimalPool.Obtain;
  Sum := FLocalBigDecimalPool.Obtain;
  Gap := FLocalBigDecimalPool.Obtain;
  One := FLocalBigDecimalPool.Obtain;
  Two := FLocalBigDecimalPool.Obtain;
  U := FLocalBigDecimalPool.Obtain;
  USqr := FLocalBigDecimalPool.Obtain;
  Tmp := FLocalBigDecimalPool.Obtain;
  Tmp2 := FLocalBigDecimalPool.Obtain;

  try
    TargetPrecision := Precision + 4;
    Gap.SetOne;
    Gap.Scale := TargetPrecision;  // 10^-(Precision+4)

    BigDecimalCopy(X, Num);
    One.SetOne;
    Two.SetWord(2);

    IsInverted := False;
    if BigDecimalCompare(X, One) < 0 then
    begin
       BigDecimalDiv(X, One, X, TargetPrecision);
       IsInverted := True;
    end;

    K := 0;
    Tmp.SetDec('1.2');

    while BigDecimalCompare(X, Tmp) > 0 do
    begin
      BigDecimalSqrt(X, X, TargetPrecision);
      Inc(K);
    end;

    BigDecimalSub(Tmp, X, One);
    BigDecimalAdd(Tmp2, X, One);
    BigDecimalDiv(U, Tmp, Tmp2, TargetPrecision);

    BigDecimalCopy(Sum, U);
    BigDecimalCopy(Term, U);

    BigDecimalMul(USqr, U, U, TargetPrecision);

    TermNum := 1;

    while True do
    begin
      Inc(TermNum, 2);

      BigDecimalMul(Term, Term, USqr, TargetPrecision);

      BigDecimalCopy(Tmp2, Term);
      Tmp2.DivWord(TermNum, TargetPrecision);

      BigDecimalAdd(Sum, Sum, Tmp2);

      if BigDecimalCompare(Tmp2, Gap) <= 0 then
        Break;
    end;

    BigDecimalMul(Sum, Sum, Two, TargetPrecision);

    if K > 0 then
    begin
       for I := 1 to K do
         BigDecimalMul(Sum, Sum, Two, TargetPrecision);
    end;

    if IsInverted then
      Sum.Negate;

    BigDecimalCopy(Res, Sum);
    Res.RoundTo(Precision);

    Result := True;
  finally
    FLocalBigDecimalPool.Recycle(X);
    FLocalBigDecimalPool.Recycle(Term);
    FLocalBigDecimalPool.Recycle(Sum);
    FLocalBigDecimalPool.Recycle(Gap);
    FLocalBigDecimalPool.Recycle(One);
    FLocalBigDecimalPool.Recycle(Two);
    FLocalBigDecimalPool.Recycle(U);
    FLocalBigDecimalPool.Recycle(USqr);
    FLocalBigDecimalPool.Recycle(Tmp);
    FLocalBigDecimalPool.Recycle(Tmp2);
  end;
end;

function GaussLegendrePrecisionToRoundCount(Precision: Integer): Integer;
begin
  if Precision <= 0 then
    Result := 1
  else
    Result := GetUInt32HighBits(Precision) + 1;
end;

procedure BigDecimalReduceToTwoPi(X, TwoPi: TCnBigDecimal);
{
  将非负参数 X 一次性规约到 [0, 2π) 范围，即 X := X mod 2π。
  采用 2π 的二倍序列（2π·2^k）贪心相减：先倍增到超过 X，再从大到小
  逐位尝试相减。迭代次数为 O(log(X/2π))，且每步 MulWord(2) 与
  BigDecimalSub 均为精确运算，不引入额外舍入误差。
  替代原先逐次减 2π 的循环减法（其迭代次数与 |X| 成正比，大参数时挂死）。
}
var
  I: Integer;
  Multiples: array of TCnBigDecimal;
begin
  if BigDecimalCompare(X, TwoPi) < 0 then
    Exit;

  try
    SetLength(Multiples, 1);
    Multiples[0] := FLocalBigDecimalPool.Obtain;
    BigDecimalCopy(Multiples[0], TwoPi);

    // 倍增：构造 2π·2^k 序列，直到超过 X
    I := 0;
    while BigDecimalCompare(Multiples[I], X) <= 0 do
    begin
      SetLength(Multiples, I + 2);
      Multiples[I + 1] := FLocalBigDecimalPool.Obtain;
      BigDecimalCopy(Multiples[I + 1], Multiples[I]);
      Multiples[I + 1].MulWord(2);
      Inc(I);
    end;

    // 贪心：从最大不超过 X 的倍数开始相减，得到 X mod 2π
    while I > 0 do
    begin
      Dec(I);
      if BigDecimalCompare(X, Multiples[I]) >= 0 then
        BigDecimalSub(X, X, Multiples[I]);
    end;
  finally
    for I := 0 to High(Multiples) do
      if Multiples[I] <> nil then
        FLocalBigDecimalPool.Recycle(Multiples[I]);
  end;
end;

function BigDecimalTrigPiPrecision(Num: TCnBigDecimal;
  Precision: Integer): Integer;
{
  返回 Sin/Cos 范围规约所需的 π 十进制精度。

  π 的误差在 X mod 2π 中会被 X/(2π) 放大，因此除结果精度和固定 guard
  之外，还要加上 |Num| 的整数位数。Num 为空或取位数失败时只保留前两者。
}
var
  IntCount, DecimalCount: Integer;
  D: Int64;
begin
  D := Int64(Precision) + CN_NORMALIZE_ANGLE_EXTRA_DIGITS;
  if (Num <> nil) and
    BigDecimalGetIntDecimalCount(Num, IntCount, DecimalCount) then
    D := D + IntCount;
  if D > MaxInt then
    D := MaxInt;
  Result := Integer(D);
end;

function InternalNormalizeAngleBigDecimal(Angle: Extended; var Res: Extended): Boolean;
{
  用 BigDecimal 把大角度精确规约到 [0, 2π)。
  浮点路径里被减掉的 2π·k 量级与 Angle 相当，其舍入误差约为 |Angle| 的一个 ulp，
  角度一大就会淹没余数。这里改为把 Angle 的精确值（Extended 总能精确表示为
  尾数乘 2 的幂）取绝对值后用 BigDecimalReduceToTwoPi 精确取模，从而把误差压到
  结果本身的 Extended 精度上。

  π 的位数须覆盖 2π·k 的整数位数，否则减出来的余数仍然失真，故按角度的十进制
  位数加 CN_NORMALIZE_ANGLE_EXTRA_DIGITS 来定 GaussLegendre 的迭代轮数。
}
var
  D: Integer;
  Neg: Boolean;
  A: Extended;
  X, Y, TwoPi: TCnBigDecimal;
begin
  Result := False;
  A := CnAbs(Angle);

  X := FLocalBigDecimalPool.Obtain;
  Y := FLocalBigDecimalPool.Obtain;
  TwoPi := FLocalBigDecimalPool.Obtain;
  try
    Neg := Angle < 0.0;
    X.SetExtended(A);

    D := Trunc(FloatLog10(A)) + 1 + CN_NORMALIZE_ANGLE_EXTRA_DIGITS;
    if D < CN_BIG_DECIMAL_DEFAULT_PRECISION then
      D := CN_BIG_DECIMAL_DEFAULT_PRECISION;

    if not GaussLegendrePi(TwoPi, GaussLegendrePrecisionToRoundCount(D)) then
      Exit;

    TwoPi.MulWord(2);

    // X := X mod 2π，结果落在 [0, 2π)
    BigDecimalReduceToTwoPi(X, TwoPi);

    if Neg and not X.IsZero then
      BigDecimalSub(Y, TwoPi, X)  // 负角取 2π 减去正余数
    else
      BigDecimalCopy(Y, X);

    Res := BigDecimalToExtended(Y);
    Result := True;
  finally
    FLocalBigDecimalPool.Recycle(X);
    FLocalBigDecimalPool.Recycle(Y);
    FLocalBigDecimalPool.Recycle(TwoPi);
  end;
end;

function BigDecimalSin(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer): Boolean;
{
  计算 sin(x)
  使用泰勒级数：sin(x) = x - x^3/3! + x^5/5! - x^7/7! + ...

  优化：
  1. 范围归约到 [0, π/2]
  2. 使用恒等式 sin(x) = sin(π-x), sin(x+2π) = sin(x)
}
var
  I, TargetPrecision, PiPrecision, Sign: Integer;
  X, X2, Term, Sum, Gap, Pi, PiOver2, TwoPi: TCnBigDecimal;
  TN: Boolean;
begin
  if Precision <= 0 then
    Precision := CN_BIG_DECIMAL_DEFAULT_PRECISION;

  if Num.IsZero then
  begin
    Res.SetZero;
    Result := True;
    Exit;
  end;

  X := FLocalBigDecimalPool.Obtain;
  X2 := FLocalBigDecimalPool.Obtain;
  Term := FLocalBigDecimalPool.Obtain;
  Sum := FLocalBigDecimalPool.Obtain;
  Gap := FLocalBigDecimalPool.Obtain;
  Pi := FLocalBigDecimalPool.Obtain;
  PiOver2 := FLocalBigDecimalPool.Obtain;
  TwoPi := FLocalBigDecimalPool.Obtain;

  try
    TargetPrecision := Precision + 10;

    // π 的位数必须覆盖 |Num| 的整数位数，否则大参数归约后的余数会失真
    PiPrecision := BigDecimalTrigPiPrecision(Num, TargetPrecision);
    GaussLegendrePi(Pi, GaussLegendrePrecisionToRoundCount(PiPrecision));

    BigDecimalCopy(TwoPi, Pi);
    TwoPi.MulWord(2);
    BigDecimalCopy(PiOver2, Pi);
    PiOver2.DivWord(2, TargetPrecision);

    // 范围归约到 [0, 2π)
    BigDecimalCopy(X, Num);
    Sign := 1;

    if X.IsNegative then
    begin
      X.Negate;
      Sign := -1;
    end;

    // X := X mod 2π
    BigDecimalReduceToTwoPi(X, TwoPi);

    // 进一步归约到 [0, π/2]，利用对称性
    if BigDecimalCompare(X, Pi) >= 0 then
    begin
      BigDecimalSub(X, X, Pi);
      Sign := -Sign;
    end;

    if BigDecimalCompare(X, PiOver2) > 0 then
    begin
      BigDecimalSub(X, Pi, X);  // sin(π - x) = sin(x)
    end;

    // 泰勒级数：sin(x) = x - x^3/3! + x^5/5! - ...
    BigDecimalMul(X2, X, X, TargetPrecision);  // x^2

    Gap.SetOne;
    Gap.Scale := Precision + 5;

    BigDecimalCopy(Sum, X);    // S = x
    BigDecimalCopy(Term, X);   // T? = x

    I := 1;
    while I <= CN_TAYLOR_MAX_ITERATIONS do
    begin
      // Term := -Term * x^2 / ((2i)(2i+1))
      BigDecimalMul(Term, Term, X2, TargetPrecision);
      Term.Negate;
      Term.DivWord(2 * I * (2 * I + 1), TargetPrecision);

      BigDecimalAdd(Sum, Sum, Term);

      TN := Term.IsNegative;
      if TN then
        Term.Negate;

      if BigDecimalCompare(Term, Gap) < 0 then
        Break;

      if TN then
        Term.Negate;
      Inc(I);
    end;

    if I > CN_TAYLOR_MAX_ITERATIONS then
      raise ECnBigDecimalException.Create(SCnErrorSinTaylorSeriesDidNotConverge);

    BigDecimalCopy(Res, Sum);
    if Sign < 0 then
      Res.Negate;

    Res.RoundTo(Precision);
    Result := True;
  finally
    FLocalBigDecimalPool.Recycle(X);
    FLocalBigDecimalPool.Recycle(X2);
    FLocalBigDecimalPool.Recycle(Term);
    FLocalBigDecimalPool.Recycle(Sum);
    FLocalBigDecimalPool.Recycle(Gap);
    FLocalBigDecimalPool.Recycle(Pi);
    FLocalBigDecimalPool.Recycle(PiOver2);
    FLocalBigDecimalPool.Recycle(TwoPi);
  end;
end;

function BigDecimalCos(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer): Boolean;
{
  计算 cos(x)
  使用泰勒级数：cos(x) = 1 - x^2/2! + x^4/4! - x^6/6! + ...
  或者利用：cos(x) = sin(π/2 - x)
}
var
  I, TargetPrecision, PiPrecision, Sign: Integer;
  X, X2, Term, Sum, Gap, Pi, TwoPi: TCnBigDecimal;
  TN: Boolean;
begin
  if Precision <= 0 then
    Precision := CN_BIG_DECIMAL_DEFAULT_PRECISION;

  if Num.IsZero then
  begin
    Res.SetOne;
    Result := True;
    Exit;
  end;

  X := FLocalBigDecimalPool.Obtain;
  X2 := FLocalBigDecimalPool.Obtain;
  Term := FLocalBigDecimalPool.Obtain;
  Sum := FLocalBigDecimalPool.Obtain;
  Gap := FLocalBigDecimalPool.Obtain;
  Pi := FLocalBigDecimalPool.Obtain;
  TwoPi := FLocalBigDecimalPool.Obtain;

  try
    TargetPrecision := Precision + 10;

    // π 的位数必须覆盖 |Num| 的整数位数，否则大参数归约后的余数会失真
    PiPrecision := BigDecimalTrigPiPrecision(Num, TargetPrecision);
    GaussLegendrePi(Pi, GaussLegendrePrecisionToRoundCount(PiPrecision));
    BigDecimalCopy(TwoPi, Pi);
    TwoPi.MulWord(2);

    // 范围归约
    BigDecimalCopy(X, Num);
    if X.IsNegative then
      X.Negate;  // cos(-x) = cos(x)

    BigDecimalReduceToTwoPi(X, TwoPi);

    Sign := 1;
    if BigDecimalCompare(X, Pi) >= 0 then
    begin
      BigDecimalSub(X, X, Pi);
      Sign := -1;  // cos(π + x) = -cos(x)
    end;

    // 泰勒级数：cos(x) = 1 - x^2/2! + x^4/4! - ...
    BigDecimalMul(X2, X, X, TargetPrecision);

    Gap.SetOne;
    Gap.Scale := Precision + 5;

    Sum.SetOne;     // S = 1
    Term.SetOne;    // T? = 1

    I := 1;
    while I <= CN_TAYLOR_MAX_ITERATIONS do
    begin
      // Term := -Term * x^2 / ((2i-1)(2i))
      BigDecimalMul(Term, Term, X2, TargetPrecision);
      Term.Negate;
      Term.DivWord((2 * I - 1) * (2 * I), TargetPrecision);

      BigDecimalAdd(Sum, Sum, Term);

      TN := Term.IsNegative;
      if TN then
        Term.Negate;

      if BigDecimalCompare(Term, Gap) < 0 then
        Break;

      if TN then
        Term.Negate;
      Inc(I);
    end;

    if I > CN_TAYLOR_MAX_ITERATIONS then
      raise ECnBigDecimalException.Create(SCnErrorCosTaylorSeriesDidNotConverge);

    BigDecimalCopy(Res, Sum);
    if Sign < 0 then
      Res.Negate;

    Res.RoundTo(Precision);
    Result := True;
  finally
    FLocalBigDecimalPool.Recycle(X);
    FLocalBigDecimalPool.Recycle(X2);
    FLocalBigDecimalPool.Recycle(Term);
    FLocalBigDecimalPool.Recycle(Sum);
    FLocalBigDecimalPool.Recycle(Gap);
    FLocalBigDecimalPool.Recycle(Pi);
    FLocalBigDecimalPool.Recycle(TwoPi);
  end;
end;

function BigDecimalArcSin(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer): Boolean;
{
  计算 arcsin(x)

  对于 |x| <= 0.5，使用恒等式：
    arcsin(x) = arctan(x / sqrt(1 - x^2))
  对于 |x| > 0.5，使用半角公式，避免 x 接近 ±1 时 1 - x^2 的精度损失：
    arcsin(x) = sign(x) * (π/2 - 2*asin(sqrt((1-|x|)/2)))

  定义域：[-1, 1]
  值域：[-π/2, π/2]
}
var
  TargetPrecision: Integer;
  X, X2, OneMinusX2, SqrtTerm, Quotient: TCnBigDecimal;
  AbsNum, Diff, Pi, ArcSinSmall: TCnBigDecimal;
  NegArg: Boolean;
begin
  if Precision <= 0 then
    Precision := CN_BIG_DECIMAL_DEFAULT_PRECISION;

  if Num.IsZero then
  begin
    Res.SetZero;
    Result := True;
    Exit;
  end;

  // 检查定义域 [-1, 1]
  if BigDecimalCompare(Num, CnBigDecimalOne) > 0 then
  begin
    Result := False;
    Exit;
  end
  else if Num.IsNegative then
  begin
    if BigDecimalCompare(Num, CnBigDecimalNegOne) < 0 then
    begin
      Result := False;
      Exit;
    end;
  end;

  TargetPrecision := Precision + 10;

  // 特殊情况：arcsin(1) = π/2，arcsin(-1) = -π/2
  if Num.IsOne then
  begin
    Pi := FLocalBigDecimalPool.Obtain;
    try
      GaussLegendrePi(Pi, GaussLegendrePrecisionToRoundCount(TargetPrecision));
      Pi.DivWord(2, TargetPrecision);
      BigDecimalCopy(Res, Pi);
      Res.RoundTo(Precision);
      Result := True;
    finally
      FLocalBigDecimalPool.Recycle(Pi);
    end;
    Exit;
  end
  else if Num.IsNegative and (BigDecimalCompare(Num, CnBigDecimalNegOne) = 0) then
  begin
    Pi := FLocalBigDecimalPool.Obtain;
    try
      GaussLegendrePi(Pi, GaussLegendrePrecisionToRoundCount(TargetPrecision));
      Pi.DivWord(2, TargetPrecision);
      Pi.Negate;
      BigDecimalCopy(Res, Pi);
      Res.RoundTo(Precision);
      Result := True;
    finally
      FLocalBigDecimalPool.Recycle(Pi);
    end;
    Exit;
  end;

  // |x| > 0.5：用半角公式，避免 1 - x^2 在 x 接近 ±1 时丢失有效数字
  if (BigDecimalCompare(Num, 0.5) > 0) or
    (BigDecimalCompare(Num, -0.5) < 0) then
  begin
    AbsNum := FLocalBigDecimalPool.Obtain;
    Diff := FLocalBigDecimalPool.Obtain;
    SqrtTerm := FLocalBigDecimalPool.Obtain;
    Pi := FLocalBigDecimalPool.Obtain;
    ArcSinSmall := FLocalBigDecimalPool.Obtain;
    try
      BigDecimalCopy(AbsNum, Num);
      NegArg := AbsNum.IsNegative;
      if NegArg then
        AbsNum.Negate;

      // Diff := (1 - |x|) / 2，先乘 5 再进位 Scale，避免除法舍入丢位
      BigDecimalSub(Diff, CnBigDecimalOne, AbsNum);
      Diff.MulWord(5);
      Diff.Scale := Diff.Scale + 1;

      if not BigDecimalSqrt(SqrtTerm, Diff, TargetPrecision) then
      begin
        Result := False;
        Exit;
      end;

      if not BigDecimalArcSin(ArcSinSmall, SqrtTerm, TargetPrecision) then
      begin
        Result := False;
        Exit;
      end;

      ArcSinSmall.MulWord(2);

      GaussLegendrePi(Pi, GaussLegendrePrecisionToRoundCount(TargetPrecision));
      Pi.DivWord(2, TargetPrecision);
      BigDecimalSub(ArcSinSmall, Pi, ArcSinSmall);
      if NegArg then
        ArcSinSmall.Negate;

      BigDecimalCopy(Res, ArcSinSmall);
      Res.RoundTo(Precision);
      Result := True;
    finally
      FLocalBigDecimalPool.Recycle(AbsNum);
      FLocalBigDecimalPool.Recycle(Diff);
      FLocalBigDecimalPool.Recycle(SqrtTerm);
      FLocalBigDecimalPool.Recycle(Pi);
      FLocalBigDecimalPool.Recycle(ArcSinSmall);
    end;
    Exit;
  end;

  X := FLocalBigDecimalPool.Obtain;
  X2 := FLocalBigDecimalPool.Obtain;
  OneMinusX2 := FLocalBigDecimalPool.Obtain;
  SqrtTerm := FLocalBigDecimalPool.Obtain;
  Quotient := FLocalBigDecimalPool.Obtain;

  try
    BigDecimalCopy(X, Num);

    // 计算 x^2
    BigDecimalMul(X2, X, X, TargetPrecision);

    // 计算 1 - x^2
    BigDecimalSub(OneMinusX2, CnBigDecimalOne, X2);

    // 计算 sqrt(1 - x^2)
    if not BigDecimalSqrt(SqrtTerm, OneMinusX2, TargetPrecision) then
    begin
      Result := False;
      Exit;
    end;

    // 计算 x / sqrt(1 - x^2)
    if not BigDecimalDiv(Quotient, X, SqrtTerm, TargetPrecision) then
    begin
      Result := False;
      Exit;
    end;

    // 计算 arctan(x / sqrt(1 - x^2))
    if not BigDecimalArcTan(Res, Quotient, Precision) then
    begin
      Result := False;
      Exit;
    end;

    Res.RoundTo(Precision);
    Result := True;
  finally
    FLocalBigDecimalPool.Recycle(X);
    FLocalBigDecimalPool.Recycle(X2);
    FLocalBigDecimalPool.Recycle(OneMinusX2);
    FLocalBigDecimalPool.Recycle(SqrtTerm);
    FLocalBigDecimalPool.Recycle(Quotient);
  end;
end;

function BigDecimalArcCos(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer): Boolean;
{
  计算 arccos(x)

  使用半角公式避免 x 接近 ±1 时 π/2 - arcsin(x) 的灾难性抵消：
    |x| <= 0.5：arccos(x) = π/2 - arcsin(x)
    x > 0.5：arccos(x) = 2*asin(sqrt((1-x)/2))
    x < -0.5：arccos(x) = π - 2*asin(sqrt((1+x)/2))

  定义域：[-1, 1]
  值域：[0, π]
}
var
  TargetPrecision: Integer;
  AbsNum, Diff, SqrtTerm, ArcSinRes, Pi: TCnBigDecimal;
  NegArg: Boolean;
begin
  if Precision <= 0 then
    Precision := CN_BIG_DECIMAL_DEFAULT_PRECISION;

  if BigDecimalCompare(Num, CnBigDecimalOne) > 0 then
  begin
    Result := False;
    Exit;
  end;
  if BigDecimalCompare(Num, CnBigDecimalNegOne) < 0 then
  begin
    Result := False;
    Exit;
  end;

  TargetPrecision := Precision + 10;

  AbsNum := FLocalBigDecimalPool.Obtain;
  Diff := FLocalBigDecimalPool.Obtain;
  SqrtTerm := FLocalBigDecimalPool.Obtain;
  ArcSinRes := FLocalBigDecimalPool.Obtain;
  Pi := FLocalBigDecimalPool.Obtain;

  try
    BigDecimalCopy(AbsNum, Num);
    NegArg := AbsNum.IsNegative;
    if NegArg then
      AbsNum.Negate;

    if BigDecimalCompare(AbsNum, 0.5) > 0 then
    begin
      // 1 - |x| 精确计算，再乘 0.5（先乘 5 再进位 Scale，避免除法舍入丢位）
      BigDecimalSub(Diff, CnBigDecimalOne, AbsNum);
      Diff.MulWord(5);
      Diff.Scale := Diff.Scale + 1;

      if not BigDecimalSqrt(SqrtTerm, Diff, TargetPrecision) then
      begin
        Result := False;
        Exit;
      end;

      if not BigDecimalArcSin(ArcSinRes, SqrtTerm, TargetPrecision) then
      begin
        Result := False;
        Exit;
      end;

      ArcSinRes.MulWord(2);

      if NegArg then
      begin
        // arccos(-a) = π - arccos(a)
        GaussLegendrePi(Pi, GaussLegendrePrecisionToRoundCount(TargetPrecision));
        BigDecimalSub(Res, Pi, ArcSinRes);
      end
      else
        BigDecimalCopy(Res, ArcSinRes);
    end
    else
    begin
      if not BigDecimalArcSin(ArcSinRes, Num, TargetPrecision) then
      begin
        Result := False;
        Exit;
      end;

      GaussLegendrePi(Pi, GaussLegendrePrecisionToRoundCount(TargetPrecision));
      Pi.DivWord(2, TargetPrecision);
      BigDecimalSub(Res, Pi, ArcSinRes);
    end;

    Res.RoundTo(Precision);
    Result := True;
  finally
    FLocalBigDecimalPool.Recycle(AbsNum);
    FLocalBigDecimalPool.Recycle(Diff);
    FLocalBigDecimalPool.Recycle(SqrtTerm);
    FLocalBigDecimalPool.Recycle(ArcSinRes);
    FLocalBigDecimalPool.Recycle(Pi);
  end;
end;

function BigDecimalArcTan(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer): Boolean;
{
  计算 arctan(x)
  使用泰勒级数：arctan(x) = x - x^3/3 + x^5/5 - x^7/7 + ...

  优化方法：
  1. 对于 |x| > 1，使用恒等式 arctan(x) = π/2 - arctan(1/x)
  2. 对于 |x| <= 1，直接使用泰勒级数
}
var
  I, K, TargetPrecision: Integer;
  X, X2, Term, Sum, Denominator, Reciprocal, Pi: TCnBigDecimal;
  HalfOne, SqrtTerm, Denominator2, AbsX, Two: TCnBigDecimal;
  Gap: TCnBigDecimal;
  IsGreaterThanOne, IsNegArg, Converged: Boolean;
begin
  if Precision <= 0 then
    Precision := CN_BIG_DECIMAL_DEFAULT_PRECISION;

  if Num.IsZero then
  begin
    Res.SetZero;
    Result := True;
    Exit;
  end;

  X := FLocalBigDecimalPool.Obtain;
  X2 := FLocalBigDecimalPool.Obtain;
  Term := FLocalBigDecimalPool.Obtain;
  Sum := FLocalBigDecimalPool.Obtain;
  Denominator := FLocalBigDecimalPool.Obtain;
  Reciprocal := FLocalBigDecimalPool.Obtain;
  Gap := FLocalBigDecimalPool.Obtain;

  try
    TargetPrecision := Precision + 10;
    BigDecimalCopy(X, Num);

    // 记下原始参数的符号。下面的 X 会被反复取绝对值、再折半迭代，
    // 到了收尾处已经看不出原来到底是正还是负，所以必须在这里先存一份。
    IsNegArg := X.IsNegative;

    // 检查是否 |x| > 1
    IsGreaterThanOne := False;
    if X.IsNegative then
    begin
      X.Negate;
      if BigDecimalCompare(X, CnBigDecimalOne) > 0 then
        IsGreaterThanOne := True;
      X.Negate;
    end
    else
    begin
      if BigDecimalCompare(X, CnBigDecimalOne) > 0 then
        IsGreaterThanOne := True;
    end;

    // 如果 |x| > 1，使用 arctan(x) = π/2 - arctan(1/x)
    if IsGreaterThanOne then
    begin
      if not BigDecimalDiv(Reciprocal, CnBigDecimalOne, X, TargetPrecision) then
      begin
        Result := False;
        Exit;
      end;
      BigDecimalCopy(X, Reciprocal);
    end;

    // 计算 x^2
    BigDecimalMul(X2, X, X, TargetPrecision);

    // 加速处理：对于 |x| > 0.5，使用加速公式
    // arctan(x) = 2*arctan(x/(1+sqrt(1+x^2)))
    K := 0;
    HalfOne := FLocalBigDecimalPool.Obtain;
    SqrtTerm := FLocalBigDecimalPool.Obtain;
    Denominator2 := FLocalBigDecimalPool.Obtain;
    AbsX := FLocalBigDecimalPool.Obtain;
    try
      HalfOne.SetOne;
      HalfOne.DivWord(2, TargetPrecision);

      // 当 |x| > 0.5 时，使用加速公式
      // 注意：需要比较 |x| 与 0.5，而不是 x^2 与 0.5
      BigDecimalCopy(AbsX, X);
      if AbsX.IsNegative then
        AbsX.Negate;

      while BigDecimalCompare(AbsX, HalfOne) > 0 do
      begin
        // 计算 sqrt(1 + x^2)
        BigDecimalAdd(SqrtTerm, CnBigDecimalOne, X2);
        if not BigDecimalSqrt(SqrtTerm, SqrtTerm, TargetPrecision) then
        begin
          Result := False;
          Exit;
        end;

        // 计算 1 + sqrt(1 + x^2)
        BigDecimalAdd(Denominator2, CnBigDecimalOne, SqrtTerm);

        // 计算 x / (1 + sqrt(1 + x^2))
        if not BigDecimalDiv(X, X, Denominator2, TargetPrecision) then
        begin
          Result := False;
          Exit;
        end;

        // 重新计算 x^2
        BigDecimalMul(X2, X, X, TargetPrecision);

        // 更新 |x| 用于下一次比较
        BigDecimalCopy(AbsX, X);
        if AbsX.IsNegative then
          AbsX.Negate;

        Inc(K);
      end;
    finally
      FLocalBigDecimalPool.Recycle(HalfOne);
      FLocalBigDecimalPool.Recycle(SqrtTerm);
      FLocalBigDecimalPool.Recycle(Denominator2);
      FLocalBigDecimalPool.Recycle(AbsX);
    end;

    // 初始化
    BigDecimalCopy(Sum, X);
    BigDecimalCopy(Term, X);
    Denominator.SetOne;

    // 收敛判据：项绝对值小于 10^(-TargetPrecision) 即停（与 Sin/Cos 的 Gap 判据同款）
    Gap.SetOne;
    Gap.Scale := TargetPrecision;

    // 泰勒级数求和
    Converged := False;
    for I := 1 to CN_TAYLOR_MAX_ITERATIONS do
    begin
      // term = term * x^2 * (-1)
      BigDecimalMul(Term, Term, X2, TargetPrecision);
      Term.Negate;

      // denominator = denominator + 2
      Denominator.AddWord(2);

      // 计算 term / denominator
      if not BigDecimalDiv(Reciprocal, Term, Denominator, TargetPrecision) then
      begin
        Result := False;
        Exit;
      end;

      // 累加
      BigDecimalAdd(Sum, Sum, Reciprocal);

      // 终止条件：级数项正负交替，取绝对值后与 Gap 比较
      // （原 Scale < -TargetPrecision 判据方向相反：Scale 语义为 值 = 尾数/10^Scale，
      //   项极小时 Scale 是大正数，原条件只在项 >= 10^TargetPrecision 的巨值时触发，
      //   实为死代码）
      if Reciprocal.IsNegative then
        Reciprocal.Negate;
      if BigDecimalCompare(Reciprocal, Gap) < 0 then
      begin
        Converged := True;
        Break;
      end;
    end;

    // 超过迭代上限仍未收敛：抛异常，与 Exp/Sin/Cos 行为对齐
    if not Converged then
      raise ECnBigDecimalException.Create(SCnErrorArcTanTaylorSeriesNotConverge);

    // 恢复加速结果：乘以 2^K
    if K > 0 then
    begin
      Two := FLocalBigDecimalPool.Obtain;
      try
        Two.SetWord(2);
        for I := 1 to K do
          BigDecimalMul(Sum, Sum, Two, TargetPrecision);
      finally
        FLocalBigDecimalPool.Recycle(Two);
      end;
    end;

    // 处理原始 |x| > 1 需要的调整
    if IsGreaterThanOne then
    begin
      // 计算 π/2
      Pi := FLocalBigDecimalPool.Obtain;
      try
        GaussLegendrePi(Pi, GaussLegendrePrecisionToRoundCount(TargetPrecision));
        Pi.DivWord(2, TargetPrecision);

        // arctan(x) = ±π/2 - arctan(1/x)，正负号取决于原始参数 x 的符号：
        //   x >  1 时 arctan(x) =  π/2 - arctan(1/x)
        //   x < -1 时 arctan(x) = -π/2 - arctan(1/x)
        // 上面那句恒等式只对 x > +1 成立。如果这里无条件用 +π/2，
        // x < -1 的结果就会被关于 π/2 反射，变成 π + 正确答案，
        // 也就是一个落在 (π/2, π) 区间里的正数。
        if IsNegArg then
          Pi.SetNegative(True);

        // 结果 = ±π/2 - arctan(1/x)
        BigDecimalSub(Sum, Pi, Sum);
      finally
        FLocalBigDecimalPool.Recycle(Pi);
      end;
    end;

    BigDecimalCopy(Res, Sum);
    Res.RoundTo(Precision);
    Result := True;
  finally
    FLocalBigDecimalPool.Recycle(X);
    FLocalBigDecimalPool.Recycle(X2);
    FLocalBigDecimalPool.Recycle(Term);
    FLocalBigDecimalPool.Recycle(Sum);
    FLocalBigDecimalPool.Recycle(Denominator);
    FLocalBigDecimalPool.Recycle(Reciprocal);
    FLocalBigDecimalPool.Recycle(Gap);
  end;
end;

function BigDecimalHyperbolicSin(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer = 0): Boolean;
{
  双曲正弦：sinh(x) = (e^x - e^(-x)) / 2
}
var
  ExpX, ExpNegX: TCnBigDecimal;
begin
  if Precision <= 0 then
    Precision := CN_BIG_DECIMAL_DEFAULT_PRECISION;

  ExpX := FLocalBigDecimalPool.Obtain;
  ExpNegX := FLocalBigDecimalPool.Obtain;

  try
    // 计算 e^x
    BigDecimalEulerExp(ExpX, Num, Precision + 5);

    // 计算 e^(-x) = 1 / e^x
    ExpNegX.SetOne;
    BigDecimalDiv(ExpNegX, ExpNegX, ExpX, Precision + 5);

    // sinh(x) = (e^x - e^(-x)) / 2
    BigDecimalSub(Res, ExpX, ExpNegX);
    Res.DivWord(2, Precision);

    Result := True;
  finally
    FLocalBigDecimalPool.Recycle(ExpX);
    FLocalBigDecimalPool.Recycle(ExpNegX);
  end;
end;

function BigDecimalHyperbolicCos(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Precision: Integer = 0): Boolean;
{
  双曲余弦：cosh(x) = (e^x + e^(-x)) / 2
}
var
  ExpX, ExpNegX: TCnBigDecimal;
begin
  if Precision <= 0 then
    Precision := CN_BIG_DECIMAL_DEFAULT_PRECISION;

  ExpX := FLocalBigDecimalPool.Obtain;
  ExpNegX := FLocalBigDecimalPool.Obtain;

  try
    BigDecimalEulerExp(ExpX, Num, Precision + 5);

    ExpNegX.SetOne;
    BigDecimalDiv(ExpNegX, ExpNegX, ExpX, Precision + 5);

    // cosh(x) = (e^x + e^(-x)) / 2
    BigDecimalAdd(Res, ExpX, ExpNegX);
    Res.DivWord(2, Precision);

    Result := True;
  finally
    FLocalBigDecimalPool.Recycle(ExpX);
    FLocalBigDecimalPool.Recycle(ExpNegX);
  end;
end;

function BigComplexDecimalEulerExp(Res, Num: TCnBigComplexDecimal;
  Precision: Integer = 0): Boolean;
{
  复数指数函数：e^(a+bi) = e^a * (cos(b) + i*sin(b))

  算法：
  1. 分离实部和虚部：z = a + bi
  2. 计算 e^a
  3. 计算 cos(b) 和 sin(b)
  4. 结果 = e^a * cos(b) + i * e^a * sin(b)
}
var
  ExpA, CosB, SinB: TCnBigDecimal;
  TargetPrecision: Integer;
begin
  if Precision <= 0 then
    Precision := CN_BIG_DECIMAL_DEFAULT_PRECISION;

  TargetPrecision := Precision + 10;  // 内部计算使用更高精度

  // 特殊情况：如果是纯实数
  if Num.IsPureReal then
  begin
    BigDecimalEulerExp(Res.R, Num.R, Precision);
    Res.I.SetZero;
    Result := True;
    Exit;
  end;

  // 特殊情况：如果是纯虚数 e^(bi) = cos(b) + i*sin(b)
  if Num.IsPureImaginary then
  begin
    BigDecimalCos(Res.R, Num.I, Precision);
    BigDecimalSin(Res.I, Num.I, Precision);
    Result := True;
    Exit;
  end;

  ExpA := FLocalBigDecimalPool.Obtain;
  CosB := FLocalBigDecimalPool.Obtain;
  SinB := FLocalBigDecimalPool.Obtain;

  try
    // 计算 e^a（实部指数）
    BigDecimalEulerExp(ExpA, Num.R, TargetPrecision);

    // 计算 cos(b) 和 sin(b)（虚部的三角函数）
    BigDecimalCos(CosB, Num.I, TargetPrecision);
    BigDecimalSin(SinB, Num.I, TargetPrecision);

    // 结果 = e^a * cos(b) + i * e^a * sin(b)
    BigDecimalMul(Res.R, ExpA, CosB, Precision);
    BigDecimalMul(Res.I, ExpA, SinB, Precision);

    Result := True;
  finally
    FLocalBigDecimalPool.Recycle(ExpA);
    FLocalBigDecimalPool.Recycle(CosB);
    FLocalBigDecimalPool.Recycle(SinB);
  end;
end;

function BigComplexDecimalLn(Res, Num: TCnBigComplexDecimal;
  Precision: Integer = 0): Boolean;
{
  计算复数的自然对数：ln(z) = ln(|z|) + i*arg(z)
  其中 |z| = sqrt(a^2 + b^2)，arg(z) = atan2(b, a)

  算法：
  1. 计算模 |z| = sqrt(a^2 + b^2)
  2. 计算 ln(|z|)
  3. 计算辐角 arg(z) = atan2(b, a)
  4. 结果 = ln(|z|) + i*arg(z)
}
var
  ModZ, LnModZ, ArgZ, A2, B2, Pi: TCnBigDecimal;
  TargetPrecision: Integer;
begin
  if Precision <= 0 then
    Precision := CN_BIG_DECIMAL_DEFAULT_PRECISION;

  TargetPrecision := Precision + 10;  // 内部计算使用更高精度

  // 特殊情况：纯实数
  if Num.IsPureReal then
  begin
    // 负实数：实数域无定义，复数域 ln(x) = ln|x| + iπ；x = 0 仍由 BigDecimalLn 抛异常
    if Num.R.IsNegative then
    begin
      ModZ := FLocalBigDecimalPool.Obtain;
      Pi := FLocalBigDecimalPool.Obtain;
      try
        BigDecimalCopy(ModZ, Num.R);
        ModZ.Negate;
        if not BigDecimalLn(Res.R, ModZ, Precision) then
        begin
          Result := False;
          Exit;
        end;
        GaussLegendrePi(Pi, GaussLegendrePrecisionToRoundCount(TargetPrecision));
        BigDecimalCopy(Res.I, Pi);
        Res.I.RoundTo(Precision);
        Result := True;
      finally
        FLocalBigDecimalPool.Recycle(ModZ);
        FLocalBigDecimalPool.Recycle(Pi);
      end;
      Exit;
    end;
    if BigDecimalLn(Res.R, Num.R, Precision) then
    begin
      Res.I.SetZero;
      Result := True;
    end
    else
      Result := False;
    Exit;
  end;

  ModZ := FLocalBigDecimalPool.Obtain;
  LnModZ := FLocalBigDecimalPool.Obtain;
  ArgZ := FLocalBigDecimalPool.Obtain;
  A2 := FLocalBigDecimalPool.Obtain;
  B2 := FLocalBigDecimalPool.Obtain;

  try
    // 计算 a^2 + b^2
    BigDecimalMul(A2, Num.R, Num.R, TargetPrecision);
    BigDecimalMul(B2, Num.I, Num.I, TargetPrecision);
    BigDecimalAdd(ModZ, A2, B2);

    // 计算 |z| = sqrt(a^2 + b^2)
    BigDecimalSqrt(ModZ, ModZ, TargetPrecision);

    // 计算 ln(|z|)
    if not BigDecimalLn(LnModZ, ModZ, TargetPrecision) then
    begin
      Result := False;
      Exit;
    end;

    // 计算幅角 arg(z) = atan2(b, a)
    // 需要处理特殊情况：
    // 1. a = 0, b > 0: arg(z) = π/2
    // 2. a = 0, b < 0: arg(z) = -π/2
    // 3. a != 0: arg(z) = atan(b/a)，需要根据象限调整

    if Num.R.IsZero then
    begin
      // a = 0 的情况
      if Num.I.IsNegative then
      begin
        // b < 0: arg(z) = -π/2
        Pi := FLocalBigDecimalPool.Obtain;
        try
          GaussLegendrePi(Pi, GaussLegendrePrecisionToRoundCount(TargetPrecision));
          Pi.DivWord(2, TargetPrecision);
          BigDecimalCopy(ArgZ, Pi);
          ArgZ.Negate;
        finally
          FLocalBigDecimalPool.Recycle(Pi);
        end;
      end
      else if Num.I.IsZero then
      begin
        // b = 0: 这不应该出现（因为已经检查过 IsPureReal）
        ArgZ.SetZero;
      end
      else
      begin
        // b > 0: arg(z) = π/2
        Pi := FLocalBigDecimalPool.Obtain;
        try
          GaussLegendrePi(Pi, GaussLegendrePrecisionToRoundCount(TargetPrecision));
          Pi.DivWord(2, TargetPrecision);
          BigDecimalCopy(ArgZ, Pi);
        finally
          FLocalBigDecimalPool.Recycle(Pi);
        end;
      end;
    end
    else
    begin
      // a != 0 的情况，使用 atan(b/a)
      if not BigDecimalDiv(ArgZ, Num.I, Num.R, TargetPrecision) then
      begin
        Result := False;
        Exit;
      end;
      BigDecimalArcTan(ArgZ, ArgZ, TargetPrecision);

      // 如果 a < 0，需要调整幅角
      if Num.R.IsNegative then
      begin
        Pi := FLocalBigDecimalPool.Obtain;
        try
          GaussLegendrePi(Pi, GaussLegendrePrecisionToRoundCount(TargetPrecision));
          if Num.I.IsNegative then
            // 第三象限：arg(z) = atan(b/a) - π
            BigDecimalSub(ArgZ, ArgZ, Pi)
          else
            // 第二象限：arg(z) = atan(b/a) + π
            BigDecimalAdd(ArgZ, ArgZ, Pi);
        finally
          FLocalBigDecimalPool.Recycle(Pi);
        end;
      end;
    end;

    // 结果 = ln(|z|) + i*arg(z)
    BigDecimalCopy(Res.R, LnModZ);
    BigDecimalCopy(Res.I, ArgZ);

    // 按精度契约将实部与虚部舍入到 Precision 位小数（内部计算为 Precision + 10 位）
    Res.R.RoundTo(Precision);
    Res.I.RoundTo(Precision);

    Result := True;
  finally
    FLocalBigDecimalPool.Recycle(ModZ);
    FLocalBigDecimalPool.Recycle(LnModZ);
    FLocalBigDecimalPool.Recycle(ArgZ);
    FLocalBigDecimalPool.Recycle(A2);
    FLocalBigDecimalPool.Recycle(B2);
  end;
end;

function BigComplexDecimalSin(Res, Num: TCnBigComplexDecimal;
  Precision: Integer): Boolean;
{
  复数正弦：sin(z) = (e^(iz) - e^(-iz)) / (2i)

  使用公式：sin(a+bi) = sin(a)cosh(b) + i*cos(a)sinh(b)
}
var
  A, B: TCnBigDecimal;
  SinA, CosA, SinhB, CoshB: TCnBigDecimal;
  TargetPrecision: Integer;
begin
  if Precision <= 0 then
    Precision := CN_BIG_DECIMAL_DEFAULT_PRECISION;

  TargetPrecision := Precision + 10;

  // 特殊情况：纯实数
  if Num.IsPureReal then
  begin
    BigDecimalSin(Res.R, Num.R, Precision);
    Res.I.SetZero;
    Result := True;
    Exit;
  end;

  A := FLocalBigDecimalPool.Obtain;
  B := FLocalBigDecimalPool.Obtain;
  SinA := FLocalBigDecimalPool.Obtain;
  CosA := FLocalBigDecimalPool.Obtain;
  SinhB := FLocalBigDecimalPool.Obtain;
  CoshB := FLocalBigDecimalPool.Obtain;

  try
    BigDecimalCopy(A, Num.R);
    BigDecimalCopy(B, Num.I);

    // 使用公式：sin(a+bi) = sin(a)cosh(b) + i*cos(a)sinh(b)

    // 计算 sin(a) 和 cos(a)
    BigDecimalSin(SinA, A, TargetPrecision);
    BigDecimalCos(CosA, A, TargetPrecision);

    // 计算 sinh(b) 和 cosh(b)
    BigDecimalHyperbolicSin(SinhB, B, TargetPrecision);
    BigDecimalHyperbolicCos(CoshB, B, TargetPrecision);

    // 实部 = sin(a) * cosh(b)
    BigDecimalMul(Res.R, SinA, CoshB, Precision);

    // 虚部 = cos(a) * sinh(b)
    BigDecimalMul(Res.I, CosA, SinhB, Precision);

    Result := True;
  finally
    FLocalBigDecimalPool.Recycle(A);
    FLocalBigDecimalPool.Recycle(B);
    FLocalBigDecimalPool.Recycle(SinA);
    FLocalBigDecimalPool.Recycle(CosA);
    FLocalBigDecimalPool.Recycle(SinhB);
    FLocalBigDecimalPool.Recycle(CoshB);
  end;
end;

function BigComplexDecimalCos(Res, Num: TCnBigComplexDecimal;
  Precision: Integer = 0): Boolean;
{
  复数余弦：cos(z) = (e^(iz) + e^(-iz)) / 2

  使用公式：cos(a+bi) = cos(a)cosh(b) - i*sin(a)sinh(b)
}
var
  A, B: TCnBigDecimal;
  SinA, CosA, SinhB, CoshB: TCnBigDecimal;
  TargetPrecision: Integer;
begin
  if Precision <= 0 then
    Precision := CN_BIG_DECIMAL_DEFAULT_PRECISION;

  TargetPrecision := Precision + 10;

  if Num.IsPureReal then
  begin
    BigDecimalCos(Res.R, Num.R, Precision);
    Res.I.SetZero;
    Result := True;
    Exit;
  end;

  A := FLocalBigDecimalPool.Obtain;
  B := FLocalBigDecimalPool.Obtain;
  SinA := FLocalBigDecimalPool.Obtain;
  CosA := FLocalBigDecimalPool.Obtain;
  SinhB := FLocalBigDecimalPool.Obtain;
  CoshB := FLocalBigDecimalPool.Obtain;

  try
    BigDecimalCopy(A, Num.R);
    BigDecimalCopy(B, Num.I);

    BigDecimalSin(SinA, A, TargetPrecision);
    BigDecimalCos(CosA, A, TargetPrecision);
    BigDecimalHyperbolicSin(SinhB, B, TargetPrecision);
    BigDecimalHyperbolicCos(CoshB, B, TargetPrecision);

    // 实部 = cos(a) * cosh(b)
    BigDecimalMul(Res.R, CosA, CoshB, Precision);

    // 虚部 = -sin(a) * sinh(b)
    BigDecimalMul(Res.I, SinA, SinhB, Precision);
    Res.I.Negate;

    Result := True;
  finally
    FLocalBigDecimalPool.Recycle(A);
    FLocalBigDecimalPool.Recycle(B);
    FLocalBigDecimalPool.Recycle(SinA);
    FLocalBigDecimalPool.Recycle(CosA);
    FLocalBigDecimalPool.Recycle(SinhB);
    FLocalBigDecimalPool.Recycle(CoshB);
  end;
end;

initialization
  FLocalBigDecimalPool := TCnBigDecimalPool.Create;

finalization
  FLocalBigDecimalPool.Free;

end.

