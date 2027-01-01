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

unit CnSEA;
{* |<PRE>
================================================================================
* 软件名称：CnPack 组件包
* 单元名称：Schoof-Elkies-Atkin 算法与模多项式相关计算
* 单元作者：CnPack 开发组 (master@cnpack.org)
* 备    注：目前在模多项式系数预存为文件的情况下，两秒内正确算出 secp128r1、secp160r1，
*           七秒内正确算出 secp192r1，十五秒内正确算出 secp224r1、SM2、secp256r1
*           （以上含读入模多项式文件的两三秒）。A 为 0、B 为 0（j 为 0、1728）的
*           曲线不跑 SEA，零点一秒内算完（如 secp256k1、secp224k1）。试过的 21 条
*           256 位的曲线，最慢的一条（GOST R 34.10-2001 CryptoPro-C）半分钟内算完。
*
*           在MACOS 的 x64 的 fpc 编译时宜加上 -O4 -CpCOREAVX2 开关优化，可提速
*           如定义 SEA_TRACE，可打印中间步骤的数据与耗时。
*           如定义 SEA_TRACE2 后期有更多打印，但略影响速度，可看情况自行定义与否
*
* 开发平台：PWin10 + Delphi 10.3
* 兼容测试：PWin9X/2000/XP/7/10/11 + Delphi/C++Builder 5 ~ 13/FPC
* 本 地 化：该单元中的字符串均符合标准
* 修改记录：2026.12.30 V1.9
*               Elkies 素数的核多项式改由模多项式和同源的洛朗级数求出：先定出像曲线的
*               方程，再逐项解出 x(φ) 在无穷远处的展开，最后用 Berlekamp-Massey 取回
*               核多项式。不再生成 L 阶除法多项式 ψL，也不在 F_p[x]/(ψL) 中求 x^p；
*               除法多项式只在新方法失败回退时才生成
*               Atkin 素数的 DDF 只做一次模幂，其余由 Frobenius 递推得到；只在 d 整除
*               L±1 时求 gcd
*               新增 TCnSeaFastRing：64 位平台上 F_p[x]/(f) 的模乘、模幂、gcd、模逆都在
*               Montgomery 形式的字数组上做，乘加内核用汇编，模数的次数大时用 Karatsuba
*               乘法。判定素数类型、求特征值、ΦL(j, Y) 求值、级数法都改用它，其余平台
*               保留通用的实现。
*               原来的办法（x^p mod ψL，再逐个 λ 求 gcd）只作为新方法失败时的回退保留，
*               其中的模乘与 gcd 也改用它，乘 Y2 不再做整个多项式乘法
*               A 为 0、B 为 0（j 为 0、1728）时不再跑 SEA：p ≡ 1 (mod 3)、p ≡ 1 (mod 4) 时
*               曲线带有定义在 F_p 上的自同构，迹的候选由 p 在二次域里的表示给出；其余
*               的 p 迹是 0，阶是 p + 1。逐个候选做点验证即可
*               点验证先按 Hasse 区间筛掉候选；几个迹都能通过验证时，改为比较验证点阶的
*               最小公倍数与 4(√p+1)，多数情况下不必再多收集素数重算
*               SM2 由三个多小时降到十秒左右；48 到 96 位的 j = 1728 曲线由几秒降到
*               零点零几秒；secp256k1、secp224k1 由一个多小时降到零点一秒
*               合并阶段的候选有几百万个时改用点的表来做：小步是曲线上的点的倍数的
*               x 坐标，大步每走一步查一次表，查到的候选才做点验证，并且先要求满足
*               其余 Atkin 素数的约束。此前这类曲线（如 CryptoPro-C）在合并阶段算不完
*               (j, j′) 是模多项式的奇异点（ΦX、ΦY 同时为零）时，级数法改按两个分支
*               各自的切线方向来算，任一条 L-同源算得通即可。此前这类曲线（如
*               gost256）要回退到生成除法多项式的老办法，算不完
*               判定素数类型时 ΦL(j, Y) 在 F_p 中的根很多的话，改在 TCnSeaFastRing 里做
*               Cantor-Zassenhaus 分裂来取根，由几十秒降到零点几秒（如 Tom-256）
*           2026.12.26 V1.8
*               修正核多项式计算：对 psi_l 取模一律改用首一副本（PowerBarrett 不接受非
*               首一的模多项式，此前 x^p mod psi_l 从未真正算出），仅在核多项式次数确为
*               (l-1)/2 或特征值已明确时返回成功，去掉按次数猜因子的回退
*               j = 0/1728 的曲线与 Elkies 失败时改用不依赖 Phi_l 分裂型的 Atkin 候选集
*               点验证改用 3 个点、累加器与表项相同时改做倍点、阶为 2 的幂的点也能用，
*               并且不再跳过；几个不同的迹都能通过验证时多收集素数重算，仍分不出则返回
*               False；最终结果验证不通过时返回 False 而不是带着错误的阶返回 True
*               p 不是素数、曲线奇异时返回 False，p 小于 64 时直接枚举点数
*               64 位 CM 曲线由 1236 秒且结果错误变为 6 秒且正确
*           2026.09.01 V1.7
*               不断优化，能算完 256 位素数域上的椭圆曲线的阶（SM2）且验证通过
*           2026.08.15 V1.6
*               不断优化，能算完 224 位素数域上的椭圆曲线的阶且验证通过
*           2026.07.30 V1.5
*               不断优化，能勉强算完 224 位素数域上的椭圆曲线的阶但未验证
*           2026.07.23 V1.4
*               不断优化，能准确算出 192 位素数域上的椭圆曲线的阶了但都挺慢
*           2026.07.15 V1.3
*               不断优化，能准确算出 160 位素数域上的椭圆曲线的阶了
*           2026.07.10 V1.2
*               实现 SEA 第二阶段：Aktin 素数检测与合并计算
*           2026.07.09 V1.1
*               实现 SEA 第一阶段：Elkies 素数检测与迹计算
*           2026.03.24 V1.0
*               创建单元，实现经典模多项式生成
================================================================================
|</PRE>}

{$I CnPack.inc}

interface

// {$DEFINE SEA_TRACE}
// 不默认定义，免得跑用例时多出打印

uses
  SysUtils, Classes, Contnrs, CnBigNumber, CnPolynomial, CnPrime, CnECC, CnContainers,
  CnNative;

type
  TCnSeaPrimeType = (sptElkies, sptAtkin, sptFailed);
  {* SEA 算法中对素数的分类：
     sptElkies - Elkies 素数，Φ_l(j, Y) 在 F_p 中有根
     sptAtkin  - Atkin 素数，Φ_l(j, Y) 在 F_p 中无根
     sptFailed - 判定失败（输入错误或计算异常）}

  TCnSeaAtkinInfo = class
  {* Atkin 素数信息类，包括可能的迹 t mod L。}
  public
    L: Int64;
    R: Integer;
    PossibleTraces: TCnInt64List;
    SplitType: Integer;
    constructor Create;
    destructor Destroy; override;
  end;

const
  CN_SEA_EXTRA_SAFETY_BITS = 48;
  {* 112 位以内的域上，CnSeaPointCount 在调用者给了足够多的模多项式时，会把收集素数的
     阈值再乘以 2^CN_SEA_EXTRA_SAFETY_BITS。阈值只是 4·sqrt(p) 的话，合并阶段里通过
     Atkin 过滤、要逐个做点验证的候选有几十万个，而多收集十来个素数只要零点几秒。
     想用到这一加速，模多项式要多准备一些：把 CnSeaMaxRequiredPrimeL 用到的阈值再乘上
     2^CN_SEA_EXTRA_SAFETY_BITS 后对应的那些素数。}

function CnSeaAtkinPossibleTraces(Traces: TCnInt64List;
  L: Integer; A, B, P: TCnBigNumber;
  PhiL: TCnBigNumberBiPolynomial = nil; J: TCnBigNumber = nil): Boolean;
{* 计算 Atkin 素数 L 的所有可能 t mod L 值集合。}

function CnSeaAtkinGenericTraces(Traces: TCnInt64List; L: Integer;
  P: TCnBigNumber; WithRamified: Boolean = False): Boolean;
{* 不依赖模多项式，直接按 t^2 - 4p 为模 L 的非剩余生成 Atkin 候选迹 t mod L。
   这是 L 为 Atkin 素数的充要条件，对 j = 0 或 1728 的曲线同样成立。
   WithRamified 为 True 时还包含 t^2 = 4p (mod L) 的 t，用于 Elkies 迭代失败
   （Frobenius 在 E[L] 上是标量）时的回退。

   参数：
     Traces: TCnInt64List                  - 返回候选迹，已存在的内容被清除
     L: Integer                           - 素数
     P: TCnBigNumber                      - 有限域素数 p
     WithRamified: Boolean                - 是否包含 t^2 = 4p (mod L) 的候选

   返回值：Boolean                        - 返回候选集是否非空
}

function CnSeaCombineElkiesAtkin(Res: TCnBigNumber;
  ElkiesTraces, ElkiesModuli: TCnInt64List;
  AtkinInfos: TObjectList;
  A, B, P: TCnBigNumber): Boolean;
{* 组合 Elkies 素数和 Atkin 素的计算结果。}

function CnGenerateClassicalModularPolynomial(Res: TCnBigNumberBiPolynomial; L: Integer): Boolean;
{* 计算并返回正整数 L 的经典模多项式 Phi_L(X, Y)，L 是素数时初步符合以下网址的结果。
   https://math.mit.edu/~drew/ClassicalModPolys.html
   合数返回 False，表示不支持。

   参数：
     Res: TCnBigNumberBiPolynomial        - 返回计算出的二元大整数多项式
     L: Integer                           - 模多项式序数

   返回值：Boolean                        - 返回计算是否成功
}

function CnGenerateClassicalModularPolynomialModP(Res: TCnInt64BiPolynomial;
  L: Integer; Prime: Int64): Boolean;
{* 在小素数模下计算经典模多项式 Phi_L(X, Y)。
   使用原始 Int64 数组以获得最大速度，Prime 必须小于 2^31。}

function CnGenerateClassicalModularPolynomialCRT(Res: TCnBigNumberBiPolynomial; L: Integer): Boolean;
{* CRT（中国剩余定理）方法计算经典模多项式 Phi_L(X, Y)。
   使用多个小素数模和 Int64 运算，相比直接 BigNumber 方法能获得约 1000 倍提速。
   当 L >= 11 时，CnGenerateClassicalModularPolynomial 会自动使用此方法。

   参数：
     Res: TCnBigNumberBiPolynomial        - 返回二元多项式
     L: Integer                           - 模多项式序数

   返回值：Boolean                        - 返回计算是否成功
}

procedure SaveModularPolynomialCoefficientsToText(P: TCnBigNumberBiPolynomial; Res: TStrings);
{* 将二元多项式的非零系数以 [X度, Y度] 系数值逐行打印到 Res 字符串列表中，采用 MIT 格式。
   同时验证对称位置 [i,j] 和 [j,i] 的系数是否相等，不相等则抛出异常。
   注意：[i,i] 对角线项无需验证（自身和自己相等）。

   参数：
     P: TCnBigNumberBiPolynomial          - 待打印的二元多项式
     Res: TStrings                        - 输出的目标字符串列表

   返回值：（无）
}

function LoadModularPolynomialCoefficientsFromText(Res: TCnBigNumberBiPolynomial;
  Lines: TStrings): Boolean;
{* 从 MIT 格式的文本字符串中加载二元模多项式系数。
   每行的格式类似于 [XDeg, YDeg] 后跟十进制值，与 SaveModularPolynomialCoefficientsToText 一致。
   对称的位置 [i,j] 与 [j,i] 均会被加载，返回加载是否成功。

   参数：
     Res: TCnBigNumberBiPolynomial        - 待加载的二元多项式
     Lines: TStrings                      - 待加载的字符串列表

   返回值：Boolean                        - 加载是否成功
}

function CnSeaJInvariant(Res, A, B, P: TCnBigNumber): Boolean;
{* 计算椭圆曲线 E: y^2 = x^3 + Ax + B 在 F_p 上的 j 不变量。
   j = 1728 * 4A^3 / (4A^3 + 27B^2) mod p

   参数：
     Res: TCnBigNumber                    - 返回 j 不变量
     A: TCnBigNumber                      - Weierstrass 方程的 a 参数
     B: TCnBigNumber                      - Weierstrass 方程的 b 参数
     P: TCnBigNumber                      - 有限域素数 p

   返回值：Boolean                        - 返回计算是否成功（判别式为零时返回 False）
}

function CnSeaCheckPrimeType(L: Integer; A, B, P: TCnBigNumber;
  JPrime: TCnBigNumber = nil; PhiL: TCnBigNumberBiPolynomial = nil;
  J: TCnBigNumber = nil): TCnSeaPrimeType;
{* 判定素数 L 对曲线 E/F_p 是 Elkies 素数还是 Atkin 素数。
   通过计算 Φ_l(j(E), Y) mod p 并检查其在 F_p 中是否有根来实现。

   参数：
     L: Integer                           - 待判定的素数
     A, B: TCnBigNumber                   - Weierstrass 方程参数
     P: TCnBigNumber                      - 有限域素数 p
     JPrime: TCnBigNumber                 - 若为 Elkies 素数且非 nil，返回一个根 j'

   返回值：TCnSeaPrimeType                - 素数类型
}

function CnSeaElkiesKernelPolynomial(Res: TCnBigNumberPolynomial;
  L: Integer; A, B, P: TCnBigNumber; DPs: TObjectList = nil;
  ScalarLambda: PInteger = nil): Boolean;
{* 对 Elkies 素数 L，计算核多项式 h(x)（首一，次数为 (l-1)/2）。
   在 F_p[x]/(psi_l) 中对 lambda = 1..(l-1)/2 计算
   gcd(psi_l, (x^p - x) * psi_l^2 * [Y2] + [Y2] * psi_lambda-1 * psi_lambda+1)，
   方括号中的 Y2 按 lambda 的奇偶只出现一次，次数为 (l-1)/2 的那个 gcd
   就是核多项式。
   E 没有有理的 L 阶子群时返回 False（此时 L 实际是 Atkin 素数）。
   DPs 非 nil 时须已含 0 到 L+1 阶的除法多项式，为 nil 时在此生成。

   参数：
     Res: TCnBigNumberPolynomial          - 返回核多项式 h(x)
     L: Integer                           - Elkies 素数
     A, B: TCnBigNumber                   - Weierstrass 方程参数
     P: TCnBigNumber                      - 有限域素数 p
     DPs: TObjectList                      - 已生成的除法多项式列表，可为 nil
     ScalarLambda: PInteger                - 非 nil 时返回 Frobenius 在核上的特征值；
                                            仅由 x 坐标即可确定时非零（此时 Res 是
                                            完整的 psi_l，调用者只使用该特征值），
                                            否则为 0，由调用者在 Res 上搜索

   返回值：Boolean                        - 返回计算是否成功
}

function CnSeaElkiesTrace(Res: TCnBigNumber; L: Integer;
  A, B: TCnBigNumber; P: TCnBigNumber; DPs: TObjectList = nil;
  J: TCnBigNumber = nil; JPrime: TCnBigNumber = nil;
  PhiL: TCnBigNumberBiPolynomial = nil): Boolean;
{* 对 Elkies 素数 L，利用核多项式计算 Frobenius 迹 t mod l。
   在商环 F_p[x]/(h(x)) 中搜索 Frobenius 的特征值 λ，
   然后 t ≡ λ + p·1/λ (mod p)。

   核多项式有两种求法。J、JPrime、PhiL 都给出时先由模多项式和同源的洛朗级数求
   （运算量 O(L^2) 次域乘），不行再退回到在 F_p[x]/(ψL) 中分解 ψL 的办法。
   后一种要用到 0 到 L+1 阶的除法多项式，DPs 为 nil 时在这里生成。

   参数：
     Res: TCnBigNumber                    - 返回 t mod l
     L: Integer                           - Elkies 素数
     A, B: TCnBigNumber                   - Weierstrass 方程参数
     P: TCnBigNumber                      - 有限域素数 p
     DPs: TObjectList                     - 已生成的除法多项式列表，可为 nil
     J: TCnBigNumber                      - E 的 j 不变量，可为 nil
     JPrime: TCnBigNumber                 - ΦL(j, Y) 在 F_p 中的一个根 j'，可为 nil
     PhiL: TCnBigNumberBiPolynomial       - 模多项式 ΦL，可为 nil

   返回值：Boolean                        - 返回计算是否成功
}

function CnSeaSafetyBits(PrimeBits: Integer): Integer;
{* 根据 p 的位数返回 SafetyBits（分段策略）。
   <=112 位返回 0；113~128 位返回 40；129~192 位返回 48；>=193 位返回 72。
   用于在素数收集阶段把阈值扩展为 4*sqrt(p)*2^SafetyBits，收集更多素数使 Atkin 过滤后的候选更少。
   实际需要的最大素数随位数增长：112 位约 47，128 位约 83，160 位 103，192 位 109，
   224 位 149，256 位 157（用 CnSeaMaxRequiredPrimeL 计算后准备 CnMP_.txt）。}

function CnSeaMaxRequiredPrimeL(P: TCnBigNumber): Integer;
{* 快速计算在素域 E/F_p 上运行 SEA 算法所需的最大模多项式次数 L_max。
   累加小素数，直到它们的乘积超过 4sqrt(p)（Hasse 界）。
   所需的素数即为 2 到 L_max 之间的所有素数（若适用，则跳过 L = p）。
   利用这一方法可以提前准备 CnMP_.txt 预计算文件，而无需运行完整的 SEA 算法。

   参数：
     P: TCnBigNumber                      - 有限域素数 p

   返回值：Integer                        - 模多项式所需最高次数，如果返回 0，表示 P 不合法或实在太大了
}

function CnSeaPointCount(Res, A, B, P: TCnBigNumber;
  ModPolys: TObjectList = nil): Boolean;
{* SEA 点不完整计数算法：计算椭圆曲线 E: y^2 = x^3 + Ax + B 在 F_p 上的点数 #E(F_p)。
   对每个小素数 l，Elkies 素数用核多项式算出 t mod l，Atkin 素数只得到 t mod l 的
   候选集，最后用中国剩余定理合并并逐个候选做 [p+1-t]P = O 的点验证，#E = p + 1 - t。
   A 为 0 或者 B 为 0（j 为 0、1728）时不跑 SEA：迹的候选由 p 直接给出（p 满足相应的
   同余条件时是二次域里范数为 p 的元素的迹，否则是 0），直接做点验证。
   ModPolys 应当是预先计算好的模多项式，次数依次为 3, 5, 7, 11……

   参数：
     Res: TCnBigNumber                    - 返回点数 #E(F_p)
     A, B: TCnBigNumber                   - Weierstrass 方程参数
     P: TCnBigNumber                      - 有限域素数 p
     ModPolys: TObjectList                - 预计算的模多项式列表，为 nil 时内部自行计算

   返回值：Boolean                        - 返回计算是否成功。返回的阶都通过了若干个点的
                                            [p+1-t]P = O 验证；找不到通过验证的迹
                                            （或曲线上找不到可用的点）时返回 False，
                                            此时 Res 为 0
}

implementation

{$IFDEF SEA_TRACE}

// 通过控制台输出进行简单跟踪。编译时加 -dSEA_TRACE。
var
  _SeaT0: TDateTime = 0;

function _SeaMs: Int64;
begin
  if _SeaT0 = 0 then _SeaT0 := Now;
  Result := Round((Now - _SeaT0) * 86400000);
end;

procedure _SeaT(const Fmt: string; const Args: array of const);
var
  S, H, M, Sec: Int64;
  NowT: TDateTime;
  NH, NM, NS, NMs: Word;
begin
  S := _SeaMs div 1000;
  H := S div 3600;
  M := (S mod 3600) div 60;
  Sec := S mod 60;
  NowT := Now;
  DecodeTime(NowT, NH, NM, NS, NMs);
  WriteLn(Format('[%2.2d:%2.2d:%2.2d|%d - %2.2d:%2.2d:%2.2d] ', [NH, NM, NS, _SeaMs, H, M, Sec]) + Format(Fmt, Args));
end;

{$ENDIF}

const
  CN_SEA_CRT_THRESHOLD = 11;
  {* 模多项式计算时，当 L >= CN_SEA_CRT_THRESHOLD 时自动切换到 CRT 方法。
     CRT 方法使用多个小素数模运算和 Int64 快速运算，比直接 BigNumber 方法快约 10~20 倍。
     L < CN_SEA_CRT_THRESHOLD 时使用 BigNumber 方法（系数较小，直接计算更快且无需 CRT 重建）。}

  CN_SEA_BSGS_THRESHOLD = 100000;
  {* 当 Elkies-Atkin 组合搜索空间 N = floor(2*QMax/M_E) 超过此阈值时，
     从暴力搜索切换到 BSGS（小步-大步）算法。}

  CN_SEA_EARLY_COMBINE_LOG2 = 8.0;
  {* 路径 B：提前 Combine 的候选数阈值（以 2 为底的对数）。
     当根据当前已收集的 Elkies/Atkin 信息估算 Hasse 区间内剩余候选数
     不超过 2^8 = 256 时，提前调用 CnSeaCombineElkiesAtkin。
     返回 True（内部已完成点验证）才停止素数循环；返回 False 则继续收集。}

  CN_SEA_MAX_BABY_STEPS = 5000;
  {* CRT 小步表的最大条目数。超过则停止添加 Atkin 素数。}

  CN_SEA_MAX_BABY_STEPS_BIG = 5000000;
  {* 大域（224 位及以上）的小步上限：选择更多 CRT 素数以减少大步次数。}

  CN_SEA_MAX_CRT_L_PRODUCT: Int64 = $20000000000000;  // 2^53
  {* CRT 组合 L 乘积上限，保证小步 r 值不溢出 Int64。}

  CN_SEA_MAX_MODPOLY_L = 199;
  {* 最大可用模多项式次数。CnMP_*.txt 预计算文件覆盖到此 L 值。
     超过此值的模多项式需要实时生成，耗时极长，应避免。}

  CN_SEA_ELKIES_BSGS_THRESHOLD = 71;
  {* 素数大于该值时采用 BSGS 查找，否则线性。
     BSGS 算法虽然能将迭代次数从 (L+1)/2 降低到大约 2*sqrt((L+1)/2)，
     但它的每次迭代都有额外的开销（比如需要通过多项式模逆来构建 baby step 表）。
     因此，对于较小的 L（<71），线性搜索反而更快。具体来看：当 L=71 时，
     线性搜索需要 36 次，而 BSGS 需要 12 次；当 L=1009 时，线性搜索需要 505 次，而 BSGS 只需要 46 次。}

function CnSeaSafetyBits(PrimeBits: Integer): Integer;
begin
  { 分段 SafetyBits 策略：
    - <=112 位：SafetyBits=0，收集到 L≈47
    - 113~128 位：SafetyBits=40，收集到 L≈83，使通过 Atkin 过滤的候选很少
    - 129~192 位：SafetyBits=48，收集到 L≈109
    - >=193 位：SafetyBits=72，收集到 L≈157（256 位曲线所需素数乘积约 2^204，
      阈值约 2^201，刚好够用；再大就会触及 CN_SEA_MAX_MODPOLY_L） }
  if PrimeBits <= 112 then
    Result := 0
  else if PrimeBits <= 128 then
    Result := 40
  else if PrimeBits <= 192 then
    Result := 48
  else
    Result := 72;
end;

var
  FSeaBigNumberPool: TCnBigNumberPool = nil;
  FSeaPolynomialPool: TCnBigNumberPolynomialPool = nil;
  FSeaRationalPolynomialPool: TCnBigNumberRationalPolynomialPool = nil;

// 计算因子和函数 sigma_k(n) = sum_{d|n} d^k
procedure CalcSigma(Res: TCnBigNumber; N, K: Integer);
var
  D, I: Integer;
  T, Base: TCnBigNumber;
begin
  Res.SetZero;
  if N <= 0 then Exit;

  T := TCnBigNumber.Create;
  Base := TCnBigNumber.Create;
  try
    for D := 1 to N do
    begin
      if (N mod D) = 0 then
      begin
        Base.SetWord(D);
        BigNumberCopy(T, Base);
        for I := 2 to K do
          BigNumberMul(T, T, Base);
        BigNumberAdd(Res, Res, T);
      end;
    end;
  finally
    Base.Free;
    T.Free;
  end;
end;

// 计算艾森斯坦级数 E4 的 q-展开式，最高到 MaxDegree 次
procedure CalcE4(Res: TCnBigNumberPolynomial; MaxDegree: Integer);
var
  I: Integer;
  Sigma: TCnBigNumber;
  C240: TCnBigNumber;
begin
  Res.MaxDegree := MaxDegree;
  Res[0].SetWord(1);

  Sigma := TCnBigNumber.Create;
  C240 := TCnBigNumber.Create;
  try
    C240.SetWord(240);
    for I := 1 to MaxDegree do
    begin
      CalcSigma(Sigma, I, 3);
      BigNumberMul(Res[I], Sigma, C240);
    end;
    Res.CorrectTop;
  finally
    C240.Free;
    Sigma.Free;
  end;
end;

// 计算艾森斯坦级数 E6 的 q-展开式，最高到 MaxDegree 次
procedure CalcE6(Res: TCnBigNumberPolynomial; MaxDegree: Integer);
var
  I: Integer;
  Sigma: TCnBigNumber;
  C504: TCnBigNumber;
begin
  Res.MaxDegree := MaxDegree;
  Res[0].SetWord(1);

  Sigma := TCnBigNumber.Create;
  C504 := TCnBigNumber.Create;
  try
    C504.SetWord(504);
    for I := 1 to MaxDegree do
    begin
      CalcSigma(Sigma, I, 5);
      BigNumberMul(Res[I], Sigma, C504);
      Res[I].Negate;
    end;
    Res.CorrectTop;
  finally
    C504.Free;
    Sigma.Free;
  end;
end;

// 计算 j-不变量的 q-展开式 J(q) = q * j(q) = 1 + 744q + 196884q^2 + ...
// 最高到 MaxDegree 次。
procedure CalcJ(Res: TCnBigNumberPolynomial; MaxDegree: Integer);
var
  E4, E6, E4_3, E6_2, Delta, DeltaInv: TCnBigNumberPolynomial;
  C1728, E3: TCnBigNumber;
begin
  E4 := TCnBigNumberPolynomial.Create;
  E6 := TCnBigNumberPolynomial.Create;
  E4_3 := TCnBigNumberPolynomial.Create;
  E6_2 := TCnBigNumberPolynomial.Create;
  Delta := TCnBigNumberPolynomial.Create;
  C1728 := TCnBigNumber.Create;
  E3 := TCnBigNumber.Create;
  E3.SetWord(3);
  try
    CalcE4(E4, MaxDegree + 1);
    CalcE6(E6, MaxDegree + 1);

    // E4^3
    BigNumberPolynomialPowerTrunc(E4_3, E4, E3, MaxDegree + 1);

    // E6^2
    BigNumberPolynomialMulTrunc(E6_2, E6, E6, MaxDegree + 1);

    // Delta = (E4^3 - E6^2) / 1728
    BigNumberPolynomialSub(Delta, E4_3, E6_2);

    C1728.SetWord(1728);
    BigNumberPolynomialDivBigNumber(Delta, C1728);

    // J(q) = E4^3 / (Delta / q)
    // Delta / q
    BigNumberPolynomialShiftRight(Delta, 1);

    // 多项式除法（求逆）：计算 (Delta/q)^-1 mod q^(MaxDegree+1)
    DeltaInv := TCnBigNumberPolynomial.Create;
    try
      BigNumberPolynomialInverseTrunc(DeltaInv, Delta, MaxDegree);

      // J(q) = E4^3 * (Delta/q)^-1 mod q^(MaxDegree+1)
      BigNumberPolynomialMulTrunc(Res, E4_3, DeltaInv, MaxDegree);
    finally
      DeltaInv.Free;
    end;
  finally
    E3.Free;
    C1728.Free;
    Delta.Free;
    E6_2.Free;
    E4_3.Free;
    E6.Free;
    E4.Free;
  end;
end;

// ================== CRT 模多项式计算 ==================
// 使用原始 Int64 数组和快速内联模运算的优化实现
// 算术运算。
//
// 在 64 位 CPU 上：素数 < 2^30，Int64 乘法由硬件原生支持（1 条指令）。
// 在 32 位 CPU 上：素数 < 2^15，Cardinal 乘法由硬件原生支持（1 条指令），
//   从而避免较慢的软件模拟 Int64 乘除法。

{$IFDEF CPU64BITS}
// 64 位：素数 < 2^30，A*B < 2^60 可放入 Int64，使用原生乘法
function SeaFastMulMod(A, B, P: Int64): Int64; {$IFDEF SUPPORT_INLINE} inline; {$ENDIF}
begin
  Result := (A * B) mod P;
end;

// 小于 2^31 素数的快速模加
function SeaFastAddMod(A, B, P: Int64): Int64; {$IFDEF SUPPORT_INLINE} inline; {$ENDIF}
begin
  Result := A + B;
  if Result >= P then Result := Result - P;
end;

// 小于 2^31 素数的快速模减
function SeaFastSubMod(A, B, P: Int64): Int64; {$IFDEF SUPPORT_INLINE} inline; {$ENDIF}
begin
  Result := A - B;
  if Result < 0 then Result := Result + P;
end;

const
  // 小于 2^30 的最大素数，用作素数搜索起点
  SeaCRTPrimeStart: Int64 = 1073741789;
  SeaCRTBitsPerPrime = 30;

{$ELSE}
// 32 位：素数 < 2^15，A*B < 2^30 可放入 Cardinal，使用原生 32 位乘法
// 避免 32 位 CPU 上软件模拟的慢速 Int64 乘除法。
function SeaFastMulMod(A, B, P: Int64): Int64; {$IFDEF SUPPORT_INLINE} inline; {$ENDIF}
begin
  Result := (Cardinal(A) * Cardinal(B)) mod Cardinal(P);
end;

function SeaFastAddMod(A, B, P: Int64): Int64; {$IFDEF SUPPORT_INLINE} inline; {$ENDIF}
begin
  Result := Int64(Cardinal(A) + Cardinal(B));
  if Result >= P then Result := Result - P;
end;

function SeaFastSubMod(A, B, P: Int64): Int64; {$IFDEF SUPPORT_INLINE} inline; {$ENDIF}
begin
  Result := Int64(Cardinal(A)) - Int64(Cardinal(B));
  if Result < 0 then Result := Result + P;
end;

const
  // 小于 2^15 的最大素数，用作素数搜索起点
  SeaCRTPrimeStart: Int64 = 32749;
  SeaCRTBitsPerPrime = 15;

{$ENDIF}

// 计算 CRT 重构 Phi_L 所需的位数。
// 理论界限：H(Phi_L) ~ exp(6*L*ln(L))，位数：6*L*log2(L)。
// 经验拟合：实际位数 ≈ 6*L*log2(L) + 17*L（O(L) 项是显著的）。
// 公式 6*L*log2(L) + 20*L + 50 对所有实用 L 提供安全裕度。
//   L=5: 219b (实际157位），L=11：498位（实际421位）,
//   L=23: 1134b (实际1018位），L=29：1475位（实际1338位）,
//   L=53: 2931b (实际~2722位），L=97：5831位
function SeaCalcBitsNeeded(L: Integer): Integer;
var
  Log2L: Double;
begin
  if L <= 1 then
    Result := 100
  else
  begin
    Log2L := Ln(L) / Ln(2.0);
    Result := Trunc(6.0 * L * Log2L) + 20 * L + 50;
  end;
end;

// 使用类似筛法的批量方法计算 sigma_k(N) mod Prime
// 一次性预计算所有 1..MaxN 的 sigma：O(MaxN * log(MaxN))
procedure SeaBatchSigmaModP(var Sigmas: array of Int64; MaxN, K: Integer; Prime: Int64);
var
  D, M: Integer;
  PowD, Acc: Int64;
begin
  for D := 0 to MaxN do
    Sigmas[D] := 0;
  for D := 1 to MaxN do
  begin
    // PowD = D^K mod Prime（模幂运算）
    PowD := Int64NonNegativeMod(D, Prime);
    Acc := 1;
    M := K;
    while M > 0 do
    begin
      if (M and 1) = 1 then
        Acc := SeaFastMulMod(Acc, PowD, Prime);
      M := M shr 1;
      if M > 0 then
        PowD := SeaFastMulMod(PowD, PowD, Prime);
    end;
    // 将 PowD 加到 D 的所有倍数位置
    M := D;
    while M <= MaxN do
    begin
      Sigmas[M] := SeaFastAddMod(Sigmas[M], Acc, Prime);
      Inc(M, D);
    end;
  end;
end;

var
  SeaSigma3Cache: array of Int64;
  SeaSigma5Cache: array of Int64;
  SeaSigma3CachePrime: Int64 = 0;
  SeaSigma5CachePrime: Int64 = 0;
  SeaSigma3CacheMaxN: Integer = 0;
  SeaSigma5CacheMaxN: Integer = 0;

// 在原始数组 J[0..MaxDegree] 中计算 J(q) mod Prime
// J(q) = q * j(q) = 1 + 744q + 196884q^2 + ...
procedure SeaCalcJRaw(var J: array of Int64; MaxDegree: Integer; Prime: Int64);
var
  E4, E6, E4_3, E6_2, Delta, DeltaInv, T2: array of Int64;
  I, J2: Integer;
  Inv1728, Sum: Int64;
begin
  SetLength(E4, MaxDegree + 2);
  SetLength(E6, MaxDegree + 2);
  SetLength(E4_3, MaxDegree + 2);
  SetLength(E6_2, MaxDegree + 2);
  SetLength(Delta, MaxDegree + 2);
  SetLength(DeltaInv, MaxDegree + 2);

  // 批量计算 sigma_3 和 sigma_5
  if (SeaSigma3CachePrime <> Prime) or (SeaSigma3CacheMaxN < MaxDegree + 1) then
  begin
    SetLength(SeaSigma3Cache, MaxDegree + 2);
    SeaBatchSigmaModP(SeaSigma3Cache, MaxDegree + 1, 3, Prime);
    SeaSigma3CachePrime := Prime;
    SeaSigma3CacheMaxN := MaxDegree + 1;
  end;
  if (SeaSigma5CachePrime <> Prime) or (SeaSigma5CacheMaxN < MaxDegree + 1) then
  begin
    SetLength(SeaSigma5Cache, MaxDegree + 2);
    SeaBatchSigmaModP(SeaSigma5Cache, MaxDegree + 1, 5, Prime);
    SeaSigma5CachePrime := Prime;
    SeaSigma5CacheMaxN := MaxDegree + 1;
  end;

  // E4[n] = 240 * sigma_3(n) mod Prime
  E4[0] := 1;
  for I := 1 to MaxDegree + 1 do
    E4[I] := SeaFastMulMod(SeaSigma3Cache[I], 240, Prime);

  // E6[n] = -504 * sigma_5(n) mod Prime
  E6[0] := 1;
  for I := 1 to MaxDegree + 1 do
    E6[I] := SeaFastSubMod(0, SeaFastMulMod(SeaSigma5Cache[I], 504, Prime), Prime);

  // E4^3 截断到 MaxDegree+1（逐项乘法）
  for I := 0 to MaxDegree + 1 do
    E4_3[I] := 0;
  for I := 0 to MaxDegree + 1 do
  begin
    if E4[I] = 0 then Continue;
    for J2 := 0 to MaxDegree + 1 - I do
    begin
      if E4[J2] = 0 then Continue;
      E4_3[I + J2] := SeaFastAddMod(E4_3[I + J2], SeaFastMulMod(E4[I], E4[J2], Prime), Prime);
    end;
  end;
  // 再乘 E4 得到 E4^3
  // 目前 E4_3 = E4^2，需要再乘一次
  // 使用临时变量
  begin
    SetLength(T2, MaxDegree + 2);
    for I := 0 to MaxDegree + 1 do
      T2[I] := 0;
    for I := 0 to MaxDegree + 1 do
    begin
      if E4_3[I] = 0 then Continue;
      for J2 := 0 to MaxDegree + 1 - I do
      begin
        if E4[J2] = 0 then Continue;
        T2[I + J2] := SeaFastAddMod(T2[I + J2], SeaFastMulMod(E4_3[I], E4[J2], Prime), Prime);
      end;
    end;
    for I := 0 to MaxDegree + 1 do
      E4_3[I] := T2[I];
  end;

  // E6^2 截断计算
  for I := 0 to MaxDegree + 1 do
    E6_2[I] := 0;
  for I := 0 to MaxDegree + 1 do
  begin
    if E6[I] = 0 then Continue;
    for J2 := 0 to MaxDegree + 1 - I do
    begin
      if E6[J2] = 0 then Continue;
      E6_2[I + J2] := SeaFastAddMod(E6_2[I + J2], SeaFastMulMod(E6[I], E6[J2], Prime), Prime);
    end;
  end;

  // Delta = (E4^3 - E6^2) * 1728 的逆
  Inv1728 := CnInt64ModularInverse2(Int64NonNegativeMod(1728, Prime), Prime);
  for I := 0 to MaxDegree + 1 do
    Delta[I] := SeaFastMulMod(SeaFastSubMod(E4_3[I], E6_2[I], Prime), Inv1728, Prime);

  // Delta / q = 右移一位
  for I := 0 to MaxDegree do
    Delta[I] := Delta[I + 1];
  Delta[MaxDegree + 1] := 0;

  // 通过牛顿迭代计算 DeltaInv = (Delta/q)^(-1) mod x^(MaxDegree+1)
  DeltaInv[0] := CnInt64ModularInverse2(Delta[0], Prime);
  for I := 1 to MaxDegree do
  begin
    Sum := 0;
    for J2 := 1 to I do
    begin
      if (Delta[J2] = 0) or (DeltaInv[I - J2] = 0) then Continue;
      Sum := SeaFastAddMod(Sum, SeaFastMulMod(Delta[J2], DeltaInv[I - J2], Prime), Prime);
    end;
    DeltaInv[I] := SeaFastMulMod(SeaFastSubMod(0, Sum, Prime), DeltaInv[0], Prime);
  end;

  // J(q) = E4^3 * DeltaInv 截断到 MaxDegree
  for I := 0 to MaxDegree do
    J[I] := 0;
  for I := 0 to MaxDegree do
  begin
    if E4_3[I] = 0 then Continue;
    for J2 := 0 to MaxDegree - I do
    begin
      if DeltaInv[J2] = 0 then Continue;
      J[I + J2] := SeaFastAddMod(J[I + J2], SeaFastMulMod(E4_3[I], DeltaInv[J2], Prime), Prime);
    end;
  end;
end;

// 使用原始 Int64 数组计算经典模多项式 Phi_L mod Prime
// 所有多项式运算使用普通数组以获得最大速度.
function CnGenerateClassicalModularPolynomialModP(Res: TCnInt64BiPolynomial;
  L: Integer; Prime: Int64): Boolean;
var
  N, I, K, D, M, U, V, MaxY, J2: Integer;
  J_q: array of Int64;
  H: array of array of Int64;  // H[k][i] = J(q)^k 中 q^i 的系数
  PmArr: array of Int64;
  Pm_Poly: array of array of Int64;
  Sm_Poly: array of array of Int64;  // Sm_Poly[k][v]
  SmDeg: array of Integer;
  PmDeg: array of Integer;
  T64, Sum: Int64;
  HTemp: array of Int64;
  PrimeL: Int64;
begin
  Result := False;
  if Res = nil then Exit;
  if L < 1 then Exit;
  if (L > 1) and not CnUInt32IsPrime(L) then Exit;

  if L = 1 then
  begin
    Res.SetZero;
    Res.SafeValue[1, 0] := 1;
    Res.SafeValue[0, 1] := Int64NonNegativeMod(Prime - 1, Prime);
    Res.CorrectTop;
    Result := True;
    Exit;
  end;

  N := L * (L + 1);
  PrimeL := Int64NonNegativeMod(L, Prime);

  // 计算 J(q) mod Prime
  SetLength(J_q, N + 1);
  SeaCalcJRaw(J_q, N, Prime);

  // 使用截断乘法计算 H[k] = J(q)^k，其中 k = 0..N
  // H[k][i] 中 i = 0..N
  SetLength(H, N + 1);
  for K := 0 to N do
  begin
    SetLength(H[K], N + 1);
    for I := 0 to N do
      H[K][I] := 0;
  end;

  // H[0] = 1
  H[0][0] := 1;

  // H[k] = H[k-1] * J(q) 截断到度数 N
  SetLength(HTemp, N + 1);
  for K := 1 to N do
  begin
    // HTemp = H[K-1] * J_q mod x^(N+1)
    for I := 0 to N do
      HTemp[I] := 0;
    for I := 0 to N do
    begin
      if H[K - 1][I] = 0 then Continue;
      J2 := N - I;
      for D := 0 to J2 do
      begin
        if J_q[D] = 0 then Continue;
        HTemp[I + D] := SeaFastAddMod(HTemp[I + D], SeaFastMulMod(H[K - 1][I], J_q[D], Prime), Prime);
      end;
    end;
    // 复制到 H[K]
    for I := 0 to N do
      H[K][I] := HTemp[I];
  end;

  // 计算 Pm_Poly[M]，其中 M = 1..L+1
  SetLength(PmDeg, L + 2);
  SetLength(SmDeg, L + 2);
  SetLength(Sm_Poly, L + 2);
  SetLength(PmArr, 0); // 将根据 M 调整大小

  // 首先计算所有 Pm_Poly 并存储为 H 类数组的行
  // Pm_Poly[M] 度数为 M*L
  // 将 Pm_Poly 临时存储在 Sm_Poly 中... 不，使用单独数组
  // 实际上，在 Sm_Poly 计算过程中即时计算 Pm_Poly[M]
  // 以节省内存。但 Sm_Poly 递推需要 Pm_Poly[1..K]，所以需要
  // 全部存储。

  SetLength(Pm_Poly, L + 2);

  for M := 1 to L + 1 do
  begin
    SetLength(PmArr, M * L + 1);
    for I := 0 to M * L do
      PmArr[I] := 0;

    for I := -M * L to 0 do
    begin
      Sum := 0;
      if (I mod L = 0) and (I div L >= -M) then
        Sum := SeaFastAddMod(Sum, H[M][(I div L) + M], Prime);
      if (I * L >= -M) then
      begin
        T64 := SeaFastMulMod(H[M][I * L + M], PrimeL, Prime);
        Sum := SeaFastAddMod(Sum, T64, Prime);
      end;
      PmArr[I + M * L] := Sum;
    end;

    SetLength(Pm_Poly[M], M * L + 1);
    PmDeg[M] := M * L;

    for D := M * L downto 0 do
    begin
      T64 := PmArr[-D + M * L];
      Pm_Poly[M][D] := T64;

      if T64 <> 0 then
      begin
        for I := -D to 0 do
        begin
          if H[D][I + D] <> 0 then
          begin
            Sum := SeaFastMulMod(T64, H[D][I + D], Prime);
            PmArr[I + M * L] := SeaFastSubMod(PmArr[I + M * L], Sum, Prime);
          end;
        end;
      end;
    end;
  end;

  // 使用牛顿递推计算 Sm_Poly
  // Sm_Poly[K] = (1/K) * Σ_{I=1}^{K} (-1)^(I-1) * Sm_Poly[K-I] * Pm_Poly[I]
  SetLength(Sm_Poly, L + 2);
  SmDeg[0] := 0;
  SetLength(Sm_Poly[0], 1);
  Sm_Poly[0][0] := 1;

  for K := 1 to L + 1 do
  begin
    // 确定 Sm_Poly[K] 的最大度数
    SmDeg[K] := 0;
    for I := 1 to K do
    begin
      if SmDeg[K - I] + PmDeg[I] > SmDeg[K] then
        SmDeg[K] := SmDeg[K - I] + PmDeg[I];
    end;
    SetLength(Sm_Poly[K], SmDeg[K] + 1);
    for I := 0 to SmDeg[K] do
      Sm_Poly[K][I] := 0;

    for I := 1 to K do
    begin
      // Sm_Poly[K] += (-1)^(I-1) * Sm_Poly[K-I] * Pm_Poly[I]
      for D := 0 to SmDeg[K - I] do
      begin
        if Sm_Poly[K - I][D] = 0 then Continue;
        for J2 := 0 to PmDeg[I] do
        begin
          if Pm_Poly[I][J2] = 0 then Continue;
          T64 := SeaFastMulMod(Sm_Poly[K - I][D], Pm_Poly[I][J2], Prime);
          if (I - 1) mod 2 = 1 then
            Sm_Poly[K][D + J2] := SeaFastSubMod(Sm_Poly[K][D + J2], T64, Prime)
          else
            Sm_Poly[K][D + J2] := SeaFastAddMod(Sm_Poly[K][D + J2], T64, Prime);
        end;
      end;
    end;

    // 除以 K：乘 K^(-1) mod Prime
    T64 := CnInt64ModularInverse2(Int64NonNegativeMod(K, Prime), Prime);
    for I := 0 to SmDeg[K] do
      Sm_Poly[K][I] := SeaFastMulMod(Sm_Poly[K][I], T64, Prime);
  end;

  // 将结果装配到 TCnInt64BiPolynomial 中
  Res.SetZero;
  MaxY := 0;
  for K := 0 to L + 1 do
    if SmDeg[K] > MaxY then MaxY := SmDeg[K];
  Res.MaxXDegree := L + 1;
  Res.MaxYDegree := MaxY;

  for K := 0 to L + 1 do
  begin
    U := L + 1 - K;
    for V := 0 to SmDeg[K] do
    begin
      if Sm_Poly[K][V] <> 0 then
      begin
        if K mod 2 = 1 then
          Res.SafeValue[U, V] := SeaFastSubMod(0, Sm_Poly[K][V], Prime)
        else
          Res.SafeValue[U, V] := Sm_Poly[K][V];
      end;
    end;
  end;
  Res.CorrectTop;

  Result := True;
end;

// 找到小于给定数的下一个素数（用于 CRT 素数选取）
function SeaFindNextPrimeBelow(N: Int64): Int64;
var
  Candidate: Int64;
begin
  Result := 0;
  if N < 3 then Exit;
  Candidate := N;
  if Candidate mod 2 = 0 then Candidate := Candidate - 1;
  while Candidate >= 3 do
  begin
    if CnUInt32IsPrime(Cardinal(Candidate)) then
    begin
      Result := Candidate;
      Exit;
    end;
    Candidate := Candidate - 2;
  end;
end;

// 使用 CRT 方法计算经典模多项式
function CnGenerateClassicalModularPolynomialCRT(Res: TCnBigNumberBiPolynomial; L: Integer): Boolean;
var
  // 小 L：委托给直接方法
  I, K, MaxX, MaxY: Integer;
  Prime: Int64;
  BitsNeeded, BitsCovered: Integer;
  Candidate: Int64;
  Primes: TCnInt64List;
  ModResults: TObjectList;  // 管理 TCnInt64BiPolynomial 对象
  ModRes: TCnInt64BiPolynomial;
  // 每个系数的 CRT 状态
  V, M, Tmp, Tmp2: TCnBigNumber;
  VModP, Diff, InvM, T, T1: Int64;
  U, VIdx: Integer;
begin
  Result := False;
  if (Res = nil) or (L < 1) then Exit;

  // 对于小 L，使用直接 BigNumber 方法
  if L < CN_SEA_CRT_THRESHOLD then
  begin
    Result := CnGenerateClassicalModularPolynomial(Res, L);
    Exit;
  end;

  if (L > 1) and not CnUInt32IsPrime(L) then Exit;

  // L=1 特殊处理
  if L = 1 then
  begin
    Result := CnGenerateClassicalModularPolynomial(Res, L);
    Exit;
  end;

  Primes := TCnInt64List.Create;
  ModResults := TObjectList.Create(True);
  V := TCnBigNumber.Create;
  M := TCnBigNumber.Create;
  Tmp := TCnBigNumber.Create;
  Tmp2 := TCnBigNumber.Create;
  try
    // 高度上界：理论公式 6*L*log2(L) + 20*L + 50
    // 详见 SeaCalcBitsNeeded 的推导与验证数据。
    BitsNeeded := SeaCalcBitsNeeded(L);
    Candidate := SeaCRTPrimeStart;
    BitsCovered := 0;

    while BitsCovered < BitsNeeded do
    begin
      Prime := SeaFindNextPrimeBelow(Candidate);
      if Prime = 0 then
        raise Exception.Create('Cannot Find Enough Primes for CRT');

      // 跳过整除 1728 (= 2^6 * 3^3) 或 <= L+1 的素数
      if (Prime <= L + 1) or (Prime <= 1728) then
      begin
        Candidate := Prime - 2;
        Continue;
      end;

      Primes.Add(Prime);
      BitsCovered := BitsCovered + SeaCRTBitsPerPrime;
      Candidate := Prime - 2;

      if Primes.Count > 500 then
        raise Exception.Create('Too Many Primes Needed, L may be Too Large');
    end;

    // 对每个素数 p_i 计算 Phi_L mod p_i
    for I := 0 to Primes.Count - 1 do
    begin
      ModRes := TCnInt64BiPolynomial.Create;
      if not CnGenerateClassicalModularPolynomialModP(ModRes, L, Primes[I]) then
      begin
        ModRes.Free;
        Exit;
      end;
      ModResults.Add(ModRes);
    end;

    // 确定结果的维度
    MaxX := L + 1;
    MaxY := 0;
    for I := 0 to ModResults.Count - 1 do
    begin
      ModRes := TCnInt64BiPolynomial(ModResults[I]);
      if ModRes.MaxYDegree > MaxY then
        MaxY := ModRes.MaxYDegree;
    end;

    // 初始化结果
    Res.SetZero;
    Res.MaxXDegree := MaxX;
    Res.MaxYDegree := MaxY;

    // 对每个系数 (U, V) 进行 CRT 重构
    for U := 0 to MaxX do
    begin
      for VIdx := 0 to MaxY do
      begin
        // 增量 CRT：
        // V = v_0 mod p_0，M = p_0
        // 对每个后续素数 p_k：
        //   t = (v_k - V mod p_k) * M^(-1) mod p_k
        //   V = V + M * t
        //   M = M * p_k

        V.SetZero;
        M.SetWord(Cardinal(Primes[0]));

        // 取 v_0 = ModResults[0].SafeValue[U, VIdx]
        V.SetWord(Cardinal(TCnInt64BiPolynomial(ModResults[0]).SafeValue[U, VIdx]));

        for K := 1 to Primes.Count - 1 do
        begin
          Prime := Primes[K];
          ModRes := TCnInt64BiPolynomial(ModResults[K]);

          // v_k = ModRes.SafeValue[U, VIdx]
          // VModP = V mod Prime
          VModP := BigNumberModWord(V, TCnBigNumberElement(Prime));

          // Diff = (v_k - VModP) mod Prime
          Diff := Int64NonNegativeMod(ModRes.SafeValue[U, VIdx] - VModP, Prime);

          if Diff = 0 then
          begin
            // V 在模 Prime 下已经正确，只需扩展 M
            BigNumberMulWord(M, TCnBigNumberElement(Prime));
            Continue;
          end;

          // InvM = M^(-1) mod Prime
          // M mod Prime
          T1 := BigNumberModWord(M, TCnBigNumberElement(Prime));
          InvM := CnInt64ModularInverse2(T1, Prime);

          // T = Diff * InvM mod Prime
          T := Int64NonNegativeMulMod(Diff, InvM, Prime);

          // V = V + M * T
          BigNumberSetInt64(Tmp, T);
          BigNumberMul(Tmp2, M, Tmp);
          BigNumberAdd(V, V, Tmp2);

          // M = M * Prime
          BigNumberMulWord(M, TCnBigNumberElement(Prime));
        end;

        // 处理符号：如果 V > M/2，则令 V = V - M
        BigNumberShiftRightOne(Tmp, M);  // Tmp = M / 2
        if BigNumberCompare(V, Tmp) > 0 then
          BigNumberSub(V, V, M);

        // 保存结果
        if not V.IsZero then
          BigNumberCopy(Res.SafeValue[U, VIdx], V);
      end;
    end;

    Res.CorrectTop;
    Result := True;
  finally
    Tmp2.Free;
    Tmp.Free;
    M.Free;
    V.Free;
    ModResults.Free;
    Primes.Free;
  end;
end;

function CnGenerateClassicalModularPolynomial(Res: TCnBigNumberBiPolynomial; L: Integer): Boolean;
var
  N, I, K, D, M, U, V, MaxY: Integer;
  J_q, PolyT: TCnBigNumberPolynomial;
  H: array of TCnBigNumberPolynomial;
  Pm_Poly, Sm_Poly: array of TCnBigNumberPolynomial;
  PmArr: array of TCnBigNumber;
  T, Sum, Coeff: TCnBigNumber;
begin
  // 对于 L >= CN_SEA_CRT_THRESHOLD，使用 CRT 方法获得约 1000 倍提速
  if L >= CN_SEA_CRT_THRESHOLD then
  begin
    Result := CnGenerateClassicalModularPolynomialCRT(Res, L);
    Exit;
  end;

  Result := False;
  if Res = nil then Exit;
  if L < 1 then Exit;

  // SEA 算法只需素数 L 的模多项式，合数 L 的模多项式计算方法不同
  // （需考虑中间等环，多项式次数为 psi(N) = N*prod(1+1/p) 而非 L+1）
  // 此处仅支持 L=1 和素数 L，避免合数输入产生静默错误
  if (L > 1) and not CnUInt32IsPrime(L) then Exit;

  // L=1: Phi_1(X, Y) = X - Y
  if L = 1 then
  begin
    Res.SetZero;
    Res.SafeValue[1, 0].SetOne;
    Res.SafeValue[0, 1].SetWord(1);
    Res.SafeValue[0, 1].Negate;
    Res.CorrectTop;
    Result := True;
    Exit;
  end;

  N := L * (L + 1);

  J_q := TCnBigNumberPolynomial.Create;
  T := TCnBigNumber.Create;
  Sum := TCnBigNumber.Create;
  Coeff := TCnBigNumber.Create;
  PolyT := TCnBigNumberPolynomial.Create;
  try
    CalcJ(J_q, N);

    SetLength(H, N + 1);
    for K := 0 to N do
    begin
      H[K] := TCnBigNumberPolynomial.Create;
      H[K].SetZero;
      H[K].MaxDegree := N;
    end;

    // H[0](q) = 1
    H[0][0].SetWord(1);

    // H[k](q) = H[k-1](q) * j(q)，截断到 N 次
    // H[k][j] 是 q^(j-k) 的系数，J_q[j] 是 q^(j-1) 的系数
    // 多项式乘积 H[k-1] * J_q 直接给出 H[k][j] = product[j]
    // （移位相互抵消：q^(j-(k-1)) * q^(n-1) = q^(j+n-k)，因此 j+n=k+i，即 H[k][i+k]）
    // 使用 BigNumberPolynomialMulTrunc 代替手动三层循环以提高效率
    // （跳过零项、复用对象并改善内存访问）
    for K := 1 to N do
      BigNumberPolynomialMulTrunc(H[K], H[K - 1], J_q, N);

    SetLength(Pm_Poly, L + 2);
    for M := 1 to L + 1 do
    begin
      SetLength(PmArr, M * L + 1);
      for I := -M * L to 0 do
      begin
        Sum.SetZero;
        if (I mod L = 0) and (I div L >= -M) then
        begin
          BigNumberAdd(Sum, Sum, H[M][(I div L) + M]);
        end;
        if (I * L >= -M) then
        begin
          BigNumberCopy(T, H[M][I * L + M]);
          BigNumberMulWord(T, L);
          BigNumberAdd(Sum, Sum, T);
        end;
        PmArr[I + M * L] := TCnBigNumber.Create;
        BigNumberCopy(PmArr[I + M * L], Sum);
      end;

      Pm_Poly[M] := TCnBigNumberPolynomial.Create;
      Pm_Poly[M].MaxDegree := M * L;
      for D := M * L downto 0 do
      begin
        BigNumberCopy(Coeff, PmArr[-D + M * L]);
        BigNumberCopy(Pm_Poly[M][D], Coeff);

        for I := -D to 0 do
        begin
          BigNumberMul(T, Coeff, H[D][I + D]);
          BigNumberSub(PmArr[I + M * L], PmArr[I + M * L], T);
        end;
      end;

      for I := 0 to M * L do
        PmArr[I].Free;
    end;

    SetLength(Sm_Poly, L + 2);
    Sm_Poly[0] := TCnBigNumberPolynomial.Create;
    Sm_Poly[0].MaxDegree := 0;
    Sm_Poly[0][0].SetWord(1);

    for K := 1 to L + 1 do
    begin
      Sm_Poly[K] := TCnBigNumberPolynomial.Create;
      Sm_Poly[K].SetZero;

      for I := 1 to K do
      begin
        BigNumberPolynomialMul(PolyT, Sm_Poly[K - I], Pm_Poly[I]);
        if (I - 1) mod 2 = 1 then
          BigNumberPolynomialSub(Sm_Poly[K], Sm_Poly[K], PolyT)
        else
          BigNumberPolynomialAdd(Sm_Poly[K], Sm_Poly[K], PolyT);
      end;

      T.SetWord(K);
      BigNumberPolynomialDivBigNumber(Sm_Poly[K], T);
    end;

    Res.SetZero;
    MaxY := 0;
    for K := 0 to L + 1 do
      if Sm_Poly[K].MaxDegree > MaxY then MaxY := Sm_Poly[K].MaxDegree;
    Res.MaxXDegree := L + 1;
    Res.MaxYDegree := MaxY;

    for K := 0 to L + 1 do
    begin
      U := L + 1 - K;
      for V := 0 to Sm_Poly[K].MaxDegree do
      begin
        if not Sm_Poly[K][V].IsZero then
        begin
          BigNumberCopy(Res.SafeValue[U, V], Sm_Poly[K][V]);
          if K mod 2 = 1 then
            Res.SafeValue[U, V].Negate;
        end;
      end;
    end;
    Res.CorrectTop;
  finally
    if Length(Sm_Poly) > 0 then
      for K := 0 to L + 1 do
        if Sm_Poly[K] <> nil then Sm_Poly[K].Free;
    if Length(Pm_Poly) > 0 then
      for K := 1 to L + 1 do
        if Pm_Poly[K] <> nil then Pm_Poly[K].Free;
    if Length(H) > 0 then
      for K := 0 to N do
        if H[K] <> nil then H[K].Free;

    PolyT.Free;
    Coeff.Free;
    Sum.Free;
    T.Free;
    J_q.Free;
  end;

  Result := True;
end;

procedure SaveModularPolynomialCoefficientsToText(P: TCnBigNumberBiPolynomial; Res: TStrings);
var
  I, J: Integer;
  YList: TCnSparseBigNumberList;
  CoeffIJ, CoeffJI: TCnBigNumber;
begin
  if (P = nil) or (Res = nil) then
    Exit;

  // 第一遍：输出所有非零系数
  for I := 0 to P.MaxXDegree do
  begin
    YList := P.YFactorsList[I];
    for J := 0 to YList.Count - 1 do
    begin
      if I >= YList[J].Exponent then
        Res.Add(Format('[%d,%d] %s', [I, YList[J].Exponent, YList[J].Value.ToDec]));
    end;
  end;

  // 第二遍：验证对称位置 [i,j] 与 [j,i] 的系数是否相等
  for I := 0 to P.MaxXDegree do
  begin
    YList := P.YFactorsList[I];
    for J := 0 to YList.Count - 1 do
    begin
      // 跳过对角线 [i,i]，只检查 i <> j
      if YList[J].Exponent = I then Continue;

      // 用 ReadonlyValue 安全读取 [j,i]
      CoeffIJ := YList[J].Value;
      CoeffJI := P.ReadonlyValue[YList[J].Exponent, I];

      if BigNumberCompare(CoeffIJ, CoeffJI) <> 0 then
        raise Exception.CreateFmt(
          'PrintModularPolynomialCoefficients: NOT Equal! [%d,%d]=%s vs [%d,%d]=%s',
          [I, YList[J].Exponent, CoeffIJ.ToDec,
           YList[J].Exponent, I, CoeffJI.ToDec]);
    end;
  end;
end;

function LoadModularPolynomialCoefficientsFromText(Res: TCnBigNumberBiPolynomial;
  Lines: TStrings): Boolean;
var
  I, M, N, SpPos, Comma: Integer;
  Line, Key, ValStr: string;
  Coeff: TCnBigNumber;
begin
  Result := False;
  if (Res = nil) or (Lines = nil) then Exit;
  Res.SetZero;

  Coeff := TCnBigNumber.Create;
  try
    for I := 0 to Lines.Count - 1 do
    begin
      Line := Trim(Lines[I]);
      if Line = '' then Continue;

      // 解析“[m,n] 数值”格式
      SpPos := Pos('] ', Line);
      if SpPos = 0 then Continue;
      Key := Copy(Line, 1, SpPos);  // [m,n]
      ValStr := Trim(Copy(Line, SpPos + 1, MaxInt));
      if ValStr = '' then Continue;

      // 从 [m,n] 提取 m 和 n
      Key := StringReplace(Key, '[', '', [rfReplaceAll]);
      Key := StringReplace(Key, ']', '', [rfReplaceAll]);
      Key := StringReplace(Key, ' ', '', [rfReplaceAll]);
      Comma := Pos(',', Key);
      if Comma = 0 then Continue;
      M := StrToInt(Copy(Key, 1, Comma - 1));
      N := StrToInt(Copy(Key, Comma + 1, MaxInt));

      Coeff.SetDec(ValStr);
      // 设置 [M, N]（SafeValue 会自动扩展维度）
      BigNumberCopy(Res.SafeValue[M, N], Coeff);
      // 同时填充对称位置 [N, M]，对角线除外
      if M <> N then
        BigNumberCopy(Res.SafeValue[N, M], Coeff);
      Result := True;
    end;
  finally
    Coeff.Free;
  end;
end;

// ==================== F_p 的 Montgomery 形式与 F_p[x]/(f) 的模乘、模幂 ====================
// SEA 的时间几乎都花在 F_p[x]/(f) 的模幂上：判定素数类型时 f 是 ΦL(j, Y)，次数 L+1；
// 求特征值时 f 是核多项式 h(x)，次数 (L-1)/2。通用的 TCnBigNumberPolynomial 每个系数
// 是一个堆上的对象，乘法和约简还要经过对象池与多次多项式拷贝，真正做乘法的时间不到一半。
// 这里把系数排成一维的 64 位字数组来做：
//   - 系数取 Montgomery 形式。卷积时先把各项乘积累加成两倍宽的数，最后每项约简一次；
//   - 约简用 Barrett：商取 ((P div x^(N-1))·(x^(2N) div f)) div x^(N+1)，与真正的商相差不超过 1，
//     差的 1 由 P - q·f 的 x^N 项系数给出。两次乘法都只算用得到的那个三角形，
//     各是 N^2/2 次域乘，所以一次模乘约 2·N^2 次域乘；
//   - 平方只算 i < j 的那一半，整体加倍后补上对角项。
// 只在 64 位平台上真正干活，其余平台以及 f 不是首一、p 太大时 Valid 为 False，
// 调用的一方改用通用的实现。

const
  // p 至多占多少个 64 位字（2048 位），超过的话不用这里的方式
  CN_SEA_MAX_NW = 32;
  // 模多项式的次数超过它时模乘用 Karatsuba 算法，分治到这么多项为止
  CN_SEA_KARA_MIN = 32;

type
{$IFDEF CPU64BITS}
  TSeaWords = array of UInt64;
  TSeaWordArr = array[0..MaxInt div SizeOf(UInt64) - 1] of UInt64;
  PSeaWord = ^TSeaWordArr;
  // 一个数 a 的 Montgomery 形式是 a·R mod p（R = 2^(64·Nw)），占 Nw 个字。两个 Montgomery 形式
  // 相乘再乘 R^(-1) 还是 Montgomery 形式，加减法与普通形式的一样
  TSeaField = record
    Nw: Integer;                                  // p 占的字数
    PInv: UInt64;                                 // -p^(-1) mod 2^64
    P: array[0..CN_SEA_MAX_NW - 1] of UInt64;     // p
    R: array[0..CN_SEA_MAX_NW - 1] of UInt64;     // Montgomery 形式的 1
    R2: array[0..CN_SEA_MAX_NW - 1] of UInt64;    // R^2 mod p，普通形式乘它就成了 Montgomery 形式
    Prime: TCnBigNumber;                          // p，不属于这个记录
  end;
{$ELSE}
  // 32 位平台上用不到这些量，声明出来只是让下面的类在各平台上都齐全
  TSeaWords = array of Cardinal;
  TSeaWordArr = array[0..MaxInt div SizeOf(Cardinal) - 1] of Cardinal;
  PSeaWord = ^TSeaWordArr;
{$ENDIF}

  TCnSeaFastRing = class
  {* F_p[x]/(f) 的一个实例：固定的素数 p、首一的模多项式 f，以及做模乘要用的预处理量。}
  private
    FNw: Integer;                      // p 占的 64 位字数
    FWc: Integer;                      // 累加器的字数：2·Nw + 2
    FPInv: TUInt64;                    // -p^(-1) mod 2^64
    FPrime: TCnBigNumber;
    FModulus: TCnBigNumberPolynomial;  // 首一的 f
    FP: TSeaWords;                     // p
    FOne: TSeaWords;                   // Montgomery 形式的 1，即 2^(64·Nw) mod p
    FPlainOne: TSeaWords;              // 普通形式的 1
    FR2: TSeaWords;                    // 2^(128·Nw) mod p，把普通形式化成 Montgomery 形式时乘它
    FF: TSeaWords;                     // f 的 N+1 个系数的 Montgomery 形式
    FMu: TSeaWords;                    // mu = x^(2N) div f 的 N+1 个系数的 Montgomery 形式
    FPow: TSeaWords;                   // x^p mod f 的 0 到 N-1 次幂的 Montgomery 形式，每项 N·Nw 个字，FrobeniusTable 里才分配
    FGcd: TSeaWords;                   // 欧几里得算法的工作区，11 个槽，每槽 N+1 项
    FWork: TSeaWords;                  // 模乘的工作区，4N+2 个累加器
    FA, FB, FSqr, FAcc, FTable: TSeaWords;   // 模乘与模幂的缓冲；FA、FB 还给 gcd、带余除法用，各有 N+1 项
    FTmpOut: array[0..31] of TUInt64;
    FTmpW: TSeaWords;                   // 给单元内的过程用的 5 个临时环元素，每个占 N·Nw 个字
    FKaraIn, FKaraOut, FKaraTmp: TSeaWords;   // Karatsuba 乘法与它做的 Barrett 约简用的缓冲，次数大时才分配
    FZero: TSeaWords;                   // 普通形式的 0，取负时当被减数
    FTmpA, FTmpB: TCnBigNumber;
    FValid: Boolean;
    function Setup: Boolean;
    function BigToWords(B: TCnBigNumber; W: PSeaWord; NoMod: Boolean = False): Boolean;
    procedure WordsToBig(W: PSeaWord; B: TCnBigNumber);
    procedure MontgomeryMul(A, B, C: PSeaWord);
    procedure Reduce(T: PSeaWord);
    procedure SubMod(A, B, R: PSeaWord);
    procedure AddMod(A, B, R: PSeaWord);
    procedure SquareToWork(A: PSeaWord; Count: Integer; Work: PSeaWord);
    procedure SmallMul(A, B: PSeaWord; Count: Integer; Square: Boolean; R, Work: PSeaWord);
    function KaraTmpWords(Count: Integer): Integer;
    procedure KaraMul(A, B: PSeaWord; Count: Integer; Square: Boolean; R, Tmp: PSeaWord);
    procedure BarrettWords(T, R: PSeaWord);
    procedure SeriesInverse;
    procedure MulByY2(R, A, Y2W: PSeaWord);
    procedure Convolve(A: PSeaWord; SA, NA: Integer; B: PSeaWord; SB, NB: Integer;
      Mlo, Mhi: Integer; Work: PSeaWord);
    procedure MulCore(A, B: PSeaWord; Square: Boolean; R: PSeaWord);
    procedure BarrettCore(T, R: PSeaWord);
    procedure ComposeCore(V, Tab, R: PSeaWord);
    function GcdSlot(I: Integer): PSeaWord;
    function Degree(W: PSeaWord; MaxD: Integer): Integer;
    function InvCoeff(Dst, Src: PSeaWord): Boolean;
    function PolyDivMod(Q, R: PSeaWord; DA: Integer; B: PSeaWord; DB: Integer;
      InvLead: PSeaWord): Integer;
    procedure PowerCore(Exp: TCnBigNumber; Base, R: PSeaWord);
    function PolyToWords(Src: TCnBigNumberPolynomial; Count: Integer; Dst: PSeaWord): Boolean;
    procedure WordsToPoly(Src: PSeaWord; Count: Integer; Res: TCnBigNumberPolynomial);
  public
    constructor Create(F: TCnBigNumberPolynomial; Prime: TCnBigNumber);
    {* 按 f 与 p 建立预处理量。f 必须首一；用不了这种方式时 Valid 为 False。}
    destructor Destroy; override;
    {* 释放预处理量}
    function Valid: Boolean;
    {* 这种方式能不能用：64 位平台、f 首一、p 是奇数且不超过 2048 位时为 True}
    function Power(Res, Base: TCnBigNumberPolynomial; Exp: TCnBigNumber): Boolean;
    {* 在商环中计算 Base 的 Exp 次幂写入 Res。Base 的次数可以不小于 f 的，先对 f 取模。}
    function Mul(Res, A, B: TCnBigNumberPolynomial): Boolean;
    {* 在商环中计算 A·B 写入 Res。A、B 的次数必须小于 f 的次数。}
    function FrobeniusTable(R1: TCnBigNumberPolynomial): Boolean;
    {* 记住 q = R1 mod f，R1 的次数必须小于 f 的次数。之后 FrobeniusStep 计算的是
       把 q 代入 x 之后的结果。}
    function FrobeniusStep(Res, V: TCnBigNumberPolynomial): Boolean;
    {* Res := V(q) mod f，q 是 FrobeniusTable 记下的多项式，V 的次数必须小于 f 的次数。
       V 的系数在 F_p 中时 V(q) = V(X^p)，所以连续调用它依次得到 V(X^p)、V(X^(p^2))……}
    function Gcd(Res, A, B: TCnBigNumberPolynomial): Boolean;
    {* Res := A 与 B 的首一最大公因式，两者都是零时 Res 是零。这是多项式之间的运算，不是环里的：
       A、B 的次数可以到 f 的次数（f 自己也行），Res 可以与 A 或 B 是同一个多项式。f 是首一的，
       所以结果与在整系数多项式环里做欧几里得算法得到的一样}
    function Inverse(Res, A: TCnBigNumberPolynomial): Boolean;
    {* Res := A 在 F_p[x]/(f) 中的逆，A 与 f 不互素时返回 False。A 的次数必须小于 f 的次数}
    // ---- 以字数组为形式的那一半：环元素是 N 个系数的 Montgomery 形式，连着放，占 ItemWords 个字 ----
    function ItemWords: Integer;
    {* 环里的一个元素占的字数（f 的次数乘以 p 占的字数）}
    function PolyWords: Integer;
    {* 一个次数不超过 f 的次数的多项式占的字数（f 的次数加 1，再乘以 p 占的字数）。
       gcd、带余除法是多项式之间的运算，它们的字数组都用这个长度}
    function Buffer(I: Integer): PSeaWord;
    {* 第 I 个临时多项式（0 <= I <= 4），内容随时会被下一次调用改掉。只在一次运算的中间结果上用}
    function ToWords(Src: TCnBigNumberPolynomial; Dst: PSeaWord): Boolean;
    {* 多项式的前 N 项化成 Montgomery 形式，不够的补 0。各项必须已经小于 p}
    procedure FromWords(Src: PSeaWord; Res: TCnBigNumberPolynomial);
    {* 环元素化回普通形式的系数写入 Res}
    procedure ZeroWords(Dst: PSeaWord);
    procedure CopyWords(Dst, Src: PSeaWord);
    {* Dst := Src，两块不能重叠}
    procedure PowerWords(R, Base: PSeaWord; Exp: TCnBigNumber);
    {* R := Base 的 Exp 次幂。R 可以与 Base 是同一块}
    procedure MulWords(R, A, B: PSeaWord; Square: Boolean = False);
    {* R := A·B，Square 为 True 时算 A^2。R 可以与 A 或 B 是同一块}
    procedure AddWords(R, A, B: PSeaWord);
    {* R := A + B}
    procedure SubWords(R, A, B: PSeaWord);
    {* R := A - B}
    procedure NegWords(R, A: PSeaWord);
    {* R := -A}
    function IsZeroWords(A: PSeaWord): Boolean;
    function EqualWords(A, B: PSeaWord): Boolean;
    function InverseWords(Dst, Src: PSeaWord): Boolean;
    {* Dst := Src 的逆，Src 与 f 不互素时返回 False 且不改 Dst。Dst 可以与 Src 是同一块}
    function GcdWords(Res, A, B: PSeaWord): Boolean;
    {* Res := A 与 B 的首一最大公因式（Montgomery 形式），三者都是 PolyWords 个字，
       两者都是零时 Res 是零。Res 可以与 A 或 B 是同一块}
    function ToPolyWords(Src: TCnBigNumberPolynomial; Dst: PSeaWord): Boolean;
    {* 次数不超过 f 的次数的多项式化成 Montgomery 形式，共 f 的次数加 1 项，不够的补 0。
       各项必须已经小于 p}
    procedure FromPolyWords(Src: PSeaWord; Res: TCnBigNumberPolynomial);
    {* PolyWords 个字的 Montgomery 形式化回普通形式的系数写入 Res}
    function DivModWords(Q, R, A, B: PSeaWord): Boolean;
    {* 带余除法，A、R、Q 都是 PolyWords 个字：R := A mod B，Q 为 nil 时不算商，否则 Q := A div B。
       B 不能是零，它的首项系数不必是 1。R 可以与 A 是同一块，Q 不能与 A、B 重叠}
  end;

{$IFDEF CPU64BITS}

function SeaAt(P: PSeaWord; K: Integer): PSeaWord; {$IFDEF SUPPORT_INLINE} inline; {$ENDIF}
begin
  Result := PSeaWord(PAnsiChar(P) + K * SizeOf(UInt64));
end;

// 前 C 个字是否全为 0
function SeaIsZero(W: PSeaWord; C: Integer): Boolean; {$IFDEF SUPPORT_INLINE} inline; {$ENDIF}
var
  I: Integer;
begin
  for I := 0 to C - 1 do
    if W^[I] <> 0 then
    begin
      Result := False;
      Exit;
    end;
  Result := True;
end;

// Src[0..C-1]·W 加到 Dst[0..C-1] 上，再加上 Carry，返回进位。Dst 可以与 Src 是同一块。
// 中间的和至多是 (2^64-1)^2 + 2·(2^64-1) = 2^128 - 1，不会溢出
{$IFDEF FPC}
{$IFDEF CPUX86_64}
{$IFDEF CALL_SYSV_AMD64}

function SeaWordMulAdd(Dst, Src: PSeaWord; C: Integer; W, Carry: UInt64): UInt64; assembler; nostackframe;
asm
  // SysV AMD64: RDI = Dst，RSI = Src，EDX = C，RCX = W，R8 = Carry。
  // MUL 要用 RDX，所以 C 挪到 R10，进位用 R11，R9 是下标 I
  TEST EDX, EDX
  JLE @@Done
  MOV R10D, EDX
  MOV R11, R8
  XOR R9D, R9D
@@Loop:
  MOV RAX, [RSI + R9*8]
  MUL RCX
  ADD RAX, R11               // 加上进位
  ADC RDX, 0
  ADD RAX, [RDI + R9*8]      // 加上 Dst[I]
  ADC RDX, 0
  MOV [RDI + R9*8], RAX
  MOV R11, RDX
  INC R9
  CMP R9, R10
  JB @@Loop
  MOV RAX, R11
  RET
@@Done:
  MOV RAX, R8
end;

{$ENDIF}
{$ENDIF}
{$ENDIF}

{$IFNDEF CALL_SYSV_AMD64}

function SeaWordMulAdd(Dst, Src: PSeaWord; C: Integer; W, Carry: UInt64): UInt64;
var
  I: Integer;
  Lo, Hi, T: UInt64;
begin
  for I := 0 to C - 1 do
  begin
    UInt64MulUInt64(Src^[I], W, Lo, Hi);
    T := Dst^[I] + Lo;
    if T < Lo then
      Hi := Hi + 1;
    T := T + Carry;
    if T < Carry then
      Hi := Hi + 1;
    Dst^[I] := T;
    Carry := Hi;
  end;
  Result := Carry;
end;

{$ENDIF}

// Acc[0] += C，进位一路向上传。调用方保证整个数不会溢出缓冲区
procedure SeaWordAddCarry(Acc: PSeaWord; C: UInt64);
var
  Old: UInt64;
begin
  while C <> 0 do
  begin
    Old := Acc^[0];
    Acc^[0] := Old + C;
    if Acc^[0] >= Old then
      Exit;
    C := 1;
    Acc := SeaAt(Acc, 1);
  end;
end;

// Acc[0..2·Nw-1] += Src[0..Nw-1] 乘 Mul[0..Nw-1]。
// Src、Mul 都小于 p，调用方保证 Acc 的整个值小于 N·p^2 < 2^(128·Nw+16)：
// 最高的字（下标 2·Nw）不到 2^16，进位传到那里就停了，所以 Acc 至少要有 2·Nw+2 个字。
// 行内的进位不会溢出：hi·2^64 + lo + 进位 + Acc 至多是 (2^64-1)^2 + 2·(2^64-1) = 2^128 - 1
{$IFDEF FPC}
{$IFDEF CPUX86_64}
{$IFDEF CALL_SYSV_AMD64}

// 非 Windows 的 64 位 Intel 平台上用汇编：每个乘加都要得到 128 位的积，Pascal 里只能
// 调用 UInt64MulUInt64，一次乘加要十几个周期。这里把乘数一整行的内层循环放在寄存器里做
// Nw = 4 的专用版本，按对角线累加：Acc[d+K] += Src[K]·Mul[d-K]，d = 0..6。同一条对角线上的
// 乘积互不依赖，分奇偶两组各自累加（低 64 位、中间 64 位、再往上的进位），最后并入 Acc。
// 一行一行地累加时每次乘加都要等上一拍的进位，要 4 个周期；这里两组的链并行，短得多。
// 256 位的素数（SM2、secp256 系列等）都走这里。七条对角线的写法相同，改动时要一起改
procedure SeaWordMulAddBlock4(Acc, Src, Mul: PSeaWord); assembler; nostackframe;
asm
  // SysV AMD64: RDI = Acc，RSI = Src，RDX = Mul（乘法要占用 RDX，先挪到 RCX）
  // RAX、RDX 是乘积；R8、R9、R10 与 R11、R12、RBX 是两组累加器，各放对角线和的低 64 位、
  // 中间 64 位和再往上的进位（至多比对角线上乘积的个数少 1）。RBX、R12 要还给调用者
  PUSH RBX
  PUSH R12
  MOV RCX, RDX
  // 对角线 0
  XOR R8D, R8D
  XOR R9D, R9D
  XOR R10D, R10D
  XOR R11D, R11D
  XOR R12D, R12D
  XOR EBX, EBX
  MOV RAX, [RSI+0]
  MUL QWORD PTR [RCX+0]
  MOV R8, RAX
  MOV R9, RDX
  // 并入 Acc[0..2]
  ADD R8, R11
  ADC R9, R12
  ADC R10, 0
  ADD R10, RBX
  ADD [RDI+0], R8
  ADC R9, 0
  ADD [RDI+8], R9
  ADC R10, 0
  ADD [RDI+16], R10
  JC @@Up0
  JMP @@Diag1
@@Up0:
  LEA RAX, [RDI+24]
@@Carry0:
  ADD QWORD PTR [RAX], 1
  LEA RAX, [RAX+8]
  JC @@Carry0
@@Diag1:
  // 对角线 1
  XOR R8D, R8D
  XOR R9D, R9D
  XOR R10D, R10D
  XOR R11D, R11D
  XOR R12D, R12D
  XOR EBX, EBX
  MOV RAX, [RSI+0]
  MUL QWORD PTR [RCX+8]
  MOV R8, RAX
  MOV R9, RDX
  MOV RAX, [RSI+8]
  MUL QWORD PTR [RCX+0]
  MOV R11, RAX
  MOV R12, RDX
  // 并入 Acc[1..3]
  ADD R8, R11
  ADC R9, R12
  ADC R10, 0
  ADD R10, RBX
  ADD [RDI+8], R8
  ADC R9, 0
  ADD [RDI+16], R9
  ADC R10, 0
  ADD [RDI+24], R10
  JC @@Up1
  JMP @@Diag2
@@Up1:
  LEA RAX, [RDI+32]
@@Carry1:
  ADD QWORD PTR [RAX], 1
  LEA RAX, [RAX+8]
  JC @@Carry1
@@Diag2:
  // 对角线 2
  XOR R8D, R8D
  XOR R9D, R9D
  XOR R10D, R10D
  XOR R11D, R11D
  XOR R12D, R12D
  XOR EBX, EBX
  MOV RAX, [RSI+0]
  MUL QWORD PTR [RCX+16]
  MOV R8, RAX
  MOV R9, RDX
  MOV RAX, [RSI+8]
  MUL QWORD PTR [RCX+8]
  MOV R11, RAX
  MOV R12, RDX
  MOV RAX, [RSI+16]
  MUL QWORD PTR [RCX+0]
  ADD R8, RAX
  ADC R9, 0
  ADD R9, RDX
  ADC R10, 0
  // 并入 Acc[2..4]
  ADD R8, R11
  ADC R9, R12
  ADC R10, 0
  ADD R10, RBX
  ADD [RDI+16], R8
  ADC R9, 0
  ADD [RDI+24], R9
  ADC R10, 0
  ADD [RDI+32], R10
  JC @@Up2
  JMP @@Diag3
@@Up2:
  LEA RAX, [RDI+40]
@@Carry2:
  ADD QWORD PTR [RAX], 1
  LEA RAX, [RAX+8]
  JC @@Carry2
@@Diag3:
  // 对角线 3
  XOR R8D, R8D
  XOR R9D, R9D
  XOR R10D, R10D
  XOR R11D, R11D
  XOR R12D, R12D
  XOR EBX, EBX
  MOV RAX, [RSI+0]
  MUL QWORD PTR [RCX+24]
  MOV R8, RAX
  MOV R9, RDX
  MOV RAX, [RSI+8]
  MUL QWORD PTR [RCX+16]
  MOV R11, RAX
  MOV R12, RDX
  MOV RAX, [RSI+16]
  MUL QWORD PTR [RCX+8]
  ADD R8, RAX
  ADC R9, 0
  ADD R9, RDX
  ADC R10, 0
  MOV RAX, [RSI+24]
  MUL QWORD PTR [RCX+0]
  ADD R11, RAX
  ADC R12, 0
  ADD R12, RDX
  ADC RBX, 0
  // 并入 Acc[3..5]
  ADD R8, R11
  ADC R9, R12
  ADC R10, 0
  ADD R10, RBX
  ADD [RDI+24], R8
  ADC R9, 0
  ADD [RDI+32], R9
  ADC R10, 0
  ADD [RDI+40], R10
  JC @@Up3
  JMP @@Diag4
@@Up3:
  LEA RAX, [RDI+48]
@@Carry3:
  ADD QWORD PTR [RAX], 1
  LEA RAX, [RAX+8]
  JC @@Carry3
@@Diag4:
  // 对角线 4
  XOR R8D, R8D
  XOR R9D, R9D
  XOR R10D, R10D
  XOR R11D, R11D
  XOR R12D, R12D
  XOR EBX, EBX
  MOV RAX, [RSI+8]
  MUL QWORD PTR [RCX+24]
  MOV R8, RAX
  MOV R9, RDX
  MOV RAX, [RSI+16]
  MUL QWORD PTR [RCX+16]
  MOV R11, RAX
  MOV R12, RDX
  MOV RAX, [RSI+24]
  MUL QWORD PTR [RCX+8]
  ADD R8, RAX
  ADC R9, 0
  ADD R9, RDX
  ADC R10, 0
  // 并入 Acc[4..6]
  ADD R8, R11
  ADC R9, R12
  ADC R10, 0
  ADD R10, RBX
  ADD [RDI+32], R8
  ADC R9, 0
  ADD [RDI+40], R9
  ADC R10, 0
  ADD [RDI+48], R10
  JC @@Up4
  JMP @@Diag5
@@Up4:
  LEA RAX, [RDI+56]
@@Carry4:
  ADD QWORD PTR [RAX], 1
  LEA RAX, [RAX+8]
  JC @@Carry4
@@Diag5:
  // 对角线 5
  XOR R8D, R8D
  XOR R9D, R9D
  XOR R10D, R10D
  XOR R11D, R11D
  XOR R12D, R12D
  XOR EBX, EBX
  MOV RAX, [RSI+16]
  MUL QWORD PTR [RCX+24]
  MOV R8, RAX
  MOV R9, RDX
  MOV RAX, [RSI+24]
  MUL QWORD PTR [RCX+16]
  MOV R11, RAX
  MOV R12, RDX
  // 并入 Acc[5..7]
  ADD R8, R11
  ADC R9, R12
  ADC R10, 0
  ADD R10, RBX
  ADD [RDI+40], R8
  ADC R9, 0
  ADD [RDI+48], R9
  ADC R10, 0
  ADD [RDI+56], R10
  JC @@Up5
  JMP @@Diag6
@@Up5:
  LEA RAX, [RDI+64]
@@Carry5:
  ADD QWORD PTR [RAX], 1
  LEA RAX, [RAX+8]
  JC @@Carry5
@@Diag6:
  // 对角线 6
  XOR R8D, R8D
  XOR R9D, R9D
  XOR R10D, R10D
  XOR R11D, R11D
  XOR R12D, R12D
  XOR EBX, EBX
  MOV RAX, [RSI+24]
  MUL QWORD PTR [RCX+24]
  MOV R8, RAX
  MOV R9, RDX
  // 并入 Acc[6..8]
  ADD R8, R11
  ADC R9, R12
  ADC R10, 0
  ADD R10, RBX
  ADD [RDI+48], R8
  ADC R9, 0
  ADD [RDI+56], R9
  ADC R10, 0
  ADD [RDI+64], R10
  JC @@Up6
  JMP @@Done
@@Up6:
  LEA RAX, [RDI+72]
@@Carry6:
  ADD QWORD PTR [RAX], 1
  LEA RAX, [RAX+8]
  JC @@Carry6
@@Done:
  POP R12
  POP RBX
end;

procedure SeaWordMulAddBlockN(Acc, Src, Mul: PSeaWord; Nw: Integer); assembler; nostackframe;
asm
  // SysV AMD64: RDI = Acc，RSI = Src，RDX = Mul，ECX = Nw
  // R12 = Acc，R13 = Src，R14 = Mul，R15 = Nw，RBX = L（乘数的下标），R8 = Mul[L]，
  // R9 = @Acc[L]，R10 = I，R11 = 进位
  PUSH RBX
  PUSH R12
  PUSH R13
  PUSH R14
  PUSH R15
  MOV R12, RDI
  MOV R13, RSI
  MOV R14, RDX
  MOV R15D, ECX
  XOR EBX, EBX
@@Row:
  MOV R8, [R14 + RBX*8]
  TEST R8, R8
  JZ @@NextRow
  LEA R9, [R12 + RBX*8]
  XOR R10D, R10D
  XOR R11D, R11D
@@Loop:
  MOV RAX, [R13 + R10*8]
  MUL R8                      // RDX:RAX = Src[I]·Mul[L]
  ADD RAX, R11                // 加上一轮的进位
  ADC RDX, 0
  ADD RAX, [R9 + R10*8]       // 加上 Acc[L+I]
  ADC RDX, 0
  MOV [R9 + R10*8], RAX
  MOV R11, RDX
  INC R10
  CMP R10, R15
  JB @@Loop
  // 这一行的进位加到 Acc[L+Nw] 上，那里是前几行留下的值，可能回绕，进位继续向上传
  LEA R10, [R9 + R15*8]
  MOV RAX, [R10]
  ADD RAX, R11
  MOV [R10], RAX
  JC @@Carry
  JMP @@NextRow
@@Carry:
  ADD R10, 8
  ADD QWORD PTR [R10], 1
  JC @@Carry
@@NextRow:
  INC RBX
  CMP RBX, R15
  JB @@Row
  POP R15
  POP R14
  POP R13
  POP R12
  POP RBX
end;

// 按 Nw 分派：4 个字用展开的版本，其余用带循环的版本
procedure SeaWordMulAddBlock(Acc, Src, Mul: PSeaWord; Nw: Integer);
begin
  if Nw = 4 then
    SeaWordMulAddBlock4(Acc, Src, Mul)
  else
    SeaWordMulAddBlockN(Acc, Src, Mul, Nw);
end;

{$ENDIF}
{$ENDIF}
{$ENDIF}

{$IFNDEF CALL_SYSV_AMD64}

procedure SeaWordMulAddBlock(Acc, Src, Mul: PSeaWord; Nw: Integer);
var
  L: Integer;
begin
  for L := 0 to Nw - 1 do
    SeaWordAddCarry(SeaAt(Acc, L + Nw), SeaWordMulAdd(SeaAt(Acc, L), Src, Nw, Mul^[L], 0));
end;

{$ENDIF}

// Acc[0..Nw-1] += Src[0..Nw-1]·W，进位加到 Acc[Nw] 上并继续向上传（与 SeaWordMulAddBlock 同样的约定）
procedure SeaWordMulAddWord(Acc, Src: PSeaWord; W: UInt64; Nw: Integer);
begin
  if W <> 0 then
    SeaWordAddCarry(SeaAt(Acc, Nw), SeaWordMulAdd(Acc, Src, Nw, W, 0));
end;

// 无符号比较
function SeaWordCmp(A, B: PSeaWord; C: Integer): Integer;
var
  I: Integer;
begin
  for I := C - 1 downto 0 do
    if A^[I] <> B^[I] then
    begin
      if A^[I] < B^[I] then
        Result := -1
      else
        Result := 1;
      Exit;
    end;
  Result := 0;
end;

// R := A - B，返回借位。R 可以与 A 或 B 是同一块
function SeaWordSub(A, B, R: PSeaWord; C: Integer): UInt64;
var
  I: Integer;
  Br, A0, B0: UInt64;
begin
  Br := 0;
  for I := 0 to C - 1 do
  begin
    A0 := A^[I];
    B0 := B^[I];
    R^[I] := A0 - B0 - Br;
    if (A0 < B0) or ((A0 = B0) and (Br <> 0)) then
      Br := 1
    else
      Br := 0;
  end;
  Result := Br;
end;

// R := A + B，返回进位。R 可以与 A 或 B 是同一块。
// 每个字上有两个进位：本字相加产生的，和加上低字传来的进位时产生的，都要传给高字
function SeaWordAdd(A, B, R: PSeaWord; C: Integer): UInt64;
var
  I: Integer;
  Cy, T, C1, C2: UInt64;
begin
  Cy := 0;
  for I := 0 to C - 1 do
  begin
    T := A^[I] + B^[I];
    if T < A^[I] then
      C1 := 1
    else
      C1 := 0;
    R^[I] := T + Cy;
    if R^[I] < T then
      C2 := 1
    else
      C2 := 0;
    Cy := C1 + C2;
  end;
  Result := Cy;
end;

// ---- 字级：Montgomery 域（系数都小于 p）里的模 p 加减 ----

// R := (A + B) mod p
procedure SeaWordAddMod(A, B, R, PP: PSeaWord; C: Integer);
begin
  if SeaWordAdd(A, B, R, C) <> 0 then
    SeaWordSub(R, PP, R, C)                 // 回绕了，减去 p 正好补回来
  else if SeaWordCmp(R, PP, C) >= 0 then
    SeaWordSub(R, PP, R, C);
end;

// R := (A - B) mod p
procedure SeaWordSubMod(A, B, R, PP: PSeaWord; C: Integer);
begin
  if SeaWordSub(A, B, R, C) <> 0 then
    SeaWordAdd(R, PP, R, C);
end;

// -P0^(-1) mod 2^64，P0 是奇数
function SeaNegInv64(P0: UInt64): UInt64;
var
  Inv: UInt64;
  I: Integer;
begin
  Inv := 1;
  for I := 1 to 6 do
    Inv := Inv * (2 - P0 * Inv);
  Result := 0 - Inv;
end;

// ---- 标量：F_p 的 Montgomery 形式。一个数是 Nw 个字的小端数组，乘 2^(64·Nw) 后 mod p 的余数 ----
// PP 是 p 的普通形式，PInv 是 -p^(-1) mod 2^64

// REDC 的加法部分：对 I = 0..Nw-1 依次让 T[I] 变成 0——T[I..I+Nw] += T[I]·PInv·p，
// 进位继续向上传。做完后 T[0..Nw-1] 都是 0，T[Nw..2·Nw] 里是约简后的值（小于 2·p）。
// T 至少要有 2·Nw+2 个字，整个值小于 2·p·2^(64·Nw)
{$IFDEF FPC}
{$IFDEF CPUX86_64}
{$IFDEF CALL_SYSV_AMD64}

procedure SeaReduceAdd(T, PP: PSeaWord; PInv: UInt64; Nw: Integer); assembler; nostackframe;
asm
  // SysV AMD64: RDI = T，RSI = PP，RDX = PInv，ECX = Nw
  // R12 = T，R13 = PP，R14 = PInv，R15 = Nw，RBX = I，R9 = @T[I]，R8 = 本行的乘数，R10 = J，
  // R11 = 进位
  PUSH RBX
  PUSH R12
  PUSH R13
  PUSH R14
  PUSH R15
  MOV R12, RDI
  MOV R13, RSI
  MOV R14, RDX
  MOV R15D, ECX
  XOR EBX, EBX
@@Row:
  LEA R9, [R12 + RBX*8]
  XOR R11D, R11D
  MOV RAX, [R9]
  TEST RAX, RAX
  JZ @@Carry
  IMUL RAX, R14               // M = T[I]·PInv，只要低 64 位
  MOV R8, RAX
  XOR R10D, R10D
@@Loop:
  MOV RAX, [R13 + R10*8]      // p[J]
  MUL R8                      // RDX:RAX = p[J]·M
  ADD RAX, R11
  ADC RDX, 0
  ADD RAX, [R9 + R10*8]
  ADC RDX, 0
  MOV [R9 + R10*8], RAX
  MOV R11, RDX
  INC R10
  CMP R10, R15
  JB @@Loop
@@Carry:
  // 这一行的进位加到 T[I+Nw] 上，那里是前几行留下的值，可能回绕，进位继续向上传
  LEA R10, [R9 + R15*8]
  MOV RAX, [R10]
  ADD RAX, R11
  MOV [R10], RAX
  JC @@Up
  JMP @@NextRow
@@Up:
  ADD R10, 8
  ADD QWORD PTR [R10], 1
  JC @@Up
@@NextRow:
  INC RBX
  CMP RBX, R15
  JB @@Row
  POP R15
  POP R14
  POP R13
  POP R12
  POP RBX
end;

{$ENDIF}
{$ENDIF}
{$ENDIF}

{$IFNDEF CALL_SYSV_AMD64}

procedure SeaReduceAdd(T, PP: PSeaWord; PInv: UInt64; Nw: Integer);
var
  I: Integer;
  C: UInt64;
begin
  for I := 0 to Nw - 1 do
  begin
    C := 0;
    if T^[I] <> 0 then
      C := SeaWordMulAdd(SeaAt(T, I), PP, Nw, T^[I] * PInv, 0);
    SeaWordAddCarry(SeaAt(T, I + Nw), C);
  end;
end;

{$ENDIF}

// T[0..2·Nw+1] := T·2^(-64·Nw) mod p，结果在 T[0..Nw-1]。
// 要求 T < p·2^(64·Nw)。过程中 T 一直小于 2·p·2^(64·Nw)，所以最高的字（下标 2·Nw）
// 只能是 0 或 1，进位传到那里就停了；T 至少要有 2·Nw+2 个字
procedure SeaReduce(T: PSeaWord; PP: PSeaWord; PInv: UInt64; Nw: Integer);
begin
  SeaReduceAdd(T, PP, PInv, Nw);
  // 结果是 T[2·Nw]·2^(64·Nw) + 高的 Nw 个字，小于 2·p。p 接近 2^(64·Nw) 时 2·p 可以
  // 超过 2^(64·Nw)，这时 T[2·Nw] 是 1，不能丢：减 p 直到小于 p，至多减两次
  while (T^[2 * Nw] <> 0) or (SeaWordCmp(SeaAt(T, Nw), PP, Nw) >= 0) do
  begin
    if SeaWordSub(SeaAt(T, Nw), PP, SeaAt(T, Nw), Nw) <> 0 then
      T^[2 * Nw] := T^[2 * Nw] - 1;
  end;
  Move(SeaAt(T, Nw)^, T^, Nw * SizeOf(UInt64));
end;

// C := A·B·2^(-64·Nw) mod p。A、B 都小于 p，C 可以与 A 或 B 是同一块
procedure SeaMontgomeryMul(A, B, C: PSeaWord; PP: PSeaWord; PInv: UInt64; Nw: Integer);
var
  T: array[0..2 * CN_SEA_MAX_NW + 3] of UInt64;
begin
  FillChar(T, (2 * Nw + 2) * SizeOf(UInt64), 0);
  SeaWordMulAddBlock(PSeaWord(@T[0]), A, B, Nw);
  SeaReduce(PSeaWord(@T[0]), PP, PInv, Nw);
  Move(T[0], C^[0], Nw * SizeOf(UInt64));
end;

// Src[0..Nw-1]·W·2^(-64·Nw) mod p 写入 C，W 是一个字
procedure SeaMontgomeryMulWord(W: UInt64; Src, C: PSeaWord; PP: PSeaWord; PInv: UInt64; Nw: Integer);
var
  T: array[0..CN_SEA_MAX_NW + 3] of UInt64;
begin
  FillChar(T, (Nw + 2) * SizeOf(UInt64), 0);
  SeaWordMulAddWord(PSeaWord(@T[0]), Src, W, Nw);
  SeaReduce(PSeaWord(@T[0]), PP, PInv, Nw);
  Move(T[0], C^[0], Nw * SizeOf(UInt64));
end;

// 非负大数 B（小于 2^(64·Nw)）的普通形式
function SeaBigToWords(B: TCnBigNumber; W: PSeaWord; Nw: Integer): Boolean;
var
  Buf: array[0..CN_SEA_MAX_NW * 8 - 1] of Byte;
  Bytes, I, K: Integer;
begin
  Result := False;
  if (Nw < 1) or (Nw > CN_SEA_MAX_NW) then Exit;
  if B.IsNegative or (BigNumberGetBitsCount(B) > Nw * 64) then Exit;
  Bytes := Nw * 8;
  FillChar(Buf[0], Bytes, 0);
  BigNumberToBinary(B, PAnsiChar(@Buf[0]), Bytes);       // 高位补 0，大端
  for I := 0 to Nw - 1 do
  begin
    W^[I] := 0;
    for K := 0 to 7 do
      W^[I] := W^[I] or (UInt64(Buf[Bytes - 1 - I * 8 - K]) shl (8 * K));
  end;
  Result := True;
end;

// Nw 个字的普通形式化成大数
procedure SeaWordsToBig(W: PSeaWord; Nw: Integer; B: TCnBigNumber);
var
  Buf: array[0..CN_SEA_MAX_NW * 8 - 1] of Byte;
  I, K: Integer;
begin
  for I := 0 to Nw - 1 do
    for K := 0 to 7 do
      Buf[Nw * 8 - 1 - I * 8 - K] := Byte(W^[I] shr (8 * K));
  B.SetBinary(PAnsiChar(@Buf[0]), Nw * 8);
end;

// 用素数 P 建立做 Montgomery 形式运算要用的量。P 是奇数、至多 2048 位时才能用
function SeaFieldInit(var Fld: TSeaField; P: TCnBigNumber): Boolean;
var
  C: TCnBigNumber;
begin
  Result := False;
  Fld.Prime := P;
  Fld.Nw := (BigNumberGetBitsCount(P) + 63) div 64;
  if (Fld.Nw < 1) or (Fld.Nw > CN_SEA_MAX_NW) or (not BigNumberIsOdd(P)) then Exit;
  if not SeaBigToWords(P, PSeaWord(@Fld.P[0]), Fld.Nw) then Exit;
  Fld.PInv := SeaNegInv64(Fld.P[0]);
  C := FSeaBigNumberPool.Obtain;
  try
    BigNumberSetWord(C, 1);
    BigNumberShiftLeft(C, C, 64 * Fld.Nw);
    BigNumberNonNegativeMod(C, C, P);                 // R mod P，Montgomery 形式的 1
    Result := SeaBigToWords(C, PSeaWord(@Fld.R[0]), Fld.Nw);
    if not Result then Exit;
    BigNumberDirectMulMod(C, C, C, P);                // R^2 mod P
    Result := SeaBigToWords(C, PSeaWord(@Fld.R2[0]), Fld.Nw);
  finally
    FSeaBigNumberPool.Recycle(C);
  end;
end;

// V mod p 的 Montgomery 形式。Tmp 是给中间结果用的大数
function SeaFieldFromBig(var Fld: TSeaField; V, Tmp: TCnBigNumber; Dst: PSeaWord): Boolean;
begin
  BigNumberNonNegativeMod(Tmp, V, Fld.Prime);
  Result := SeaBigToWords(Tmp, Dst, Fld.Nw);
  if Result then
    SeaMontgomeryMul(Dst, PSeaWord(@Fld.R2[0]), Dst, PSeaWord(@Fld.P[0]), Fld.PInv, Fld.Nw);
end;

// 非负的小整数 W（一个字，小于 p）的 Montgomery 形式
function SeaFieldFromWord(var Fld: TSeaField; W: UInt64; Dst: PSeaWord): Boolean;
var
  T: array[0..CN_SEA_MAX_NW - 1] of UInt64;
begin
  Result := False;
  FillChar(T, Fld.Nw * SizeOf(UInt64), 0);
  T[0] := W;
  if SeaWordCmp(PSeaWord(@T[0]), PSeaWord(@Fld.P[0]), Fld.Nw) >= 0 then Exit;
  SeaMontgomeryMul(PSeaWord(@T[0]), PSeaWord(@Fld.R2[0]), Dst, PSeaWord(@Fld.P[0]), Fld.PInv, Fld.Nw);
  Result := True;
end;

// Montgomery 形式化回普通形式的系数写入 Res
procedure SeaFieldToBig(var Fld: TSeaField; Src: PSeaWord; Res: TCnBigNumber);
var
  T, One: array[0..CN_SEA_MAX_NW - 1] of UInt64;
begin
  FillChar(One, Fld.Nw * SizeOf(UInt64), 0);
  One[0] := 1;
  SeaMontgomeryMul(Src, PSeaWord(@One[0]), PSeaWord(@T[0]), PSeaWord(@Fld.P[0]), Fld.PInv, Fld.Nw);
  SeaWordsToBig(PSeaWord(@T[0]), Fld.Nw, Res);
end;

// A 在 F_p 中的逆的 Montgomery 形式。A 是零时返回 False
function SeaFieldInv(var Fld: TSeaField; A, Dst: PSeaWord): Boolean;
var
  T1, T2: TCnBigNumber;
begin
  Result := False;
  if SeaIsZero(A, Fld.Nw) then Exit;
  T1 := nil;
  T2 := nil;
  try
    T1 := FSeaBigNumberPool.Obtain;
    T2 := FSeaBigNumberPool.Obtain;
    SeaFieldToBig(Fld, A, T1);
    if not BigNumberModularInverse(T2, T1, Fld.Prime, True) then Exit;
    Result := SeaFieldFromBig(Fld, T2, T1, Dst);
  finally
    FSeaBigNumberPool.Recycle(T2);
    FSeaBigNumberPool.Recycle(T1);
  end;
end;

{$ENDIF}

constructor TCnSeaFastRing.Create(F: TCnBigNumberPolynomial; Prime: TCnBigNumber);
begin
  inherited Create;
  FValid := False;
  FPrime := TCnBigNumber.Create;
  FModulus := FSeaPolynomialPool.Obtain;
  FTmpA := TCnBigNumber.Create;
  FTmpB := TCnBigNumber.Create;
  BigNumberCopy(FPrime, Prime);
  BigNumberPolynomialCopy(FModulus, F);
{$IFDEF CPU64BITS}
  FValid := Setup;
{$ENDIF}
end;

destructor TCnSeaFastRing.Destroy;
begin
  FSeaPolynomialPool.Recycle(FModulus);
  FTmpB.Free;
  FTmpA.Free;
  FPrime.Free;
  inherited Destroy;
end;

function TCnSeaFastRing.Valid: Boolean;
begin
  Result := FValid;
end;

{$IFDEF CPU64BITS}

function TCnSeaFastRing.Setup: Boolean;
var
  N, I: Integer;
begin
  Result := False;
  N := FModulus.MaxDegree;
  FNw := (BigNumberGetBitsCount(FPrime) + 63) div 64;
  if (N < 1) or (FNw < 1) or (FNw > 32) or (not BigNumberIsOdd(FPrime)) or
     (not BigNumberPolynomialIsMonic(FModulus)) then Exit;
  FWc := 2 * FNw + 2;

  BigNumberSetWord(FTmpA, 1);
  BigNumberShiftLeft(FTmpA, FTmpA, 64 * FNw);          // 2^(64·Nw)
  BigNumberNonNegativeMod(FTmpB, FTmpA, FPrime);       // Montgomery 形式的 1

  SetLength(FP, FNw);
  if not BigToWords(FPrime, PSeaWord(@FP[0]), True) then Exit;
  FPInv := SeaNegInv64(FP[0]);
  SetLength(FOne, FNw);
  if not BigToWords(FTmpB, PSeaWord(@FOne[0])) then Exit;
  BigNumberDirectMulMod(FTmpA, FTmpB, FTmpB, FPrime);  // 2^(128·Nw) mod p
  SetLength(FR2, FNw);
  if not BigToWords(FTmpA, PSeaWord(@FR2[0])) then Exit;
  SetLength(FPlainOne, FNw);
  FillChar(FPlainOne[0], FNw * SizeOf(UInt64), 0);
  FPlainOne[0] := 1;
  SetLength(FZero, FNw);
  FillChar(FZero[0], FNw * SizeOf(UInt64), 0);

  // f 的系数化成 Montgomery 形式
  SetLength(FF, (N + 1) * FNw);
  for I := 0 to N do
  begin
    if not BigToWords(FModulus[I], SeaAt(PSeaWord(@FF[0]), I * FNw)) then Exit;
    MontgomeryMul(SeaAt(PSeaWord(@FF[0]), I * FNw), PSeaWord(@FR2[0]), SeaAt(PSeaWord(@FF[0]), I * FNw));
  end;

  // mu = x^(2N) div f，次数是 N。它在字数组上求，工作区借 FWork，所以 FWork 先分配
  SetLength(FMu, (N + 1) * FNw);
  SetLength(FWork, (4 * N + 2) * FWc);
  SeriesInverse;

  // FPow（Frobenius 表，N^2 个字）只有 FrobeniusTable 用得到，到那时再分配：模数是 L 阶除法
  // 多项式时 N 有好几千，一开始就分配要占几百 MB
  SetLength(FGcd, 11 * (N + 1) * FNw);
  SetLength(FA, (N + 1) * FNw);                // 给 gcd、带余除法用，要放得下 f 自己
  SetLength(FB, (N + 1) * FNw);
  SetLength(FSqr, N * FNw);
  SetLength(FAcc, N * FNw);
  SetLength(FTable, 16 * N * FNw);
  SetLength(FTmpW, 5 * N * FNw);
  if N > CN_SEA_KARA_MIN then
  begin
    // 次数大时模乘用 Karatsuba 算法：FKaraIn 放凑成 N+1 项的两个操作数，FKaraOut 放乘积（2N+1 项），
    // FKaraTmp 是递归的临时区
    SetLength(FKaraIn, 2 * (N + 1) * FNw);
    SetLength(FKaraOut, (2 * N + 3) * FNw);
    I := KaraTmpWords(N);
    if I < KaraTmpWords(N + 1) then
      I := KaraTmpWords(N + 1);
    SetLength(FKaraTmp, I);
  end;
  Result := True;
end;

// 大数化成 Nw 个字的普通形式（小端字序）。NoMod 为 False 时先对 p 取模；
// p 自身要传 True，否则 p mod p = 0
function TCnSeaFastRing.BigToWords(B: TCnBigNumber; W: PSeaWord; NoMod: Boolean): Boolean;
begin
  if NoMod then
    BigNumberCopy(FTmpA, B)
  else
    BigNumberNonNegativeMod(FTmpA, B, FPrime);
  Result := SeaBigToWords(FTmpA, W, FNw);
end;

// Nw 个字的普通形式化成大数
procedure TCnSeaFastRing.WordsToBig(W: PSeaWord; B: TCnBigNumber);
begin
  SeaWordsToBig(W, FNw, B);
end;

// C := A·B·2^(-64·Nw) mod p。A、B 都小于 p，C 可以与 A 或 B 是同一块
procedure TCnSeaFastRing.MontgomeryMul(A, B, C: PSeaWord);
begin
  SeaMontgomeryMul(A, B, C, PSeaWord(@FP[0]), FPInv, FNw);
end;

// T[0..2·Nw+1] := T·2^(-64·Nw) mod p，结果在 T[0..Nw-1]，要求 T < p·2^(64·Nw)。
// 见 SeaReduce
procedure TCnSeaFastRing.Reduce(T: PSeaWord);
begin
  SeaReduce(T, PSeaWord(@FP[0]), FPInv, FNw);
end;

// R := (A - B) mod p。A、B 都小于 p，R 可以与 A 或 B 是同一块
procedure TCnSeaFastRing.SubMod(A, B, R: PSeaWord);
begin
  if SeaWordSub(A, B, R, FNw) <> 0 then
    SeaWordAdd(R, PSeaWord(@FP[0]), R, FNw);
end;

// R := (A + B) mod p。A、B 都小于 p，R 可以与 A 或 B 是同一块
procedure TCnSeaFastRing.AddMod(A, B, R: PSeaWord);
begin
  if SeaWordAdd(A, B, R, FNw) <> 0 then
    SeaWordSub(R, PSeaWord(@FP[0]), R, FNw)      // 回绕了，减去 p 正好补回来
  else if SeaWordCmp(R, PSeaWord(@FP[0]), FNw) >= 0 then
    SeaWordSub(R, PSeaWord(@FP[0]), R, FNw);
end;

// A 的平方累加到 Work 的 2·Count-1 个槽位上（槽位由调用方清零）：先算 i < j 的那些对，
// 整体加倍，再补上对角项
procedure TCnSeaFastRing.SquareToWork(A: PSeaWord; Count: Integer; Work: PSeaWord);
var
  I, J, M, K: Integer;
  W: PSeaWord;
  C, Sh: UInt64;
begin
  for I := 0 to Count - 2 do
  begin
    if SeaIsZero(SeaAt(A, I * FNw), FNw) then
      Continue;
    for J := I + 1 to Count - 1 do
    begin
      if SeaIsZero(SeaAt(A, J * FNw), FNw) then
        Continue;
      SeaWordMulAddBlock(SeaAt(Work, (I + J) * FWc), SeaAt(A, I * FNw), SeaAt(A, J * FNw), FNw);
    end;
  end;
  // 整体加倍
  for M := 0 to 2 * Count - 3 do
  begin
    W := SeaAt(Work, M * FWc);
    C := 0;
    for K := 0 to 2 * FNw do
    begin
      Sh := W^[K];
      W^[K] := (Sh shl 1) or C;
      C := Sh shr 63;
    end;
  end;
  // 再补上对角项
  for I := 0 to Count - 1 do
    SeaWordMulAddBlock(SeaAt(Work, 2 * I * FWc), SeaAt(A, I * FNw), SeaAt(A, I * FNw), FNw);
end;

// Work[m - Mlo] += Σ_{i+j=m} A[i]·B[j]，Mlo <= m <= Mhi。
// A 的第 i 项在 A + i·SA 处，B 的第 j 项在 B + j·SB 处。Work 的各槽位由调用方清零
procedure TCnSeaFastRing.Convolve(A: PSeaWord; SA, NA: Integer; B: PSeaWord; SB, NB: Integer;
  Mlo, Mhi: Integer; Work: PSeaWord);
var
  I, J, JLo, JHi: Integer;
  AI: PSeaWord;
begin
  for I := 0 to NA - 1 do
  begin
    AI := SeaAt(A, I * SA);
    if SeaIsZero(AI, FNw) then
      Continue;
    JLo := Mlo - I;
    if JLo < 0 then
      JLo := 0;
    JHi := Mhi - I;
    if JHi > NB - 1 then
      JHi := NB - 1;
    for J := JLo to JHi do
    begin
      if SeaIsZero(SeaAt(B, J * SB), FNw) then
        Continue;
      SeaWordMulAddBlock(SeaAt(Work, (I + J - Mlo) * FWc), AI, SeaAt(B, J * SB), FNw);
    end;
  end;
end;

// R := A·B mod f；Square 为 True 时算 A^2，B 不用。R 可以与 A 或 B 是同一块
procedure TCnSeaFastRing.MulCore(A, B: PSeaWord; Square: Boolean; R: PSeaWord);
var
  N, M: Integer;
  T: PSeaWord;
begin
  N := FModulus.MaxDegree;

  if Length(FKaraTmp) > 0 then
  begin
    // 次数大：乘积与 Barrett 约简里的两次乘法都用 Karatsuba 算法，各项直接是 Montgomery 形式
    KaraMul(A, B, N, Square, PSeaWord(@FWork[0]), PSeaWord(@FKaraTmp[0]));
    BarrettWords(PSeaWord(@FWork[0]), R);
    Exit;
  end;

  // T = A·B（或者 A^2），各项是还没有约简的累加和，共 2N-1 项
  T := PSeaWord(@FWork[0]);
  FillChar(T^, (2 * N - 1) * FWc * SizeOf(UInt64), 0);
  if not Square then
    Convolve(A, FNw, N, B, FNw, N, 0, 2 * N - 2, T)
  else
    SquareToWork(A, N, T);
  for M := 0 to 2 * N - 2 do
    Reduce(SeaAt(T, M * FWc));
  BarrettCore(T, R);
end;

// T 是已经约简过的 2N-1 个槽位（P = A·B 的各项），R := P mod f
procedure TCnSeaFastRing.BarrettCore(T, R: PSeaWord);
var
  N, M, K: Integer;
  U, V: PSeaWord;
  HasDelta: Boolean;
begin
  N := FModulus.MaxDegree;
  if N = 1 then
  begin
    Move(T^, R^, FNw * SizeOf(UInt64));
    Exit;
  end;

  // Barrett 约简，q 是 P div f 的商：
  // U = (Q1·mu) div x^(N+1)，其中 Q1 = P div x^(N-1) 就是 T 的后 N 项
  U := SeaAt(T, (2 * N - 1) * FWc);
  FillChar(U^, (N - 1) * FWc * SizeOf(UInt64), 0);
  Convolve(SeaAt(T, (N - 1) * FWc), FWc, N, PSeaWord(@FMu[0]), FNw, N + 1, N + 1, 2 * N - 1, U);
  for M := 0 to N - 2 do
    Reduce(SeaAt(U, M * FWc));
  // U 与 q 至多差 1。V = U·f 的 0 到 N 次项
  V := SeaAt(U, (N - 1) * FWc);
  FillChar(V^, (N + 1) * FWc * SizeOf(UInt64), 0);
  Convolve(U, FWc, N - 1, PSeaWord(@FF[0]), FNw, N + 1, 0, N, V);
  for M := 0 to N do
    Reduce(SeaAt(V, M * FWc));
  // P - U·f = r + (q - U)·f，q - U 是 0 或者 1，就看它的 x^N 项
  SubMod(SeaAt(T, N * FWc), SeaAt(V, N * FWc), PSeaWord(@FTmpOut[0]));
  HasDelta := not SeaIsZero(PSeaWord(@FTmpOut[0]), FNw);
  for K := 0 to N - 1 do
  begin
    SubMod(SeaAt(T, K * FWc), SeaAt(V, K * FWc), SeaAt(R, K * FNw));
    if HasDelta then
      SubMod(SeaAt(R, K * FNw), SeaAt(PSeaWord(@FF[0]), K * FNw), SeaAt(R, K * FNw));
  end;
end;

// ---- 次数大时的模乘：Karatsuba 乘法与 Barrett 约简 ----
// 模数是 L 阶除法多项式时次数 N 有上万，逐项累加的乘法是 N^2 次域乘，做一次模幂要一个多小时。
// 乘积的各项只与输入有关，可以按 Karatsuba 的办法分治：两半各乘一次，两半的和再乘一次，
// 中段的系数由这三个乘积加减得到。域乘的次数降到 N^1.585（N = 12288 时约为原来的 1/13）。
// 各层的输入、输出都是小于 p 的 Montgomery 形式，分治时的加减法就是模 p 的加减法

// 做一次长度不超过 Count 的 Karatsuba 乘法要多少个字的临时区。有两种情形，取大的：
// 直接逐项累加时是 2·Count-1 个累加器；分治时这一层放两半的和与它们的乘积，共 4·m-1 项
// （m 是较大的那一半的项数），再加上较长的那一半自己要的
function TCnSeaFastRing.KaraTmpWords(Count: Integer): Integer;
var
  M, Rec: Integer;
begin
  Result := (2 * Count + 1) * FWc;
  if Count > CN_SEA_KARA_MIN then
  begin
    M := Count - Count div 2;
    Rec := (4 * M - 1) * FNw + KaraTmpWords(M);
    if Rec > Result then
      Result := Rec;
  end;
end;

// R[0..2·Count-2] := A·B（Square 为 True 时是 A^2），Count 不超过 CN_SEA_KARA_MIN。
// 乘积先累加在 Work 的 2·Count-1 个槽位里（每槽 FWc 个字），最后每项约简一次。
// R 不能与 A、B 重叠
procedure TCnSeaFastRing.SmallMul(A, B: PSeaWord; Count: Integer; Square: Boolean;
  R, Work: PSeaWord);
var
  I: Integer;
begin
  FillChar(Work^, (2 * Count - 1) * FWc * SizeOf(UInt64), 0);
  if Square then
    SquareToWork(A, Count, Work)
  else
    Convolve(A, FNw, Count, B, FNw, Count, 0, 2 * Count - 2, Work);
  for I := 0 to 2 * Count - 2 do
  begin
    Reduce(SeaAt(Work, I * FWc));
    Move(SeaAt(Work, I * FWc)^, SeaAt(R, I * FNw)^, FNw * SizeOf(UInt64));
  end;
end;

// R[0..2·Count-2] := A·B（Square 为 True 时是 A^2），各项是 Montgomery 形式。
// Count 不超过 CN_SEA_KARA_MIN 时逐项累加；再大就分成两半：低半 h 项、高半 m 项（h 或 h+1 项），
//   R 的开头是低半的乘积，结尾是高半的乘积，中段再加上 (A低 + A高)·(B低 + B高) - 这两个乘积。
// R 不能与 A、B 重叠。Tmp 是 KaraTmpWords(Count) 个字的临时区，用完内容作废
procedure TCnSeaFastRing.KaraMul(A, B: PSeaWord; Count: Integer; Square: Boolean;
  R, Tmp: PSeaWord);
var
  H, M, I: Integer;
  SA, SB, Mid: PSeaWord;
begin
  if Count <= CN_SEA_KARA_MIN then
  begin
    SmallMul(A, B, Count, Square, R, Tmp);
    Exit;
  end;
  H := Count div 2;
  M := Count - H;
  KaraMul(A, B, H, Square, R, Tmp);
  KaraMul(SeaAt(A, H * FNw), SeaAt(B, H * FNw), M, Square, SeaAt(R, 2 * H * FNw), Tmp);

  // 两半的和 SA、SB（各 m 项）与它们的乘积 Mid（2m-1 项）依次放在临时区里
  SA := Tmp;
  SB := SeaAt(Tmp, M * FNw);
  Mid := SeaAt(Tmp, 2 * M * FNw);
  for I := 0 to H - 1 do
    AddMod(SeaAt(A, I * FNw), SeaAt(A, (H + I) * FNw), SeaAt(SA, I * FNw));
  if not Square then
    for I := 0 to H - 1 do
      AddMod(SeaAt(B, I * FNw), SeaAt(B, (H + I) * FNw), SeaAt(SB, I * FNw));
  // m 比 h 大 1 时最高的一项只有高半有
  if M > H then
  begin
    Move(SeaAt(A, (2 * H) * FNw)^, SeaAt(SA, H * FNw)^, FNw * SizeOf(UInt64));
    if not Square then
      Move(SeaAt(B, (2 * H) * FNw)^, SeaAt(SB, H * FNw)^, FNw * SizeOf(UInt64));
  end;
  if Square then
    SB := SA;
  KaraMul(SA, SB, M, Square, Mid, SeaAt(Tmp, (4 * M - 1) * FNw));

  // 先让 Mid[I] 减去低半乘积与高半乘积的第 I 项，它就是结果中段的系数。
  // 低半的乘积只有 2h-1 项，下标超过它的是 0
  for I := 0 to 2 * M - 2 do
  begin
    SubMod(SeaAt(Mid, I * FNw), SeaAt(R, (2 * H + I) * FNw), SeaAt(Mid, I * FNw));
    if I <= 2 * H - 2 then
      SubMod(SeaAt(Mid, I * FNw), SeaAt(R, I * FNw), SeaAt(Mid, I * FNw));
  end;
  // 再把中段加到结果上。位置 2h-1 只属于中段：低半的乘积只到 2h-2，高半的从 2h 起，那里直接写。
  // 两步分开做：合在一起时后一半要读的低半乘积已经被前一半改写过
  for I := 0 to 2 * M - 2 do
    if H + I = 2 * H - 1 then
      Move(SeaAt(Mid, I * FNw)^, SeaAt(R, (H + I) * FNw)^, FNw * SizeOf(UInt64))
    else
      AddMod(SeaAt(R, (H + I) * FNw), SeaAt(Mid, I * FNw), SeaAt(R, (H + I) * FNw));
end;

// T 是乘积的 2N-1 项（各项是 Montgomery 形式），R := T mod f。
// 做法与 BarrettCore 相同，两次乘法在这里直接乘出整个乘积再取用得着的那些项：
//   U = (P div x^(N-1))·mu 的第 N+1 到 2N-1 项，V = U·f 的 0 到 N 项，R := P - V（U 与商差 1 时再减 f）
procedure TCnSeaFastRing.BarrettWords(T, R: PSeaWord);
var
  N, K: Integer;
  QA, UA, V: PSeaWord;
  HasDelta: Boolean;
begin
  N := FModulus.MaxDegree;
  // QA 是 P div x^(N-1)，凑成 N+1 项，最高一项补 0
  QA := PSeaWord(@FKaraIn[0]);
  Move(SeaAt(T, (N - 1) * FNw)^, QA^, N * FNw * SizeOf(UInt64));
  FillChar(SeaAt(QA, N * FNw)^, FNw * SizeOf(UInt64), 0);
  KaraMul(QA, PSeaWord(@FMu[0]), N + 1, False, PSeaWord(@FKaraOut[0]), PSeaWord(@FKaraTmp[0]));
  // UA 是商的近似值 U（N-1 项），凑成 N+1 项
  UA := SeaAt(QA, (N + 1) * FNw);
  Move(SeaAt(PSeaWord(@FKaraOut[0]), (N + 1) * FNw)^, UA^, (N - 1) * FNw * SizeOf(UInt64));
  FillChar(SeaAt(UA, (N - 1) * FNw)^, 2 * FNw * SizeOf(UInt64), 0);
  KaraMul(UA, PSeaWord(@FF[0]), N + 1, False, PSeaWord(@FKaraOut[0]), PSeaWord(@FKaraTmp[0]));
  V := PSeaWord(@FKaraOut[0]);
  SubMod(SeaAt(T, N * FNw), SeaAt(V, N * FNw), PSeaWord(@FTmpOut[0]));
  HasDelta := not SeaIsZero(PSeaWord(@FTmpOut[0]), FNw);
  for K := 0 to N - 1 do
  begin
    SubMod(SeaAt(T, K * FNw), SeaAt(V, K * FNw), SeaAt(R, K * FNw));
    if HasDelta then
      SubMod(SeaAt(R, K * FNw), SeaAt(PSeaWord(@FF[0]), K * FNw), SeaAt(R, K * FNw));
  end;
end;

// FMu := mu = x^(2N) div f 的 N+1 个系数的 Montgomery 形式。
// 不做除法。令 h(t) = t^N·f(1/t)，也就是 f 的系数倒过来，则 x^(2N)/f(x) = x^N / h(1/x)，
// mu 的系数就是 h^(-1) mod t^(N+1) 的系数再倒回去。逆用牛顿迭代求，从 1 项起每一步加倍：
// g := g·(2 - h·g)，h 与 g 都只取用得着的那一段。工作区借 FWork，这时 FMu 之外还没有别的缓冲
procedure TCnSeaFastRing.SeriesInverse;
var
  N, M, I: Integer;
  H, G, T, U: PSeaWord;
  Tmp: TSeaWords;
begin
  N := FModulus.MaxDegree;
  H := PSeaWord(@FWork[0]);                        // h，N+1 项
  G := SeaAt(H, (N + 1) * FNw);                    // h 的逆，N+1 项
  T := SeaAt(G, (N + 1) * FNw);                    // 2N+1 项
  U := SeaAt(T, (2 * N + 1) * FNw);                // 2N+1 项
  SetLength(Tmp, KaraTmpWords(N + 1));
  for I := 0 to N do
    Move(SeaAt(PSeaWord(@FF[0]), (N - I) * FNw)^, SeaAt(H, I * FNw)^, FNw * SizeOf(UInt64));
  FillChar(G^, (N + 1) * FNw * SizeOf(UInt64), 0);
  Move(FOne[0], G^, FNw * SizeOf(UInt64));
  M := 1;
  while M < N + 1 do
  begin
    M := 2 * M;
    if M > N + 1 then
      M := N + 1;
    // T := 2 - h·G：常数项是 2 - 1 = 1，其余取负
    KaraMul(H, G, M, False, T, PSeaWord(@Tmp[0]));
    Move(FOne[0], T^, FNw * SizeOf(UInt64));
    for I := 1 to M - 1 do
      SubMod(PSeaWord(@FZero[0]), SeaAt(T, I * FNw), SeaAt(T, I * FNw));
    // G := G·T，只留前 M 项
    KaraMul(G, T, M, False, U, PSeaWord(@Tmp[0]));
    Move(U^, G^, M * FNw * SizeOf(UInt64));
  end;
  for I := 0 to N do
    Move(SeaAt(G, (N - I) * FNw)^, SeaAt(PSeaWord(@FMu[0]), I * FNw)^, FNw * SizeOf(UInt64));
end;

// R := (Σ V_i·Tab_i) mod f，Tab_i 是已经 mod 过 f 的多项式：R 的第 k 个系数是
// Σ V_i·Tab_i[k]。V_i 在 V + i·Nw 处，Tab_i 在 Tab + i·N·Nw 处，都是 Montgomery 形式；
// R 可以与 V 是同一块
procedure TCnSeaFastRing.ComposeCore(V, Tab, R: PSeaWord);
var
  N, I, K: Integer;
  T, TI: PSeaWord;
begin
  N := FModulus.MaxDegree;
  T := PSeaWord(@FWork[0]);
  FillChar(T^, N * FWc * SizeOf(UInt64), 0);
  for I := 0 to N - 1 do
  begin
    if SeaIsZero(SeaAt(V, I * FNw), FNw) then
      Continue;
    TI := SeaAt(Tab, I * N * FNw);
    for K := 0 to N - 1 do
      if not SeaIsZero(SeaAt(TI, K * FNw), FNw) then
        SeaWordMulAddBlock(SeaAt(T, K * FWc), SeaAt(V, I * FNw), SeaAt(TI, K * FNw), FNw);
  end;
  // 各项都已经 mod 过 f，和的次数小于 f 的次数，约简系数就行了
  for K := 0 to N - 1 do
    Reduce(SeaAt(T, K * FWc));
  for K := 0 to N - 1 do
    Move(SeaAt(T, K * FWc)^, SeaAt(R, K * FNw)^, FNw * SizeOf(UInt64));
end;

// R := Base^Exp，Base 与 R 都是 N 个系数的 Montgomery 形式，可以是同一块。
// 指数位数多时用宽度 4 的滑动窗口法：Tab[k] = Base^(2k+1)，k = 0..7；
// 每个窗口以指数的最高位 1 打头，最低位也是 1（窗口值恒为奇数），至多 4 位
procedure TCnSeaFastRing.PowerCore(Exp: TCnBigNumber; Base, R: PSeaWord);
var
  N, Bits, W, I, S, L, LMax, G, Val: Integer;
  Tab: PSeaWord;
begin
  N := FModulus.MaxDegree;
  Bits := BigNumberGetBitsCount(Exp);
  W := 1;
  if Bits >= 24 then
    W := 4;

  Tab := PSeaWord(@FTable[0]);
  FillChar(Tab^, (1 shl (W - 1)) * N * FNw * SizeOf(UInt64), 0);
  Move(Base^, Tab^, N * FNw * SizeOf(UInt64));              // Tab[0] = Base
  if W > 1 then
  begin
    MulCore(Base, nil, True, PSeaWord(@FSqr[0]));           // Base^2
    G := 1;
    while G < (1 shl (W - 1)) do
    begin
      // Tab[G] = Tab[G-1]·Base^2
      MulCore(SeaAt(Tab, (G - 1) * N * FNw), PSeaWord(@FSqr[0]), False, SeaAt(Tab, G * N * FNw));
      Inc(G);
    end;
  end;

  FillChar(R^, N * FNw * SizeOf(UInt64), 0);
  Move(FOne[0], R^, FNw * SizeOf(UInt64));                  // R := 1
  I := Bits - 1;
  while I >= 0 do
  begin
    if BigNumberIsBitSet(Exp, I) then
    begin
      // 窗口 [I-L+1 .. I]，L 至多 W，最低位 I-L+1 是这 L 位里最低的 1
      LMax := W;
      if I + 1 < LMax then
        LMax := I + 1;
      L := 1;
      for S := 1 to LMax - 1 do
        if BigNumberIsBitSet(Exp, I - S) then
          L := S + 1;
      Val := 0;
      for S := 0 to L - 1 do
        Val := Val * 2 + Ord(BigNumberIsBitSet(Exp, I - S));   // 最高位在左
      for S := 1 to L do
        MulCore(R, nil, True, R);
      MulCore(R, SeaAt(Tab, (Val shr 1) * N * FNw), False, R);
      Dec(I, L);
    end
    else
    begin
      MulCore(R, nil, True, R);
      Dec(I);
    end;
  end;
end;

// 多项式的前 Count 项化成 Montgomery 形式（不够的补 0），各项必须已经小于 p
function TCnSeaFastRing.PolyToWords(Src: TCnBigNumberPolynomial; Count: Integer;
  Dst: PSeaWord): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 0 to Count - 1 do
  begin
    if I <= Src.MaxDegree then
    begin
      if not BigToWords(Src[I], SeaAt(Dst, I * FNw)) then Exit;
      MontgomeryMul(SeaAt(Dst, I * FNw), PSeaWord(@FR2[0]), SeaAt(Dst, I * FNw));
    end
    else
      FillChar(SeaAt(Dst, I * FNw)^, FNw * SizeOf(UInt64), 0);
  end;
  Result := True;
end;

// 前 Count 项的 Montgomery 形式化成普通形式写回多项式
procedure TCnSeaFastRing.WordsToPoly(Src: PSeaWord; Count: Integer; Res: TCnBigNumberPolynomial);
var
  I: Integer;
begin
  Res.Clear;
  for I := 0 to Count - 1 do
  begin
    MontgomeryMul(SeaAt(Src, I * FNw), PSeaWord(@FPlainOne[0]), PSeaWord(@FTmpOut[0]));
    WordsToBig(PSeaWord(@FTmpOut[0]), Res.Add);
  end;
  Res.CorrectTop;
end;

function TCnSeaFastRing.Power(Res, Base: TCnBigNumberPolynomial; Exp: TCnBigNumber): Boolean;
var
  B: TCnBigNumberPolynomial;
begin
  Result := False;
  if (Res = nil) or (Base = nil) or (Exp = nil) or Exp.IsNegative then Exit;
  if Exp.IsZero then
  begin
    BigNumberPolynomialSetOne(Res);
    Result := True;
    Exit;
  end;
  B := FSeaPolynomialPool.Obtain;
  try
    BigNumberPolynomialCopy(B, Base);
    BigNumberPolynomialNonNegativeModBigNumber(B, FPrime);
    if B.MaxDegree >= FModulus.MaxDegree then
      BigNumberPolynomialGaloisMod(B, B, FModulus, FPrime);
    if not PolyToWords(B, FModulus.MaxDegree, PSeaWord(@FA[0])) then Exit;
    PowerCore(Exp, PSeaWord(@FA[0]), PSeaWord(@FAcc[0]));
    WordsToPoly(PSeaWord(@FAcc[0]), FModulus.MaxDegree, Res);
    Result := True;
  finally
    FSeaPolynomialPool.Recycle(B);
  end;
end;

function TCnSeaFastRing.Mul(Res, A, B: TCnBigNumberPolynomial): Boolean;
begin
  Result := False;
  if (Res = nil) or (A = nil) or (B = nil) then Exit;
  if (A.MaxDegree >= FModulus.MaxDegree) or (B.MaxDegree >= FModulus.MaxDegree) then Exit;
  if not PolyToWords(A, FModulus.MaxDegree, PSeaWord(@FA[0])) then Exit;
  if not PolyToWords(B, FModulus.MaxDegree, PSeaWord(@FB[0])) then Exit;
  MulCore(PSeaWord(@FA[0]), PSeaWord(@FB[0]), False, PSeaWord(@FA[0]));
  WordsToPoly(PSeaWord(@FA[0]), FModulus.MaxDegree, Res);
  Result := True;
end;

// R := A·Y2 mod f，Y2 = x^3 + A·x + B 是曲线方程的右端，Y2W 是 Y2 的 Montgomery 形式
// （第 0 项是 B，第 1 项是 A，N 个系数）。Y2 的次数必须小于 f 的次数，L 阶除法多项式的次数
// 是 (L^2-1)/2，L 至少取 3 时满足。A、R 都是 N 个系数的 Montgomery 形式，可以是同一块。
// Y2 只有三项，乘它不必做整个多项式乘法：三项各自错开 0、1、3 位累加，乘积的次数最多是
// N+2，高出 f 的三项逐个减去 f 的倍式
procedure TCnSeaFastRing.MulByY2(R, A, Y2W: PSeaWord);
var
  N, I, K, J: Integer;
  T, V, C: PSeaWord;
begin
  N := FModulus.MaxDegree;
  T := PSeaWord(@FWork[0]);                        // N+3 个累加器
  FillChar(T^, (N + 3) * FWc * SizeOf(UInt64), 0);
  for I := 0 to N - 1 do
  begin
    if SeaIsZero(SeaAt(A, I * FNw), FNw) then
      Continue;
    SeaWordMulAddBlock(SeaAt(T, I * FWc), SeaAt(A, I * FNw), Y2W, FNw);
    SeaWordMulAddBlock(SeaAt(T, (I + 1) * FWc), SeaAt(A, I * FNw), SeaAt(Y2W, FNw), FNw);
    SeaWordMulAddBlock(SeaAt(T, (I + 3) * FWc), SeaAt(A, I * FNw), PSeaWord(@FOne[0]), FNw);
  end;
  for I := 0 to N + 2 do
    Reduce(SeaAt(T, I * FWc));
  V := SeaAt(T, (N + 3) * FWc);                    // N+3 项，乘积的各项
  for I := 0 to N + 2 do
    Move(SeaAt(T, I * FWc)^, SeaAt(V, I * FNw)^, FNw * SizeOf(UInt64));
  for K := N + 2 downto N do
  begin
    C := SeaAt(V, K * FNw);
    if SeaIsZero(C, FNw) then
      Continue;
    for J := 0 to N do
    begin
      MontgomeryMul(C, SeaAt(PSeaWord(@FF[0]), J * FNw), PSeaWord(@FTmpOut[0]));
      SubMod(SeaAt(V, (K - N + J) * FNw), PSeaWord(@FTmpOut[0]), SeaAt(V, (K - N + J) * FNw));
    end;
  end;
  Move(V^, R^, N * FNw * SizeOf(UInt64));
end;

function TCnSeaFastRing.FrobeniusTable(R1: TCnBigNumberPolynomial): Boolean;
var
  N, I: Integer;
  Tab: PSeaWord;
begin
  Result := False;
  if (R1 = nil) or (R1.MaxDegree >= FModulus.MaxDegree) then Exit;
  N := FModulus.MaxDegree;
  SetLength(FPow, N * N * FNw);
  Tab := PSeaWord(@FPow[0]);
  FillChar(Tab^, N * N * FNw * SizeOf(UInt64), 0);
  // 第 0 项是 1。f 是一次的时候环里只有常数，表只要这一项
  Move(FOne[0], Tab^, FNw * SizeOf(UInt64));
  if N < 2 then
  begin
    Result := True;
    Exit;
  end;
  if not PolyToWords(R1, N, SeaAt(Tab, N * FNw)) then Exit;   // 第 1 项是 q
  for I := 2 to N - 1 do
    MulCore(SeaAt(Tab, (I - 1) * N * FNw), SeaAt(Tab, N * FNw), False, SeaAt(Tab, I * N * FNw));
  Result := True;
end;

function TCnSeaFastRing.FrobeniusStep(Res, V: TCnBigNumberPolynomial): Boolean;
var
  N: Integer;
begin
  Result := False;
  if (Res = nil) or (V = nil) or (V.MaxDegree >= FModulus.MaxDegree) then Exit;
  N := FModulus.MaxDegree;
  if not PolyToWords(V, N, PSeaWord(@FA[0])) then Exit;
  ComposeCore(PSeaWord(@FA[0]), PSeaWord(@FPow[0]), PSeaWord(@FSqr[0]));
  WordsToPoly(PSeaWord(@FSqr[0]), N, Res);
  Result := True;
end;

// 欧几里得算法的工作区的第 I 个槽（每个槽放得下一个 N 次多项式的 Montgomery 形式）
function TCnSeaFastRing.GcdSlot(I: Integer): PSeaWord;
begin
  Result := SeaAt(PSeaWord(@FGcd[0]), I * (FModulus.MaxDegree + 1) * FNw);
end;

// W 的次数，至多 MaxD；全是零时返回 -1
function TCnSeaFastRing.Degree(W: PSeaWord; MaxD: Integer): Integer;
begin
  Result := MaxD;
  while (Result >= 0) and SeaIsZero(SeaAt(W, Result * FNw), FNw) do
    Dec(Result);
end;

// Dst := Src 在 F_p 中的逆的 Montgomery 形式，Src 是 Montgomery 形式。Src 是零时返回 False
function TCnSeaFastRing.InvCoeff(Dst, Src: PSeaWord): Boolean;
var
  T0, T1: PSeaWord;
begin
  Result := False;
  if SeaIsZero(Src, FNw) then Exit;
  T0 := GcdSlot(9);
  T1 := GcdSlot(10);
  MontgomeryMul(Src, PSeaWord(@FPlainOne[0]), T0);          // 还原成普通形式
  WordsToBig(T0, FTmpB);
  if not BigNumberModularInverse(FTmpA, FTmpB, FPrime) then Exit;
  BigToWords(FTmpA, T1);
  MontgomeryMul(T1, PSeaWord(@FR2[0]), Dst);                // 再化成 Montgomery 形式
  Result := True;
end;

// 多项式的带余除法，都在 Montgomery 域：R 里是被除式的 DA+1 项，B 是除式的 DB+1 项
// （DB >= 0，首项系数的逆的 Montgomery 形式是 InvLead）。结束后 R 里是余式（高于 DB 的项
// 都清掉了），商的各项写在 Q 里（Q 为 nil 时不要商）。返回余式的次数
function TCnSeaFastRing.PolyDivMod(Q, R: PSeaWord; DA: Integer; B: PSeaWord; DB: Integer;
  InvLead: PSeaWord): Integer;
var
  K, I: Integer;
  RI, BI, AI, QK, T1: PSeaWord;
begin
  QK := GcdSlot(7);
  T1 := GcdSlot(10);
  for K := DA downto DB do
  begin
    RI := SeaAt(R, K * FNw);
    if Q <> nil then
      FillChar(SeaAt(Q, (K - DB) * FNw)^, FNw * SizeOf(UInt64), 0);
    if SeaIsZero(RI, FNw) then
      Continue;
    MontgomeryMul(RI, InvLead, QK);                         // 商的这一项
    if Q <> nil then
      Move(QK^, SeaAt(Q, (K - DB) * FNw)^, FNw * SizeOf(UInt64));
    FillChar(RI^, FNw * SizeOf(UInt64), 0);
    // R 的低 DB 项减去 QK·B
    for I := 0 to DB - 1 do
    begin
      BI := SeaAt(B, I * FNw);
      if SeaIsZero(BI, FNw) then
        Continue;
      AI := SeaAt(R, (K - DB + I) * FNw);
      MontgomeryMul(QK, BI, T1);
      SeaWordSubMod(AI, T1, AI, PSeaWord(@FP[0]), FNw);
    end;
  end;
  Result := Degree(R, DB - 1);
end;

function TCnSeaFastRing.Gcd(Res, A, B: TCnBigNumberPolynomial): Boolean;
begin
  Result := False;
  if (Res = nil) or (A = nil) or (B = nil) then Exit;
  if (A.MaxDegree > FModulus.MaxDegree) or (B.MaxDegree > FModulus.MaxDegree) then Exit;
  if not ToPolyWords(A, PSeaWord(@FA[0])) then Exit;
  if not ToPolyWords(B, PSeaWord(@FB[0])) then Exit;
  Result := GcdWords(PSeaWord(@FA[0]), PSeaWord(@FA[0]), PSeaWord(@FB[0]));
  if Result then
    FromPolyWords(PSeaWord(@FA[0]), Res);
end;

function TCnSeaFastRing.GcdWords(Res, A, B: PSeaWord): Boolean;
var
  N, DA, DB, DR, I: Integer;
  R0, R1, RT, Inv: PSeaWord;
begin
  Result := False;
  N := FModulus.MaxDegree;
  R0 := GcdSlot(0);
  R1 := GcdSlot(1);
  Inv := GcdSlot(8);
  // 欧几里得算法的工作区：R0 放 A、R1 放 B，各 N+1 项
  FillChar(R0^, 2 * (N + 1) * FNw * SizeOf(UInt64), 0);
  Move(A^, R0^, (N + 1) * FNw * SizeOf(UInt64));
  Move(B^, R1^, (N + 1) * FNw * SizeOf(UInt64));
  DA := Degree(R0, N);
  DB := Degree(R1, N);
  // 让 R0 的次数不小于 R1 的
  if DA < DB then
  begin
    RT := R0; R0 := R1; R1 := RT;
    I := DA; DA := DB; DB := I;
  end;
  while DB >= 0 do
  begin
    if not InvCoeff(Inv, SeaAt(R1, DB * FNw)) then Exit;
    DR := PolyDivMod(nil, R0, DA, R1, DB, Inv);            // R0 := R0 mod R1
    RT := R0; R0 := R1; R1 := RT;                          // (R0, R1) := (R1, 余式)
    DA := DB;
    DB := DR;
  end;
  // R0 是最大公因式，化成首一
  if DA >= 0 then
  begin
    if not InvCoeff(Inv, SeaAt(R0, DA * FNw)) then Exit;
    for I := 0 to DA do
      MontgomeryMul(SeaAt(R0, I * FNw), Inv, SeaAt(R0, I * FNw));
  end;
  Move(R0^, Res^, (N + 1) * FNw * SizeOf(UInt64));
  Result := True;
end;

function TCnSeaFastRing.Inverse(Res, A: TCnBigNumberPolynomial): Boolean;
var
  N: Integer;
begin
  Result := False;
  if (Res = nil) or (A = nil) then Exit;
  if A.MaxDegree >= FModulus.MaxDegree then Exit;
  N := FModulus.MaxDegree;
  if not PolyToWords(A, N, PSeaWord(@FA[0])) then Exit;
  Result := InverseWords(PSeaWord(@FB[0]), PSeaWord(@FA[0]));
  if Result then
    WordsToPoly(PSeaWord(@FB[0]), N, Res);
end;

// 扩展欧几里得：r0·u0 + r1·u1 = Src (mod f)，从 r0 = f、u0 = 0、r1 = Src、u1 = 1 开始，
// 余式变成常数时 u0 就是逆（再除以这个常数）
function TCnSeaFastRing.InverseWords(Dst, Src: PSeaWord): Boolean;
var
  N, DR0, DR1, DR2, DQ, DU0, DU1, DU2, I, J: Integer;
  R0, R1, R2, RT, U0, U1, U2, UT, Q, Inv, T1: PSeaWord;
begin
  Result := False;
  N := FModulus.MaxDegree;
  R0 := GcdSlot(0);
  R1 := GcdSlot(1);
  R2 := GcdSlot(2);
  U0 := GcdSlot(3);
  U1 := GcdSlot(4);
  U2 := GcdSlot(5);
  Q := GcdSlot(6);
  Inv := GcdSlot(8);
  T1 := GcdSlot(10);
  FillChar(R0^, 7 * (N + 1) * FNw * SizeOf(UInt64), 0);
  Move(FF[0], R0^, (N + 1) * FNw * SizeOf(UInt64));
  DR0 := N;
  Move(Src^, R1^, N * FNw * SizeOf(UInt64));
  DR1 := Degree(R1, N - 1);
  if DR1 < 0 then Exit;
  DU0 := -1;
  Move(FOne[0], U1^, FNw * SizeOf(UInt64));
  DU1 := 0;
  while DR1 >= 0 do
  begin
    if not InvCoeff(Inv, SeaAt(R1, DR1 * FNw)) then Exit;
    // R2 取 R0 的副本当作被除式，余式落在 R2 里，商落在 Q 里
    Move(R0^, R2^, (DR0 + 1) * FNw * SizeOf(UInt64));
    FillChar(SeaAt(R2, (DR0 + 1) * FNw)^, (N - DR0) * FNw * SizeOf(UInt64), 0);
    DQ := DR0 - DR1;
    DR2 := PolyDivMod(Q, R2, DR0, R1, DR1, Inv);
    // U2 := U0 - Q·U1。U 的次数严格上升，Q·U1 的次数至多是 N（最后一轮余式是常数时取到）
    FillChar(U2^, (N + 1) * FNw * SizeOf(UInt64), 0);
    for I := 0 to DQ do
    begin
      if SeaIsZero(SeaAt(Q, I * FNw), FNw) then
        Continue;
      for J := 0 to DU1 do
      begin
        if SeaIsZero(SeaAt(U1, J * FNw), FNw) then
          Continue;
        MontgomeryMul(SeaAt(Q, I * FNw), SeaAt(U1, J * FNw), T1);
        SeaWordSubMod(SeaAt(U2, (I + J) * FNw), T1, SeaAt(U2, (I + J) * FNw), PSeaWord(@FP[0]), FNw);
      end;
    end;
    for J := 0 to DU0 do
      SeaWordAddMod(SeaAt(U2, J * FNw), SeaAt(U0, J * FNw), SeaAt(U2, J * FNw), PSeaWord(@FP[0]), FNw);
    DU2 := Degree(U2, N);
    RT := R0; R0 := R1; R1 := R2; R2 := RT;
    DR0 := DR1;
    DR1 := DR2;
    UT := U0; U0 := U1; U1 := U2; U2 := UT;
    DU0 := DU1;
    DU1 := DU2;
  end;
  // R0 是 A 与 f 的最大公因式，必须是常数；逆是 U0 除以它
  if DR0 <> 0 then Exit;
  if not InvCoeff(Inv, R0) then Exit;
  for I := 0 to DU0 do
    MontgomeryMul(SeaAt(U0, I * FNw), Inv, SeaAt(U0, I * FNw));
  Move(U0^, Dst^, N * FNw * SizeOf(UInt64));
  Result := True;
end;

// 带余除法，见声明的说明。A、B、R、Q 都是 PolyWords 个字
function TCnSeaFastRing.DivModWords(Q, R, A, B: PSeaWord): Boolean;
var
  N, DA, DB: Integer;
  Inv: PSeaWord;
begin
  Result := False;
  N := FModulus.MaxDegree;
  DA := Degree(A, N);
  DB := Degree(B, N);
  if DB < 0 then Exit;
  // 商、余数都是整块写满 N+1 项，高次的 0 也要写进去，不能留着调用方缓冲里的旧数据
  if Q <> nil then
    FillChar(Q^, (N + 1) * FNw * SizeOf(UInt64), 0);
  // 被除式次数更低时商是 0、余式就是它自己
  if DA < DB then
  begin
    if R <> A then
      Move(A^, R^, (N + 1) * FNw * SizeOf(UInt64));
    Result := True;
    Exit;
  end;
  if R <> A then
    Move(A^, R^, (N + 1) * FNw * SizeOf(UInt64));
  Inv := GcdSlot(8);
  if not InvCoeff(Inv, SeaAt(B, DB * FNw)) then Exit;
  PolyDivMod(Q, R, DA, B, DB, Inv);
  Result := True;
end;

// 一个环元素占的字数
function TCnSeaFastRing.ItemWords: Integer;
begin
  Result := FModulus.MaxDegree * FNw;
end;

// 一个次数不超过 f 的次数的多项式占的字数
function TCnSeaFastRing.PolyWords: Integer;
begin
  Result := (FModulus.MaxDegree + 1) * FNw;
end;

function TCnSeaFastRing.ToPolyWords(Src: TCnBigNumberPolynomial; Dst: PSeaWord): Boolean;
begin
  Result := PolyToWords(Src, FModulus.MaxDegree + 1, Dst);
end;

procedure TCnSeaFastRing.FromPolyWords(Src: PSeaWord; Res: TCnBigNumberPolynomial);
begin
  WordsToPoly(Src, FModulus.MaxDegree + 1, Res);
end;

function TCnSeaFastRing.Buffer(I: Integer): PSeaWord;
begin
  Result := PSeaWord(@FTmpW[I * FModulus.MaxDegree * FNw]);
end;

function TCnSeaFastRing.ToWords(Src: TCnBigNumberPolynomial; Dst: PSeaWord): Boolean;
begin
  Result := PolyToWords(Src, FModulus.MaxDegree, Dst);
end;

procedure TCnSeaFastRing.FromWords(Src: PSeaWord; Res: TCnBigNumberPolynomial);
begin
  WordsToPoly(Src, FModulus.MaxDegree, Res);
end;

procedure TCnSeaFastRing.ZeroWords(Dst: PSeaWord);
begin
  FillChar(Dst^, ItemWords * SizeOf(UInt64), 0);
end;

procedure TCnSeaFastRing.CopyWords(Dst, Src: PSeaWord);
begin
  Move(Src^, Dst^, ItemWords * SizeOf(UInt64));
end;

procedure TCnSeaFastRing.PowerWords(R, Base: PSeaWord; Exp: TCnBigNumber);
begin
  PowerCore(Exp, Base, R);
end;

procedure TCnSeaFastRing.MulWords(R, A, B: PSeaWord; Square: Boolean);
begin
  MulCore(A, B, Square, R);
end;

procedure TCnSeaFastRing.AddWords(R, A, B: PSeaWord);
var
  I: Integer;
begin
  for I := 0 to FModulus.MaxDegree - 1 do
    SeaWordAddMod(SeaAt(A, I * FNw), SeaAt(B, I * FNw), SeaAt(R, I * FNw), PSeaWord(@FP[0]), FNw);
end;

procedure TCnSeaFastRing.SubWords(R, A, B: PSeaWord);
var
  I: Integer;
begin
  for I := 0 to FModulus.MaxDegree - 1 do
    SeaWordSubMod(SeaAt(A, I * FNw), SeaAt(B, I * FNw), SeaAt(R, I * FNw), PSeaWord(@FP[0]), FNw);
end;

procedure TCnSeaFastRing.NegWords(R, A: PSeaWord);
var
  I: Integer;
begin
  // 0 - A[I]。被减数取 0 时减法的借位只会是 0 或 1，加上 p 就补回来了
  for I := 0 to FModulus.MaxDegree - 1 do
    SeaWordSubMod(PSeaWord(@FZero[0]), SeaAt(A, I * FNw), SeaAt(R, I * FNw), PSeaWord(@FP[0]), FNw);
end;

function TCnSeaFastRing.IsZeroWords(A: PSeaWord): Boolean;
begin
  Result := SeaIsZero(A, ItemWords);
end;

function TCnSeaFastRing.EqualWords(A, B: PSeaWord): Boolean;
begin
  Result := SeaWordCmp(A, B, ItemWords) = 0;
end;

{$ELSE}

// 32 位平台：Valid 恒为 False，下面的方法不会被调用
function TCnSeaFastRing.Setup: Boolean;
begin
  Result := False;
end;

function TCnSeaFastRing.BigToWords(B: TCnBigNumber; W: PSeaWord; NoMod: Boolean): Boolean;
begin
  Result := False;
end;

procedure TCnSeaFastRing.WordsToBig(W: PSeaWord; B: TCnBigNumber);
begin
end;

procedure TCnSeaFastRing.MontgomeryMul(A, B, C: PSeaWord);
begin
end;

procedure TCnSeaFastRing.Reduce(T: PSeaWord);
begin
end;

procedure TCnSeaFastRing.SubMod(A, B, R: PSeaWord);
begin
end;

procedure TCnSeaFastRing.AddMod(A, B, R: PSeaWord);
begin
end;

procedure TCnSeaFastRing.SquareToWork(A: PSeaWord; Count: Integer; Work: PSeaWord);
begin
end;

procedure TCnSeaFastRing.SmallMul(A, B: PSeaWord; Count: Integer; Square: Boolean;
  R, Work: PSeaWord);
begin
end;

function TCnSeaFastRing.KaraTmpWords(Count: Integer): Integer;
begin
  Result := 0;
end;

procedure TCnSeaFastRing.KaraMul(A, B: PSeaWord; Count: Integer; Square: Boolean;
  R, Tmp: PSeaWord);
begin
end;

procedure TCnSeaFastRing.BarrettWords(T, R: PSeaWord);
begin
end;

procedure TCnSeaFastRing.SeriesInverse;
begin
end;

procedure TCnSeaFastRing.MulByY2(R, A, Y2W: PSeaWord);
begin
end;

procedure TCnSeaFastRing.Convolve(A: PSeaWord; SA, NA: Integer; B: PSeaWord; SB, NB: Integer;
  Mlo, Mhi: Integer; Work: PSeaWord);
begin
end;

procedure TCnSeaFastRing.MulCore(A, B: PSeaWord; Square: Boolean; R: PSeaWord);
begin
end;

procedure TCnSeaFastRing.BarrettCore(T, R: PSeaWord);
begin
end;

procedure TCnSeaFastRing.ComposeCore(V, Tab, R: PSeaWord);
begin
end;

procedure TCnSeaFastRing.PowerCore(Exp: TCnBigNumber; Base, R: PSeaWord);
begin
end;

function TCnSeaFastRing.PolyToWords(Src: TCnBigNumberPolynomial; Count: Integer;
  Dst: PSeaWord): Boolean;
begin
  Result := False;
end;

procedure TCnSeaFastRing.WordsToPoly(Src: PSeaWord; Count: Integer; Res: TCnBigNumberPolynomial);
begin
end;

function TCnSeaFastRing.Power(Res, Base: TCnBigNumberPolynomial; Exp: TCnBigNumber): Boolean;
begin
  Result := False;
end;

function TCnSeaFastRing.Mul(Res, A, B: TCnBigNumberPolynomial): Boolean;
begin
  Result := False;
end;

function TCnSeaFastRing.FrobeniusTable(R1: TCnBigNumberPolynomial): Boolean;
begin
  Result := False;
end;

function TCnSeaFastRing.FrobeniusStep(Res, V: TCnBigNumberPolynomial): Boolean;
begin
  Result := False;
end;

function TCnSeaFastRing.GcdSlot(I: Integer): PSeaWord;
begin
  Result := nil;
end;

function TCnSeaFastRing.Degree(W: PSeaWord; MaxD: Integer): Integer;
begin
  Result := -1;
end;

function TCnSeaFastRing.InvCoeff(Dst, Src: PSeaWord): Boolean;
begin
  Result := False;
end;

function TCnSeaFastRing.PolyDivMod(Q, R: PSeaWord; DA: Integer; B: PSeaWord; DB: Integer;
  InvLead: PSeaWord): Integer;
begin
  Result := -1;
end;

function TCnSeaFastRing.Gcd(Res, A, B: TCnBigNumberPolynomial): Boolean;
begin
  Result := False;
end;

function TCnSeaFastRing.Inverse(Res, A: TCnBigNumberPolynomial): Boolean;
begin
  Result := False;
end;

function TCnSeaFastRing.ItemWords: Integer;
begin
  Result := 0;
end;

function TCnSeaFastRing.PolyWords: Integer;
begin
  Result := 0;
end;

function TCnSeaFastRing.ToPolyWords(Src: TCnBigNumberPolynomial; Dst: PSeaWord): Boolean;
begin
  Result := False;
end;

procedure TCnSeaFastRing.FromPolyWords(Src: PSeaWord; Res: TCnBigNumberPolynomial);
begin
end;

function TCnSeaFastRing.Buffer(I: Integer): PSeaWord;
begin
  Result := nil;
end;

function TCnSeaFastRing.ToWords(Src: TCnBigNumberPolynomial; Dst: PSeaWord): Boolean;
begin
  Result := False;
end;

procedure TCnSeaFastRing.FromWords(Src: PSeaWord; Res: TCnBigNumberPolynomial);
begin
end;

procedure TCnSeaFastRing.ZeroWords(Dst: PSeaWord);
begin
end;

procedure TCnSeaFastRing.CopyWords(Dst, Src: PSeaWord);
begin
end;

procedure TCnSeaFastRing.PowerWords(R, Base: PSeaWord; Exp: TCnBigNumber);
begin
end;

procedure TCnSeaFastRing.MulWords(R, A, B: PSeaWord; Square: Boolean);
begin
end;

procedure TCnSeaFastRing.AddWords(R, A, B: PSeaWord);
begin
end;

procedure TCnSeaFastRing.SubWords(R, A, B: PSeaWord);
begin
end;

procedure TCnSeaFastRing.NegWords(R, A: PSeaWord);
begin
end;

function TCnSeaFastRing.IsZeroWords(A: PSeaWord): Boolean;
begin
  Result := True;
end;

function TCnSeaFastRing.EqualWords(A, B: PSeaWord): Boolean;
begin
  Result := False;
end;

function TCnSeaFastRing.InverseWords(Dst, Src: PSeaWord): Boolean;
begin
  Result := False;
end;

function TCnSeaFastRing.GcdWords(Res, A, B: PSeaWord): Boolean;
begin
  Result := False;
end;

function TCnSeaFastRing.DivModWords(Q, R, A, B: PSeaWord): Boolean;
begin
  Result := False;
end;

{$ENDIF}

// 在 F_p[x]/(F) 中计算 Base 的 Exp 次幂，F 首一。能用 TCnSeaFastRing 时用它，
// 其余平台用通用的实现
function SeaPolyPowerMod(Res, Base: TCnBigNumberPolynomial; Exp, Prime: TCnBigNumber;
  F: TCnBigNumberPolynomial): Boolean;
var
  Ring: TCnSeaFastRing;
begin
  Result := False;
  if (Res = nil) or (Base = nil) or (Exp = nil) or (Prime = nil) or (F = nil) then Exit;
  Ring := TCnSeaFastRing.Create(F, Prime);
  try
    if Ring.Valid then
      Result := Ring.Power(Res, Base, Exp)
    else
      Result := BigNumberPolynomialGaloisPowerBarrett(Res, Base, Exp, Prime, F);
  finally
    Ring.Free;
  end;
end;

// 在 F_p[x]/(F) 中计算 A·B，F 首一，A、B 的次数小于 F 的次数。
// 能用 TCnSeaFastRing 时用它，其余平台用通用的实现
function SeaPolyMulMod(Res, A, B: TCnBigNumberPolynomial; Prime: TCnBigNumber;
  F: TCnBigNumberPolynomial): Boolean;
var
  Ring: TCnSeaFastRing;
begin
  Result := False;
  if (Res = nil) or (A = nil) or (B = nil) or (Prime = nil) or (F = nil) then Exit;
  Ring := TCnSeaFastRing.Create(F, Prime);
  try
    if Ring.Valid then
      Result := Ring.Mul(Res, A, B)
    else
    begin
      Result := BigNumberPolynomialGaloisMul(Res, A, B, Prime, F);
      BigNumberPolynomialNonNegativeModBigNumber(Res, Prime);
      Res.CorrectTop;
    end;
  finally
    Ring.Free;
  end;
end;

{$IFDEF CPU64BITS}

// 与下面 SeaEvaluateModularPolynomial 算的是同一个东西，区别在怎么得到每个系数 mod P 的值：
// ΦL 的系数长达几千位，那里每个系数都要对 P 做一次大数除法。这里把系数按 64 位的字拆开，
// c = Σ W[k]·2^(64·k)，预先算好 Q[k] = 2^(64·k)·R^2 mod P 的 Montgomery 形式（R = 2^(64·Nw)），
// Σ W[k]·Q[k] 做一次 REDC 就是 c 的 Montgomery 形式：每个字只是一次单字乘多字。
// P 不到两个字长、或者放不下缓冲时返回 False，调用方改用另一种
function SeaEvaluateModularPolynomialWords(Res: TCnBigNumberPolynomial;
  PhiL: TCnBigNumberBiPolynomial; XValue, P: TCnBigNumber): Boolean;
var
  Nw, MaxDeg, MaxY, MaxK, I, J, K, M, Bytes, Total, T: Integer;
  PInv, Wd: UInt64;
  PW, One, R2, W64, XW, CM, T1, PlainOne: TSeaWords;
  XPows, Pow2, Acc, AccW: TSeaWords;
  Buf: array of Byte;
  YL: TCnSparseBigNumberList;
  Pair: TCnExponentBigNumberPair;
  C: TCnBigNumber;
begin
  Result := False;
  if (Res = nil) or (PhiL = nil) or (XValue = nil) or (P = nil) or P.IsZero or P.IsNegative then Exit;
  Nw := (BigNumberGetBitsCount(P) + 63) div 64;
  // 字乘法要求两个乘数都小于 P；P 不到两个字长时 2^64 不小于 P
  if (Nw < 2) or (Nw > CN_SEA_MAX_NW) or (not BigNumberIsOdd(P)) then Exit;
  MaxDeg := PhiL.MaxXDegree;
  MaxY := PhiL.MaxYDegree;
  if (MaxDeg < 0) or (MaxY < 0) or (MaxDeg > 100000) or (MaxY > 100000) then Exit;

  // 系数至多占多少个字
  MaxK := 1;
  for J := 0 to MaxDeg do
  begin
    YL := PhiL.YFactorsList[J];
    if YL <> nil then
      for I := 0 to YL.Count - 1 do
      begin
        Pair := YL[I];
        if (Pair <> nil) and (Pair.Value <> nil) then
        begin
          M := (BigNumberGetBytesCount(Pair.Value) + 7) div 8;
          if M > MaxK then
            MaxK := M;
        end;
      end;
  end;
  Total := MaxK * 8;

  SetLength(PW, Nw);
  SetLength(One, Nw);
  SetLength(R2, Nw);
  SetLength(W64, Nw);
  SetLength(XW, Nw);
  SetLength(CM, Nw);
  SetLength(T1, Nw);
  SetLength(PlainOne, Nw);
  SetLength(AccW, 2 * Nw + 2);
  SetLength(XPows, (MaxDeg + 1) * Nw);
  SetLength(Pow2, MaxK * Nw);
  SetLength(Acc, (MaxY + 1) * Nw);
  SetLength(Buf, Total);
  FillChar(Acc[0], Length(Acc) * SizeOf(UInt64), 0);
  FillChar(PlainOne[0], Nw * SizeOf(UInt64), 0);
  PlainOne[0] := 1;

  C := FSeaBigNumberPool.Obtain;
  try
    if not SeaBigToWords(P, PSeaWord(@PW[0]), Nw) then Exit;
    PInv := SeaNegInv64(PW[0]);
    // Montgomery 形式的 1（R mod P）与 R^2 mod P
    BigNumberSetWord(C, 1);
    BigNumberShiftLeft(C, C, 64 * Nw);
    BigNumberNonNegativeMod(C, C, P);
    if not SeaBigToWords(C, PSeaWord(@One[0]), Nw) then Exit;
    BigNumberDirectMulMod(C, C, C, P);
    if not SeaBigToWords(C, PSeaWord(@R2[0]), Nw) then Exit;
    // XValue 的各次幂的 Montgomery 形式
    BigNumberNonNegativeMod(C, XValue, P);
    if not SeaBigToWords(C, PSeaWord(@XW[0]), Nw) then Exit;
    SeaMontgomeryMul(PSeaWord(@XW[0]), PSeaWord(@R2[0]), PSeaWord(@XW[0]), PSeaWord(@PW[0]), PInv, Nw);
    Move(One[0], XPows[0], Nw * SizeOf(UInt64));
    for J := 1 to MaxDeg do
      SeaMontgomeryMul(PSeaWord(@XPows[(J - 1) * Nw]), PSeaWord(@XW[0]), PSeaWord(@XPows[J * Nw]),
        PSeaWord(@PW[0]), PInv, Nw);
    // Q[k] = 2^(64·k)·R^2 mod P 的 Montgomery 形式：Q[0] 就是 R^2 mod P，每往上一个字乘一次 2^64
    Move(R2[0], Pow2[0], Nw * SizeOf(UInt64));
    if MaxK > 1 then
    begin
      FillChar(XW[0], Nw * SizeOf(UInt64), 0);
      XW[1] := 1;                                    // 普通形式的 2^64
      SeaMontgomeryMul(PSeaWord(@XW[0]), PSeaWord(@R2[0]), PSeaWord(@W64[0]), PSeaWord(@PW[0]), PInv, Nw);
      for K := 1 to MaxK - 1 do
        SeaMontgomeryMul(PSeaWord(@Pow2[(K - 1) * Nw]), PSeaWord(@W64[0]), PSeaWord(@Pow2[K * Nw]),
          PSeaWord(@PW[0]), PInv, Nw);
    end;

    // Res[I] = Σ_J c[J, I]·XValue^J，c[J, I] 是 X^J·Y^I 的系数
    Res.Clear;
    Res.MaxDegree := MaxY;
    for I := 0 to MaxY do
      Res[I].SetZero;
    for J := 0 to MaxDeg do
    begin
      YL := PhiL.YFactorsList[J];
      if YL = nil then
        Continue;
      for I := 0 to YL.Count - 1 do
      begin
        Pair := YL[I];
        if (Pair = nil) or (Pair.Value = nil) or Pair.Value.IsZero then
          Continue;
        // 系数的绝对值按大端写到 Buf 的右端，前面补 0（上一个系数可能写得更靠左，所以要清）
        Bytes := BigNumberGetBytesCount(Pair.Value);
        FillChar(Buf[0], Total - Bytes, 0);
        BigNumberToBinary(Pair.Value, PAnsiChar(@Buf[Total - Bytes]));
        M := (Bytes + 7) div 8;
        FillChar(AccW[0], (2 * Nw + 2) * SizeOf(UInt64), 0);
        for K := 0 to M - 1 do
        begin
          // 第 K 个字（低到高）占 Buf[Total-8-8K .. Total-1-8K]，大端
{$IFDEF FPC}
{$IFDEF ENDIAN_LITTLE}
          Wd := PUInt64(@Buf[Total - 8 - 8 * K])^;      // 偏移是 8 的倍数，对齐的
          Wd := ((Wd and $00FF00FF00FF00FF) shl 8) or ((Wd shr 8) and $00FF00FF00FF00FF);
          Wd := ((Wd and $0000FFFF0000FFFF) shl 16) or ((Wd shr 16) and $0000FFFF0000FFFF);
          Wd := (Wd shl 32) or (Wd shr 32);
{$ELSE}
          Wd := 0;
          for T := Total - 8 - 8 * K to Total - 1 - 8 * K do
            Wd := (Wd shl 8) or Buf[T];
{$ENDIF}
{$ELSE}
          Wd := 0;
          for T := Total - 8 - 8 * K to Total - 1 - 8 * K do
            Wd := (Wd shl 8) or Buf[T];
{$ENDIF}
          SeaWordMulAddWord(PSeaWord(@AccW[0]), PSeaWord(@Pow2[K * Nw]), Wd, Nw);
        end;
        SeaReduce(PSeaWord(@AccW[0]), PSeaWord(@PW[0]), PInv, Nw);   // 系数的 Montgomery 形式
        if Pair.Value.IsNegative then
        begin
          // 系数是负的：取负。减法的借位只会是 0 或 1，加上 P 就补回来了
          FillChar(T1[0], Nw * SizeOf(UInt64), 0);
          SeaWordSubMod(PSeaWord(@T1[0]), PSeaWord(@AccW[0]), PSeaWord(@CM[0]), PSeaWord(@PW[0]), Nw);
        end
        else
          Move(AccW[0], CM[0], Nw * SizeOf(UInt64));
        SeaMontgomeryMul(PSeaWord(@CM[0]), PSeaWord(@XPows[J * Nw]), PSeaWord(@T1[0]),
          PSeaWord(@PW[0]), PInv, Nw);
        // 列表是稀疏的，下标不等于次数
        SeaWordAddMod(SeaAt(PSeaWord(@Acc[0]), Pair.Exponent * Nw), PSeaWord(@T1[0]),
          SeaAt(PSeaWord(@Acc[0]), Pair.Exponent * Nw), PSeaWord(@PW[0]), Nw);
      end;
    end;
    // Montgomery 形式化回普通形式
    for I := 0 to MaxY do
    begin
      SeaMontgomeryMul(SeaAt(PSeaWord(@Acc[0]), I * Nw), PSeaWord(@PlainOne[0]), PSeaWord(@T1[0]),
        PSeaWord(@PW[0]), PInv, Nw);
      SeaWordsToBig(PSeaWord(@T1[0]), Nw, Res[I]);
    end;
    Res.CorrectTop;
    Result := True;
  finally
    FSeaBigNumberPool.Recycle(C);
  end;
end;

{$ENDIF}

// 把古典模多项式 PhiL(X, Y) 里的 X 换成 XValue，得到关于 Y 的多项式 Res，系数都在 0 到 P-1 之间。
// PhiL 的系数是绝对值很大的整数，项数是次数的平方级：这里先把 XValue 的各次幂算好，再按它
// 稀疏存储的结构把每个系数乘上对应的幂，每个系数只做一次乘法和一次取模
function SeaEvaluateModularPolynomial(Res: TCnBigNumberPolynomial;
  PhiL: TCnBigNumberBiPolynomial; XValue, P: TCnBigNumber): Boolean;
var
  XPows: array of TCnBigNumber;
  YL: TCnSparseBigNumberList;
  Pair: TCnExponentBigNumberPair;
  T, C: TCnBigNumber;
  I, J, N: Integer;
begin
  Result := False;
  if (Res = nil) or (PhiL = nil) or (XValue = nil) or (P = nil) or P.IsZero then Exit;
  {$IFDEF CPU64BITS}
  if SeaEvaluateModularPolynomialWords(Res, PhiL, XValue, P) then
  begin
    Result := True;
    Exit;
  end;
  {$ENDIF}
  N := PhiL.MaxXDegree;
  SetLength(XPows, N + 1);
  for I := 0 to N do
    XPows[I] := nil;
  T := nil;
  C := nil;
  try
    T := FSeaBigNumberPool.Obtain;
    C := FSeaBigNumberPool.Obtain;
    // XPows[J] = XValue^J mod P
    XPows[0] := FSeaBigNumberPool.Obtain;
    BigNumberSetWord(XPows[0], 1);
    for J := 1 to N do
    begin
      XPows[J] := FSeaBigNumberPool.Obtain;
      BigNumberDirectMulMod(XPows[J], XPows[J - 1], XValue, P);
    end;
    // Res[I] = Σ_J c[J, I]·XValue^J，c[J, I] 是 X^J·Y^I 的系数
    Res.Clear;
    Res.MaxDegree := PhiL.MaxYDegree;
    for I := 0 to Res.MaxDegree do
      Res[I].SetZero;
    for J := 0 to N do
    begin
      YL := PhiL.YFactorsList[J];
      if YL = nil then
        Continue;
      for I := 0 to YL.Count - 1 do
      begin
        Pair := YL[I];
        if (Pair = nil) or (Pair.Value = nil) or Pair.Value.IsZero or XPows[J].IsZero then
          Continue;
        BigNumberNonNegativeMod(C, Pair.Value, P);     // 系数可正可负
        BigNumberDirectMulMod(T, C, XPows[J], P);
        BigNumberAddMod(Res[Pair.Exponent], Res[Pair.Exponent], T, P);
      end;
    end;
    Res.CorrectTop;
    Result := True;
  finally
    for I := 0 to N do
      FSeaBigNumberPool.Recycle(XPows[I]);
    FSeaBigNumberPool.Recycle(C);
    FSeaBigNumberPool.Recycle(T);
  end;
end;

// ================ SEA 第一阶段实现 ================

function CnSeaJInvariant(Res, A, B, P: TCnBigNumber): Boolean;
var
  T1, T2, Num, Den: TCnBigNumber;
begin
  // j = 1728 * 4A^3 / (4A^3 + 27B^2) mod p
  Result := False;
  if (Res = nil) or (A = nil) or (B = nil) or (P = nil) then Exit;
  if P.IsZero or P.IsNegative then Exit;

  T1 := FSeaBigNumberPool.Obtain;
  T2 := FSeaBigNumberPool.Obtain;
  Num := FSeaBigNumberPool.Obtain;
  Den := FSeaBigNumberPool.Obtain;
  try
    // Num = 4 * A^3 mod p
    BigNumberMul(T1, A, A);
    BigNumberNonNegativeMod(T1, T1, P);
    BigNumberMul(T1, T1, A);
    BigNumberNonNegativeMod(T1, T1, P);
    BigNumberCopy(Num, T1);
    BigNumberMulWord(Num, 4);
    BigNumberNonNegativeMod(Num, Num, P);

    // T2 = 27 * B^2 mod p
    BigNumberMul(T1, B, B);
    BigNumberNonNegativeMod(T1, T1, P);
    BigNumberCopy(T2, T1);
    BigNumberMulWord(T2, 27);
    BigNumberNonNegativeMod(T2, T2, P);

    // Den = 4A^3 + 27B^2 mod p （即判别式相关量）
    BigNumberAdd(Den, Num, T2);
    BigNumberNonNegativeMod(Den, Den, P);

    if Den.IsZero then Exit; // 奇异曲线，无 j 不变量

    // j = 1728 * Num / Den mod p
    BigNumberMulWord(Num, 1728);
    BigNumberNonNegativeMod(Num, Num, P);
    BigNumberModularInverse(T1, Den, P);
    BigNumberMul(Res, Num, T1);
    BigNumberNonNegativeMod(Res, Res, P);

    Result := True;
  finally
    FSeaBigNumberPool.Recycle(Den);
    FSeaBigNumberPool.Recycle(Num);
    FSeaBigNumberPool.Recycle(T2);
    FSeaBigNumberPool.Recycle(T1);
  end;
end;

// G 是一些互不相同的一次因子之积，也就是在 F_p 上完全分解、没有重根的多项式。取出它的一个根写入 Res。
// 次数是 1 时根直接由系数得出。次数大时用 Cantor-Zassenhaus 的办法分裂：(Y + c)^((p-1)/2) mod G 在 G 的
// 每个根上的值是 ±1，它减 1 之后与 G 的最大公因式就是使这个值为 +1 的那些根上的因子之积，c 取得合适时
// 恰好分下一半。留下次数较小的那一部分，递归到次数为 1 为止。模幂与 gcd 都在 TCnSeaFastRing 里做。
// 一般的 Elkies 素数只有两个有理根，走不到分裂；Frobenius 在 E[L] 上是纯量时 ΦL(j, Y) 的 L+1 个根全在
// F_p 中，这时通用的多项式分解要把它们全分开，要几十秒，所以另写这个办法。
// 用不了 TCnSeaFastRing、或者换了二十次 c 还分不开时返回 False，调用的一方改用通用的分解
function SeaRootOfSplitPoly(Res: TCnBigNumber; G: TCnBigNumberPolynomial; P: TCnBigNumber): Boolean;
const
  CN_SEA_SPLIT_TRIES = 20;
var
  H, T, Base, U, Q2: TCnBigNumberPolynomial;
  Exp, C, One: TCnBigNumber;
  Ring: TCnSeaFastRing;
  Tries: Integer;
begin
  Result := False;
  if (Res = nil) or (G = nil) or (P = nil) or (G.MaxDegree < 1) then Exit;

  H := nil; T := nil; Base := nil; U := nil; Q2 := nil;
  Exp := nil; C := nil; One := nil;
  Ring := nil;
  try
    H := FSeaPolynomialPool.Obtain;
    T := FSeaPolynomialPool.Obtain;
    Base := FSeaPolynomialPool.Obtain;
    U := FSeaPolynomialPool.Obtain;
    Q2 := FSeaPolynomialPool.Obtain;
    Exp := FSeaBigNumberPool.Obtain;
    C := FSeaBigNumberPool.Obtain;
    One := FSeaBigNumberPool.Obtain;

    BigNumberPolynomialCopy(H, G);
    BigNumberPolynomialGaloisMonic(H, P);       // 环要求模多项式首一
    BigNumberCopy(Exp, P);
    BigNumberSubWord(Exp, 1);
    BigNumberShiftRightOne(Exp, Exp);            // (p - 1) / 2
    C.SetZero;
    One.SetOne;
    Tries := 0;
    while H.MaxDegree > 1 do
    begin
      Ring := TCnSeaFastRing.Create(H, P);
      try
        if not Ring.Valid then
          Exit;
        // Base := Y + c
        BigNumberAddWord(C, 1);
        Base.SetZero;
        Base.MaxDegree := 1;
        BigNumberCopy(Base[0], C);
        BigNumberNonNegativeMod(Base[0], Base[0], P);
        Base[1].SetOne;
        if not Ring.Power(T, Base, Exp) then
          Exit;
        // U := gcd(T - 1, H)
        BigNumberSub(T[0], T[0], One);
        if T[0].IsNegative then
          BigNumberAdd(T[0], T[0], P);
        if not Ring.Gcd(U, T, H) then
          Exit;
      finally
        FreeAndNil(Ring);
      end;
      if (U.MaxDegree > 0) and (U.MaxDegree < H.MaxDegree) then
      begin
        // 分开了，留下次数较小的那一部分
        if 2 * U.MaxDegree <= H.MaxDegree then
          BigNumberPolynomialCopy(H, U)
        else
        begin
          if not BigNumberPolynomialGaloisDiv(Q2, nil, H, U, P) then
            Exit;
          BigNumberPolynomialCopy(H, Q2);
        end;
        Tries := 0;
      end
      else
      begin
        // 这一次没分开（U 是 0、1 次的或者就是 H），换一个 c 再来
        Inc(Tries);
        if Tries > CN_SEA_SPLIT_TRIES then
          Exit;
      end;
    end;

    // H = c1·Y + c0，根是 -c0/c1
    if H[1].IsZero then
      Exit;
    BigNumberModularInverse(T[0], H[1], P, True);
    BigNumberDirectMulMod(Res, H[0], T[0], P);
    if not Res.IsZero then
      BigNumberSub(Res, P, Res);
    Result := True;
  finally
    Ring.Free;
    FSeaBigNumberPool.Recycle(One);
    FSeaBigNumberPool.Recycle(C);
    FSeaBigNumberPool.Recycle(Exp);
    FSeaPolynomialPool.Recycle(Q2);
    FSeaPolynomialPool.Recycle(U);
    FSeaPolynomialPool.Recycle(Base);
    FSeaPolynomialPool.Recycle(T);
    FSeaPolynomialPool.Recycle(H);
  end;
end;

// CnSeaCheckPrimeType 的实现。FYOut、XPowPOut 非 nil 时分别带回 ΦL(j, Y)（已首一化）
// 与 Y^p mod ΦL(j, Y)，供 Atkin 素数的处理复用，省掉一次模幂；带回 Y^p 时 XValid 为 True
function SeaCheckPrimeType(L: Integer; A, B, P: TCnBigNumber;
  JPrime: TCnBigNumber; PhiL: TCnBigNumberBiPolynomial;
  J: TCnBigNumber; FYOut, XPowPOut: TCnBigNumberPolynomial;
  var XValid: Boolean): TCnSeaPrimeType;
var
  OwnJ: Boolean;
  OwnPhiL: Boolean;
  FY: TCnBigNumberPolynomial;
  Roots: TCnBigNumberList;
  G, XPowP, XPmX, YPoly: TCnBigNumberPolynomial;
  Factors: TCnBigNumberPolynomialList;
  Idx: Integer;
  Ring: TCnSeaFastRing;
  UseRing: Boolean;
  GotRoot: Boolean;
  {$IFDEF SEA_TRACE}
  T0, T1, T2: TDateTime;
  {$ENDIF}
begin
  Result := sptFailed;
  XValid := False;
  if (L < 2) or ((L > 2) and not CnUInt32IsPrime(L)) then Exit;
  if (A = nil) or (B = nil) or (P = nil) then Exit;

  OwnJ := (J = nil);
  if OwnJ then
    J := FSeaBigNumberPool.Obtain;
  OwnPhiL := (PhiL = nil);
  if OwnPhiL then
    PhiL := TCnBigNumberBiPolynomial.Create;
  FY := FSeaPolynomialPool.Obtain;
  Roots := TCnBigNumberList.Create;
  try
    // 计算 j 不变量
    if OwnJ then
      if not CnSeaJInvariant(J, A, B, P) then Exit;

    // 生成模多项式 Phi_L(X, Y)
    if OwnPhiL then
    begin
      if not CnGenerateClassicalModularPolynomial(PhiL, L) then
	    Exit;
    end;

    {$IFDEF SEA_TRACE} T0 := Now; {$ENDIF}
    // 在 X = j 处求值，得到关于 Y 的一元多项式 f(Y) = Phi_L(j, Y) mod p
    if not SeaEvaluateModularPolynomial(FY, PhiL, J, P) then Exit;
    {$IFDEF SEA_TRACE} T1 := Now; {$ENDIF}

    // 常数多项式无法有根
    if FY.MaxDegree <= 0 then Exit;

    // 搜索 f(Y) 在 F_p 中的线性因子（根）
    BigNumberPolynomialGaloisFindLinearFactors(Roots, FY, P);

    if Roots.Count > 0 then
    begin
      Result := sptElkies;
      if JPrime <> nil then
        BigNumberCopy(JPrime, Roots[0]);
    end
    else
    begin
      // 对较大的 p，使用 GCD(g(Y), Y^p - Y) 检测线性因子
      G := FSeaPolynomialPool.Obtain;
      XPowP := FSeaPolynomialPool.Obtain;
      XPmX := FSeaPolynomialPool.Obtain;
      YPoly := FSeaPolynomialPool.Obtain;
      try
        YPoly.SetCoefficients([0, 1]);
        BigNumberPolynomialGaloisMonic(FY, P);
        if FYOut <> nil then
          BigNumberPolynomialCopy(FYOut, FY);
        // 模幂与 gcd 都在 F_p[Y]/(FY) 里做：建一次 TCnSeaFastRing 两边共用，环元素用字数组表示；
        // 用不了它（不是 64 位平台等）时用通用的实现
        UseRing := False;
        Ring := TCnSeaFastRing.Create(FY, P);
        try
          if Ring.Valid then
            UseRing := Ring.Power(XPowP, YPoly, P);
          if not UseRing then
            BigNumberPolynomialGaloisPowerBarrett(XPowP, YPoly, P, P, FY);
          if XPowPOut <> nil then
          begin
            BigNumberPolynomialCopy(XPowPOut, XPowP);
            XValid := True;
          end;
          BigNumberPolynomialGaloisSub(XPmX, XPowP, YPoly, P);
          if UseRing then
            UseRing := Ring.Gcd(G, XPmX, FY);
          if not UseRing then
            BigNumberPolynomialGaloisGreatestCommonDivisor(G, XPmX, FY, P);
        finally
          Ring.Free;
        end;
        {$IFDEF SEA_TRACE} T2 := Now; {$ENDIF}

        // G 是 f 的全部互不相同的 F_p 有理根上的线性因子之积，其次数就是有理根的个数
        if G.MaxDegree > 0 then
        begin
          Result := sptElkies;
          if JPrime <> nil then
          begin
            // 只要取出一个根。根多时通用的分解要把它们全分开，很慢，先用快的办法试
            GotRoot := SeaRootOfSplitPoly(JPrime, G, P);
            if not GotRoot then
            begin
              Factors := TCnBigNumberPolynomialList.Create;
              try
                if BigNumberPolynomialGaloisFactorCantorZassenhaus(Factors, G, P) then
                begin
                  for Idx := 0 to Factors.Count - 1 do
                  begin
                    // 一次因子 c1·Y + c0 的根是 -c0/c1，分解结果不保证首一
                    if (TCnBigNumberPolynomial(Factors[Idx]).MaxDegree = 1) and
                       (not TCnBigNumberPolynomial(Factors[Idx])[1].IsZero) then
                    begin
                      BigNumberModularInverse(G[0], TCnBigNumberPolynomial(Factors[Idx])[1], P, True);
                      BigNumberDirectMulMod(JPrime, TCnBigNumberPolynomial(Factors[Idx])[0], G[0], P);
                      if not JPrime.IsZero then
                      begin
                        BigNumberSub(G[0], P, JPrime);
                        BigNumberCopy(JPrime, G[0]);
                      end;
                      Break;
                    end;
                  end;
                end;
              finally
                Factors.Free;
              end;
            end;
          end;
        end
        else
          Result := sptAtkin;
        {$IFDEF SEA_TRACE}
        if Result = sptElkies then
          _SeaT('[Prime] L=%d: Elkies, %d rational roots, eval %d ms, power+gcd %d ms, root %d ms',
            [L, G.MaxDegree, Round((T1 - T0) * 86400000), Round((T2 - T1) * 86400000),
             Round((Now - T2) * 86400000)])
        else
          _SeaT('[Prime] L=%d: Atkin, eval %d ms, power+gcd %d ms',
            [L, Round((T1 - T0) * 86400000), Round((T2 - T1) * 86400000)]);
        {$ENDIF}
      finally
        FSeaPolynomialPool.Recycle(YPoly);
        FSeaPolynomialPool.Recycle(XPmX);
        FSeaPolynomialPool.Recycle(XPowP);
        FSeaPolynomialPool.Recycle(G);
      end;
    end;
  finally
    Roots.Free;
    FSeaPolynomialPool.Recycle(FY);
    if OwnPhiL then
	  PhiL.Free;
    if OwnJ then
      FSeaBigNumberPool.Recycle(J);
  end;
end;

// 生成 0 到 MaxL+1 阶的除法多项式；DPs 已经生成过时什么都不做
procedure SeaEnsureDivisionPolynomials(var DPs: TObjectList;
  A, B, P: TCnBigNumber; MaxL: Int64);
begin
  if DPs <> nil then Exit;
  {$IFDEF SEA_TRACE} _SeaT('[SEA] GenerateDivisionPolynomials start (max L=%d)', [MaxL]); {$ENDIF}
  DPs := TObjectList.Create(True);
  CnGenerateGaloisDivisionPolynomials(A, B, P, MaxL + 1, DPs);
  {$IFDEF SEA_TRACE} _SeaT('[SEA] GenerateDivisionPolynomials done (%d polys)', [DPs.Count]); {$ENDIF}
end;

function CnSeaElkiesKernelPolynomial(Res: TCnBigNumberPolynomial;
  L: Integer; A, B, P: TCnBigNumber; DPs: TObjectList;
  ScalarLambda: PInteger): Boolean;
var
  OwnDPs: Boolean;
  PsiL, PsiM, Mu, Y2, XPowP, XPmX: TCnBigNumberPolynomial;
  T1, T2, G, H: TCnBigNumberPolynomial;
  Lambda, TargetDeg, FullDeg: Integer;
  ScalarLam: Integer;
  BQ: TCnBigNumber;
  PModL: Int64;
  Ring: TCnSeaFastRing;
  UseRing: Boolean;
{$IFDEF CPU64BITS}
  WK: TSeaWords;
  IW, PW: Integer;
{$ENDIF}
  XPmXW, Y2W, WF, WF2, WS, WT, WG, WH, WPsi: PSeaWord;
begin
  Result := False;
  if (Res = nil) or (L < 3) then Exit;
  if (A = nil) or (B = nil) or (P = nil) then Exit;

  OwnDPs := False;
  PsiM := nil;
  Mu := nil;
  Y2 := nil;
  XPowP := nil;
  XPmX := nil;
  T1 := nil;
  T2 := nil;
  G := nil;
  H := nil;
  BQ := nil;
  Ring := nil;
  UseRing := False;
  // 工作区的各个指针在 64 位平台上才赋值，先都置空
  XPmXW := nil; Y2W := nil; WF := nil; WF2 := nil; WS := nil; WT := nil; WG := nil; WH := nil; WPsi := nil;

  try
    // 生成 0 到 L+1 阶的除法多项式
    if DPs = nil then
    begin
      DPs := TObjectList.Create(True);
      CnGenerateGaloisDivisionPolynomials(A, B, P, L + 1, DPs);
      OwnDPs := True;
    end;
    if DPs.Count <= L then Exit;
    // 取 Psi_L(x) 作为模多项式，由 DPs 拥有。它的首项系数是 L 而不是 1，
    // 次数应为 (L^2 - 1) / 2
    PsiL := TCnBigNumberPolynomial(DPs[L]);
    TargetDeg := (L - 1) div 2;
    FullDeg := (L * L - 1) div 2;
    if PsiL.MaxDegree <> FullDeg then Exit;

    // BigNumberPolynomialGaloisPowerBarrett 只接受首一的模多项式，对非首一的
    // 模多项式直接返回 False 且不写结果。所以对 Psi_L 取模的运算一律改用
    // 它的首一副本 PsiM 做模，gcd 的结果不受首项系数影响。
    PsiM := FSeaPolynomialPool.Obtain;
    BigNumberPolynomialCopy(PsiM, PsiL);
    BigNumberPolynomialGaloisMonic(PsiM, P);

    // x^p 以及 Lambda 循环里的模乘、gcd 都在 F_p[x]/(PsiL) 里做。64 位平台上建一个
    // TCnSeaFastRing，环元素用字数组表示；模数是 L 阶除法多项式时次数有上万，
    // 它做一次模乘比通用的实现快一个数量级。其余平台以及它用不了时用通用的实现
    {$IFDEF CPU64BITS}
    Ring := TCnSeaFastRing.Create(PsiM, P);
    UseRing := Ring.Valid;
    {$ENDIF}

    // 设置 Y2 = x^3 + Ax + B
    Y2 := FSeaPolynomialPool.Obtain;
    Y2.SetCoefficients([B, A, 0, 1]);

    // 计算 x^p mod PsiM（大 PsiM 时使用 Barrett 约简）
    XPowP := FSeaPolynomialPool.Obtain;
    XPowP.SetCoefficients([0, 1]); // x
    {$IFDEF SEA_TRACE} _SeaT('[ElkKern] L=%d x^p mod Psi start deg=%d', [L, PsiM.MaxDegree]); {$ENDIF}
    if UseRing then
    begin
      if not Ring.Power(XPowP, XPowP, P) then Exit;
    end
    else
    begin
      // 预计算一次 Barrett 参数 Mu，供 x^p、Y2^((p-1)/2) 以及 Lambda 循环中的
      // 多项式乘法复用，避免每次都做长除法约简。
      Mu := FSeaPolynomialPool.Obtain;
      if not BigNumberPolynomialGaloisBarrettMu(Mu, PsiM, P) then Exit;
      if not BigNumberPolynomialGaloisPowerBarrett(XPowP, XPowP, P, P, PsiM, Mu) then Exit;
    end;
    {$IFDEF SEA_TRACE} _SeaT('[ElkKern] L=%d x^p mod Psi done', [L]); {$ENDIF}

    // XPmX = x^p - x mod PsiM
    XPmX := FSeaPolynomialPool.Obtain;
    T1 := FSeaPolynomialPool.Obtain;
    T1.SetCoefficients([0, 1]); // x
    BigNumberPolynomialGaloisSub(XPmX, XPowP, T1, P, PsiM);

    T2 := FSeaPolynomialPool.Obtain;
    G := FSeaPolynomialPool.Obtain;
    H := FSeaPolynomialPool.Obtain;
    ScalarLam := 0;

    // x^p = x (mod PsiL)：E[L] 的所有点的 x 坐标都在 F_p 中，Frobenius 在 E[L]
    // 上为 +1 或 -1。y^p = y 时为 +1，y^p = -y 时为 -1，
    // 即 Y2^((p-1)/2) mod PsiM 为 1 或 -1。
    if XPmX.IsZero then
    begin
      BQ := FSeaBigNumberPool.Obtain;
      BigNumberCopy(BQ, P);
      BQ.SubWord(1);
      BigNumberShiftRightOne(BQ, BQ); // (p-1)/2
      if UseRing then
      begin
        if not Ring.Power(T2, Y2, BQ) then Exit;
      end
      else
        BigNumberPolynomialGaloisPowerBarrett(T2, Y2, BQ, P, PsiM, Mu);
      if T2.IsOne then
        ScalarLam := 1
      else
      begin
        BigNumberPolynomialGaloisAddWord(T2, 1, P);
        if not T2.IsZero then Exit;
        ScalarLam := L - 1;
      end;
      // 返回完整的 PsiM，调用者只使用 ScalarLambda
      BigNumberPolynomialCopy(Res, PsiM);
      if ScalarLambda <> nil then
        ScalarLambda^ := ScalarLam;
      Result := True;
      Exit;
    end;

    // 对核为 ker(pi - lambda) 中的点 P 有 x^pi = x([lambda]P)，代入
    // x([n]P) = x - psi_{n-1} * psi_{n+1} / psi_n^2 得
    //   lambda 奇: G = (x^p - x) * psi_l^2 + Y2 * psi_{l-1} * psi_{l+1}
    //   lambda 偶: G = (x^p - x) * psi_l^2 * Y2 + psi_{l-1} * psi_{l+1}
    // 本库的偶数阶除法多项式不含因子 y，所以按奇偶分别补乘 Y2。
    // 核多项式 h_lambda 整除 G_lambda。
    // 对于奇素数 L，特征值 lambda 和 L-lambda 共享同一个核多项式 h(x)。
    // 搜索 lambda = 1..(L-1)/2 覆盖全部特征值
    {$IFDEF SEA_TRACE} _SeaT('[ElkKern] L=%d deg=%d loop 1..%d', [L, TargetDeg, (L-1) div 2]); {$ENDIF}

    {$IFDEF CPU64BITS}
    if UseRing then
    begin
      // 工作区里依次是 XPmX、Y2、F[lambda]、F[lambda+1]、两个乘积（各 IW 个字，共 6 块），
      // 以及 G、gcd 的结果、psiL 自己（各 PW 个字，多项式的长度，共 3 块）
      IW := Ring.ItemWords;
      PW := Ring.PolyWords;
      SetLength(WK, 6 * IW + 3 * PW);
      FillChar(WK[0], Length(WK) * SizeOf(WK[0]), 0);
      XPmXW := PSeaWord(@WK[0]);
      Y2W := SeaAt(XPmXW, IW);
      WF := SeaAt(Y2W, IW);
      WF2 := SeaAt(WF, IW);
      WS := SeaAt(WF2, IW);
      WT := SeaAt(WS, IW);
      WG := SeaAt(WT, IW);
      WH := SeaAt(WG, PW);
      WPsi := SeaAt(WH, PW);
      Ring.ToWords(XPmX, XPmXW);
      Ring.ToWords(Y2, Y2W);
      Ring.ToPolyWords(PsiM, WPsi);
    end;
    {$ENDIF}

    for Lambda := 1 to TargetDeg do
    begin
      {$IFDEF SEA_TRACE}
      if (Lambda mod ((L - 1) div 10 + 1) = 1) or (Lambda = L - 1) then
        _SeaT('[ElkKern] L=%d Lambda =%d/%d', [L, Lambda, L-1]);
      {$ENDIF}
      if UseRing then
      begin
        Ring.ToWords(TCnBigNumberPolynomial(DPs[Lambda]), WF);
        Ring.MulWords(WS, WF, WF);                                // F[lambda]^2
        Ring.MulWords(WS, WS, XPmXW);                             // (x^p - x)·F[lambda]^2
        Ring.ToWords(TCnBigNumberPolynomial(DPs[Lambda - 1]), WT);
        Ring.ToWords(TCnBigNumberPolynomial(DPs[Lambda + 1]), WF2);
        Ring.MulWords(WT, WT, WF2);                               // F[lambda-1]·F[lambda+1]
        // 奇数 lambda: G = (x^p - x)·F[lambda]^2 + Y2·F[lambda-1]·F[lambda+1]
        // 偶数 lambda: G = Y2·(x^p - x)·F[lambda]^2 + F[lambda-1]·F[lambda+1]
        // Y2 只有三项，乘它不必做整个多项式乘法
        if (Lambda and 1) <> 0 then
          Ring.MulByY2(WT, WT, Y2W)
        else
          Ring.MulByY2(WS, WS, Y2W);
        // WG 有 N+1 项，最后一项保持为 0
        Ring.AddWords(WG, WS, WT);
        if Ring.IsZeroWords(WG) then
          Exit;
        Ring.GcdWords(WH, WPsi, WG);
        Ring.FromPolyWords(WH, H);
      end
      else
      begin
        if (Lambda and 1) <> 0 then
        begin
          // lambda 为奇数: G = (x^p - x) * F[lambda]^2 + F[lambda-1] * F[lambda+1] * Y2
          BigNumberPolynomialGaloisMulBarrett(T1, TCnBigNumberPolynomial(DPs[Lambda]), TCnBigNumberPolynomial(DPs[Lambda]), P, PsiM, Mu);
          BigNumberPolynomialGaloisMulBarrett(T1, T1, XPmX, P, PsiM, Mu);

          BigNumberPolynomialGaloisMulBarrett(T2, TCnBigNumberPolynomial(DPs[Lambda - 1]), TCnBigNumberPolynomial(DPs[Lambda + 1]), P, PsiM, Mu);
          BigNumberPolynomialGaloisMulBarrett(T2, T2, Y2, P, PsiM, Mu);

          BigNumberPolynomialGaloisAdd(G, T1, T2, P, PsiM);
        end
        else
        begin
          // lambda 为偶数: G = (x^p - x) * F[lambda]^2 * Y2 + F[lambda-1] * F[lambda+1]
          BigNumberPolynomialGaloisMulBarrett(T1, TCnBigNumberPolynomial(DPs[Lambda]), TCnBigNumberPolynomial(DPs[Lambda]), P, PsiM, Mu);
          BigNumberPolynomialGaloisMulBarrett(T1, T1, XPmX, P, PsiM, Mu);
          BigNumberPolynomialGaloisMulBarrett(T1, T1, Y2, P, PsiM, Mu);

          BigNumberPolynomialGaloisMulBarrett(T2, TCnBigNumberPolynomial(DPs[Lambda - 1]), TCnBigNumberPolynomial(DPs[Lambda + 1]), P, PsiM, Mu);

          BigNumberPolynomialGaloisAdd(G, T1, T2, P, PsiM);
        end;

        // H = gcd(PsiM, G)，结果首一
        if G.IsZero then
        begin
          // 对 E[L] 的每一点 P 都有 x(pi(P)) = x([lambda]P)，即 Frobenius 在 E[L]
          // 上是标量 ±lambda。E[L] 分裂为 L+1 条有理子群，t = ±2*lambda 的符号
          // 无法由 x 坐标确定，返回失败，由调用者按 t^2 = 4p (mod L) 的候选集处理。
          Exit;
        end;
        BigNumberPolynomialGaloisGreatestCommonDivisor(H, PsiM, G, P);
      end;

      if (not H.IsZero) and (H.MaxDegree = TargetDeg) then
      begin
        // E[L] 中恰有一条 Frobenius 稳定子群 ker(pi ± lambda)，H 就是它的核
        // 多项式。特征值是 lambda 还是 L - lambda 仅凭 x 坐标无法区分，由
        // 调用者在 F_p[x]/(H) 中借助 y 坐标搜索。
        BigNumberPolynomialCopy(Res, H);
        if ScalarLambda <> nil then
          ScalarLambda^ := 0;
        Result := True;
        Exit;
      end
      else if (not H.IsZero) and (H.MaxDegree = 2 * TargetDeg) then
      begin
        // gcd 的次数是 2*(L-1)/2：E[L] 有两条 Frobenius 稳定子群，Frobenius 在
        // 它们上分别为 +lambda 与 -lambda（t = 0 (mod L)，lambda^2 = -p (mod L)）。
        // 两个特征值给出同一个迹 t = lambda + p/lambda = 0 (mod L)，
        // 所以不需要区分它们，直接返回 lambda。
        PModL := BigNumberModWord(P, L);
        if (Lambda * Lambda) mod L = (L - PModL) mod L then
        begin
          BigNumberPolynomialCopy(Res, PsiM);
          if ScalarLambda <> nil then
            ScalarLambda^ := Lambda;
          Result := True;
        end;
        Exit;
      end;
    end;
    // PsiM 没有次数为 (L-1)/2 的因子：E 没有有理的 L 阶子群，L 实际是 Atkin
    // 素数（例如 j = 0 或 1728 时，Phi_L(j, Y) 在 F_p 中的根可能来自曲线的
    // 扭曲而不是曲线本身）。

    // 只有在 Res 的次数确实为 (L-1)/2、或 Frobenius 的特征值已明确时才返回
    // True，调用者不会再核对次数。
    if ScalarLambda <> nil then
      ScalarLambda^ := 0;
    Result := False;
  finally
    FSeaBigNumberPool.Recycle(BQ);
    FSeaPolynomialPool.Recycle(H);
    FSeaPolynomialPool.Recycle(G);
    FSeaPolynomialPool.Recycle(T2);
    FSeaPolynomialPool.Recycle(T1);
    FSeaPolynomialPool.Recycle(XPmX);
    FSeaPolynomialPool.Recycle(XPowP);
    FSeaPolynomialPool.Recycle(Y2);
    FSeaPolynomialPool.Recycle(Mu);
    FSeaPolynomialPool.Recycle(PsiM);
    Ring.Free;                     // 没建过时是 nil
    if OwnDPs then
      DPs.Free;
  end;
end;

function CnSeaCheckPrimeType(L: Integer; A, B, P: TCnBigNumber;
  JPrime: TCnBigNumber; PhiL: TCnBigNumberBiPolynomial;
  J: TCnBigNumber): TCnSeaPrimeType;
var
  XValid: Boolean;
begin
  Result := SeaCheckPrimeType(L, A, B, P, JPrime, PhiL, J, nil, nil, XValid);
end;

// ==================== 由模多项式与同源级数求核多项式 ====================
// 记 φ: E → E' 为 L-同源，Vélu 公式给出 x(φ) = x + Σ(核中点的贡献)，它是 x 的
// 有理函数，分母是核多项式 h(x) = ∏(x - x(T)) 的平方：
//   x(φ) = Ω(x) / h(x)^2，Ω 首一、次数 L，h 首一、次数 D = (L-1)/2
// 所以 x(φ) 在 x = ∞ 处有洛朗展开
//   x(φ) = x + c1/x + c2/x^2 + ...
// 把它记作 F。φ 与 E' 的方程 y^2 = x^3 + A'x + B' 相容的条件是
//   F^3 + A'·F + B' = (x^3 + Ax + B)·(dF/dx)^2
// 令 t = 1/x，G = 1 + Σ cn·t^(n+1)（即 F = G/t），H = G - t·G'（即 dF/dx = H），
// 两边乘 t^3 得幂级数恒等式
//   G^3 + A'·G·t^2 + B'·t^3 = (1 + A·t^2 + B·t^3)·H^2
// 比较 t^(n+1) 的系数：含 cn 的只有 G^3 的 3·cn 与 H^2 的 -2n·cn，其余只含
// c1..c(n-1)，所以
//   (2n+3)·cn = 只含 c1..c(n-1) 与 A、B、A'、B' 的已知量
// 给定像曲线的方程 (A', B')，级数就逐项确定了。
//
// 像曲线的方程不能只由 j' 定出：j 相同的曲线 (A'w^2, B'w^3) 中哪一条是 Vélu 公式
// 的像，取决于归一化。把同源放到模曲线上看，ω_E^4、ω_E^6 分别与 A、B 成比例，
// 而 Φ_L(j, j') = 0 对参数求导给出 E4、E6 在两点上的比值，于是
//   A'/A = L^2·ΦX^2·j·(j-1728) / (ΦY^2·j'·(j'-1728))
//   (B'/B)^2 = (A'/A)^3·j·(j'-1728) / (j'·(j-1728))
// B' 的符号对应像曲线的两条扭曲，其中只有一条与 E 之间有定义在 F_p 上的同源。
//
// 最后 F = Ω/h^2 是多项式之比，等价于 c2、c3、... 满足以 h^2 的系数为特征的
// 线性递推，用 Berlekamp-Massey 求出 h^2 再开方就得到核多项式。
// 全程不生成 L 阶除法多项式 ψL，也不在 F_p[x]/(ψL) 中求 x^p，运算量是 O(L^2) 次
// 域乘，而后者是 O(L^2.6·log p) 次。

// 数组各元素加上 Coef 乘以源数组左移 Shift 位后的对应项，只处理下标不超过 MaxIdx 的部分
procedure SeaArrAddMul(var Dst: array of TCnBigNumber; const Src: array of TCnBigNumber;
  Shift: Integer; Coef, P: TCnBigNumber; MaxIdx: Integer);
var
  K: Integer;
  T: TCnBigNumber;
begin
  if (Shift > MaxIdx) or Coef.IsZero then
    Exit;
  T := FSeaBigNumberPool.Obtain;
  try
    for K := 0 to MaxIdx - Shift do
    begin
      if Src[K].IsZero then
        Continue;
      BigNumberDirectMulMod(T, Coef, Src[K], P);
      BigNumberAddMod(Dst[K + Shift], Dst[K + Shift], T, P);
    end;
  finally
    FSeaBigNumberPool.Recycle(T);
  end;
end;

// 模素数 P 的平方根：Res^2 ≡ A (mod P)。A 不是二次剩余时返回 False
function SeaSqrtModPrime(Res, A, P: TCnBigNumber): Boolean;
var
  Q, Exp, Z, C, R, T, B, Tmp: TCnBigNumber;
  S, I, M: Integer;
  Found: Boolean;
begin
  Result := False;
  if (Res = nil) or (A = nil) or (P = nil) then Exit;
  if A.IsZero then
  begin
    Res.SetZero;
    Result := True;
    Exit;
  end;

  Q := nil; Exp := nil; Z := nil; C := nil; R := nil; T := nil; B := nil; Tmp := nil;
  try
    Q := FSeaBigNumberPool.Obtain;
    Exp := FSeaBigNumberPool.Obtain;
    Z := FSeaBigNumberPool.Obtain;
    C := FSeaBigNumberPool.Obtain;
    R := FSeaBigNumberPool.Obtain;
    T := FSeaBigNumberPool.Obtain;
    B := FSeaBigNumberPool.Obtain;
    Tmp := FSeaBigNumberPool.Obtain;

    // 欧拉判别：A 是二次剩余当且仅当 A^((P-1)/2) = 1
    BigNumberCopy(Q, P);
    BigNumberSubWord(Q, 1);
    BigNumberShiftRightOne(Q, Q);
    BigNumberPowerMod(Tmp, A, Q, P);
    if not Tmp.IsOne then
      Exit;

    // P ≡ 3 (mod 4) 时平方根是 A^((P+1)/4)
    if (BigNumberGetLow32(P) and 3) = 3 then
    begin
      BigNumberAddWord(Q, 1);
      BigNumberShiftRightOne(Q, Q);
      BigNumberPowerMod(Res, A, Q, P);
      Result := True;
      Exit;
    end;

    // Tonelli-Shanks：P - 1 = Q·2^S，Q 为奇数
    BigNumberCopy(Q, P);
    BigNumberSubWord(Q, 1);
    S := 0;
    while not BigNumberIsOdd(Q) do
    begin
      BigNumberShiftRightOne(Q, Q);
      Inc(S);
    end;

    // 找一个模 P 的二次非剩余 Z
    Z.SetWord(2);
    Found := False;
    while BigNumberCompare(Z, P) < 0 do
    begin
      if BigNumberLegendre(Z, P) = -1 then
      begin
        Found := True;
        Break;
      end;
      BigNumberAddWord(Z, 1);
    end;
    if not Found then
      Exit;

    BigNumberPowerMod(C, Z, Q, P);                  // C = Z^Q
    BigNumberCopy(Exp, Q);
    BigNumberAddWord(Exp, 1);
    BigNumberShiftRightOne(Exp, Exp);
    BigNumberPowerMod(R, A, Exp, P);                // R = A^((Q+1)/2)
    BigNumberPowerMod(T, A, Q, P);                  // T = A^Q
    M := S;
    while not T.IsOne do
    begin
      // 找最小的 I >= 1 使 T^(2^I) = 1
      BigNumberCopy(Tmp, T);
      I := 0;
      while not Tmp.IsOne do
      begin
        BigNumberDirectMulMod(Tmp, Tmp, Tmp, P);
        Inc(I);
        if I >= M then
          Exit;
      end;
      // B = C^(2^(M-I-1))
      BigNumberSetWord(Exp, 1);
      BigNumberShiftLeft(Exp, Exp, M - I - 1);
      BigNumberPowerMod(B, C, Exp, P);
      M := I;
      BigNumberDirectMulMod(R, R, B, P);            // R = R·B
      BigNumberDirectMulMod(C, B, B, P);            // C = B^2
      BigNumberDirectMulMod(T, T, C, P);            // T = T·B^2
    end;
    BigNumberCopy(Res, R);
    Result := True;
  finally
    FSeaBigNumberPool.Recycle(Tmp);
    FSeaBigNumberPool.Recycle(B);
    FSeaBigNumberPool.Recycle(T);
    FSeaBigNumberPool.Recycle(R);
    FSeaBigNumberPool.Recycle(C);
    FSeaBigNumberPool.Recycle(Z);
    FSeaBigNumberPool.Recycle(Exp);
    FSeaBigNumberPool.Recycle(Q);
  end;
end;

// 生成 L-同源的 x(φ) = x + Σ cn·x^-n 的前 N 项，写入 C[1..N]（C[0] 不用）。
// AA、BB 是像曲线的系数，A、B 是 E 的系数。各项系数增量维护，共 O(N^2) 次域乘。
{$IFDEF CPU64BITS}

// SeaElkiesSeries 的字数组版本，算的是同一个东西：五个级数的系数和各个中间量都取 Montgomery
// 形式放在一维的字数组里，每一步是固定的几次域乘法和几个“乘上常数再加到移位后的位置上”，
// 不再经过大数对象。建不起缓冲时返回 False，调用方改用另一种
function SeaElkiesSeriesWords(var C: array of TCnBigNumber; N: Integer;
  AA, BB, A, B, P: TCnBigNumber): Boolean;
const
  // V 里依次放的数的个数
  CN_SEA_ES_COUNT = 18;
var
  Fld: TSeaField;
  Buf, V: TSeaWords;
  // 五个级数的系数 G、G2、G3、H、H2 各占一段，每个系数占 Nw 个字
  G, G2, G3, H, H2: PSeaWord;
  // V 里依次放的 CN_SEA_ES_COUNT 个数，每个占 Nw 个字
  AA2, BB2, A2, B2, Zero, Lhs, Rhs, T, Inv, U2, U3, C3U, C2U, C3U2, W, W2, Neg2W, Cn: PSeaWord;
  Tmp, Tmp2: TCnBigNumber;
  I, N1, MaxIdx, Nw: Integer;
  Failed: Boolean;

  procedure Mul(Src1, Src2, Dst: PSeaWord);
  begin
    SeaMontgomeryMul(Src1, Src2, Dst, PSeaWord(@Fld.P[0]), Fld.PInv, Nw);
  end;

  procedure Add(Dst, Src1, Src2: PSeaWord);
  begin
    SeaWordAddMod(Src1, Src2, Dst, PSeaWord(@Fld.P[0]), Nw);
  end;

  procedure Neg(Dst, Src: PSeaWord);
  begin
    SeaWordSubMod(Zero, Src, Dst, PSeaWord(@Fld.P[0]), Nw);
  end;

  // Dst := Src·K，K 是一个不大的正整数
  procedure MulSmall(Src: PSeaWord; K: UInt64; Dst: PSeaWord);
  begin
    if not SeaFieldFromWord(Fld, K, T) then
      Failed := True
    else
      Mul(Src, T, Dst);
  end;

  // Dst[K+Shift] += Src[K]·Mul，K = 0..MaxIdx-Shift
  procedure AddMul(Dst, Src: PSeaWord; Shift: Integer; MulBy: PSeaWord);
  var
    K: Integer;
    Tb: array[0..CN_SEA_MAX_NW - 1] of UInt64;
  begin
    for K := 0 to MaxIdx - Shift do
    begin
      if SeaIsZero(SeaAt(Src, K * Nw), Nw) then
        Continue;
      SeaMontgomeryMul(SeaAt(Src, K * Nw), MulBy, PSeaWord(@Tb[0]), PSeaWord(@Fld.P[0]), Fld.PInv, Nw);
      SeaWordAddMod(SeaAt(Dst, (K + Shift) * Nw), PSeaWord(@Tb[0]), SeaAt(Dst, (K + Shift) * Nw),
        PSeaWord(@Fld.P[0]), Nw);
    end;
  end;

begin
  Result := False;
  if (N < 2) or (Length(C) < N + 1) then Exit;
  if not SeaFieldInit(Fld, P) then Exit;
  Nw := Fld.Nw;
  MaxIdx := N + 1;
  SetLength(Buf, 5 * (MaxIdx + 1) * Nw);
  FillChar(Buf[0], Length(Buf) * SizeOf(UInt64), 0);
  G := PSeaWord(@Buf[0]);
  G2 := SeaAt(G, (MaxIdx + 1) * Nw);
  G3 := SeaAt(G2, (MaxIdx + 1) * Nw);
  H := SeaAt(G3, (MaxIdx + 1) * Nw);
  H2 := SeaAt(H, (MaxIdx + 1) * Nw);
  SetLength(V, CN_SEA_ES_COUNT * Nw);
  FillChar(V[0], Length(V) * SizeOf(UInt64), 0);
  AA2 := PSeaWord(@V[0]);
  BB2 := SeaAt(AA2, Nw);
  A2 := SeaAt(BB2, Nw);
  B2 := SeaAt(A2, Nw);
  Zero := SeaAt(B2, Nw);
  Lhs := SeaAt(Zero, Nw);
  Rhs := SeaAt(Lhs, Nw);
  T := SeaAt(Rhs, Nw);
  Inv := SeaAt(T, Nw);
  U2 := SeaAt(Inv, Nw);
  U3 := SeaAt(U2, Nw);
  C3U := SeaAt(U3, Nw);
  C2U := SeaAt(C3U, Nw);
  C3U2 := SeaAt(C2U, Nw);
  W := SeaAt(C3U2, Nw);
  W2 := SeaAt(W, Nw);
  Neg2W := SeaAt(W2, Nw);
  Cn := SeaAt(Neg2W, Nw);
  Failed := False;
  Tmp := nil;
  Tmp2 := nil;
  try
    Tmp := FSeaBigNumberPool.Obtain;
    Tmp2 := FSeaBigNumberPool.Obtain;
    if not (SeaFieldFromBig(Fld, AA, Tmp, AA2) and SeaFieldFromBig(Fld, BB, Tmp, BB2) and
       SeaFieldFromBig(Fld, A, Tmp, A2) and SeaFieldFromBig(Fld, B, Tmp, B2)) then Exit;

    // 还没有任何 cn 时 G、G^2、G^3、H、H^2 都是 1
    Move(Fld.R[0], G^[0], Nw * SizeOf(UInt64));
    Move(Fld.R[0], G2^[0], Nw * SizeOf(UInt64));
    Move(Fld.R[0], G3^[0], Nw * SizeOf(UInt64));
    Move(Fld.R[0], H^[0], Nw * SizeOf(UInt64));
    Move(Fld.R[0], H2^[0], Nw * SizeOf(UInt64));

    for I := 1 to N do
    begin
      N1 := I + 1;
      // 此时 G3[N1]、H2[N1] 中恰好不含 cn 的项（cn 还没加进去）

      // 左边 t^(n+1)：[G^3] + A'·[G]_(n-1)，n = 2 时再加 B'。
      // G = 1 + Σ cn·t^(n+1) 没有 t^1 项，所以 [G]_(n-1) 在 n = 1 时是 1，n = 2 时是 0
      Move(SeaAt(G3, N1 * Nw)^, Lhs^, Nw * SizeOf(UInt64));
      if I >= 3 then
      begin
        Mul(AA2, SeaAt(G, (I - 1) * Nw), T);           // G[I-1] 里是 c_(I-2)
        Add(Lhs, Lhs, T);
      end
      else if I = 1 then
        Add(Lhs, Lhs, AA2);
      if I = 2 then
        Add(Lhs, Lhs, BB2);

      // 右边 t^(n+1)：[H^2] + A·[H^2]_(n-1) + B·[H^2]_(n-2)
      Move(SeaAt(H2, N1 * Nw)^, Rhs^, Nw * SizeOf(UInt64));
      if I >= 2 then
      begin
        Mul(A2, SeaAt(H2, (I - 1) * Nw), T);
        Add(Rhs, Rhs, T);
      end
      else
        Add(Rhs, Rhs, A2);                             // [H^2]_0 = 1
      if I >= 3 then
      begin
        Mul(B2, SeaAt(H2, (I - 2) * Nw), T);
        Add(Rhs, Rhs, T);
      end
      else if I = 2 then
        Add(Rhs, Rhs, B2);                             // [H^2]_0 = 1

      // cn = (右边 - 左边) / (2n+3)
      BigNumberSetWord(Tmp, 2 * I + 3);
      if not BigNumberModularInverse(Tmp2, Tmp, P, True) then Exit;
      if not SeaFieldFromBig(Fld, Tmp2, Tmp, Inv) then Exit;
      SeaWordSubMod(Rhs, Lhs, Cn, PSeaWord(@Fld.P[0]), Nw);
      Mul(Cn, Inv, Cn);
      SeaFieldToBig(Fld, Cn, C[I]);

      // 把 cn 并入各级数
      Mul(Cn, Cn, U2);
      Mul(U2, Cn, U3);
      MulSmall(Cn, 3, C3U);
      MulSmall(Cn, 2, C2U);
      MulSmall(U2, 3, C3U2);
      MulSmall(Cn, I, W);                              // n·cn
      Mul(W, W, W2);
      MulSmall(W, 2, Neg2W);
      Neg(Neg2W, Neg2W);                               // -2n·cn
      if Failed then Exit;

      // G^3 += 3cn·t^n·G^2 + 3cn^2·t^2n·G + cn^3·t^3n（这里的 n 是 N1 = I+1）
      AddMul(G3, G2, N1, C3U);
      AddMul(G3, G, 2 * N1, C3U2);
      if 3 * N1 <= MaxIdx then
        Add(SeaAt(G3, 3 * N1 * Nw), SeaAt(G3, 3 * N1 * Nw), U3);
      // G^2 += 2cn·t^n·G + cn^2·t^2n
      AddMul(G2, G, N1, C2U);
      if 2 * N1 <= MaxIdx then
        Add(SeaAt(G2, 2 * N1 * Nw), SeaAt(G2, 2 * N1 * Nw), U2);
      // H = G - t·G' = 1 - Σ n·cn·t^(n+1)，H^2 += (-2n·cn)·t^n·H + n^2·cn^2·t^2n
      AddMul(H2, H, N1, Neg2W);
      if 2 * N1 <= MaxIdx then
        Add(SeaAt(H2, 2 * N1 * Nw), SeaAt(H2, 2 * N1 * Nw), W2);
      Move(Cn^, SeaAt(G, N1 * Nw)^, Nw * SizeOf(UInt64));
      Neg(SeaAt(H, N1 * Nw), W);
    end;
    Result := True;
  finally
    FSeaBigNumberPool.Recycle(Tmp2);
    FSeaBigNumberPool.Recycle(Tmp);
  end;
end;

// SeaBerlekampMassey 的字数组版本，算法相同：Cf、Bf、OldC 与序列 S 的系数都取 Montgomery 形式
function SeaBerlekampMasseyWords(var Cf, Bf: array of TCnBigNumber; var LRes: Integer;
  const S: array of TCnBigNumber; Off, N: Integer; P: TCnBigNumber): Boolean;
var
  Fld: TSeaField;
  Buf, V: TSeaWords;
  Cw, Bw, OldC, Sw: PSeaWord;
  Bnv, Dv, Coef, T, InvB: PSeaWord;
  Tmp: TCnBigNumber;
  L, M, Nn, I, Nw: Integer;

  procedure Mul(Src1, Src2, Dst: PSeaWord);
  begin
    SeaMontgomeryMul(Src1, Src2, Dst, PSeaWord(@Fld.P[0]), Fld.PInv, Nw);
  end;

  procedure Add(Dst, Src1, Src2: PSeaWord);
  begin
    SeaWordAddMod(Src1, Src2, Dst, PSeaWord(@Fld.P[0]), Nw);
  end;

  procedure Sub(Dst, Src1, Src2: PSeaWord);
  begin
    SeaWordSubMod(Src1, Src2, Dst, PSeaWord(@Fld.P[0]), Nw);
  end;

begin
  Result := False;
  if (N < 1) or (Length(Cf) < N + 1) or (Length(Bf) < N + 1) or (Length(S) < Off + N) then Exit;
  if not SeaFieldInit(Fld, P) then Exit;
  Nw := Fld.Nw;
  SetLength(Buf, (3 * (N + 1) + Off + N) * Nw);
  FillChar(Buf[0], Length(Buf) * SizeOf(UInt64), 0);
  Cw := PSeaWord(@Buf[0]);
  Bw := SeaAt(Cw, (N + 1) * Nw);
  OldC := SeaAt(Bw, (N + 1) * Nw);
  Sw := SeaAt(OldC, (N + 1) * Nw);
  SetLength(V, 5 * Nw);
  FillChar(V[0], Length(V) * SizeOf(UInt64), 0);
  Bnv := PSeaWord(@V[0]);
  Dv := SeaAt(Bnv, Nw);
  Coef := SeaAt(Dv, Nw);
  T := SeaAt(Coef, Nw);
  InvB := SeaAt(T, Nw);
  Tmp := FSeaBigNumberPool.Obtain;
  try
    for I := 0 to Off + N - 1 do
      if not SeaFieldFromBig(Fld, S[I], Tmp, SeaAt(Sw, I * Nw)) then Exit;
    Move(Fld.R[0], Cw^[0], Nw * SizeOf(UInt64));
    Move(Fld.R[0], Bw^[0], Nw * SizeOf(UInt64));
    Move(Fld.R[0], Bnv^[0], Nw * SizeOf(UInt64));
    L := 0;
    M := 1;
    for Nn := 0 to N - 1 do
    begin
      // D = S[n] + Σ Cf[i]·S[n-i]
      Move(SeaAt(Sw, (Off + Nn) * Nw)^, Dv^, Nw * SizeOf(UInt64));
      I := 1;
      while (I <= L) and (Nn - I >= 0) do
      begin
        Mul(SeaAt(Cw, I * Nw), SeaAt(Sw, (Off + Nn - I) * Nw), T);
        Add(Dv, Dv, T);
        Inc(I);
      end;
      if SeaIsZero(Dv, Nw) then
      begin
        Inc(M);
        Continue;
      end;
      if not SeaFieldInv(Fld, Bnv, InvB) then Exit;
      Mul(Dv, InvB, Coef);                             // Coef = D / Bn

      if 2 * L <= Nn then
      begin
        Move(Cw^, OldC^, (N + 1) * Nw * SizeOf(UInt64));
        for I := 0 to N - M do
        begin
          if SeaIsZero(SeaAt(Bw, I * Nw), Nw) then Continue;
          Mul(Coef, SeaAt(Bw, I * Nw), T);
          Sub(SeaAt(Cw, (I + M) * Nw), SeaAt(Cw, (I + M) * Nw), T);
        end;
        Move(OldC^, Bw^, (N + 1) * Nw * SizeOf(UInt64));
        Move(Dv^, Bnv^, Nw * SizeOf(UInt64));
        L := Nn + 1 - L;
        M := 1;
      end
      else
      begin
        for I := 0 to N - M do
        begin
          if SeaIsZero(SeaAt(Bw, I * Nw), Nw) then Continue;
          Mul(Coef, SeaAt(Bw, I * Nw), T);
          Sub(SeaAt(Cw, (I + M) * Nw), SeaAt(Cw, (I + M) * Nw), T);
        end;
        Inc(M);
      end;
    end;
    LRes := L;
    for I := 0 to N do
    begin
      SeaFieldToBig(Fld, SeaAt(Cw, I * Nw), Cf[I]);
      SeaFieldToBig(Fld, SeaAt(Bw, I * Nw), Bf[I]);
    end;
    Result := True;
  finally
    FSeaBigNumberPool.Recycle(Tmp);
  end;
end;

{$ENDIF}

function SeaElkiesSeriesBig(var C: array of TCnBigNumber; N: Integer;
  AA, BB, A, B, P: TCnBigNumber): Boolean;
var
  G, G2, G3, H, H2: array of TCnBigNumber;
  Lhs, Rhs, T, Inv, Zero, U2, U3, W, W2, C3U, C2U, C3U2, Neg2W: TCnBigNumber;
  I, N1, MaxIdx: Integer;
begin
  Result := False;
  if (N < 2) or (Length(C) < N + 1) then Exit;
  MaxIdx := N + 1;
  SetLength(G, MaxIdx + 1);
  SetLength(G2, MaxIdx + 1);
  SetLength(G3, MaxIdx + 1);
  SetLength(H, MaxIdx + 1);
  SetLength(H2, MaxIdx + 1);
  Lhs := nil; Rhs := nil; T := nil; Inv := nil; Zero := nil; U2 := nil; U3 := nil;
  W := nil; W2 := nil; C3U := nil; C2U := nil; C3U2 := nil; Neg2W := nil;
  try
    for I := 0 to MaxIdx do
    begin
      G[I] := FSeaBigNumberPool.Obtain;
      G2[I] := FSeaBigNumberPool.Obtain;
      G3[I] := FSeaBigNumberPool.Obtain;
      H[I] := FSeaBigNumberPool.Obtain;
      H2[I] := FSeaBigNumberPool.Obtain;
      G[I].SetZero;
      G2[I].SetZero;
      G3[I].SetZero;
      H[I].SetZero;
      H2[I].SetZero;
    end;
    Lhs := FSeaBigNumberPool.Obtain;
    Rhs := FSeaBigNumberPool.Obtain;
    T := FSeaBigNumberPool.Obtain;
    Inv := FSeaBigNumberPool.Obtain;
    Zero := FSeaBigNumberPool.Obtain;
    U2 := FSeaBigNumberPool.Obtain;
    U3 := FSeaBigNumberPool.Obtain;
    W := FSeaBigNumberPool.Obtain;
    W2 := FSeaBigNumberPool.Obtain;
    C3U := FSeaBigNumberPool.Obtain;
    C2U := FSeaBigNumberPool.Obtain;
    C3U2 := FSeaBigNumberPool.Obtain;
    Neg2W := FSeaBigNumberPool.Obtain;
    // 池里取出的对象不保证是零，用作“零”的要自己清
    Zero.SetZero;

    // 还没有任何 cn 时 G、G^2、G^3、H、H^2 都是 1
    G[0].SetOne;
    G2[0].SetOne;
    G3[0].SetOne;
    H[0].SetOne;
    H2[0].SetOne;

    for I := 1 to N do
    begin
      N1 := I + 1;
      // 此时 G3[N1]、H2[N1] 中恰好不含 cn 的项（cn 还没加进去）

      // 左边 t^(n+1)：[G^3] + A'·[G]_(n-1)，n = 2 时再加 B'。
      // G = 1 + Σ cn·t^(n+1) 没有 t^1 项，所以 [G]_(n-1) 在 n = 1 时是 1，n = 2 时是 0
      BigNumberCopy(Lhs, G3[N1]);
      if I >= 3 then
      begin
        BigNumberDirectMulMod(T, AA, C[I - 2], P);
        BigNumberAddMod(Lhs, Lhs, T, P);
      end
      else if I = 1 then
        BigNumberAddMod(Lhs, Lhs, AA, P);
      if I = 2 then
        BigNumberAddMod(Lhs, Lhs, BB, P);

      // 右边 t^(n+1)：[H^2] + A·[H^2]_(n-1) + B·[H^2]_(n-2)
      BigNumberCopy(Rhs, H2[N1]);
      if I >= 2 then
      begin
        BigNumberDirectMulMod(T, A, H2[I - 1], P);
        BigNumberAddMod(Rhs, Rhs, T, P);
      end
      else
        BigNumberAddMod(Rhs, Rhs, A, P);          // [H^2]_0 = 1
      if I >= 3 then
      begin
        BigNumberDirectMulMod(T, B, H2[I - 2], P);
        BigNumberAddMod(Rhs, Rhs, T, P);
      end
      else if I = 2 then
        BigNumberAddMod(Rhs, Rhs, B, P);           // [H^2]_0 = 1

      // cn = (右边 - 左边) / (2n+3)
      BigNumberSubMod(C[I], Rhs, Lhs, P);
      BigNumberSetWord(T, 2 * I + 3);
      if not BigNumberModularInverse(Inv, T, P, True) then Exit;
      BigNumberDirectMulMod(C[I], C[I], Inv, P);

      // 把 cn 并入各级数
      BigNumberDirectMulMod(U2, C[I], C[I], P);
      BigNumberDirectMulMod(U3, U2, C[I], P);
      BigNumberMulWordNonNegativeMod(C3U, C[I], 3, P);
      BigNumberMulWordNonNegativeMod(C2U, C[I], 2, P);
      BigNumberMulWordNonNegativeMod(C3U2, U2, 3, P);
      BigNumberMulWordNonNegativeMod(W, C[I], I, P);        // n·cn
      BigNumberDirectMulMod(W2, W, W, P);
      BigNumberMulWordNonNegativeMod(Neg2W, W, 2, P);
      BigNumberSubMod(Neg2W, Zero, Neg2W, P);               // -2n·cn

      // G^3 += 3cn·t^n·G^2 + 3cn^2·t^2n·G + cn^3·t^3n（这里的 n 是 N1 = I+1）
      SeaArrAddMul(G3, G2, N1, C3U, P, MaxIdx);
      SeaArrAddMul(G3, G, 2 * N1, C3U2, P, MaxIdx);
      if 3 * N1 <= MaxIdx then
        BigNumberAddMod(G3[3 * N1], G3[3 * N1], U3, P);
      // G^2 += 2cn·t^n·G + cn^2·t^2n
      SeaArrAddMul(G2, G, N1, C2U, P, MaxIdx);
      if 2 * N1 <= MaxIdx then
        BigNumberAddMod(G2[2 * N1], G2[2 * N1], U2, P);
      // H = G - t·G' = 1 - Σ n·cn·t^(n+1)，H^2 += (-2n·cn)·t^n·H + n^2·cn^2·t^2n
      SeaArrAddMul(H2, H, N1, Neg2W, P, MaxIdx);
      if 2 * N1 <= MaxIdx then
        BigNumberAddMod(H2[2 * N1], H2[2 * N1], W2, P);
      BigNumberCopy(G[N1], C[I]);
      BigNumberSubMod(H[N1], Zero, W, P);
    end;
    Result := True;
  finally
    FSeaBigNumberPool.Recycle(Neg2W);
    FSeaBigNumberPool.Recycle(C3U2);
    FSeaBigNumberPool.Recycle(C2U);
    FSeaBigNumberPool.Recycle(C3U);
    FSeaBigNumberPool.Recycle(W2);
    FSeaBigNumberPool.Recycle(W);
    FSeaBigNumberPool.Recycle(U3);
    FSeaBigNumberPool.Recycle(U2);
    FSeaBigNumberPool.Recycle(Zero);
    FSeaBigNumberPool.Recycle(Inv);
    FSeaBigNumberPool.Recycle(T);
    FSeaBigNumberPool.Recycle(Rhs);
    FSeaBigNumberPool.Recycle(Lhs);
    if Length(H2) > 0 then
      for I := 0 to MaxIdx do
      begin
        FSeaBigNumberPool.Recycle(H2[I]);
        FSeaBigNumberPool.Recycle(H[I]);
        FSeaBigNumberPool.Recycle(G3[I]);
        FSeaBigNumberPool.Recycle(G2[I]);
        FSeaBigNumberPool.Recycle(G[I]);
      end;
  end;
end;

// 64 位平台上先用字数组算，其余平台以及它用不了时改用大数对象的写法
function SeaElkiesSeries(var C: array of TCnBigNumber; N: Integer;
  AA, BB, A, B, P: TCnBigNumber): Boolean;
begin
  Result := False;
  if (N < 2) or (Length(C) < N + 1) then Exit;
  {$IFDEF CPU64BITS}
  if SeaElkiesSeriesWords(C, N, AA, BB, A, B, P) then
  begin
    Result := True;
    Exit;
  end;
  {$ENDIF}
  Result := SeaElkiesSeriesBig(C, N, AA, BB, A, B, P);
end;

// Berlekamp-Massey：求序列 S[Off..Off+N-1] 在 F_p 上最短的线性递推
//   S[n] + Σ_{i=1}^{L} Cf[i]·S[n-i] = 0 (n >= L)，其中 Cf[0] = 1。
// Cf、Bf 须能容纳 N+1 项。返回递推的阶 L
function SeaBerlekampMasseyBig(var Cf, Bf: array of TCnBigNumber; var LRes: Integer;
  const S: array of TCnBigNumber; Off, N: Integer; P: TCnBigNumber): Boolean;
var
  OldC: array of TCnBigNumber;
  Bn, D, Coef, T: TCnBigNumber;
  L, M, Nn, I: Integer;
begin
  Result := False;
  if (N < 1) or (Length(Cf) < N + 1) or (Length(Bf) < N + 1) or (Length(S) < Off + N) then Exit;
  SetLength(OldC, N + 1);
  Bn := nil; D := nil; Coef := nil; T := nil;
  try
    for I := 0 to N do
    begin
      OldC[I] := FSeaBigNumberPool.Obtain;
      Cf[I].SetZero;
      Bf[I].SetZero;
    end;
    Bn := FSeaBigNumberPool.Obtain;
    D := FSeaBigNumberPool.Obtain;
    Coef := FSeaBigNumberPool.Obtain;
    T := FSeaBigNumberPool.Obtain;

    Cf[0].SetOne;
    Bf[0].SetOne;
    Bn.SetOne;
    L := 0;
    M := 1;
    for Nn := 0 to N - 1 do
    begin
      // D = S[n] + Σ Cf[i]·S[n-i]
      BigNumberCopy(D, S[Off + Nn]);
      I := 1;
      while (I <= L) and (Nn - I >= 0) do
      begin
        BigNumberDirectMulMod(T, Cf[I], S[Off + Nn - I], P);
        BigNumberAddMod(D, D, T, P);
        Inc(I);
      end;
      if D.IsZero then
      begin
        Inc(M);
        Continue;
      end;
      if not BigNumberModularInverse(T, Bn, P, True) then Exit;
      BigNumberDirectMulMod(Coef, D, T, P);              // Coef = D / Bn

      if 2 * L <= Nn then
      begin
        for I := 0 to N do
          BigNumberCopy(OldC[I], Cf[I]);
        for I := 0 to N - M do
        begin
          if Bf[I].IsZero then Continue;
          BigNumberDirectMulMod(T, Coef, Bf[I], P);
          BigNumberSubMod(Cf[I + M], Cf[I + M], T, P);
        end;
        for I := 0 to N do
          BigNumberCopy(Bf[I], OldC[I]);
        BigNumberCopy(Bn, D);
        L := Nn + 1 - L;
        M := 1;
      end
      else
      begin
        for I := 0 to N - M do
        begin
          if Bf[I].IsZero then Continue;
          BigNumberDirectMulMod(T, Coef, Bf[I], P);
          BigNumberSubMod(Cf[I + M], Cf[I + M], T, P);
        end;
        Inc(M);
      end;
    end;
    LRes := L;
    Result := True;
  finally
    FSeaBigNumberPool.Recycle(T);
    FSeaBigNumberPool.Recycle(Coef);
    FSeaBigNumberPool.Recycle(D);
    FSeaBigNumberPool.Recycle(Bn);
    if Length(OldC) > 0 then
      for I := 0 to N do
        FSeaBigNumberPool.Recycle(OldC[I]);
  end;
end;

// 64 位平台上先用字数组算，其余平台以及它用不了时改用大数对象的写法
function SeaBerlekampMassey(var Cf, Bf: array of TCnBigNumber; var LRes: Integer;
  const S: array of TCnBigNumber; Off, N: Integer; P: TCnBigNumber): Boolean;
begin
  Result := False;
  if (N < 1) or (Length(Cf) < N + 1) or (Length(Bf) < N + 1) or (Length(S) < Off + N) then Exit;
  {$IFDEF CPU64BITS}
  if SeaBerlekampMasseyWords(Cf, Bf, LRes, S, Off, N, P) then
  begin
    Result := True;
    Exit;
  end;
  {$ENDIF}
  Result := SeaBerlekampMasseyBig(Cf, Bf, LRes, S, Off, N, P);
end;

// 首一多项式 E（低到高，次数 M 为偶数）的首一平方根写入 Res；不是完全平方时返回 False
function SeaMonicPolySqrt(Res: TCnBigNumberPolynomial; const E: array of TCnBigNumber;
  M: Integer; P: TCnBigNumber): Boolean;
var
  Hd: array of TCnBigNumber;
  Sum, T, Inv2, Two: TCnBigNumber;
  D, J, I, K, ILo, IHi: Integer;
begin
  Result := False;
  if (Res = nil) or (M < 2) or ((M mod 2) <> 0) or (Length(E) <= M) then Exit;
  if not E[M].IsOne then Exit;
  D := M div 2;
  SetLength(Hd, D + 1);
  Sum := nil; T := nil; Inv2 := nil; Two := nil;
  try
    for I := 0 to D do
    begin
      Hd[I] := FSeaBigNumberPool.Obtain;
      Hd[I].SetZero;
    end;
    Sum := FSeaBigNumberPool.Obtain;
    T := FSeaBigNumberPool.Obtain;
    Inv2 := FSeaBigNumberPool.Obtain;
    Two := FSeaBigNumberPool.Obtain;
    Two.SetWord(2);
    if not BigNumberModularInverse(Inv2, Two, P, True) then Exit;

    // h 首一，次数 D。h^2 的 x^(M-J) 项 (1 <= J <= D) 里含 h[D-J] 的只有
    // 2·h[D-J]，其余因子的下标都大于 D-J
    Hd[D].SetOne;
    for J := 1 to D do
    begin
      BigNumberCopy(Sum, E[M - J]);
      I := D - J + 1;
      while I <= D - 1 do
      begin
        K := M - J - I;
        BigNumberDirectMulMod(T, Hd[I], Hd[K], P);
        BigNumberSubMod(Sum, Sum, T, P);
        Inc(I);
      end;
      BigNumberDirectMulMod(Hd[D - J], Sum, Inv2, P);
    end;

    // 逐项核对 h^2 = E
    for J := 0 to M do
    begin
      Sum.SetZero;
      ILo := J - D;
      if ILo < 0 then ILo := 0;
      IHi := J;
      if IHi > D then IHi := D;
      for I := ILo to IHi do
      begin
        BigNumberDirectMulMod(T, Hd[I], Hd[J - I], P);
        BigNumberAddMod(Sum, Sum, T, P);
      end;
      if BigNumberCompare(Sum, E[J]) <> 0 then Exit;
    end;

    Res.Clear;
    for I := 0 to D do
      BigNumberCopy(Res.Add, Hd[I]);
    Result := True;
  finally
    FSeaBigNumberPool.Recycle(Two);
    FSeaBigNumberPool.Recycle(Inv2);
    FSeaBigNumberPool.Recycle(T);
    FSeaBigNumberPool.Recycle(Sum);
    if Length(Hd) > 0 then
      for I := 0 to D do
        FSeaBigNumberPool.Recycle(Hd[I]);
  end;
end;

// 对 Elkies 素数 L，由 j、ΦL(j, Y) 的一个根 j' 与模多项式求核多项式 h(x)。
// 只适用于 j、j' 都不是 0 或 1728 的情形（否则像曲线的方程带有额外的自由度）；
// (j, j') 是模多项式的奇点时按各个分支的切线方向来求，见函数里的说明。
// 把古典模多项式 PhiL(X, Y) 里的 X 换成 XValue，得到关于 Y 的多项式 Res，同时在 ResX、ResXX 里
// 得到先对 X 求一次、二次导数再代入的结果。做法同 SeaEvaluateModularPolynomial。
// 只在 (j, j') 是模多项式的奇异点时用，不必求快
function SeaEvaluateModularPolynomialDX(Res, ResX, ResXX: TCnBigNumberPolynomial;
  PhiL: TCnBigNumberBiPolynomial; XValue, P: TCnBigNumber): Boolean;
var
  XPows: array of TCnBigNumber;
  YL: TCnSparseBigNumberList;
  Pair: TCnExponentBigNumberPair;
  T, C: TCnBigNumber;
  I, J, N: Integer;
begin
  Result := False;
  if (Res = nil) or (ResX = nil) or (ResXX = nil) or (PhiL = nil) or (XValue = nil) or
     (P = nil) or P.IsZero then Exit;
  N := PhiL.MaxXDegree;
  SetLength(XPows, N + 1);
  for I := 0 to N do
    XPows[I] := nil;
  T := nil;
  C := nil;
  try
    T := FSeaBigNumberPool.Obtain;
    C := FSeaBigNumberPool.Obtain;
    XPows[0] := FSeaBigNumberPool.Obtain;
    BigNumberSetWord(XPows[0], 1);
    for J := 1 to N do
    begin
      XPows[J] := FSeaBigNumberPool.Obtain;
      BigNumberDirectMulMod(XPows[J], XPows[J - 1], XValue, P);
    end;
    Res.Clear;
    Res.MaxDegree := PhiL.MaxYDegree;
    ResX.Clear;
    ResX.MaxDegree := PhiL.MaxYDegree;
    ResXX.Clear;
    ResXX.MaxDegree := PhiL.MaxYDegree;
    for I := 0 to Res.MaxDegree do
    begin
      Res[I].SetZero;
      ResX[I].SetZero;
      ResXX[I].SetZero;
    end;
    for J := 0 to N do
    begin
      YL := PhiL.YFactorsList[J];
      if YL = nil then
        Continue;
      for I := 0 to YL.Count - 1 do
      begin
        Pair := YL[I];
        if (Pair = nil) or (Pair.Value = nil) or Pair.Value.IsZero then
          Continue;
        BigNumberNonNegativeMod(C, Pair.Value, P);
        BigNumberDirectMulMod(T, C, XPows[J], P);
        BigNumberAddMod(Res[Pair.Exponent], Res[Pair.Exponent], T, P);
        if J >= 1 then
        begin
          BigNumberMulWordNonNegativeMod(C, C, J, P);
          BigNumberDirectMulMod(T, C, XPows[J - 1], P);
          BigNumberAddMod(ResX[Pair.Exponent], ResX[Pair.Exponent], T, P);
          if J >= 2 then
          begin
            BigNumberMulWordNonNegativeMod(C, C, J - 1, P);
            BigNumberDirectMulMod(T, C, XPows[J - 2], P);
            BigNumberAddMod(ResXX[Pair.Exponent], ResXX[Pair.Exponent], T, P);
          end;
        end;
      end;
    end;
    Res.CorrectTop;
    ResX.CorrectTop;
    ResXX.CorrectTop;
    Result := True;
  finally
    for I := 0 to N do
      FSeaBigNumberPool.Recycle(XPows[I]);
    FSeaBigNumberPool.Recycle(C);
    FSeaBigNumberPool.Recycle(T);
  end;
end;

// 已知像曲线与原曲线的 A 系数之比 G = A'/A，求 L-同源的核多项式，写入 Res
// （办法见 SeaKernelPolynomialViaIsogeny 前面的说明）。j、j' 都不是 0 或 1728
function SeaKernelFromG(Res: TCnBigNumberPolynomial; L: Integer;
  A, B, P, J, JPrime, G: TCnBigNumber): Boolean;
var
  H2, Hs, AA, BB, T1, T2, Zero, C1728: TCnBigNumber;
  C, Cf, Bf, EArr: array of TCnBigNumber;
  D, N, I, LL, Eps: Integer;
begin
  Result := False;
  D := (L - 1) div 2;
  H2 := nil; Hs := nil; AA := nil; BB := nil; T1 := nil; T2 := nil; Zero := nil; C1728 := nil;
  try
    H2 := FSeaBigNumberPool.Obtain;
    Hs := FSeaBigNumberPool.Obtain;
    AA := FSeaBigNumberPool.Obtain;
    BB := FSeaBigNumberPool.Obtain;
    T1 := FSeaBigNumberPool.Obtain;
    T2 := FSeaBigNumberPool.Obtain;
    Zero := FSeaBigNumberPool.Obtain;
    C1728 := FSeaBigNumberPool.Obtain;
    C1728.SetWord(1728);
    Zero.SetZero;

    // H2 = (B'/B)^2 = G^3·j·(j'-1728) / (j'·(j-1728))
    BigNumberDirectMulMod(H2, G, G, P);
    BigNumberDirectMulMod(H2, H2, G, P);
    BigNumberDirectMulMod(H2, H2, J, P);
    BigNumberSubMod(T2, JPrime, C1728, P);
    BigNumberDirectMulMod(H2, H2, T2, P);
    BigNumberSubMod(T2, J, C1728, P);
    BigNumberDirectMulMod(T1, JPrime, T2, P);
    if T1.IsZero then Exit;
    if not BigNumberModularInverse(T2, T1, P, True) then Exit;
    BigNumberDirectMulMod(H2, H2, T2, P);
    // B'/B 不在 F_p 中：j' 对应的曲线与 E 之间的同源定义在 F_p^2 上
    if not SeaSqrtModPrime(Hs, H2, P) then Exit;

    BigNumberDirectMulMod(AA, G, A, P);

    // 级数取 4D+16 项：Berlekamp-Massey 定出 2D 阶的递推需要 4D 项，其余用于核对
    N := 4 * D + 16;
    SetLength(C, N + 2);
    SetLength(Cf, N + 1);
    SetLength(Bf, N + 1);
    SetLength(EArr, 2 * D + 1);
    for I := 0 to N + 1 do
    begin
      C[I] := FSeaBigNumberPool.Obtain;
      C[I].SetZero;
      if I <= N then
      begin
        Cf[I] := FSeaBigNumberPool.Obtain;
        Bf[I] := FSeaBigNumberPool.Obtain;
      end;
      if I <= 2 * D then
      begin
        EArr[I] := FSeaBigNumberPool.Obtain;
        EArr[I].SetZero;
      end;
    end;

    for Eps := 0 to 1 do
    begin
      // 像曲线的两条扭曲 (AA, BB) 与 (AA, -BB)
      BigNumberDirectMulMod(BB, Hs, B, P);
      if Eps = 1 then
        BigNumberSubMod(BB, Zero, BB, P);

      if not SeaElkiesSeries(C, N, AA, BB, A, B, P) then Exit;
      if not SeaBerlekampMassey(Cf, Bf, LL, C, 1, N, P) then Exit;
      // x(φ) 的分母恰是 h^2，递推的阶必须是 2D；像曲线取错扭曲时不满足
      if LL <> 2 * D then Continue;

      // 递推 S[n] + Σ Cf[i]·S[n-i] = 0（S[n] = c_(n+1)）对应 h^2 的低到高系数
      // E[k] = Cf[2D-k]，E[2D] = Cf[0] = 1
      for I := 0 to 2 * D do
        BigNumberCopy(EArr[I], Cf[2 * D - I]);
      if not SeaMonicPolySqrt(Res, EArr, 2 * D, P) then Continue;
      {$IFDEF SEA_TRACE}
      if Eps = 0 then
        _SeaT('[ElkIso] L=%d kernel polynomial deg=%d, twist +', [L, Res.MaxDegree])
      else
        _SeaT('[ElkIso] L=%d kernel polynomial deg=%d, twist -', [L, Res.MaxDegree]);
      {$ENDIF}
      Result := True;
      Exit;
    end;
  finally
    if Length(EArr) > 0 then
      for I := 0 to 2 * D do
        FSeaBigNumberPool.Recycle(EArr[I]);
    if Length(Bf) > 0 then
      for I := 0 to N do
        FSeaBigNumberPool.Recycle(Bf[I]);
    if Length(Cf) > 0 then
      for I := 0 to N do
        FSeaBigNumberPool.Recycle(Cf[I]);
    if Length(C) > 0 then
      for I := 0 to N + 1 do
        FSeaBigNumberPool.Recycle(C[I]);
    FSeaBigNumberPool.Recycle(C1728);
    FSeaBigNumberPool.Recycle(Zero);
    FSeaBigNumberPool.Recycle(T2);
    FSeaBigNumberPool.Recycle(T1);
    FSeaBigNumberPool.Recycle(BB);
    FSeaBigNumberPool.Recycle(AA);
    FSeaBigNumberPool.Recycle(Hs);
    FSeaBigNumberPool.Recycle(H2);
  end;
end;

function SeaKernelPolynomialViaIsogeny(Res: TCnBigNumberPolynomial; L: Integer;
  A, B, P, J, JPrime: TCnBigNumber; PhiL: TCnBigNumberBiPolynomial): Boolean;
var
  FY, DFY, FX, DFX, FXX: TCnBigNumberPolynomial;
  PhiX, PhiY, G, S1, S2, Disc, T1, T2, C1728: TCnBigNumber;
  PhiXX, PhiXY, PhiYY: TCnBigNumber;
begin
  Result := False;
  if (Res = nil) or (L < 3) or (A = nil) or (B = nil) or (P = nil) or (J = nil) or
     (JPrime = nil) or (PhiL = nil) then Exit;
  if not CnUInt32IsPrime(L) then Exit;

  FY := nil; DFY := nil; FX := nil; DFX := nil; FXX := nil;
  PhiX := nil; PhiY := nil; G := nil; S1 := nil; S2 := nil; Disc := nil;
  T1 := nil; T2 := nil; C1728 := nil;
  PhiXX := nil; PhiXY := nil; PhiYY := nil;
  try
    PhiX := FSeaBigNumberPool.Obtain;
    PhiY := FSeaBigNumberPool.Obtain;
    G := FSeaBigNumberPool.Obtain;
    S1 := FSeaBigNumberPool.Obtain;
    S2 := FSeaBigNumberPool.Obtain;
    Disc := FSeaBigNumberPool.Obtain;
    T1 := FSeaBigNumberPool.Obtain;
    T2 := FSeaBigNumberPool.Obtain;
    C1728 := FSeaBigNumberPool.Obtain;
    PhiXX := FSeaBigNumberPool.Obtain;
    PhiXY := FSeaBigNumberPool.Obtain;
    PhiYY := FSeaBigNumberPool.Obtain;
    C1728.SetWord(1728);

    // j = 0 或 1728 的曲线及其像曲线带有 ±1 之外的自同构，下面的公式退化
    if J.IsZero or JPrime.IsZero or (BigNumberCompare(J, C1728) = 0) or
       (BigNumberCompare(JPrime, C1728) = 0) then Exit;

    FY := FSeaPolynomialPool.Obtain;
    DFY := FSeaPolynomialPool.Obtain;

    // ΦY = ΦL 对 Y 的偏导在 (j, j') 处的值
    SeaEvaluateModularPolynomial(FY, PhiL, J, P);
    BigNumberPolynomialGaloisDerivative(DFY, FY, P);
    BigNumberPolynomialGaloisGetValue(PhiY, DFY, JPrime, P);
    // 模多项式关于 X、Y 对称，ΦL 对 X 的偏导在 (j, j') 处的值等于对 Y 的偏导在 (j', j) 处的值
    SeaEvaluateModularPolynomial(FY, PhiL, JPrime, P);
    BigNumberPolynomialGaloisDerivative(DFY, FY, P);
    BigNumberPolynomialGaloisGetValue(PhiX, DFY, J, P);

    if (not PhiX.IsZero) and (not PhiY.IsZero) then
    begin
      // G = L^2·ΦX^2·j·(j-1728) / (ΦY^2·j'·(j'-1728))
      BigNumberDirectMulMod(PhiX, PhiX, PhiX, P);
      BigNumberDirectMulMod(PhiY, PhiY, PhiY, P);
      BigNumberMulWordNonNegativeMod(G, PhiX, L * L, P);
      BigNumberDirectMulMod(G, G, J, P);
      BigNumberSubMod(T2, J, C1728, P);
      BigNumberDirectMulMod(G, G, T2, P);
      BigNumberDirectMulMod(T1, PhiY, JPrime, P);
      BigNumberSubMod(T2, JPrime, C1728, P);
      BigNumberDirectMulMod(T1, T1, T2, P);
      if T1.IsZero then Exit;
      if not BigNumberModularInverse(T2, T1, P, True) then Exit;
      BigNumberDirectMulMod(G, G, T2, P);
      Result := SeaKernelFromG(Res, L, A, B, P, J, JPrime, G);
      Exit;
    end;

    // 两个偏导同时为零：(j, j') 是模多项式 ΦL(X, Y) = 0 在 F_p 上的奇点，ΦL(j, Y) 在 j' 处有重根。
    // 这时 E 的两条 L-同源映到 j 不变量相同、互为二次扭曲的两条曲线上，它们在模曲线上是两个点，
    // 投到 (j, j') 平面上合成了一处。上面的公式用到沿模曲线的切线方向 s = dj'/dj（它等于 -ΦX/ΦY），
    // 在这里要换成各个分支自己的方向：由二阶泰勒展开，方向 (1, s) 满足
    //   ΦXX + 2·ΦXY·s + ΦYY·s^2 = 0，
    // 而上面的 G 只与 s^2 有关：G = L^2·s^2·j·(j-1728) / (j'·(j'-1728))。
    // 两个分支对应两条同源，任意一条都能定出迹，哪一条算得通就用哪一条。
    // 只有一个偏导为零不是奇点，公式同样用不了
    if not (PhiX.IsZero and PhiY.IsZero) then Exit;
    FX := FSeaPolynomialPool.Obtain;
    DFX := FSeaPolynomialPool.Obtain;
    FXX := FSeaPolynomialPool.Obtain;
    // Φ(j, Y)、它对 j 求一次导数、二次导数之后关于 Y 的多项式
    if not SeaEvaluateModularPolynomialDX(FY, FX, FXX, PhiL, J, P) then Exit;
    BigNumberPolynomialGaloisGetValue(PhiXX, FXX, JPrime, P);
    BigNumberPolynomialGaloisDerivative(DFX, FX, P);
    BigNumberPolynomialGaloisGetValue(PhiXY, DFX, JPrime, P);
    BigNumberPolynomialGaloisDerivative(DFY, FY, P);
    BigNumberPolynomialGaloisDerivative(DFX, DFY, P);
    BigNumberPolynomialGaloisGetValue(PhiYY, DFX, JPrime, P);

    // ΦYY·s^2 + 2·ΦXY·s + ΦXX = 0
    S2.SetZero;
    if PhiYY.IsZero then
    begin
      // 另一个分支的方向是 dj/dj' = 0，用不上；这一个：2·ΦXY·s + ΦXX = 0
      if PhiXY.IsZero then Exit;
      BigNumberAddMod(T1, PhiXY, PhiXY, P);
      if not BigNumberModularInverse(T2, T1, P, True) then Exit;
      BigNumberDirectMulMod(S1, PhiXX, T2, P);
      BigNumberNegate(S1);
      BigNumberNonNegativeMod(S1, S1, P);
    end
    else
    begin
      // 判别式 (2ΦXY)^2 - 4·ΦYY·ΦXX：两个分支都定义在 F_p 上时它是平方
      BigNumberAddMod(T1, PhiXY, PhiXY, P);
      BigNumberDirectMulMod(Disc, T1, T1, P);
      BigNumberDirectMulMod(T2, PhiYY, PhiXX, P);
      BigNumberAddMod(T2, T2, T2, P);
      BigNumberAddMod(T2, T2, T2, P);
      BigNumberSubMod(Disc, Disc, T2, P);
      if not SeaSqrtModPrime(S1, Disc, P) then Exit;       // S1 = √D
      BigNumberAddMod(T1, PhiYY, PhiYY, P);                // 2·ΦYY
      if not BigNumberModularInverse(T2, T1, P, True) then Exit;
      BigNumberAddMod(T1, PhiXY, PhiXY, P);                // 2·ΦXY
      // s = (-2·ΦXY ± √D) / (2·ΦYY)
      BigNumberAddMod(S2, T1, S1, P);
      BigNumberDirectMulMod(S2, S2, T2, P);
      BigNumberNegate(S2);
      BigNumberNonNegativeMod(S2, S2, P);
      BigNumberSubMod(S1, T1, S1, P);
      BigNumberDirectMulMod(S1, S1, T2, P);
      BigNumberNegate(S1);
      BigNumberNonNegativeMod(S1, S1, P);
    end;

    // 公共的分母 j'·(j'-1728)
    BigNumberCopy(T1, JPrime);
    BigNumberSubMod(T2, JPrime, C1728, P);
    BigNumberDirectMulMod(T1, T1, T2, P);
    if T1.IsZero then Exit;
    if not BigNumberModularInverse(T2, T1, P, True) then Exit;
    // 第一个分支
    BigNumberDirectMulMod(G, S1, S1, P);
    BigNumberMulWordNonNegativeMod(G, G, L * L, P);
    BigNumberDirectMulMod(G, G, J, P);
    BigNumberSubMod(T1, J, C1728, P);
    BigNumberDirectMulMod(G, G, T1, P);
    BigNumberDirectMulMod(G, G, T2, P);
    Result := SeaKernelFromG(Res, L, A, B, P, J, JPrime, G);
    // 第二个分支
    if (not Result) and not S2.IsZero then
    begin
      BigNumberDirectMulMod(G, S2, S2, P);
      BigNumberMulWordNonNegativeMod(G, G, L * L, P);
      BigNumberDirectMulMod(G, G, J, P);
      BigNumberDirectMulMod(G, G, T1, P);
      BigNumberDirectMulMod(G, G, T2, P);
      Result := SeaKernelFromG(Res, L, A, B, P, J, JPrime, G);
    end;
    {$IFDEF SEA_TRACE}
    if Result then
      _SeaT('[ElkIso] L=%d kernel polynomial deg=%d from the singular point', [L, Res.MaxDegree]);
    {$ENDIF}
  finally
    FSeaBigNumberPool.Recycle(PhiYY);
    FSeaBigNumberPool.Recycle(PhiXY);
    FSeaBigNumberPool.Recycle(PhiXX);
    FSeaBigNumberPool.Recycle(C1728);
    FSeaBigNumberPool.Recycle(T2);
    FSeaBigNumberPool.Recycle(T1);
    FSeaBigNumberPool.Recycle(Disc);
    FSeaBigNumberPool.Recycle(S2);
    FSeaBigNumberPool.Recycle(S1);
    FSeaBigNumberPool.Recycle(G);
    FSeaBigNumberPool.Recycle(PhiY);
    FSeaBigNumberPool.Recycle(PhiX);
    FSeaPolynomialPool.Recycle(FXX);
    FSeaPolynomialPool.Recycle(DFX);
    FSeaPolynomialPool.Recycle(FX);
    FSeaPolynomialPool.Recycle(DFY);
    FSeaPolynomialPool.Recycle(FY);
  end;
end;

// ==================== Elkies 迹：纯多项式点运算 ====================

{$IFDEF CPU64BITS}

// 纯多项式点加法的字数组版本，处理倍点和单位元。点 (X, Y) 的实际坐标是 (X, Y·s)，s^2 = Y2 是
// 一个取定的平方根。各量都是 TCnSeaFastRing 里的一个环元素（N 个系数的 Montgomery 形式，
// 各占 Ring.ItemWords 个字），AW 是常数多项式 A。SX、SY 不能与其它各块重叠。
// 要做的那个除法除数为零时返回 False
function SeaPolyPointAddWords(Ring: TCnSeaFastRing; SX, SY, PX, PY, QX, QY,
  Y2, InvY2, AW: PSeaWord): Boolean;
var
  T1, T2, T3, R, Inv: PSeaWord;
begin
  Result := True;
  // 处理单位元
  if Ring.IsZeroWords(PX) and Ring.IsZeroWords(PY) then
  begin
    Ring.CopyWords(SX, QX);
    Ring.CopyWords(SY, QY);
    Exit;
  end;
  if Ring.IsZeroWords(QX) and Ring.IsZeroWords(QY) then
  begin
    Ring.CopyWords(SX, PX);
    Ring.CopyWords(SY, PY);
    Exit;
  end;

  T1 := Ring.Buffer(0);
  T2 := Ring.Buffer(1);
  T3 := Ring.Buffer(2);
  R := Ring.Buffer(3);
  Inv := Ring.Buffer(4);

  if Ring.EqualWords(PX, QX) then
  begin
    // X 相等：倍点或相反点
    if Ring.EqualWords(PY, QY) then
    begin
      // 倍点 [2]P
      // Num = 3*PX^2 + A
      Ring.MulWords(T1, PX, PX, True);
      Ring.AddWords(T2, T1, T1);
      Ring.AddWords(T2, T2, T1);
      Ring.AddWords(T2, T2, AW);

      // Den = 2*PY
      Ring.AddWords(T3, PY, PY);

      // R = Num * Den^(-1)
      Result := Ring.InverseWords(Inv, T3);
      if not Result then Exit;
      Ring.MulWords(R, T2, Inv);

      // SX = R^2 * InvY2 - 2*PX
      Ring.MulWords(T1, R, R, True);
      Ring.MulWords(T1, T1, InvY2);
      Ring.SubWords(SX, T1, PX);
      Ring.SubWords(SX, SX, PX);

      // SY = R * (PX - SX) * InvY2 - PY
      Ring.SubWords(T1, PX, SX);
      Ring.MulWords(SY, R, T1);
      Ring.MulWords(SY, SY, InvY2);
      Ring.SubWords(SY, SY, PY);
    end
    else
    begin
      // Y 为相反点，结果是单位元
      Ring.ZeroWords(SX);
      Ring.ZeroWords(SY);
    end;
  end
  else
  begin
    // 一般加法 P + Q（PX <> QX）
    // R = (QY - PY) / (QX - PX)
    Ring.SubWords(T3, QX, PX);
    Result := Ring.InverseWords(Inv, T3);
    if not Result then Exit;
    Ring.SubWords(T1, QY, PY);
    Ring.MulWords(R, T1, Inv);

    // SX = R^2 * Y2 - PX - QX
    Ring.MulWords(T1, R, R, True);
    Ring.MulWords(SX, T1, Y2);
    Ring.SubWords(SX, SX, PX);
    Ring.SubWords(SX, SX, QX);

    // SY = R * (PX - SX) - PY
    Ring.SubWords(T1, PX, SX);
    Ring.MulWords(SY, R, T1);
    Ring.SubWords(SY, SY, PY);
  end;
end;

// 求特征值：在 F_p[x]/(H) 里找 Lambda（0 <= Lambda < L），使通用点 P = (x, 1) 满足
// [Lambda]P = pi(P)。Ring 是由核多项式 H 建立的。算法与 CnSeaElkiesTrace 里用多项式对象
// 的那份相同，只是环元素都是 Ring 的字数组。找不到时返回 False
function SeaElkiesEigenWords(Ring: TCnSeaFastRing; H: TCnBigNumberPolynomial;
  A, B, P: TCnBigNumber; L: Integer; var Lambda: Integer): Boolean;
const
  // W 里各环元素的下标（以一个环元素为单位）
  CN_SEA_EW_Y2 = 0;
  CN_SEA_EW_INVY2 = 1;
  CN_SEA_EW_PIPIX = 2;
  CN_SEA_EW_PIPIY = 3;
  CN_SEA_EW_PX = 4;
  CN_SEA_EW_PY = 5;
  CN_SEA_EW_AW = 6;
  CN_SEA_EW_GX = 7;
  CN_SEA_EW_GY = 8;
  CN_SEA_EW_NEGMX = 9;
  CN_SEA_EW_NEGMY = 10;
  CN_SEA_EW_TX = 11;
  CN_SEA_EW_TY = 12;
  // 从它起是小步表，第 I 个点是紧挨着的两块 [I+1]P = (X, Y)
  CN_SEA_EW_BABY = 13;
var
  IW, M, BabyLen, GiantMax, BabyIdx, GiantIdx, K: Integer;
  W: TSeaWords;
  BQ: TCnBigNumber;
  Base: PSeaWord;
  Y2, InvY2, PiPX, PiPY, PX, PY, AW, BX, BY: PSeaWord;
  Q: TCnBigNumberPolynomial;

  // 小步表里第 I 个点的 X 坐标，Y 坐标紧随其后
  function Baby(I: Integer): PSeaWord;
  begin
    Result := SeaAt(Base, (CN_SEA_EW_BABY + 2 * I) * IW);
  end;

begin
  Result := False;
  IW := Ring.ItemWords;
  // lambda = b*M +/- a，a ∈ {1..M}，M 取到使 M*M >= (L+1) div 2；
  // L 小时不做大步，把 [1]P 到 [(L+1) div 2]P 算一遍总能碰到
  M := 1;
  while M * M < ((L + 1) div 2) do
    Inc(M);
  if L >= CN_SEA_ELKIES_BSGS_THRESHOLD then
    BabyLen := M
  else
    BabyLen := (L + 1) div 2;
  SetLength(W, (CN_SEA_EW_BABY + 2 * BabyLen) * IW);
  FillChar(W[0], Length(W) * SizeOf(UInt64), 0);
  Base := PSeaWord(@W[0]);
  Y2 := SeaAt(Base, CN_SEA_EW_Y2 * IW);
  InvY2 := SeaAt(Base, CN_SEA_EW_INVY2 * IW);
  PiPX := SeaAt(Base, CN_SEA_EW_PIPIX * IW);
  PiPY := SeaAt(Base, CN_SEA_EW_PIPIY * IW);
  PX := SeaAt(Base, CN_SEA_EW_PX * IW);
  PY := SeaAt(Base, CN_SEA_EW_PY * IW);
  AW := SeaAt(Base, CN_SEA_EW_AW * IW);

  Q := FSeaPolynomialPool.Obtain;
  BQ := FSeaBigNumberPool.Obtain;
  try
    // 曲线多项式 Y2 = x^3 + A*x + B 与曲线参数 A（都化成环元素）
    Q.SetCoefficients([B, A, 0, 1]);
    if Q.MaxDegree >= H.MaxDegree then
      BigNumberPolynomialGaloisMod(Q, Q, H, P);
    if not Ring.ToWords(Q, Y2) then Exit;
    Q.SetCoefficients([A]);
    if not Ring.ToWords(Q, AW) then Exit;
    // 倍点要除以 Y2：核里的点都不是 2 阶点，Y2 在环中可逆
    if not Ring.InverseWords(InvY2, Y2) then Exit;

    // 通用点 P = (x, 1)，x 先对 H 取模
    Q.SetCoefficients([0, 1]);
    if Q.MaxDegree >= H.MaxDegree then
      BigNumberPolynomialGaloisMod(Q, Q, H, P);
    if not Ring.ToWords(Q, PX) then Exit;
    Q.SetCoefficients([1]);
    if not Ring.ToWords(Q, PY) then Exit;

    // pi(P) 的 X 分量是 x^p；Y 分量是 Y2^((p-1)/2)：点的 y 坐标是 Y·s，s^2 = Y2，
    // 而 s^p = s·Y2^((p-1)/2)
    Ring.PowerWords(PiPX, PX, P);
    BigNumberCopy(BQ, P);
    BQ.SubWord(1);
    BigNumberShiftRightOne(BQ, BQ);
    Ring.PowerWords(PiPY, Y2, BQ);

    // 小步表：[1]P = P、[K]P = [K-1]P + P，K = 2..BabyLen。
    // pi(P) 与其中的 [K]P 的 X 相同时，Y 也相同则 lambda = K，相反则 lambda = L - K
    for K := 1 to BabyLen do
    begin
      BX := Baby(K - 1);
      BY := SeaAt(BX, IW);
      if K = 1 then
      begin
        Ring.CopyWords(BX, PX);
        Ring.CopyWords(BY, PY);
      end
      else if not SeaPolyPointAddWords(Ring, BX, BY, Baby(K - 2), SeaAt(Baby(K - 2), IW),
        PX, PY, Y2, InvY2, AW) then
        Exit;
      if Ring.EqualWords(BX, PiPX) then
      begin
        if Ring.EqualWords(BY, PiPY) then
          Lambda := K
        else
          Lambda := L - K;
        Result := True;
        Exit;
      end;
    end;
    if L < CN_SEA_ELKIES_BSGS_THRESHOLD then Exit;

    // 大步：G := pi(P) - [b*M]P，b = 1、2、…。G 与小步表里的 [a]P 的 X 相同时，Y 相同则
    // lambda = b*M + a，相反则 lambda = b*M - a；G 是单位元时 lambda = b*M。
    // 任取 1..L-1 里的 lambda，lambda 与 L - lambda 中总有一个能写成 b*M +/- a（a <= M），
    // 所以 b 走到 b*M 超过 L 为止就够了
    Ring.CopyWords(SeaAt(Base, CN_SEA_EW_NEGMX * IW), Baby(M - 1));
    Ring.NegWords(SeaAt(Base, CN_SEA_EW_NEGMY * IW), SeaAt(Baby(M - 1), IW));
    Ring.CopyWords(SeaAt(Base, CN_SEA_EW_GX * IW), PiPX);
    Ring.CopyWords(SeaAt(Base, CN_SEA_EW_GY * IW), PiPY);
    GiantMax := (L - 1 + M - 1) div M + 1;
    for GiantIdx := 1 to GiantMax do
    begin
      if not SeaPolyPointAddWords(Ring, SeaAt(Base, CN_SEA_EW_TX * IW),
        SeaAt(Base, CN_SEA_EW_TY * IW), SeaAt(Base, CN_SEA_EW_GX * IW),
        SeaAt(Base, CN_SEA_EW_GY * IW), SeaAt(Base, CN_SEA_EW_NEGMX * IW),
        SeaAt(Base, CN_SEA_EW_NEGMY * IW), Y2, InvY2, AW) then
        Exit;
      Ring.CopyWords(SeaAt(Base, CN_SEA_EW_GX * IW), SeaAt(Base, CN_SEA_EW_TX * IW));
      Ring.CopyWords(SeaAt(Base, CN_SEA_EW_GY * IW), SeaAt(Base, CN_SEA_EW_TY * IW));

      if Ring.IsZeroWords(SeaAt(Base, CN_SEA_EW_GX * IW)) and
         Ring.IsZeroWords(SeaAt(Base, CN_SEA_EW_GY * IW)) then
      begin
        Lambda := (GiantIdx * M) mod L;
        Result := True;
        Exit;
      end;
      for BabyIdx := 0 to BabyLen - 1 do
        if Ring.EqualWords(SeaAt(Base, CN_SEA_EW_GX * IW), Baby(BabyIdx)) then
        begin
          if Ring.EqualWords(SeaAt(Base, CN_SEA_EW_GY * IW), SeaAt(Baby(BabyIdx), IW)) then
            Lambda := (BabyIdx + 1) + GiantIdx * M
          else
          begin
            Lambda := (GiantIdx * M - (BabyIdx + 1)) mod L;
            if Lambda < 0 then
              Inc(Lambda, L);
          end;
          Result := True;
          Exit;
        end;
    end;
  finally
    FSeaBigNumberPool.Recycle(BQ);
    FSeaPolynomialPool.Recycle(Q);
  end;
end;

{$ENDIF}

// 纯多项式椭圆曲线点加法（处理倍点和单位元）。
// 点表示为 (X, Y)，实际坐标为 (X, Y * sqrt(Y2(x)))。
// 商环 F_p[x]/(h(x)) 中的所有运算通过多项式模逆实现。
procedure SeaPolyPointAdd(SX, SY: TCnBigNumberPolynomial;
  PX, PY, QX, QY, Y2, InvY2, H: TCnBigNumberPolynomial;
  A, P: TCnBigNumber);
var
  T1, T2, T3, R, Delta, InvDelta: TCnBigNumberPolynomial;
begin
  // 处理单位元
  if PX.IsZero and PY.IsZero then
  begin
    BigNumberPolynomialCopy(SX, QX);
    BigNumberPolynomialCopy(SY, QY);
    Exit;
  end;
  if QX.IsZero and QY.IsZero then
  begin
    BigNumberPolynomialCopy(SX, PX);
    BigNumberPolynomialCopy(SY, PY);
    Exit;
  end;

  T1 := nil;
  T2 := nil;
  T3 := nil;
  R := nil;
  Delta := nil;
  InvDelta := nil;
  try
    T1 := FSeaPolynomialPool.Obtain;
    T2 := FSeaPolynomialPool.Obtain;
    T3 := FSeaPolynomialPool.Obtain;
    R := FSeaPolynomialPool.Obtain;
    Delta := FSeaPolynomialPool.Obtain;
    InvDelta := FSeaPolynomialPool.Obtain;

    if BigNumberPolynomialGaloisEqual(PX, QX, P) then
    begin
      // X 相等：倍点或相反点
      if BigNumberPolynomialGaloisEqual(PY, QY, P) then
      begin
        // 倍点 [2]P
        // Num = 3*PX^2 + A
        BigNumberPolynomialGaloisMul(T1, PX, PX, P, H);
        BigNumberPolynomialGaloisAdd(T2, T1, T1, P, H);   // 2*PX^2
        BigNumberPolynomialGaloisAdd(T2, T2, T1, P, H);   // 3*PX^2
        BigNumberPolynomialGaloisAddBigNumber(T2, A, P);   // 3*PX^2 + A

        // Den = 2*PY
        BigNumberPolynomialGaloisAdd(T3, PY, PY, P, H);

        // R = Num * Den^{-1}
        BigNumberPolynomialGaloisModularInverse(InvDelta, T3, H, P);
        BigNumberPolynomialGaloisMul(R, T2, InvDelta, P, H);

        // SX = R^2 * InvY2 - 2*PX
        BigNumberPolynomialGaloisMul(T1, R, R, P, H);
        BigNumberPolynomialGaloisMul(SX, T1, InvY2, P, H);
        BigNumberPolynomialGaloisSub(T1, SX, PX, P, H);
        BigNumberPolynomialGaloisSub(SX, T1, PX, P, H);

        // SY = R * (PX - SX) * InvY2 - PY
        BigNumberPolynomialGaloisSub(T1, PX, SX, P, H);
        BigNumberPolynomialGaloisMul(SY, R, T1, P, H);
        BigNumberPolynomialGaloisMul(SY, SY, InvY2, P, H);
        BigNumberPolynomialGaloisSub(SY, SY, PY, P, H);
      end
      else
      begin
        // Y 为相反点，结果是单位元
        SX.SetZero;
        SY.SetZero;
      end;
    end
    else
    begin
      // 一般加法 P + Q（X1 != X2）
      // R = (QY - PY) / (QX - PX)
      BigNumberPolynomialGaloisSub(Delta, QX, PX, P, H);
      BigNumberPolynomialGaloisModularInverse(InvDelta, Delta, H, P);
      BigNumberPolynomialGaloisSub(T1, QY, PY, P, H);
      BigNumberPolynomialGaloisMul(R, T1, InvDelta, P, H);

      // SX = R^2 * Y2 - PX - QX
      BigNumberPolynomialGaloisMul(T1, R, R, P, H);
      BigNumberPolynomialGaloisMul(SX, T1, Y2, P, H);
      BigNumberPolynomialGaloisSub(SX, SX, PX, P, H);
      BigNumberPolynomialGaloisSub(SX, SX, QX, P, H);

      // SY = R * (PX - SX) - PY
      BigNumberPolynomialGaloisSub(T1, PX, SX, P, H);
      BigNumberPolynomialGaloisMul(SY, R, T1, P, H);
      BigNumberPolynomialGaloisSub(SY, SY, PY, P, H);
    end;
  finally
    FSeaPolynomialPool.Recycle(InvDelta);
    FSeaPolynomialPool.Recycle(Delta);
    FSeaPolynomialPool.Recycle(R);
    FSeaPolynomialPool.Recycle(T3);
    FSeaPolynomialPool.Recycle(T2);
    FSeaPolynomialPool.Recycle(T1);
  end;
end;

function CnSeaElkiesTrace(Res: TCnBigNumber; L: Integer;
  A, B, P: TCnBigNumber; DPs: TObjectList;
  J, JPrime: TCnBigNumber; PhiL: TCnBigNumberBiPolynomial): Boolean;
var
  H, Y2, InvY2: TCnBigNumberPolynomial;
  ElkiesOk: Boolean;
  BQ: TCnBigNumber;
  // Frobenius 像与点坐标用纯多项式表示（非有理式）
  PiPX, PiPY: TCnBigNumberPolynomial;
  PX, PY: TCnBigNumberPolynomial;
  // 线性搜索迭代变量
  RSX, RSY, TSX, TSY: TCnBigNumberPolynomial;
  // BSGS 变量
  BabyX, BabyY: array of TCnBigNumberPolynomial;
  NegMX, NegMY: TCnBigNumberPolynomial;
  GX, GY: TCnBigNumberPolynomial;
  M, BabyIdx, GiantIdx, Lambda: Integer;
  UseBSGS: Boolean;
  I: Integer;
  T, LambdaInv, K: TCnBigNumber;
  Found: Boolean;
  BabyLen, GiantMax: Integer;
  ScalarLam: Integer;
  Ring: TCnSeaFastRing;
begin
  Result := False;
  if (Res = nil) or (L < 3) then Exit;
  if (A = nil) or (B = nil) or (P = nil) then Exit;

  H := nil;
  Y2 := nil;
  InvY2 := nil;
  BQ := nil;
  PiPX := nil;
  PiPY := nil;
  PX := nil;
  PY := nil;
  RSX := nil;
  RSY := nil;
  TSX := nil;
  TSY := nil;
  NegMX := nil;
  NegMY := nil;
  GX := nil;
  GY := nil;
  T := nil;
  LambdaInv := nil;
  K := nil;
  SetLength(BabyX, 0);
  SetLength(BabyY, 0);
  try
    // 步骤1：计算核多项式 h(x)，度数 (L-1)/2
    H := FSeaPolynomialPool.Obtain;
    ScalarLam := 0;
    {$IFDEF SEA_TRACE} _SeaT('[ElkiesTrace] L=%d KernelPoly start', [L]); {$ENDIF}
    // 已知模多项式与 j' 时先走同源级数法，它不需要除法多项式
    ElkiesOk := False;
    if (J <> nil) and (JPrime <> nil) and (PhiL <> nil) then
      ElkiesOk := SeaKernelPolynomialViaIsogeny(H, L, A, B, P, J, JPrime, PhiL);
    if not ElkiesOk then
      ElkiesOk := CnSeaElkiesKernelPolynomial(H, L, A, B, P, DPs, @ScalarLam);
    if not ElkiesOk then Exit;
    {$IFDEF SEA_TRACE} _SeaT('[ElkiesTrace] L=%d KernelPoly done deg=%d sLam=%d', [L, H.MaxDegree, ScalarLam]); {$ENDIF}

    // 非标量情形：后面的特征值搜索要求 H 是次数 (L-1)/2 的首一核多项式
    if ScalarLam = 0 then
    begin
      if H.MaxDegree <> (L - 1) div 2 then Exit;
      BigNumberPolynomialGaloisMonic(H, P);
    end;

    // 标量 Frobenius：特征值已知，直接计算迹
    // t = lambda + p * lambda^{-1} mod L
    if ScalarLam > 0 then
    begin
      T := FSeaBigNumberPool.Obtain;
      LambdaInv := FSeaBigNumberPool.Obtain;
      K := FSeaBigNumberPool.Obtain;
      K.SetWord(L);
      BigNumberSetWord(T, ScalarLam);
      BigNumberModularInverse(LambdaInv, T, K);
      // t = lambda + p * lambda^{-1} mod L
      BigNumberSetWord(T, ScalarLam);
      BigNumberNonNegativeMod(T, T, K);
      BigNumberNonNegativeMod(LambdaInv, LambdaInv, K);
      BigNumberMul(Res, P, LambdaInv);
      BigNumberNonNegativeMod(Res, Res, K);
      BigNumberAdd(Res, Res, T);
      BigNumberNonNegativeMod(Res, Res, K);
      Result := True;
      Exit;
    end;

    {$IFDEF SEA_TRACE} _SeaT('[ElkiesTrace] L=%d eigen search start', [L]); {$ENDIF}
    // 步骤2-6：搜索特征值 lambda 使 [lambda]P = pi(P)，P 是核里的通用点。
    // 64 位平台上环 F_p[x]/(h) 的元素用字数组表示（TCnSeaFastRing），快得多；
    Found := False;
    {$IFDEF CPU64BITS}
    Ring := TCnSeaFastRing.Create(H, P);
    try
      Found := Ring.Valid and SeaElkiesEigenWords(Ring, H, A, B, P, L, Lambda);
    finally
      Ring.Free;
    end;
    {$ENDIF}
    if not Found then
    begin
      // 其余平台，以及上面用不了字数组时：环元素用 TCnBigNumberPolynomial 表示
      // 步骤2：曲线多项式 Y2 = x^3 + Ax + B
      Y2 := FSeaPolynomialPool.Obtain;
      Y2.SetCoefficients([B, A, 0, 1]);

      BQ := FSeaBigNumberPool.Obtain;

      // 步骤2b：预计算 InvY2 = Y2^{-1} mod h（用于倍点）
      InvY2 := FSeaPolynomialPool.Obtain;
      BigNumberPolynomialGaloisModularInverse(InvY2, Y2, H, P);

      // 步骤3：用纯多项式计算 Frobenius 像 pi(P)
      // pi(P) 的 x 分量 = x^p mod h(x)
      // pi(P) 的 y 系数 = Y2^((p-1)/2) mod h(x)
      PiPX := FSeaPolynomialPool.Obtain;
      PiPX.SetCoefficients([0, 1]); // x
      SeaPolyPowerMod(PiPX, PiPX, P, P, H); // x^p mod h

      PiPY := FSeaPolynomialPool.Obtain;
      BigNumberCopy(BQ, P);
      BQ.SubWord(1);
      BigNumberShiftRightOne(BQ, BQ); // (p-1)/2
      SeaPolyPowerMod(PiPY, Y2, BQ, P, H); // Y2^((p-1)/2) mod h

      // 步骤4：通用点 P = (x, 1) 用多项式表示
      PX := FSeaPolynomialPool.Obtain;
      PX.SetCoefficients([0, 1]); // x
      // 将 PX 对 h(x) 取模，以得到正确的商环表示。
      // 当 deg(H) = 1（L=3）时，x 必须约简为常数。
      if H.MaxDegree <= PX.MaxDegree then
      begin
        RSX := FSeaPolynomialPool.Obtain;
        BigNumberPolynomialGaloisDiv(nil, RSX, PX, H, P);
        BigNumberPolynomialCopy(PX, RSX);
        FSeaPolynomialPool.Recycle(RSX);
        RSX := nil;
      end;
      PY := FSeaPolynomialPool.Obtain;
      PY.SetOne; // 1

      // 步骤5-6：搜索特征值 lambda 使 [lambda]P = pi(P)
      Found := False;
      Lambda := 0;

      UseBSGS := (L >= CN_SEA_ELKIES_BSGS_THRESHOLD);


      if UseBSGS then
      begin
        // ===== BSGS 搜索 =====
        // lambda = a + b*m，其中 a ∈ {1..m}，b ∈ {0..m}
        // 小步表：[1]P，[2]P，...，[m]P
        // 大步：G = pi(P) - [b*m]P，查找 G = [a]P

        M := 1;
        while M * M < ((L + 1) div 2) do
          Inc(M);

        BabyLen := M;
        SetLength(BabyX, BabyLen);
        SetLength(BabyY, BabyLen);

        // 小步0：[1]P = (x, 1)
        BabyX[0] := FSeaPolynomialPool.Obtain;
        BabyY[0] := FSeaPolynomialPool.Obtain;
        BigNumberPolynomialCopy(BabyX[0], PX);
        BigNumberPolynomialCopy(BabyY[0], PY);

        // 小步1：[2]P（[1]P 的倍点）
        if BabyLen >= 2 then
        begin
          BabyX[1] := FSeaPolynomialPool.Obtain;
          BabyY[1] := FSeaPolynomialPool.Obtain;
          SeaPolyPointAdd(BabyX[1], BabyY[1], BabyX[0], BabyY[0],
            BabyX[0], BabyY[0], Y2, InvY2, H, A, P);
        end;

        // 小步2..m-1：[a+1]P = [a]P + P
        for BabyIdx := 2 to BabyLen - 1 do
        begin
          BabyX[BabyIdx] := FSeaPolynomialPool.Obtain;
          BabyY[BabyIdx] := FSeaPolynomialPool.Obtain;
          SeaPolyPointAdd(BabyX[BabyIdx], BabyY[BabyIdx], BabyX[BabyIdx - 1], BabyY[BabyIdx - 1],
            PX, PY, Y2, InvY2, H, A, P);
        end;

        // [m]P 位于 BabyX[m-1]、BabyY[m-1] 中
        // 计算 -[m]P = (MX, -MY)
        NegMX := FSeaPolynomialPool.Obtain;
        NegMY := FSeaPolynomialPool.Obtain;
        BigNumberPolynomialCopy(NegMX, BabyX[BabyLen - 1]);
        BigNumberPolynomialCopy(NegMY, BabyY[BabyLen - 1]);
        BigNumberPolynomialGaloisNegate(NegMY, P);

        // 大步：G = pi(P)
        GX := FSeaPolynomialPool.Obtain;
        GY := FSeaPolynomialPool.Obtain;
        BigNumberPolynomialCopy(GX, PiPX);
        BigNumberPolynomialCopy(GY, PiPY);

        // lambda can be any value in [1, L-1] and is represented as b*M +/- a,
        // so the giant-step bound must cover ceil((L-1)/M), not just M+1.
        GiantMax := (L - 1 + M - 1) div M + 1;
        for GiantIdx := 0 to GiantMax do
        begin
          // 检查 G 是否为单位元（lambda = b*m）
          if GX.IsZero and GY.IsZero then
          begin
            if GiantIdx > 0 then
            begin
              Lambda := GiantIdx * M;
              Found := True;
              Break;
            end;
          end
          else
          begin
            // 在小步表中搜索 X 坐标匹配
            for BabyIdx := 0 to BabyLen - 1 do
            begin
              if BigNumberPolynomialGaloisEqual(GX, BabyX[BabyIdx], P) then
              begin
                // X 坐标匹配，检查 Y 符号
                if BigNumberPolynomialGaloisEqual(GY, BabyY[BabyIdx], P) then
                  Lambda := (BabyIdx + 1) + GiantIdx * M
                else
                begin
                  // G = -[a]P, so pi(P) = [b*M - a]P (mod L).
                  Lambda := (GiantIdx * M - (BabyIdx + 1)) mod L;
                  if Lambda < 0 then
                    Inc(Lambda, L);
                end;
                Found := True;
                Break;
              end;
            end;
            if Found then Break;
          end;

          // G = G + (-[m]P) = G - [m]P
          if GiantIdx < GiantMax then
          begin
            TSX := FSeaPolynomialPool.Obtain;
            TSY := FSeaPolynomialPool.Obtain;
            SeaPolyPointAdd(TSX, TSY, GX, GY, NegMX, NegMY, Y2, InvY2, H, A, P);
            BigNumberPolynomialCopy(GX, TSX);
            BigNumberPolynomialCopy(GY, TSY);
            FSeaPolynomialPool.Recycle(TSX);
            FSeaPolynomialPool.Recycle(TSY);
            TSX := nil;
            TSY := nil;
          end;
        end;
      end
      else
      begin
        // ===== 线性搜索（纯多项式）=====
        RSX := FSeaPolynomialPool.Obtain;
        RSY := FSeaPolynomialPool.Obtain;
        BigNumberPolynomialCopy(RSX, PX); // [1]P
        BigNumberPolynomialCopy(RSY, PY);

        TSX := FSeaPolynomialPool.Obtain;
        TSY := FSeaPolynomialPool.Obtain;

        for I := 1 to (L + 1) div 2 do
        begin
          if BigNumberPolynomialGaloisEqual(RSX, PiPX, P) then
          begin
            if BigNumberPolynomialGaloisEqual(RSY, PiPY, P) then
              Lambda := I
            else
              Lambda := L - I;
            Found := True;
            Break;
          end;

        // RS = RS + P = [I+1]P（增量加法）
          if I < (L + 1) div 2 then
          begin
            SeaPolyPointAdd(TSX, TSY, RSX, RSY, PX, PY, Y2, InvY2, H, A, P);
            BigNumberPolynomialCopy(RSX, TSX);
            BigNumberPolynomialCopy(RSY, TSY);
          end;
        end;
      end;

    end;

    if not Found then Exit;

    // 步骤 7：计算 t = lambda + p * lambda^{-1} mod L
    T := FSeaBigNumberPool.Obtain;
    LambdaInv := FSeaBigNumberPool.Obtain;
    K := FSeaBigNumberPool.Obtain;

    if Lambda = 0 then
    begin
      // t = 0 mod L
      Res.SetZero;
      Result := True;
      Exit;
    end;

    // lambda^{-1} mod L
    K.SetWord(L);
    BigNumberSetWord(T, Lambda);
    BigNumberModularInverse(LambdaInv, T, K);

    // t = lambda + p * lambda^{-1} mod L
    BigNumberSetWord(T, Lambda);
    BigNumberNonNegativeMod(T, T, K);
    BigNumberNonNegativeMod(LambdaInv, LambdaInv, K);
    BigNumberMul(Res, P, LambdaInv);
    BigNumberNonNegativeMod(Res, Res, K);
    BigNumberAdd(Res, Res, T);
    BigNumberNonNegativeMod(Res, Res, K);

    Result := True;
  finally
    FSeaBigNumberPool.Recycle(K);
    FSeaBigNumberPool.Recycle(LambdaInv);
    FSeaBigNumberPool.Recycle(T);
    FSeaPolynomialPool.Recycle(GY);
    FSeaPolynomialPool.Recycle(GX);
    FSeaPolynomialPool.Recycle(NegMY);
    FSeaPolynomialPool.Recycle(NegMX);
    // 回收小步表
    for BabyIdx := 0 to Length(BabyX) - 1 do
    begin
      if BabyX[BabyIdx] <> nil then
        FSeaPolynomialPool.Recycle(BabyX[BabyIdx]);
      if BabyY[BabyIdx] <> nil then
        FSeaPolynomialPool.Recycle(BabyY[BabyIdx]);
    end;
    SetLength(BabyX, 0);
    SetLength(BabyY, 0);
    FSeaPolynomialPool.Recycle(TSY);
    FSeaPolynomialPool.Recycle(TSX);
    FSeaPolynomialPool.Recycle(RSY);
    FSeaPolynomialPool.Recycle(RSX);
    FSeaPolynomialPool.Recycle(PY);
    FSeaPolynomialPool.Recycle(PX);
    FSeaPolynomialPool.Recycle(PiPY);
    FSeaPolynomialPool.Recycle(PiPX);
    FSeaPolynomialPool.Recycle(InvY2);
    FSeaBigNumberPool.Recycle(BQ);
    FSeaPolynomialPool.Recycle(Y2);
    FSeaPolynomialPool.Recycle(H);
  end;
end;

const
  // 判断迹是否唯一时，候选的阶去掉小素因子后剩下的部分至多这么多位才去分解它
  // （Pollard Rho 分解更长的数会很慢，这时不做判断，照旧把其余候选都验证一遍）
  CN_SEA_UNIQUE_FACTOR_BITS = 160;

function SeaAtkinPossibleTraces(Traces: TCnInt64List; L: Integer;
  A, B, P: TCnBigNumber; PhiL: TCnBigNumberBiPolynomial; J: TCnBigNumber;
  FYCache, XPowPCache: TCnBigNumberPolynomial): Boolean; forward;

// 通过检查 E/F_p 上若干个点 P 都满足 [p+1-t]P = O 来验证候选迹 t
const
  // 参与验证的仿射点个数。只用一个点时，若它的阶恰好整除错误的 |p+1-t|，
  // 错误的迹也会被放过；多取几个点可以把这种误报的概率压到可以忽略
  CN_SEA_VERIFY_POINTS = 3;

var
  SeaVTCacheValid: Boolean;
  SeaVTCacheKeyA, SeaVTCacheKeyB, SeaVTCacheKeyP: TCnBigNumber;
  SeaVTPtCount: Integer;
  // SeaVTPtTabX/Y[I] 是第 I 个点的表，第 k 项为 [2^k]P_I 的仿射坐标。
  // SeaVTPtTwoPow[I] 非零时 P_I 的阶是 2 的 SeaVTPtTwoPow[I] 次幂，反复倍点会到达
  // 无穷远点，建不了表，此时 SeaVTPtTabX/Y[I] 为 nil
  SeaVTPtTabX: array[0..CN_SEA_VERIFY_POINTS - 1] of TCnBigNumberList;
  SeaVTPtTabY: array[0..CN_SEA_VERIFY_POINTS - 1] of TCnBigNumberList;
  SeaVTPtTwoPow: array[0..CN_SEA_VERIFY_POINTS - 1] of Integer;

procedure SeaVTFreeCache;
var
  I: Integer;
begin
  for I := 0 to CN_SEA_VERIFY_POINTS - 1 do
  begin
    SeaVTPtTabX[I].Free;
    SeaVTPtTabY[I].Free;
    SeaVTPtTabX[I] := nil;
    SeaVTPtTabY[I] := nil;
    SeaVTPtTwoPow[I] := 0;
  end;
  SeaVTPtCount := 0;
  SeaVTCacheKeyA.Free;
  SeaVTCacheKeyB.Free;
  SeaVTCacheKeyP.Free;
  SeaVTCacheKeyA := nil;
  SeaVTCacheKeyB := nil;
  SeaVTCacheKeyP := nil;
  SeaVTCacheValid := False;
end;

function SeaVTFindPoint(X, Y, A, B, P: TCnBigNumber;
  var StartX: Int64): Boolean;
var
  Y2, D1, D2: TCnBigNumber;
begin
  Result := False;
  Y2 := FSeaBigNumberPool.Obtain;
  D1 := FSeaBigNumberPool.Obtain;
  D2 := FSeaBigNumberPool.Obtain;
  try
    while (StartX < 10000) and (not Result) do
    begin
      X.SetWord(StartX);
      if BigNumberCompare(X, P) >= 0 then
        Break;
      // y^2 = x^3 + Ax + B mod p
      BigNumberDirectMulMod(Y2, X, X, P);
      BigNumberDirectMulMod(Y2, Y2, X, P);
      BigNumberDirectMulMod(D1, A, X, P);
      BigNumberAddMod(Y2, Y2, D1, P);
      BigNumberAddMod(Y2, Y2, B, P);
      Inc(StartX);
      if Y2.IsZero then
        Continue;

      BigNumberCopy(D1, P);
      D1.SubWord(1);
      BigNumberShiftRightOne(D1, D1);
      BigNumberPowerMod(D2, Y2, D1, P);
      if not D2.IsOne then
        Continue;
      if BigNumberTonelliShanks(Y, Y2, P) then
        Result := True;
    end;
  finally
    FSeaBigNumberPool.Recycle(D2);
    FSeaBigNumberPool.Recycle(D1);
    FSeaBigNumberPool.Recycle(Y2);
  end;
end;

// 雅可比坐标倍点：(RX, RY, RZ) := [2](RX, RY, RZ)，Z = 0 表示无穷远点
procedure SeaVTJacobianDouble(RX, RY, RZ, A, P: TCnBigNumber);
var
  D1, D2, D3, D4, D5, D6, D7, D8, D9: TCnBigNumber;
begin
  D1 := nil; D2 := nil; D3 := nil; D4 := nil;
  D5 := nil; D6 := nil; D7 := nil; D8 := nil; D9 := nil;
  try
    D1 := FSeaBigNumberPool.Obtain;
    D2 := FSeaBigNumberPool.Obtain;
    D3 := FSeaBigNumberPool.Obtain;
    D4 := FSeaBigNumberPool.Obtain;
    D5 := FSeaBigNumberPool.Obtain;
    D6 := FSeaBigNumberPool.Obtain;
    D7 := FSeaBigNumberPool.Obtain;
    D8 := FSeaBigNumberPool.Obtain;
    D9 := FSeaBigNumberPool.Obtain;
    BigNumberDirectMulMod(D1, RX, RX, P);           // XX
    BigNumberDirectMulMod(D2, RY, RY, P);           // YY
    BigNumberDirectMulMod(D3, D2, D2, P);           // YYYY
    BigNumberDirectMulMod(D4, RZ, RZ, P);           // ZZ
    BigNumberAddMod(D5, RX, D2, P);                 // X + YY
    BigNumberDirectMulMod(D5, D5, D5, P);           // (X+YY)^2
    BigNumberSubMod(D5, D5, D1, P);                 // - XX
    BigNumberSubMod(D5, D5, D3, P);                 // - YYYY
    BigNumberAddMod(D5, D5, D5, P);                 // S
    BigNumberDirectMulMod(D6, D4, D4, P);           // Z^4
    BigNumberDirectMulMod(D6, D6, A, P);            // a*Z^4
    BigNumberMulWordNonNegativeMod(D1, D1, 3, P);   // 3*XX
    BigNumberAddMod(D6, D6, D1, P);                 // M
    BigNumberAddMod(D7, RY, RZ, P);                 // Y + Z
    BigNumberDirectMulMod(D7, D7, D7, P);           // (Y+Z)^2
    BigNumberSubMod(D7, D7, D2, P);                 // - YY
    BigNumberSubMod(D7, D7, D4, P);                 // Z3
    BigNumberDirectMulMod(D8, D6, D6, P);           // M^2
    BigNumberSubMod(D8, D8, D5, P);                 // M^2 - S
    BigNumberSubMod(D8, D8, D5, P);                 // X3
    BigNumberSubMod(D9, D5, D8, P);                 // S - X3
    BigNumberDirectMulMod(D9, D9, D6, P);           // M*(S-X3)
    BigNumberMulWordNonNegativeMod(D3, D3, 8, P);   // 8*YYYY
    BigNumberSubMod(D9, D9, D3, P);                 // Y3
    BigNumberCopy(RX, D8);
    BigNumberCopy(RY, D9);
    BigNumberCopy(RZ, D7);
  finally
    FSeaBigNumberPool.Recycle(D9);
    FSeaBigNumberPool.Recycle(D8);
    FSeaBigNumberPool.Recycle(D7);
    FSeaBigNumberPool.Recycle(D6);
    FSeaBigNumberPool.Recycle(D5);
    FSeaBigNumberPool.Recycle(D4);
    FSeaBigNumberPool.Recycle(D3);
    FSeaBigNumberPool.Recycle(D2);
    FSeaBigNumberPool.Recycle(D1);
  end;
end;

function SeaVTBuildTable(A, B, P: TCnBigNumber): Boolean;
var
  X, Y: TCnBigNumber;
  RX, RY, RZ: TCnBigNumber;
  ZInv, TX, TY: TCnBigNumber;
  I, Bits, Pt: Integer;
  StartX: Int64;
begin
  Result := False;
  SeaVTFreeCache;
  X := FSeaBigNumberPool.Obtain;
  Y := FSeaBigNumberPool.Obtain;
  RX := FSeaBigNumberPool.Obtain;
  RY := FSeaBigNumberPool.Obtain;
  RZ := FSeaBigNumberPool.Obtain;
  ZInv := FSeaBigNumberPool.Obtain;
  TX := FSeaBigNumberPool.Obtain;
  TY := FSeaBigNumberPool.Obtain;
  try
    Bits := BigNumberGetBitsCount(P);
    StartX := 0;
    Pt := 0;
    while Pt < CN_SEA_VERIFY_POINTS do
    begin
      if not SeaVTFindPoint(X, Y, A, B, P, StartX) then
        Break;
      SeaVTPtTabX[Pt] := TCnBigNumberList.Create;
      SeaVTPtTabY[Pt] := TCnBigNumberList.Create;
      BigNumberCopy(SeaVTPtTabX[Pt].Add, X);
      BigNumberCopy(SeaVTPtTabY[Pt].Add, Y);
      SeaVTPtTwoPow[Pt] := 0;
      // 雅可比坐标：R = [2^0]P = (X, Y, 1)，表第 i 项为 [2^i]P 的仿射坐标，
      // i = 0..Bits（|p+1-t| 可能比 p 多一位）
      BigNumberCopy(RX, X);
      BigNumberCopy(RY, Y);
      RZ.SetWord(1);
      for I := 0 to Bits - 1 do
      begin
        SeaVTJacobianDouble(RX, RY, RZ, A, P);
        if RZ.IsZero then
        begin
          // [2^(I+1)]P = O：P 的阶是 2 的幂 2^(I+1)（阶的奇因子不会在反复倍点中
          // 消失）。再往上的坐标没有定义，这个点建不了完整的表，但它的验证条件
          // 很简单：[N]P = O 当且仅当 2^(I+1) 整除 N。
          SeaVTPtTwoPow[Pt] := I + 1;
          Break;
        end;

        BigNumberModularInverse(ZInv, RZ, P);
        BigNumberDirectMulMod(TX, RX, ZInv, P);
        BigNumberDirectMulMod(TX, TX, ZInv, P);
        BigNumberDirectMulMod(TY, RY, ZInv, P);
        BigNumberDirectMulMod(TY, TY, ZInv, P);
        BigNumberDirectMulMod(TY, TY, ZInv, P);
        BigNumberCopy(SeaVTPtTabX[Pt].Add, TX);
        BigNumberCopy(SeaVTPtTabY[Pt].Add, TY);
      end;
      Inc(Pt);
    end;
    SeaVTPtCount := Pt;
    SeaVTCacheKeyA := TCnBigNumber.Create;
    SeaVTCacheKeyB := TCnBigNumber.Create;
    SeaVTCacheKeyP := TCnBigNumber.Create;
    BigNumberCopy(SeaVTCacheKeyA, A);
    BigNumberCopy(SeaVTCacheKeyB, B);
    BigNumberCopy(SeaVTCacheKeyP, P);
    SeaVTCacheValid := True;
    Result := SeaVTPtCount > 0;
  finally
    FSeaBigNumberPool.Recycle(TY);
    FSeaBigNumberPool.Recycle(TX);
    FSeaBigNumberPool.Recycle(ZInv);
    FSeaBigNumberPool.Recycle(RZ);
    FSeaBigNumberPool.Recycle(RY);
    FSeaBigNumberPool.Recycle(RX);
    FSeaBigNumberPool.Recycle(Y);
    FSeaBigNumberPool.Recycle(X);
  end;
end;

// 验证点表里的第 Pt 个点是否被 N 消去，即 [N]P = O。表必须已经按当前的曲线建好
function SeaVTPointAnnihilated(N: TCnBigNumber; Pt: Integer; A, P: TCnBigNumber): Boolean;
var
  RX, RY, RZ, SX, SY, SZ: TCnBigNumber;
  D1, D2, D3, D4, D5, D6, D7, D8, D9: TCnBigNumber;
  I, Bits: Integer;
begin
  Result := False;
  RX := nil; RY := nil; RZ := nil; SX := nil; SY := nil; SZ := nil;
  D1 := nil; D2 := nil; D3 := nil; D4 := nil;
  D5 := nil; D6 := nil; D7 := nil; D8 := nil; D9 := nil;

  try
    RX := FSeaBigNumberPool.Obtain;
    RY := FSeaBigNumberPool.Obtain;
    RZ := FSeaBigNumberPool.Obtain;
    SX := FSeaBigNumberPool.Obtain;
    SY := FSeaBigNumberPool.Obtain;
    SZ := FSeaBigNumberPool.Obtain;
    D1 := FSeaBigNumberPool.Obtain;
    D2 := FSeaBigNumberPool.Obtain;
    D3 := FSeaBigNumberPool.Obtain;
    D4 := FSeaBigNumberPool.Obtain;
    D5 := FSeaBigNumberPool.Obtain;
    D6 := FSeaBigNumberPool.Obtain;
    D7 := FSeaBigNumberPool.Obtain;
    D8 := FSeaBigNumberPool.Obtain;
    D9 := FSeaBigNumberPool.Obtain;

    if SeaVTPtTwoPow[Pt] > 0 then
    begin
      // 阶为 2^k 的点：[N]P = O 当且仅当 N 的低 k 位全为 0
      for I := 0 to SeaVTPtTwoPow[Pt] - 1 do
        if BigNumberIsBitSet(N, I) then
          Exit;
      Result := True;
      Exit;
    end;
    BigNumberCopy(SX, SeaVTPtTabX[Pt][0]);
    BigNumberCopy(SY, SeaVTPtTabY[Pt][0]);
    SZ.SetWord(1);

    RZ.SetZero;
    Bits := BigNumberGetBitsCount(N);
    for I := Bits - 1 downto 0 do
    begin
      if not BigNumberIsBitSet(N, I) then
        Continue;
      if RZ.IsZero then
      begin
        BigNumberCopy(RX, SeaVTPtTabX[Pt][I]);
        BigNumberCopy(RY, SeaVTPtTabY[Pt][I]);
        BigNumberCopy(RZ, SZ);
      end
      else
      begin
        BigNumberCopy(SX, SeaVTPtTabX[Pt][I]);
        BigNumberCopy(SY, SeaVTPtTabY[Pt][I]);
        SZ.SetWord(1);
        BigNumberDirectMulMod(D1, RZ, RZ, P);
        BigNumberDirectMulMod(D2, SX, D1, P);
        BigNumberSubMod(D3, D2, RX, P);            // H = U2 - X1
        BigNumberDirectMulMod(D4, RZ, D1, P);
        BigNumberDirectMulMod(D4, D4, SY, P);
        BigNumberSubMod(D5, D4, RY, P);
        BigNumberAddMod(D5, D5, D5, P);            // r = 2(S2 - Y1)
        if D3.IsZero and D5.IsZero then
        begin
          // 累加器与表项是同一个点（H = 0 且 r = 0），通用加法公式在这种情形
          // 下退化成无穷远点，必须改做倍点。小域上 R 与表项相差 P 的阶的倍数
          // 时就会出现，不处理的话错误的迹也会被判定为通过
          SeaVTJacobianDouble(RX, RY, RZ, A, P);
        end
        else
        begin
          BigNumberAddMod(D6, D3, D3, P);
          BigNumberDirectMulMod(D6, D6, D6, P);
          BigNumberDirectMulMod(D7, D6, D3, P);
          BigNumberDirectMulMod(D8, RX, D6, P);
          BigNumberDirectMulMod(D9, D5, D5, P);
          BigNumberSubMod(D9, D9, D7, P);
          BigNumberSubMod(D9, D9, D8, P);
          BigNumberSubMod(D9, D9, D8, P);
          BigNumberSubMod(D6, D8, D9, P);
          BigNumberDirectMulMod(D6, D6, D5, P);
          BigNumberDirectMulMod(D7, D7, RY, P);
          BigNumberAddMod(D7, D7, D7, P);
          BigNumberSubMod(D6, D6, D7, P);
          BigNumberAddMod(D4, RZ, SZ, P);
          BigNumberDirectMulMod(D4, D4, D4, P);
          BigNumberSubMod(D4, D4, D1, P);
          BigNumberSubMod(D4, D4, SZ, P);
          BigNumberDirectMulMod(D4, D4, D3, P);
          BigNumberCopy(RX, D9);
          BigNumberCopy(RY, D6);
          BigNumberCopy(RZ, D4);
        end;
      end;
    end;
    Result := RZ.IsZero;
  finally
    FSeaBigNumberPool.Recycle(D9);
    FSeaBigNumberPool.Recycle(D8);
    FSeaBigNumberPool.Recycle(D7);
    FSeaBigNumberPool.Recycle(D6);
    FSeaBigNumberPool.Recycle(D5);
    FSeaBigNumberPool.Recycle(D4);
    FSeaBigNumberPool.Recycle(D3);
    FSeaBigNumberPool.Recycle(D2);
    FSeaBigNumberPool.Recycle(D1);
    FSeaBigNumberPool.Recycle(SZ);
    FSeaBigNumberPool.Recycle(SY);
    FSeaBigNumberPool.Recycle(SX);
    FSeaBigNumberPool.Recycle(RZ);
    FSeaBigNumberPool.Recycle(RY);
    FSeaBigNumberPool.Recycle(RX);
  end;
end;

function SeaVerifyTrace(A, B, P, T: TCnBigNumber): Boolean;
var
  N, TT, PP: TCnBigNumber;
  Pt: Integer;
begin
  Result := False;
  N := nil; TT := nil; PP := nil;
  try
    N := FSeaBigNumberPool.Obtain;
    TT := FSeaBigNumberPool.Obtain;
    PP := FSeaBigNumberPool.Obtain;

    // 迹一定在 Hasse 区间 |t| <= 2·sqrt(p) 里。Combine 给出的候选是按放大了的上界筛选出来的，
    // 可以离区间很远，这样的候选不是迹，不必验证；验证点表也只覆盖到 p 的位数那么多位。
    // 比较 t^2 与 4p，不用开方
    BigNumberMul(TT, T, T);
    BigNumberCopy(PP, P);
    BigNumberMulWord(PP, 4);
    if BigNumberCompare(TT, PP) > 0 then
      Exit;

    // N = |p + 1 - t|
    BigNumberSub(N, P, T);
    BigNumberAddWord(N, 1);
    if N.IsNegative then
      N.Negate;

    // 用 CN_SEA_VERIFY_POINTS 个点逐个检查 [N]P = O，避免小阶点引起的误报。
    // 对 48 位素数，尝试 3 个点时误报概率小于 1/2^48，已经足够。
    {$IFDEF SEA_TRACE2} _SeaT('[DbgVT] T=%s N=%s', [T.ToDec, N.ToDec]); {$ENDIF}
    if not (SeaVTCacheValid and (SeaVTCacheKeyA <> nil) and
            (BigNumberCompare(SeaVTCacheKeyA, A) = 0) and
            (BigNumberCompare(SeaVTCacheKeyB, B) = 0) and
            (BigNumberCompare(SeaVTCacheKeyP, P) = 0)) then
      SeaVTBuildTable(A, B, P);

    // 建表失败就无法验证
    if not SeaVTCacheValid then
      Exit;
    if SeaVTPtCount = 0 then
    begin
      // 曲线上找不到仿射点，只可能是 #E = 1，此时 |p + 1 - t| 必须等于 1
      Result := N.IsOne;
      Exit;
    end;

    // 任何一个点没有被 N 消去就否定候选 t
    Result := True;
    for Pt := 0 to SeaVTPtCount - 1 do
      if not SeaVTPointAnnihilated(N, Pt, A, P) then
      begin
        Result := False;
        Break;
      end;
  finally
    FSeaBigNumberPool.Recycle(PP);
    FSeaBigNumberPool.Recycle(TT);
    FSeaBigNumberPool.Recycle(N);
  end;
end;

// 候选迹 T 通过了点验证之后，判断还能不能有另一个迹也通过全部验证点的验证。
// 两个不同的迹 T、T' 被同一个点 P 消去时 ord(P) 整除 T - T'，而 |T - T'| 不超过
// 4(√p+1)。把验证点表里各个点的阶的最小公倍数 L 算出来：L 比这个数大时，非零的 T - T'
// 不可能是 L 的倍数，迹就是唯一的。
// 验证点的阶整除候选的阶 N = |p+1-T|。N 先除掉 2^16 以内的素因子，剩下的部分是素数
// 就直接用，是合数就分解开（位数太多时分解太慢，这时不做判断）。有了 N 的素因子，
// 逐个因子从 N 里往下降，降到点不再被消去为止，剩下的就是点的阶。
// L 不够大、分解不了时返回 False，调用的一方照旧把其余候选都验证一遍。
// 验证点表必须已经按当前的曲线建好。
function SeaTraceUnique(A, B, P, T: TCnBigNumber): Boolean;
var
  N, Limit, Tmp, Quo, Rem, Ord, Lcm, Full: TCnBigNumber;
  Small: array of Int64;
  Factors: TCnBigNumberList;
  I, Pt, Cnt: Integer;
  Q: TCnBigNumber;
  L: Int64;
begin
  Result := False;
  if not (SeaVTCacheValid and (SeaVTCacheKeyA <> nil) and
          (BigNumberCompare(SeaVTCacheKeyA, A) = 0) and
          (BigNumberCompare(SeaVTCacheKeyB, B) = 0) and
          (BigNumberCompare(SeaVTCacheKeyP, P) = 0)) then
    Exit;
  N := nil; Limit := nil; Tmp := nil; Quo := nil; Rem := nil;
  Ord := nil; Lcm := nil; Full := nil;
  Factors := nil;
  SetLength(Small, 0);
  try
    N := FSeaBigNumberPool.Obtain;
    Limit := FSeaBigNumberPool.Obtain;
    Tmp := FSeaBigNumberPool.Obtain;
    Quo := FSeaBigNumberPool.Obtain;
    Rem := FSeaBigNumberPool.Obtain;
    Ord := FSeaBigNumberPool.Obtain;
    Lcm := FSeaBigNumberPool.Obtain;
    Full := FSeaBigNumberPool.Obtain;

    // N = |p + 1 - t|，Limit = 4(√p+1)
    BigNumberSub(N, P, T);
    BigNumberAddWord(N, 1);
    if N.IsNegative then
      N.Negate;
    if N.IsZero then
      Exit;
    if not BigNumberSqrt(Limit, P) then
      Exit;
    BigNumberAddWord(Limit, 1);
    BigNumberMulWord(Limit, 4);
    if BigNumberCompare(N, Limit) <= 0 then
      Exit;
    BigNumberCopy(Full, N);

    // 除掉 2^16 以内的素因子，除掉的记在 Small 里
    for I := Low(CN_PRIME_NUMBERS_SQRT_UINT32) to High(CN_PRIME_NUMBERS_SQRT_UINT32) do
    begin
      L := CN_PRIME_NUMBERS_SQRT_UINT32[I];
      // N < L^2 时剩下的 N 只能是 1 或者素数，不用再试
      BigNumberSetWord(Tmp, Cardinal(L));
      BigNumberMul(Tmp, Tmp, Tmp);
      if BigNumberCompare(N, Tmp) < 0 then
        Break;
      if BigNumberModWord(N, L) <> 0 then
        Continue;
      Cnt := Length(Small);
      SetLength(Small, Cnt + 1);
      Small[Cnt] := L;
      while BigNumberModWord(N, L) = 0 do
        BigNumberDivWord(N, L);
    end;

    // 剩下的部分的素因子
    Factors := TCnBigNumberList.Create;
    if N.IsOne then
      // 已经除尽了
    else if BigNumberIsProbablyPrime(N) then
      Factors.Add(BigNumberDuplicate(N))
    else if BigNumberGetBitsCount(N) <= CN_SEA_UNIQUE_FACTOR_BITS then
      BigNumberFindFactors(N, Factors)
    else
      Exit;                         // 剩下的是很长的合数，不分解

    // 各个验证点的阶，以及它们的最小公倍数
    BigNumberSetWord(Lcm, 1);
    for Pt := 0 to SeaVTPtCount - 1 do
    begin
      BigNumberCopy(Ord, Full);
      // 2^16 以内的素因子（Small 里每个素数只出现一次）
      for I := 0 to Length(Small) - 1 do
      begin
        L := Small[I];
        // 还能除、并且除下来还是 O，就再除一次
        while BigNumberModWord(Ord, L) = 0 do
        begin
          BigNumberCopy(Quo, Ord);
          BigNumberDivWord(Quo, L);
          if not SeaVTPointAnnihilated(Quo, Pt, A, P) then
            Break;
          BigNumberCopy(Ord, Quo);
        end;
      end;
      // 大素因子（Factors 里同一个素数的各次幂是重复出现的，逐个试就是了）
      for I := 0 to Factors.Count - 1 do
      begin
        Q := Factors[I];
        BigNumberMod(Rem, Ord, Q);
        while Rem.IsZero do
        begin
          BigNumberDiv(Quo, Rem, Ord, Q);         // 参数依次是商、余数、被除数、除数
          if not SeaVTPointAnnihilated(Quo, Pt, A, P) then
            Break;
          BigNumberCopy(Ord, Quo);
          BigNumberMod(Rem, Ord, Q);
        end;
      end;
      // 把这个点的阶并入最小公倍数（这些函数不允许结果与参数是同一个对象）
      BigNumberLcm(Tmp, Lcm, Ord);
      BigNumberCopy(Lcm, Tmp);
    end;
    Result := BigNumberCompare(Lcm, Limit) > 0;
  finally
    Factors.Free;
    FSeaBigNumberPool.Recycle(Full);
    FSeaBigNumberPool.Recycle(Lcm);
    FSeaBigNumberPool.Recycle(Ord);
    FSeaBigNumberPool.Recycle(Rem);
    FSeaBigNumberPool.Recycle(Quo);
    FSeaBigNumberPool.Recycle(Tmp);
    FSeaBigNumberPool.Recycle(Limit);
    FSeaBigNumberPool.Recycle(N);
  end;
end;
// CnSeaPointCount 的一次完整计算。Ambiguous 返回是否出现了几个不同的迹都能通过
// 点验证的情形（此时返回 False），调用者可以多收集一些素数后重新调用。
function SeaPointCountOnce(Res, A, B, P: TCnBigNumber; ModPolys: TObjectList;
  ExtraSafety: Integer; var Ambiguous: Boolean): Boolean;
var
  Pa, Ta: TCnInt64List;
  QMax, QMul, BQ, M_E, Tmp, T, QTmp: TCnBigNumber;
  ElkStopBound, ElkModProd, QBase: TCnBigNumber;
  JVal: TCnBigNumber;
  I, J, ModPolyIdx, RequiredModPolyCount, SafetyBits, ExtraBits, PolyCount, N: Integer;
  L: Int64;
  LVal, TMod: Int64;
  Found, NeedHasseAdjust, UseElkiesModulus, SpecialJ, VerifyFound, EarlyStopped: Boolean;
  EarlyCombined, InfoUpdated: Boolean;
  AtkinRatioEst, EarlyEstLog2: Double;
  DPs: TObjectList;
  Y2, P1, P2, G: TCnBigNumberPolynomial;
  FYCache, XPowPCache: TCnBigNumberPolynomial;
  XPowPValid: Boolean;
  TraceRes, JPrime: TCnBigNumber;
  PrimeType: TCnSeaPrimeType;
  ElkiesOk: Boolean;
  AtkinInfos: TObjectList;
  ElkiesTraces, ElkiesModuli: TCnInt64List;
  AtkinTraces: TCnInt64List;
  Info: TCnSeaAtkinInfo;
begin
  Result := False;
  Ambiguous := False;
  if (Res = nil) or (A = nil) or (B = nil) or (P = nil) then Exit;
  if P.IsZero or P.IsNegative then Exit;

{$IFDEF SEA_TRACE}
  _SeaT0 := Now;  // 每次 SEA 运行都重置跟踪计时器
{$ENDIF}
  Pa := nil;
  Ta := nil;
  DPs := nil;
  QMax := nil;
  QMul := nil;
  BQ := nil;
  M_E := nil;
  Tmp := nil;
  T := nil;
  QTmp := nil;
  ElkStopBound := nil;
  ElkModProd := nil;
  QBase := nil;
  Y2 := nil;
  P1 := nil;
  P2 := nil;
  G := nil;
  FYCache := nil;
  XPowPCache := nil;
  XPowPValid := False;
  TraceRes := nil;
  JVal := nil;
  JPrime := nil;

  NeedHasseAdjust := False;
  UseElkiesModulus := False;
  EarlyStopped := False;
  EarlyCombined := False;

  AtkinInfos := nil;
  ElkiesTraces := nil;
  ElkiesModuli := nil;
  AtkinTraces := nil;

  try
    Pa := TCnInt64List.Create;
    Ta := TCnInt64List.Create;

    QMax := FSeaBigNumberPool.Obtain;
    QMul := FSeaBigNumberPool.Obtain;
    BQ := FSeaBigNumberPool.Obtain;
    M_E := FSeaBigNumberPool.Obtain;
    ElkStopBound := FSeaBigNumberPool.Obtain;
    ElkModProd := FSeaBigNumberPool.Obtain;
    QBase := FSeaBigNumberPool.Obtain;
    Tmp := FSeaBigNumberPool.Obtain;
    T := FSeaBigNumberPool.Obtain;
    QTmp := FSeaBigNumberPool.Obtain;
    TraceRes := FSeaBigNumberPool.Obtain;
    AtkinInfos := TObjectList.Create(True);
    ElkiesTraces := TCnInt64List.Create;
    ElkiesModuli := TCnInt64List.Create;
    AtkinTraces := TCnInt64List.Create;

    // 输入检查：p 必须是素数，曲线必须非奇异（4A^3 + 27B^2 ≠ 0）。
    // 否则后面的计算没有意义，以前会给出错误的结果或抛出底层的异常。
    if not BigNumberIsProbablyPrime(P) then Exit;
    BigNumberDirectMulMod(Tmp, A, A, P);
    BigNumberDirectMulMod(Tmp, Tmp, A, P);
    BigNumberMulWordNonNegativeMod(Tmp, Tmp, 4, P);
    BigNumberDirectMulMod(T, B, B, P);
    BigNumberMulWordNonNegativeMod(T, T, 27, P);
    BigNumberAddMod(Tmp, Tmp, T, P);
    if Tmp.IsZero then Exit;

    // p 小于 64 时直接枚举 F_p 上的点。这样的域上 Hasse 区间内可能另有一个 t'
    // 使 p + 1 - t' 恰好是 #E 的倍数，[p + 1 - t']P = O 对每个点都成立，
    // 点验证区分不出 t 与 t'，而收集到的素数也不足以用中国剩余定理定出 t。
    // （p ≥ 41 时 2*#E > p + 1 + 2*sqrt(p)，这种情形不会再出现。）
    if BigNumberGetBitsCount(P) < 7 then
    begin
      BigNumberSetWord(QMax, 1);                        // 无穷远点
      N := BigNumberGetLow32(P);
      for I := 0 to N - 1 do
      begin
        // x^3 + A*x + B 是剩余时对应两个点，为零时对应一个点
        BigNumberSetWord(T, I);
        BigNumberDirectMulMod(BQ, T, T, P);
        BigNumberDirectMulMod(BQ, BQ, T, P);
        BigNumberDirectMulMod(QMul, A, T, P);
        BigNumberAddMod(BQ, BQ, QMul, P);
        BigNumberAddMod(BQ, BQ, B, P);
        case BigNumberJacobiSymbol(BQ, P) of
          1: BigNumberAddWord(QMax, 2);
          0: BigNumberAddWord(QMax, 1);
        end;
      end;
      BigNumberCopy(Res, QMax);
      Result := True;
      Exit;
    end;

    // 处理 L = 2 的特殊情形：检查 gcd(x^p - x, x^3+Ax+B)
    JVal := FSeaBigNumberPool.Obtain;
    if not CnSeaJInvariant(JVal, A, B, P) then
    begin
      FSeaBigNumberPool.Recycle(JVal);
      JVal := nil;
    end;

    JPrime := FSeaBigNumberPool.Obtain;
    JPrime.SetZero;

    // j = 0 或 1728 的曲线带有 ±1 之外的自同构，其扭曲不止一条（四条或六条）。
    // Phi_L(j, Y) 在 F_p 中的根以及它的分裂型可能对应 E 的某条扭曲而不是 E
    // 本身，这时不能单凭 Phi_L 判断 L 对 E 是 Elkies 还是 Atkin 素数，候选集
    // 也不能按 Phi_L 的分裂型来算。
    SpecialJ := False;
    if JVal <> nil then
    begin
      SpecialJ := JVal.IsZero;
      if not SpecialJ then
      begin
        Tmp.SetWord(1728);
        BigNumberNonNegativeMod(Tmp, Tmp, P);
        SpecialJ := BigNumberCompare(JVal, Tmp) = 0;
      end;
    end;

    // 计算所需素数列表：乘积 > 4 * sqrt(p) * 2^SafetyBits
    // SafetyBits 随 p 的位数动态增长，确保 Atkin 过滤足够强
    if not BigNumberSqrt(QMax, P) then Exit;
    BigNumberAddWord(QMax, 1);
    BigNumberMulWord(QMax, 4);
    // 早停阈值：4*(sqrt(p)+1) = 2*QMax，与 CnSeaCombineElkiesAtkin 中
    // M_E > 2*QMax 时迹唯一确定的判定保持一致。
    BigNumberCopy(ElkStopBound, QMax);
    SafetyBits := CnSeaSafetyBits(BigNumberGetBitsCount(P)) + ExtraSafety;
    for J := 1 to SafetyBits do
      BigNumberShiftLeftOne(QMax, QMax);
    BigNumberCopy(QBase, QMax);
    // 112 位以内、j 不是 0 或 1728、调用者又给了足够多的模多项式时，再提高阈值，
    // 合并阶段要逐个做点验证的候选能少好几个数量级。j 为 0 或 1728 的曲线求核多项式
    // 要生成除法多项式并在 F_p[x]/(ψL) 里求 x^p，代价随 L 四次方增长，不这样做
    ExtraBits := 0;
    if (not SpecialJ) and (BigNumberGetBitsCount(P) <= 112) and (ModPolys <> nil) then
      ExtraBits := CN_SEA_EXTRA_SAFETY_BITS;
    for J := 1 to ExtraBits do
      BigNumberShiftLeftOne(QMax, QMax);
    QMul.SetOne;
    I := Low(CN_PRIME_NUMBERS_SQRT_UINT32);
    PolyCount := 0;

    while (BigNumberCompare(QMul, QMax) <= 0) and (I <= High(CN_PRIME_NUMBERS_SQRT_UINT32)) do
    begin
      L := CN_PRIME_NUMBERS_SQRT_UINT32[I];
      // 保护：在可用最大模多项式 L 处停止，避免耗时的即时生成
      if L > CN_SEA_MAX_MODPOLY_L then Break;
      // 原本的阈值已经达到、调用者给的模多项式也用完了：再往后的素数只是为了
      // 追加的阈值才要的，不要了。原本的阈值还没达到时照常收集，模多项式不够的话
      // 下面照样报错
      if (L >= 3) and (ModPolys <> nil) and (PolyCount >= ModPolys.Count) and
         (BigNumberCompare(QMul, QBase) > 0) then Break;
      // 跳过 L = P 的情况
      BigNumberSetWord(BQ, L);
      if BigNumberCompare(BQ, P) <> 0 then
      begin
        BigNumberMulWord(QMul, L);
        Pa.Add(L);
        Ta.Add(0);
        if L >= 3 then
          Inc(PolyCount);
      end;
      Inc(I);
    end;

    // 注意：如果在达到阈值前触发 L > CN_SEA_MAX_MODPOLY_L 的保护，
    // 则已使用可用的模多项式。
    if Pa.Count = 0 then
      raise ECnEccException.Create('No Primes Available for SEA.');

    // 验证外部 ModPolys：必须对 Pa 中每个素数 L >= 3 各有一个条目
    if ModPolys <> nil then
    begin
      RequiredModPolyCount := 0;
      for I := 0 to Pa.Count - 1 do
        if Pa[I] >= 3 then
          Inc(RequiredModPolyCount);
      if ModPolys.Count < RequiredModPolyCount then
        raise ECnEccException.CreateFmt(
          'ModPolys has %d Entries but SEA Needs %d (Primes 3..%d for this p). ' +
          'Use CnSeaMaxRequiredPrimeL to Determine the Required L in Advance.',
          [ModPolys.Count, RequiredModPolyCount, Pa[Pa.Count - 1]]);
    end;
    // 准备 Y2 = x^3 + Ax + B
    Y2 := FSeaPolynomialPool.Obtain;
    P1 := FSeaPolynomialPool.Obtain;
    P2 := FSeaPolynomialPool.Obtain;
    G := FSeaPolynomialPool.Obtain;
    // 判定素数类型时算出的 ΦL(j, Y) 与 Y^p mod ΦL(j, Y)，Atkin 素数接着用
    FYCache := FSeaPolynomialPool.Obtain;
    XPowPCache := FSeaPolynomialPool.Obtain;
    Y2.SetCoefficients([B, A, 0, 1]);

    // 处理 L = 2 的特殊情形：检查 gcd(x^p - x, x^3+Ax+B)
    // Phi_L(j, Y) 在 F_p 中的根以及它的分裂型可能对应 E 的某条扭曲而不是 E
    // 本身，这时不能单凭 Phi_L 判断 L 对 E 是 Elkies 还是 Atkin 素数，候选集
    // 也不能按 Phi_L 的分裂型来算。
    if Pa.Count > 0 then
    begin
      L := Pa[0];
      if L = 2 then
      begin
        {$IFDEF SEA_TRACE} _SeaT('[SEA] L=2 x^p mod Y2 start (deg 3, %d-bit p)', [BigNumberGetBitsCount(P)]); {$ENDIF}
        P1.SetCoefficients([0, 1]); // x
        SeaPolyPowerMod(P1, P1, P, P, Y2); // x^p mod Y2
        P2.SetCoefficients([0, 1]); // x
        BigNumberPolynomialGaloisSub(P1, P1, P2, P); // x^p - x
        BigNumberPolynomialGaloisGreatestCommonDivisor(G, P1, Y2, P);
        if G.IsOne then
          Ta[0] := 1
        else
          Ta[0] := 0;
        ElkiesTraces.Add(Ta[0]);
        ElkiesModuli.Add(2);
        {$IFDEF SEA_TRACE} _SeaT('[SEA] L=2 done t=%d', [Ta[0]]); {$ENDIF}
      end;
    end;

    // 除法多项式只用于 j = 0、1728 的曲线以及同源级数法失败时的回退。生成到最大素数阶
    // 的代价随 L 四次方增长，256 位时要三分钟以上，所以等到确实需要时再生成
    if SpecialJ and (Pa.Count > 0) then
      SeaEnsureDivisionPolynomials(DPs, A, B, P, Pa[Pa.Count - 1]);

    // 初始化已收集的 Elkies 模数乘积（包含 L=2 时已加入的模数）
    ElkModProd.SetOne;
    for J := 0 to ElkiesModuli.Count - 1 do
    begin
      BigNumberSetInt64(Tmp, ElkiesModuli[J]);
      BigNumberMul(ElkModProd, ElkModProd, Tmp);
    end;

    // 对每个素数 L >= 3 计算迹
    ModPolyIdx := 0;
    for I := 0 to Pa.Count - 1 do
    begin
      L := Pa[I];
      if L = 2 then Continue; // 已处理

      InfoUpdated := False;
      {$IFDEF SEA_TRACE} _SeaT('[SEA] L=%d start', [L]); {$ENDIF}

      // 检查是 Elkies 还是 Atkin，是 Elkies 素数时顺便取一个根 j'
      JPrime.SetZero;
      if (ModPolys <> nil) and (ModPolyIdx < ModPolys.Count) then
        PrimeType := SeaCheckPrimeType(L, A, B, P, JPrime, TCnBigNumberBiPolynomial(ModPolys[ModPolyIdx]), JVal,
          FYCache, XPowPCache, XPowPValid)
      else
        PrimeType := SeaCheckPrimeType(L, A, B, P, JPrime, nil, JVal, FYCache, XPowPCache, XPowPValid);
      Inc(ModPolyIdx);

      {$IFDEF SEA_TRACE} _SeaT('[SEA] L=%d type=%d ElmAtk', [L, Ord(PrimeType)]); {$ENDIF}

      if PrimeType = sptElkies then
      begin
        {$IFDEF SEA_TRACE} _SeaT('[SEA] L=%d ElkiesTrace start', [L]); {$ENDIF}
        // 尝试 Elkies 方法。模多项式已知、j 不是 0 或 1728 时先用同源级数法求核多项式，
        // 不行再生成除法多项式，走分解 ψL 的路子
        ElkiesOk := False;
        if (ModPolys <> nil) and (not SpecialJ) then
        begin
          ElkiesOk := CnSeaElkiesTrace(TraceRes, L, A, B, P, nil, JVal, JPrime,
            TCnBigNumberBiPolynomial(ModPolys[ModPolyIdx - 1]));
        end;
        if not ElkiesOk then
        begin
          SeaEnsureDivisionPolynomials(DPs, A, B, P, Pa[Pa.Count - 1]);
          ElkiesOk := CnSeaElkiesTrace(TraceRes, L, A, B, P, DPs);
        end;
        if ElkiesOk then
        begin
          Ta[I] := TraceRes.GetInt64;
          ElkiesTraces.Add(Ta[I]);
          ElkiesModuli.Add(L);
          InfoUpdated := True;
          {$IFDEF SEA_TRACE} _SeaT('[SEA] L=%d Elkies OK t=%d', [L, Ta[I]]); {$ENDIF}
          // 实时累计 Elkies 模数乘积；一旦超过 Hasse 区间长度 2*QMax，
          // 迹已被唯一确定，无需再处理后续素数。
          BigNumberSetInt64(Tmp, L);
          BigNumberMul(ElkModProd, ElkModProd, Tmp);
          if BigNumberCompare(ElkModProd, ElkStopBound) > 0 then
          begin
            EarlyStopped := True;
            {$IFDEF SEA_TRACE} _SeaT('[SEA] Early stop after L=%d: Elkies product > 2*QMax', [L]); {$ENDIF}
            Break;
          end;
        end
        else
        begin
          // Elkies eigen search failure does NOT prove that L is an Atkin prime.
          // On a true Elkies prime t^2 - 4p is a quadratic residue, so the generic
          // Atkin filter would exclude the real trace. Skip this modulus instead.
          {$IFDEF SEA_TRACE} _SeaT('[SEA] L=%d Elkies FAIL -> skip', [L]); {$ENDIF}
          Ta[I] := -1;
        end;
      end
      else if PrimeType = sptAtkin then
      begin
        {$IFDEF SEA_TRACE} _SeaT('[SEA] L=%d AtkinPossibleTraces start', [L]); {$ENDIF}
        AtkinTraces.Clear;
        if SpecialJ then
          // j = 0 或 1728：Phi_L(j, Y) 的分裂型对应的是 E 的某条扭曲，
          // 按分裂型得到的候选集不一定包含 E 本身的迹，改用通用的候选集
          ElkiesOk := CnSeaAtkinGenericTraces(AtkinTraces, L, P, False)
        else if (ModPolys <> nil) and (ModPolyIdx - 1 < ModPolys.Count) then
        begin
          if XPowPValid then
            ElkiesOk := SeaAtkinPossibleTraces(AtkinTraces, L, A, B, P,
              TCnBigNumberBiPolynomial(ModPolys[ModPolyIdx - 1]), JVal, FYCache, XPowPCache)
          else
            ElkiesOk := CnSeaAtkinPossibleTraces(AtkinTraces, L, A, B, P,
              TCnBigNumberBiPolynomial(ModPolys[ModPolyIdx - 1]), JVal);
        end
        else
          ElkiesOk := CnSeaAtkinPossibleTraces(AtkinTraces, L, A, B, P, nil, JVal);
        if ElkiesOk then
        begin
          Info := TCnSeaAtkinInfo.Create;
          Info.L := L;
          Info.R := 0;
          Info.PossibleTraces.AddList(AtkinTraces);
          AtkinInfos.Add(Info);
          Ta[I] := -1;
          InfoUpdated := True;
          {$IFDEF SEA_TRACE} _SeaT('[SEA] L=%d Atkin OK %d cand', [L, AtkinTraces.Count]); {$ENDIF}
        end
        else
        begin
          Ta[I] := -1;
          {$IFDEF SEA_TRACE} _SeaT('[SEA] L=%d Atkin FAILED', [L]); {$ENDIF}
        end;
      end
      else
      begin
        Ta[I] := -1;
      end;

      // 路径 B：按当前信息量估算剩余候选数，达到 2^8 以内时提前 Combine。
      // 仅在本次素数处理成功收集了新信息后才尝试，避免重复无效调用。
      if InfoUpdated and (ElkiesTraces.Count > 0) and (AtkinInfos.Count > 0) then
      begin
        AtkinRatioEst := 1.0;
        for J := 0 to AtkinInfos.Count - 1 do
          AtkinRatioEst := AtkinRatioEst *
            (TCnSeaAtkinInfo(AtkinInfos[J]).PossibleTraces.Count /
             TCnSeaAtkinInfo(AtkinInfos[J]).L);
        if AtkinRatioEst > 0 then
        begin
          // 估算 Hasse 区间内候选数 ≈ (2*QMax / M_E) * Atkin 过滤比例；
          // 用位长近似 log2(2*QMax / M_E)，避免大数与浮点互转。
          EarlyEstLog2 :=
            (BigNumberGetBitsCount(ElkStopBound) - BigNumberGetBitsCount(ElkModProd)) +
            Ln(AtkinRatioEst) / Ln(2.0);
          if EarlyEstLog2 <= CN_SEA_EARLY_COMBINE_LOG2 then
          begin
            {$IFDEF SEA_TRACE} _SeaT('[SEA] Early combine try after L=%d: %d Elk %d Atk, est log2=%.1f', [L, ElkiesTraces.Count, AtkinInfos.Count, EarlyEstLog2]); {$ENDIF}
            if CnSeaCombineElkiesAtkin(Res, ElkiesTraces, ElkiesModuli, AtkinInfos, A, B, P) then
            begin
              EarlyCombined := True;
              {$IFDEF SEA_TRACE} _SeaT('[SEA] Early combine OK after L=%d -> stop prime loop', [L]); {$ENDIF}
              Break;
            end
            else
            begin
              {$IFDEF SEA_TRACE} _SeaT('[SEA] Early combine FAIL after L=%d -> continue', [L]); {$ENDIF}
            end;
          end;
        end;
      end;
    end;

    if not EarlyCombined then
    begin
      // 中国剩余定理合并结果
      {$IFDEF SEA_TRACE} _SeaT('[SEA] Combine: %d Elk %d Atk', [ElkiesTraces.Count, AtkinInfos.Count]); {$ENDIF}
      if AtkinInfos.Count > 0 then
      begin
        {$IFDEF SEA_TRACE} _SeaT('[SEA] -> CnSeaCombineElkiesAtkin start', []); {$ENDIF}
        if not CnSeaCombineElkiesAtkin(Res, ElkiesTraces, ElkiesModuli, AtkinInfos, A, B, P) then
        begin
          {$IFDEF SEA_TRACE} _SeaT('[SEA] -> Combine FAIL, trying brute-force fallback', []); {$ENDIF}
          // 暴力回退：在 Hasse 范围内搜索 t = T_E + k*M_E，
          // 同时进行 Atkin 过滤和点验证
          BigNumberChineseRemainderTheorem(TraceRes, ElkiesTraces, ElkiesModuli);
          M_E.SetOne;
          for J := 0 to ElkiesModuli.Count - 1 do
          begin
            BQ.SetInt64(ElkiesModuli[J]);
            BigNumberMul(M_E, M_E, BQ);
          end;
          BigNumberSqrt(QMax, P);
          QMax.AddWord(1);
          BigNumberMulWord(QMax, 2); // 2*sqrt(p) + 2
          // N = floor(2*QMax / M_E) + 1
          BigNumberAdd(QMul, QMax, QMax);
          BigNumberDiv(QMul, nil, QMul, M_E);
          // N = floor(2*QMax / M_E)：实际所需的搜索范围
          // （修正阈值后的 BSGS 应能处理大多数情况；
          //   暴力搜索是覆盖完整 Hasse 范围的最后回退手段）
          N := Integer(BigNumberGetInt64(QMul));
          if N > 100000000 then N := 100000000; // 1 亿次安全上限
          {$IFDEF SEA_TRACE} _SeaT('[SEA] -> Brute-force N=%d', [N]); {$ENDIF}
          VerifyFound := False;
          Ambiguous := False;
          for J := -N to N do
          begin
            BigNumberSetInt64(Tmp, J);
            BigNumberMul(Tmp, Tmp, M_E);
            BigNumberAdd(T, TraceRes, Tmp);
            // 检查 Hasse 界
            BigNumberCopy(QTmp, T);
            if QTmp.IsNegative then QTmp.Negate;
            if BigNumberCompare(QTmp, QMax) > 0 then Continue;
            // 检查 Atkin 约束
            Found := True;
            for I := 0 to AtkinInfos.Count - 1 do
            begin
              LVal := TCnSeaAtkinInfo(AtkinInfos[I]).L;
              TMod := BigNumberModWord(T, LVal);
              if T.IsNegative then
                TMod := (LVal - TMod) mod LVal;
              if TCnSeaAtkinInfo(AtkinInfos[I]).PossibleTraces.IndexOf(TMod) < 0 then
              begin
                Found := False;
                Break;
              end;
            end;
            if Found then
            begin
              // 不在第一个通过的候选处停下：曲线上所有点的阶都很小时，错误的迹
              // 也可能通过点验证，必须把通过验证的候选全部找出来
              if SeaVerifyTrace(A, B, P, T) then
              begin
                if not VerifyFound then
                begin
                  BigNumberCopy(Res, T);
                  VerifyFound := True;
                  {$IFDEF SEA_TRACE} _SeaT('[SEA] -> Brute-force found t at k=%d', [J]); {$ENDIF}
                  // 能证明没有第二个迹也通过验证时就不用再往下找了
                  if SeaTraceUnique(A, B, P, T) then
                    Break;
                end
                else if BigNumberCompare(Res, T) <> 0 then
                begin
                  Ambiguous := True;
                  Break;
                end;
              end;
              Found := False;
            end;
          end;
          if Ambiguous then
          begin
            {$IFDEF SEA_TRACE}
            _SeaT('[SEA] -> ambiguous: both %s and %s pass verification', [Res.ToDec, T.ToDec]);
            {$ENDIF}
            Res.SetZero;
            Exit;
          end;
          if not VerifyFound then
          begin
            {$IFDEF SEA_TRACE} _SeaT('[SEA] -> Brute-force also failed, using Elkies-only CRT', []); {$ENDIF}
            {$IFDEF SEA_TRACE}
            for I := 0 to ElkiesTraces.Count - 1 do
              _SeaT('[SEA] Elkies L=%d t=%d', [ElkiesModuli[I], ElkiesTraces[I]]);
            for I := 0 to AtkinInfos.Count - 1 do
            begin
              Info := TCnSeaAtkinInfo(AtkinInfos[I]);
              _SeaT('[SEA] Atkin L=%d R=%d cand=%d', [Info.L, Info.R, Info.PossibleTraces.Count]);
            end;
            {$ENDIF}
            BigNumberChineseRemainderTheorem(Res, ElkiesTraces, ElkiesModuli);
            NeedHasseAdjust := True;
            UseElkiesModulus := True;
          end;
        end;
      end
      else
      begin
        if EarlyStopped then
        begin
          // 没有 Atkin 信息时，早停后未处理的 Pa/Ta 条目不能参与 CRT；
          // 改用已收集的 Elkies 模数，其结果已满足 M_E > 2*QMax。
          BigNumberChineseRemainderTheorem(Res, ElkiesTraces, ElkiesModuli);
          NeedHasseAdjust := True;
          UseElkiesModulus := True;
        end
        else
        begin
          BigNumberChineseRemainderTheorem(Res, Ta, Pa);
          NeedHasseAdjust := True;
          UseElkiesModulus := False;
        end;
      end;

      if NeedHasseAdjust then
      begin
        BigNumberSqrt(QMax, P);
        QMax.AddWord(1);
        QMax.ShiftLeftOne; // 2*sqrt(p) + 1（上界）

        // 计算 CRT 使用的模数乘积
        QMul.SetOne;
        if UseElkiesModulus then
        begin
          // 仅 Elkies 的 CRT 回退：只使用 Elkies 模数乘积
          for J := 0 to ElkiesModuli.Count - 1 do
          begin
            BQ.SetInt64(ElkiesModuli[J]);
            BigNumberMul(QMul, QMul, BQ);
          end;
        end
        else
        begin
          // 完整 CRT：使用所有素数的乘积
          for J := 0 to Pa.Count - 1 do
          begin
            BQ.SetInt64(Pa[J]);
            BigNumberMul(QMul, QMul, BQ);
          end;
        end;

        if UseElkiesModulus then
        begin
          // 仅 Elkies 的 CRT：M_E 可能小于 4*sqrt(p)，尝试两个候选值
          // CRT 结果 Res 位于 [0, M_E) 内，可能的 t 为 Res 或 Res - M_E
          VerifyFound := False;
          Ambiguous := False;
          // 候选 1：t = Res（如果位于 Hasse 界内）
          if BigNumberCompare(Res, QMax) <= 0 then
          begin
            if SeaVerifyTrace(A, B, P, Res) then
              VerifyFound := True;
          end;
          // 候选 2：t = Res - QMul。两个候选都要检查，都通过时无法区分。
          BigNumberSub(Tmp, Res, QMul);
          BigNumberCopy(QTmp, Tmp);
          if QTmp.IsNegative then QTmp.Negate;
          if (BigNumberCompare(QTmp, QMax) <= 0) and SeaVerifyTrace(A, B, P, Tmp) then
          begin
            if VerifyFound then
              Ambiguous := True
            else
            begin
              BigNumberCopy(Res, Tmp);
              VerifyFound := True;
            end;
          end;
          if Ambiguous then
          begin
            {$IFDEF SEA_TRACE}
            _SeaT('[SEA] -> ambiguous: both %s and %s pass verification', [Res.ToDec, Tmp.ToDec]);
            {$ENDIF}
            Res.SetZero;
            Exit;
          end;
          if not VerifyFound then
          begin
            // 后面的最终验证会拒绝这个结果并返回 False
            {$IFDEF SEA_TRACE} _SeaT('[SEA] -> Elkies-only CRT verification FAILED', []); {$ENDIF}
          end;
        end
        else
        begin
          // 完整 CRT：QMul > 4*sqrt(p)，一次调整即可
          if BigNumberUnsignedCompare(Res, QMax) >= 0 then
          begin
            if Res.IsNegative then
              BigNumberAdd(Res, Res, QMul)
            else
              BigNumberSub(Res, Res, QMul);
          end;
        end;
      end;
    end; // if not EarlyCombined

    // 最终把关：不论前面走的是哪条路径（完整 CRT、Atkin 合并、暴力回退还是
    // 仅 Elkies 的 CRT），返回之前都要求迹 t 通过 [p + 1 - t]P = O 的点验证。
    // 验证不过就返回 False，不把未经验证的阶当成结果交给调用者。
    BigNumberCopy(TraceRes, Res);
    if not SeaVerifyTrace(A, B, P, TraceRes) then
    begin
      {$IFDEF SEA_TRACE} _SeaT('[SEA] Final verification FAILED for t=%s, giving up', [TraceRes.ToDec]); {$ENDIF}
      Res.SetZero;
      Exit;
    end;

    // #E = p + 1 - t
    Res.Negate;
    BigNumberAdd(Res, Res, P);
    Res.AddWord(1);

    Result := True;
  finally
    FSeaPolynomialPool.Recycle(G);
    FSeaPolynomialPool.Recycle(P2);
    FSeaPolynomialPool.Recycle(P1);
    FSeaPolynomialPool.Recycle(XPowPCache);
    FSeaPolynomialPool.Recycle(FYCache);
    FSeaPolynomialPool.Recycle(Y2);
    FSeaBigNumberPool.Recycle(TraceRes);
    FSeaBigNumberPool.Recycle(QTmp);
    FSeaBigNumberPool.Recycle(T);
    FSeaBigNumberPool.Recycle(Tmp);
    FSeaBigNumberPool.Recycle(QBase);
    FSeaBigNumberPool.Recycle(ElkModProd);
    FSeaBigNumberPool.Recycle(ElkStopBound);
    FSeaBigNumberPool.Recycle(M_E);
    FSeaBigNumberPool.Recycle(BQ);
    FSeaBigNumberPool.Recycle(QMul);
    FSeaBigNumberPool.Recycle(QMax);
    if JVal <> nil then
      FSeaBigNumberPool.Recycle(JVal);
    FSeaBigNumberPool.Recycle(JPrime);
    DPs.Free;
    AtkinTraces.Free;
    ElkiesModuli.Free;
    ElkiesTraces.Free;
    AtkinInfos.Free;
    Ta.Free;
    Pa.Free;
  end;
end;

// ==================== j 为 0 或 1728 的曲线：迹的候选由 p 直接给出 ====================
// 这两种曲线的阶不必跑 SEA，按 p 的同余类分两种情形。
// 一、p ≡ 1 (mod 3) 时的 j = 0、p ≡ 1 (mod 4) 时的 j = 1728：曲线带有定义在 F_p 上的
//   三阶、四阶自同构，Frobenius 自同态 pi 与它们交换，落在虚二次域 Q(sqrt(-3))、Q(i) 的
//   整数环里，范数是 p。迹 t = pi + pi 的共轭：
//     j = 0    ：4p = t^2 + 3·v^2。pi 乘上环里的单位仍是范数为 p 的元素，|t| 至多取三个值；
//     j = 1728 ：p = u^2 + w^2，|t| 是 2u 或者 2w。
//   每个候选的相反数也是候选（二次扭曲的迹变号）。
// 二、p ≡ 2 (mod 3) 时的 j = 0、p ≡ 3 (mod 4) 时的 j = 1728：迹是 0，#E = p + 1。
//   前一种映射 x -> x^3 是 F_p 的双射，x^3 + B 取遍 F_p，各点的特征和为 0；
//   后一种 x 与 -x 的右端互为相反数，而 -1 不是二次剩余，特征和同样为 0。
// 所以这里只把非负的候选放进 Res，真正的迹由调用者逐个连同相反数做点验证来定
// （见 CnSeaPointCount）。p 小、j 不对时返回 False。

// 用 Cornacchia 的算法求 x^2 + D·y^2 = M 的一组解 x > 0、y > 0，写入 X、Y，D 是 3 或 4。
// R 要满足 R^2 ≡ -D (mod M)。对 (M, R) 做辗转相除：
//   D = 3：第一个小于 sqrt(M) 的余数就是 x，剩下的 M - x^2 是 3 乘一个平方；
//   D = 4：第一个小于 sqrt(M) 的余数 r 和它前面的余数 a 给出 M = r^2 + (a mod r)^2，
//          x 是其中奇数的那个，y 是偶数的那个的一半。
// M 是素数（D = 4）或者 4 倍素数（D = 3）时表示存在就一定找得到；找不到返回 False
function SeaCornacchia(X, Y: TCnBigNumber; D: Integer; M, R: TCnBigNumber): Boolean;
var
  A1, B1, Q, T, MSquare: TCnBigNumber;
begin
  Result := False;
  A1 := nil; B1 := nil; Q := nil; T := nil; MSquare := nil;
  try
    A1 := TCnBigNumber.Create;
    B1 := TCnBigNumber.Create;
    Q := TCnBigNumber.Create;
    T := TCnBigNumber.Create;
    MSquare := TCnBigNumber.Create;

    BigNumberCopy(A1, M);
    BigNumberCopy(B1, R);                      // R < M
    // M - B1 的平方与 B1 的平方模 M 相同，取小的那个少做几步除法
    BigNumberAdd(T, B1, B1);
    if BigNumberCompare(T, M) > 0 then
      BigNumberSub(B1, M, B1);
    BigNumberSqrt(MSquare, M);
    while BigNumberCompare(B1, MSquare) > 0 do
    begin
      BigNumberDiv(Q, T, A1, B1);              // 参数依次是商、余数、被除数、除数
      if T.IsZero then
        Exit;                                  // 除尽了，没有小于 sqrt(M) 的余数
      BigNumberCopy(A1, B1);
      BigNumberCopy(B1, T);
    end;
    if B1.IsZero then
      Exit;
    if D = 4 then
    begin
      BigNumberDiv(Q, T, A1, B1);              // T = a mod r
      if T.IsZero then
        Exit;
      if BigNumberIsOdd(B1) then
      begin
        BigNumberCopy(X, B1);                  // r 是奇数
        BigNumberCopy(Y, T);
      end
      else
      begin
        BigNumberCopy(X, T);
        BigNumberCopy(Y, B1);
      end;
      BigNumberShiftRightOne(Y, Y);
      // 核对 X^2 + 4·Y^2 = M
      BigNumberSqr(T, Y);
      BigNumberShiftLeftOne(T, T);
      BigNumberShiftLeftOne(T, T);
      BigNumberSqr(Q, X);
      BigNumberAdd(T, T, Q);
      Result := BigNumberCompare(T, M) = 0;
      Exit;
    end;
    // Y^2 = (M - X^2) / 3，必须除得尽，并且是完全平方
    BigNumberSqr(T, B1);
    BigNumberSub(T, M, T);
    if BigNumberDivWord(T, D) <> 0 then
      Exit;
    if T.IsZero or (not BigNumberIsPerfectSquare(T)) then
      Exit;
    BigNumberSqrt(Y, T);
    BigNumberCopy(X, B1);
    Result := True;
  finally
    MSquare.Free;
    T.Free;
    Q.Free;
    B1.Free;
    A1.Free;
  end;
end;

function SeaSpecialJTraceCandidates(Res: TCnBigNumberList; A, B, P: TCnBigNumber): Boolean;
var
  M, R, X, Y, T: TCnBigNumber;

  // 往候选表里加一个非负的候选，已经有了的不再加
  procedure AddCand(V: TCnBigNumber);
  var
    I: Integer;
  begin
    if V.IsNegative then
      V.Negate;
    for I := 0 to Res.Count - 1 do
      if BigNumberCompare(Res[I], V) = 0 then
        Exit;
    BigNumberCopy(Res.Add, V);
  end;

begin
  Result := False;
  if (Res = nil) or (A = nil) or (B = nil) or (P = nil) then Exit;
  // 很小的素数上曲线一算就完，不必走这里
  if BigNumberGetBitsCount(P) < 32 then Exit;

  M := nil; R := nil; X := nil; Y := nil; T := nil;
  try
    M := TCnBigNumber.Create;
    R := TCnBigNumber.Create;
    X := TCnBigNumber.Create;
    Y := TCnBigNumber.Create;
    T := TCnBigNumber.Create;
    T.SetZero;

    if A.IsZero then
    begin
      if BigNumberModWord(P, 3) <> 1 then
      begin
        // j = 0，p ≡ 2 (mod 3)：迹是 0
        BigNumberCopy(Res.Add, T);
      end
      else
      begin
        // j = 0，p ≡ 1 (mod 3)：4p = t^2 + 3·v^2
        BigNumberCopy(M, P);
        BigNumberShiftLeftOne(M, M);
        BigNumberShiftLeftOne(M, M);            // 4p
        BigNumberCopy(T, P);
        BigNumberSubWord(T, 3);                 // -3 mod p
        if not SeaSqrtModPrime(R, T, P) then Exit;
        // R^2 ≡ -3 (mod p)。要它对 4p 也成立，R 必须是奇数：奇数的平方模 4 是 1，-3 模 4 也是 1
        if not BigNumberIsOdd(R) then
          BigNumberAdd(R, R, P);
        if not SeaCornacchia(X, Y, 3, M, R) then Exit;
        // (X + Y·sqrt(-3))/2 乘上单位 (-1 + sqrt(-3))/2 或者 (-1 - sqrt(-3))/2，迹变成
        // -(X + 3Y)/2 或者 -(X - 3Y)/2，取绝对值
        AddCand(X);
        BigNumberMulWord(Y, 3);
        BigNumberAdd(T, X, Y);
        BigNumberShiftRightOne(T, T);
        AddCand(T);
        BigNumberSub(T, X, Y);
        if T.IsNegative then
          T.Negate;
        BigNumberShiftRightOne(T, T);
        AddCand(T);
      end;
    end
    else if B.IsZero then
    begin
      if (BigNumberGetLow32(P) and 3) <> 1 then
      begin
        // j = 1728，p ≡ 3 (mod 4)：迹是 0
        BigNumberCopy(Res.Add, T);
      end
      else
      begin
        // j = 1728，p ≡ 1 (mod 4)：p = X^2 + (2Y)^2，迹是 ±2X、±4Y
        BigNumberCopy(T, P);
        BigNumberSubWord(T, 1);                 // -1 mod p
        if not SeaSqrtModPrime(R, T, P) then Exit;
        if not SeaCornacchia(X, Y, 4, P, R) then Exit;
        BigNumberMulWord(X, 2);
        AddCand(X);
        BigNumberMulWord(Y, 4);
        AddCand(Y);
      end;
    end
    else
      Exit;
    Result := Res.Count > 0;
    {$IFDEF SEA_TRACE} _SeaT('[SEA] j is 0 or 1728, %d candidates for the trace', [Res.Count]); {$ENDIF}
  finally
    T.Free;
    Y.Free;
    X.Free;
    R.Free;
    M.Free;
  end;
end;

function CnSeaPointCount(Res, A, B, P: TCnBigNumber;
  ModPolys: TObjectList = nil): Boolean;
var
  Extra, I, Neg, Found: Integer;
  Amb: Boolean;
  Cands: TCnBigNumberList;
  T, Trace: TCnBigNumber;
begin
  Result := False;
  if (Res = nil) or (A = nil) or (B = nil) or (P = nil) then Exit;

  // j 为 0 或 1728、p 满足同余条件时迹的候选只有几个，由 p 直接给出
  // （见 SeaSpecialJTraceCandidates），逐个连同相反数做点验证就能定下来，不必跑下面的 SEA。
  // 一个都没通过、或者不止一个通过（曲线上的点阶都太小）时照旧跑 SEA
  Cands := nil;
  T := nil;
  Trace := nil;
  try
    Cands := TCnBigNumberList.Create;
    if SeaSpecialJTraceCandidates(Cands, A, B, P) then
    begin
      Trace := TCnBigNumber.Create;
      T := TCnBigNumber.Create;
      Found := 0;
      for I := 0 to Cands.Count - 1 do
        for Neg := 0 to 1 do
        begin
          BigNumberCopy(T, Cands[I]);
          if Neg = 1 then
          begin
            if T.IsZero then
              Continue;
            BigNumberNegate(T);
          end;
          if SeaVerifyTrace(A, B, P, T) then
          begin
            BigNumberCopy(Trace, T);
            Inc(Found);
          end;
        end;
      if Found = 1 then
      begin
        // #E = p + 1 - t
        BigNumberCopy(Res, P);
        BigNumberAddWord(Res, 1);
        BigNumberSub(Res, Res, Trace);
        Result := True;
        Exit;
      end;
      {$IFDEF SEA_TRACE} _SeaT('[SEA] %d of the candidates passed the point test, fall back to SEA', [Found]); {$ENDIF}
    end;
  finally
    Trace.Free;
    T.Free;
    Cands.Free;
  end;

  // 曲线上点的阶都很小时，几个不同的迹都能通过点验证，单靠验证分不出真假。
  // 这时多收集一些素数再算：Elkies 素数的乘积一旦超过 Hasse 区间的长度，
  // 迹就被唯一确定了。模多项式不够用时（ModPolys 已用完，或实时生成太慢）
  // 保持返回 False，不把无法判定的结果交给调用者。
  Extra := 0;
  for I := 0 to 2 do
  begin
    Amb := False;
    try
      Result := SeaPointCountOnce(Res, A, B, P, ModPolys, Extra, Amb);
    except
      on ECnEccException do
        Result := False;   // 需要的模多项式比 ModPolys 提供的多
    end;
    if Result or (not Amb) then
      Break;
    Extra := Extra + 32;
  end;
  if not Result then
    Res.SetZero;
end;

// ==================== 最大所需 L 计算 ====================

function CnSeaMaxRequiredPrimeL(P: TCnBigNumber): Integer;
var
  QMax, QMul, BQ: TCnBigNumber;
  I, J, SafetyBits: Integer;
  L: Int64;
begin
  Result := 0;
  if (P = nil) or P.IsZero or P.IsNegative then Exit;

  QMax := TCnBigNumber.Create;
  QMul := TCnBigNumber.Create;
  BQ := TCnBigNumber.Create;
  try
    // 扩展阈值：乘积 > 4*sqrt(p) * 2^SafetyBits
    // 通过 CnSeaSafetyBits 计算 SafetyBits（分段函数）
    if not BigNumberSqrt(QMax, P) then Exit;
    BigNumberAddWord(QMax, 1);
    BigNumberMulWord(QMax, 4);
    SafetyBits := CnSeaSafetyBits(BigNumberGetBitsCount(P));
    for J := 1 to SafetyBits do
      BigNumberShiftLeftOne(QMax, QMax);

    QMul.SetOne;
    I := Low(CN_PRIME_NUMBERS_SQRT_UINT32);

    while (BigNumberCompare(QMul, QMax) <= 0) and (I <= High(CN_PRIME_NUMBERS_SQRT_UINT32)) do
    begin
      L := CN_PRIME_NUMBERS_SQRT_UINT32[I];
      // 保护：在可用模多项式的最大 L 处停止
      if L > CN_SEA_MAX_MODPOLY_L then Break;

      // 跳过 L = P（与域特征相同）
      BigNumberSetWord(BQ, L);
      if BigNumberCompare(BQ, P) <> 0 then
      begin
        BigNumberMulWord(QMul, L);
        Result := L;
      end;

      Inc(I);
    end;

    if I > High(CN_PRIME_NUMBERS_SQRT_UINT32) then
      Result := 0;  // P 太大，超出可用素数表范围
  finally
    BQ.Free;
    QMul.Free;
    QMax.Free;
  end;
end;

// ==================== Atkin 素数处理 ====================

function SeaInt64GCD(A, B: Integer): Integer;
begin
  while B <> 0 do
  begin
    Result := A mod B;
    A := B;
    B := Result;
  end;
  Result := A;
end;

function SeaInt64LCM(A, B: Integer): Integer;
var
  G: Integer;
begin
  if (A = 0) or (B = 0) then
  begin
    Result := 0;
    Exit;
  end;
  G := SeaInt64GCD(A, B);
  Result := (A div G) * B;
end;

function SeaInt64PowMod(Base, Exp, M: Int64): Int64;
var
  B, E: Int64;
begin
  Result := 1;
  B := Base mod M;
  E := Exp;
  while E > 0 do
  begin
    if E and 1 = 1 then
      Result := (Result * B) mod M;
    B := (B * B) mod M;
    E := E shr 1;
  end;
end;

function SeaFindPrimitiveRoot(L: Int64): Int64;
var
  N, T, G: Int64;
  Factors: array of Int64;
  I, Idx: Integer;
  IsPrim: Boolean;
begin
  Result := 0;
  if L < 2 then Exit;
  if L = 2 then begin Result := 1; Exit; end;
  N := L - 1;
  T := N;
  SetLength(Factors, 0);
  I := 2;
  while I * I <= T do
  begin
    if T mod I = 0 then
    begin
      Idx := Length(Factors);
      SetLength(Factors, Idx + 1);
      Factors[Idx] := I;
      while T mod I = 0 do T := T div I;
    end;
    Inc(I);
  end;
  if T > 1 then
  begin
    Idx := Length(Factors);
    SetLength(Factors, Idx + 1);
    Factors[Idx] := T;
  end;
  G := 2;
  while G <= L - 1 do
  begin
    IsPrim := True;
    for I := 0 to High(Factors) do
    begin
      if SeaInt64PowMod(G, (L - 1) div Factors[I], L) = 1 then
      begin
        IsPrim := False;
        Break;
      end;
    end;
    if IsPrim then
    begin
      Result := G;
      Exit;
    end;
    Inc(G);
  end;
end;

function SeaFindNonResidue(L: Int64): Int64;
var
  D: Int64;
begin
  Result := 0;
  D := 2;
  while D <= L - 1 do
  begin
    if SeaInt64PowMod(D, (L - 1) div 2, L) = L - 1 then
    begin
      Result := D;
      Exit;
    end;
    Inc(D);
  end;
end;

procedure SeaFp2Mul(a1, b1, a2, b2: Int64; Delta, L: Int64; var ra, rb: Int64);
var
  T1, T2, T3: Int64;
begin
  T1 := (a1 * a2) mod L;
  T2 := (b1 * b2) mod L;
  T2 := (T2 * Delta) mod L;
  ra := (T1 + T2) mod L;
  T3 := (a1 * b2 + b1 * a2) mod L;
  rb := T3;
end;

procedure SeaFp2Pow(a, b: Int64; Exp: Int64; Delta, L: Int64; var ra, rb: Int64);
var
  CA, CB, TA, TB: Int64;
begin
  ra := 1;
  rb := 0;
  CA := a mod L;
  CB := b mod L;
  while Exp > 0 do
  begin
    if Exp and 1 = 1 then
    begin
      SeaFp2Mul(ra, rb, CA, CB, Delta, L, TA, TB);
      ra := TA;
      rb := TB;
    end;
    SeaFp2Mul(CA, CB, CA, CB, Delta, L, TA, TB);
    CA := TA;
    CB := TB;
    Exp := Exp shr 1;
  end;
end;

procedure SeaFindNorm1Generator(var ga, gb: Int64; Delta, L: Int64);
var
  LP1, T: Int64;
  Factors: array of Int64;
  I, Idx: Integer;
  IsGen: Boolean;
  A, B, TA, TB: Int64;
  Q: Int64;
begin
  LP1 := L + 1;
  T := LP1;
  SetLength(Factors, 0);
  I := 2;
  while I * I <= T do
  begin
    if T mod I = 0 then
    begin
      Idx := Length(Factors);
      SetLength(Factors, Idx + 1);
      Factors[Idx] := I;
      while T mod I = 0 do T := T div I;
    end;
    Inc(I);
  end;
  if T > 1 then
  begin
    Idx := Length(Factors);
    SetLength(Factors, Idx + 1);
    Factors[Idx] := T;
  end;
  B := 1;
  while B <= L - 1 do
  begin
    Q := (1 + (Delta * ((B * B) mod L)) mod L) mod L;
    // Q = a^2，对范1元素 (a,b)。接受 Q=0（a=0）或二次剩余。
    if (Q <> 0) and (SeaInt64PowMod(Q, (L - 1) div 2, L) <> 1) then
    begin
      Inc(B);
      Continue;
    end;
    A := 0;
    while A <= L - 1 do
    begin
      if (A * A) mod L = Q then
      begin
        IsGen := True;
        for I := 0 to High(Factors) do
        begin
          SeaFp2Pow(A, B, LP1 div Factors[I], Delta, L, TA, TB);
          if (TA = 1) and (TB = 0) then
          begin
            IsGen := False;
            Break;
          end;
        end;
        if IsGen then
        begin
          ga := A;
          gb := B;
          Exit;
        end;
      end;
      Inc(A);
    end;
    Inc(B);
  end;
end;

procedure SeaAtkinTracesRDivLm1(Traces: TCnInt64List; L: Int64; R: Integer;
  P: TCnBigNumber);
var
  G, PModL, Lambda, LambdaInv, T2: Int64;
  K, T: Int64;
begin
  G := SeaFindPrimitiveRoot(L);
  PModL := BigNumberModWord(P, L);
  K := 0;
  while K <= R - 1 do
  begin
    Lambda := SeaInt64PowMod(G, ((L - 1) div R) * K, L);
    if Lambda = 0 then
    begin
      Inc(K);
      Continue;
    end;
    LambdaInv := SeaInt64PowMod(Lambda, R - 1, L);
    T2 := (Lambda + 2 + LambdaInv) mod L;
    T2 := (PModL * T2) mod L;
    if T2 = 0 then
    begin
      if Traces.IndexOf(0) < 0 then Traces.Add(0);
    end
    else
    begin
      if SeaInt64PowMod(T2, (L - 1) div 2, L) = 1 then
      begin
        T := 0;
        while T <= L - 1 do
        begin
          if (T * T) mod L = T2 then
          begin
            if Traces.IndexOf(T) < 0 then Traces.Add(T);
            if Traces.IndexOf(L - T) < 0 then Traces.Add(L - T);
            Break;
          end;
          Inc(T);
        end;
      end;
    end;
    Inc(K);
  end;
end;

procedure SeaAtkinTracesRDivLp1(Traces: TCnInt64List; L: Int64; R: Integer;
  P: TCnBigNumber);
var
  Delta, GA, GB: Int64;
  LP1DivR, K: Int64;
  LA, LB: Int64;
  T2, T: Int64;
  PModL: Int64;
begin
  Delta := SeaFindNonResidue(L);
  SeaFindNorm1Generator(GA, GB, Delta, L);
  LP1DivR := (L + 1) div R;
  PModL := BigNumberModWord(P, L);
  K := 0;
  while K <= R - 1 do
  begin
    SeaFp2Pow(GA, GB, LP1DivR * K, Delta, L, LA, LB);
    T2 := (2 * PModL * ((LA + 1) mod L)) mod L;
    if T2 = 0 then
    begin
      if Traces.IndexOf(0) < 0 then Traces.Add(0);
    end
    else
    begin
      if SeaInt64PowMod(T2, (L - 1) div 2, L) = 1 then
      begin
        T := 0;
        while T <= L - 1 do
        begin
          if (T * T) mod L = T2 then
          begin
            if Traces.IndexOf(T) < 0 then Traces.Add(T);
            if Traces.IndexOf(L - T) < 0 then Traces.Add(L - T);
            Break;
          end;
          Inc(T);
        end;
      end;
    end;
    Inc(K);
  end;
end;

function CnSeaAtkinGenericTraces(Traces: TCnInt64List; L: Integer;
  P: TCnBigNumber; WithRamified: Boolean): Boolean;
var
  T, Disc, PModL: Int64;
  I: Integer;
begin
  Result := False;
  if (Traces = nil) or (L < 3) then Exit;
  Traces.Clear;
  // L 对 E 是 Atkin 素数，当且仅当 x^2 - t x + p 在 F_L 上不可约，
  // 即 t^2 - 4p 是模 L 的非剩余。这个判据不依赖 Phi_L(j, Y) 的分裂型。
  PModL := BigNumberModWord(P, L);
  for I := 0 to L - 1 do
  begin
    T := I;
    Disc := (T * T - 4 * PModL) mod L;
    if Disc < 0 then
      Disc := Disc + L;
    if Disc = 0 then
    begin
      // t^2 = 4p (mod L)：x^2 - t x + p 有二重根，Frobenius 在 E[L] 上
      // 是重数 2 的特征值或幂零的倍数
      if WithRamified then
        Traces.Add(T);
    end
    else if SeaInt64PowMod(Disc, (L - 1) div 2, L) <> 1 then
      Traces.Add(T);
  end;
  Result := Traces.Count > 0;
end;

// TCnSeaAtkinInfo

constructor TCnSeaAtkinInfo.Create;
begin
  inherited Create;
  PossibleTraces := TCnInt64List.Create;
end;

destructor TCnSeaAtkinInfo.Destroy;
begin
  PossibleTraces.Free;
  inherited Destroy;
end;

// ==================== Atkin 素数处理 ====================

// 首一无平方因子的多项式 F（次数 N >= 1，没有一次因子）在 F_p 上各不可约因子的次数的
// 最小公倍数，也就是模多项式 ΦL(j, Y) 的分裂型 1^r·…·r 中 r 的值。L 是那个素数。
//
// d 次不可约因子恰是 x^(p^d) ≡ x 的那些因子，所以要依次用到 x^(p^d) mod F，d = 1..N/2。
// 直接对每个 d 做一次 p 次幂的模幂，代价是 (N/2)·log p 次模乘；这里只做一次模幂
// 得到 R = x^p mod F，其余的用 Frobenius 的 F_p-线性来递推：
//   g(x)^p = g(x^p)，所以 x^(p^(d+1)) = (x^(p^d))(R)，即把 R 代入 x^(p^d)。
//   - 64 位平台上预先生成 R^i mod F (i = 0..N-1)，代入是 N^2 次域乘，不再有模幂；
//   - 其余平台每一步做 N 次带余除法。
// 另外 Atkin 素数的 r 整除 L-1 或 L+1，各因子的次数都是 r，所以只有整除 L-1 或 L+1 的
// d 才可能分出因子，其余的 d 不必求 gcd。
//
// XPowP 非 nil 时应当是 x^p mod F；为 nil 时在这里计算
function SeaIrreducibleDegreeLcm(F: TCnBigNumberPolynomial; L: Integer;
  Prime: TCnBigNumber; XPowP: TCnBigNumberPolynomial): Integer;
var
  N, D, I, J: Integer;
  Mu, R1, V, W, T, G, Rem, XPoly: TCnBigNumberPolynomial;
  Pow: array of TCnBigNumberPolynomial;
  Tmp: TCnBigNumber;
  Ring: TCnSeaFastRing;
  UseFast, NeedGcd, Ok: Boolean;
  WA: TSeaWords;                   // 只在 64 位平台上用
begin
  Result := 0;
  N := F.MaxDegree;
  if (N < 1) or (not BigNumberPolynomialIsMonic(F)) then Exit;
  Result := N;
  if N <= 1 then Exit;

  Mu := nil; R1 := nil; V := nil; W := nil; T := nil; G := nil; Rem := nil; XPoly := nil;
  Tmp := nil;
  Ring := nil;
  SetLength(Pow, 0);
  SetLength(WA, 0);
  try
    Mu := FSeaPolynomialPool.Obtain;
    R1 := FSeaPolynomialPool.Obtain;
    V := FSeaPolynomialPool.Obtain;
    W := FSeaPolynomialPool.Obtain;
    T := FSeaPolynomialPool.Obtain;
    G := FSeaPolynomialPool.Obtain;
    Rem := FSeaPolynomialPool.Obtain;
    Tmp := FSeaBigNumberPool.Obtain;
    XPoly := FSeaPolynomialPool.Obtain;
    XPoly.SetCoefficients([0, 1]);

    Ring := TCnSeaFastRing.Create(F, Prime);
    UseFast := Ring.Valid;
    {$IFDEF CPU64BITS}
    if UseFast then
    begin
      // Rem 开始时就是 F 自己，有 N+1 项，所以按多项式的长度分配
      SetLength(WA, 2 * Ring.PolyWords);
      FillChar(WA[0], Length(WA) * SizeOf(UInt64), 0);
    end;
    {$ENDIF}
    if UseFast then
    begin
      // R1 = x^p mod F，之后代入 x^p 只是一次矩阵乘向量
      if XPowP <> nil then
        BigNumberPolynomialCopy(R1, XPowP)
      else if not Ring.Power(R1, XPoly, Prime) then
      begin
        Result := 0;
        Exit;
      end;
      if R1.MaxDegree >= N then
        BigNumberPolynomialGaloisMod(R1, R1, F, Prime);
      if not Ring.FrobeniusTable(R1) then
      begin
        Result := 0;
        Exit;
      end;
    end
    else
    begin
      if not BigNumberPolynomialGaloisBarrettMu(Mu, F, Prime) then
      begin
        Result := 0;
        Exit;
      end;
      // R1 = x^p mod F
      if XPowP <> nil then
      begin
        BigNumberPolynomialCopy(R1, XPowP);
        if R1.MaxDegree >= N then
          BigNumberPolynomialGaloisMod(R1, R1, F, Prime);
      end
      else if not BigNumberPolynomialGaloisPowerBarrett(R1, XPoly, Prime, Prime, F, Mu) then
      begin
        Result := 0;
        Exit;
      end;
      // Pow[i] = R1^i mod F
      SetLength(Pow, N);
      for I := 0 to N - 1 do
        Pow[I] := nil;
      for I := 0 to N - 1 do
      begin
        Pow[I] := FSeaPolynomialPool.Obtain;
        if I = 0 then
          Pow[I].SetOne
        else if not BigNumberPolynomialGaloisMulBarrett(Pow[I], Pow[I - 1], R1, Prime, F, Mu) then
        begin
          Result := 0;
          Exit;
        end;
      end;
    end;
    BigNumberPolynomialCopy(V, R1);              // V = x^(p^d)，d = 1
    BigNumberPolynomialCopy(Rem, F);             // Rem = 还没定出次数的因子之积
    Result := 1;
    D := 1;
    while (D <= N div 2) and (Rem.MaxDegree > 0) do
    begin
      // G = gcd(V - x, Rem)：次数整除 D 的因子。F 没有一次因子，D = 1 时不用求
      NeedGcd := D >= 2;
      if UseFast and NeedGcd then
        NeedGcd := ((L - 1) mod D = 0) or ((L + 1) mod D = 0);
      if NeedGcd then
      begin
        BigNumberPolynomialGaloisSub(T, V, XPoly, Prime);
        if UseFast then
        begin
          // gcd、除法都在 Ring 里做。Rem 可以是 F 自己，有 N+1 项，所以用多项式长度的那组接口
          Ok := Ring.ToPolyWords(T, PSeaWord(@WA[0]));
          if Ok then
            Ok := Ring.ToPolyWords(Rem, PSeaWord(@WA[Ring.PolyWords]));
          if Ok then
            Ok := Ring.GcdWords(PSeaWord(@WA[0]), PSeaWord(@WA[0]), PSeaWord(@WA[Ring.PolyWords]));
          if Ok then
            Ring.FromPolyWords(PSeaWord(@WA[0]), G);
          if Ok and (G.MaxDegree > 0) then
          begin
            // Rem := Rem div G
            Ok := Ring.ToPolyWords(Rem, PSeaWord(@WA[Ring.PolyWords]));
            if Ok then
              Ok := Ring.DivModWords(nil, PSeaWord(@WA[Ring.PolyWords]), PSeaWord(@WA[Ring.PolyWords]),
                PSeaWord(@WA[0]));
            if Ok then
              Ring.FromPolyWords(PSeaWord(@WA[Ring.PolyWords]), Rem);
          end;
          if not Ok then
          begin
            Result := 0;
            Exit;
          end;
        end
        else
          BigNumberPolynomialGaloisGreatestCommonDivisor(G, T, Rem, Prime);
        if G.MaxDegree > 0 then
        begin
          Result := SeaInt64LCM(Result, D);
          if not UseFast then
          begin
            BigNumberPolynomialGaloisDiv(T, nil, Rem, G, Prime);
            BigNumberPolynomialCopy(Rem, T);
            if Rem.MaxDegree > 0 then
              BigNumberPolynomialGaloisMod(V, V, Rem, Prime);
          end;
        end;
      end;
      Inc(D);
      if (D > N div 2) or (Rem.MaxDegree <= 0) then
        Break;

      if UseFast then
      begin
        // V := V(R1) mod F（Rem 整除 F，求 gcd 时不必再对 Rem 取模）
        if not Ring.FrobeniusStep(V, V) then
        begin
          Result := 0;
          Exit;
        end;
      end
      else
      begin
        // V := V(R1) = Σ V_i·Pow[i]，结果次数小于 N，再对 Rem 取模
        W.MaxDegree := N - 1;
        for J := 0 to N - 1 do
          W[J].SetZero;
        for I := 0 to V.MaxDegree do
        begin
          if V[I].IsZero then
            Continue;
          for J := 0 to Pow[I].MaxDegree do
          begin
            if Pow[I][J].IsZero then
              Continue;
            BigNumberDirectMulMod(Tmp, V[I], Pow[I][J], Prime);
            BigNumberAddMod(W[J], W[J], Tmp, Prime);
          end;
        end;
        W.CorrectTop;
        if Rem.MaxDegree > 0 then
          BigNumberPolynomialGaloisMod(W, W, Rem, Prime);
        BigNumberPolynomialCopy(V, W);
      end;
    end;
    // 剩下的部分次数大于 N/2，是不可约的
    if Rem.MaxDegree > 0 then
      Result := SeaInt64LCM(Result, Rem.MaxDegree);
  finally
    Ring.Free;
    if Length(Pow) > 0 then
      for I := 0 to N - 1 do
        FSeaPolynomialPool.Recycle(Pow[I]);
    FSeaBigNumberPool.Recycle(Tmp);
    FSeaPolynomialPool.Recycle(XPoly);
    FSeaPolynomialPool.Recycle(Rem);
    FSeaPolynomialPool.Recycle(G);
    FSeaPolynomialPool.Recycle(T);
    FSeaPolynomialPool.Recycle(W);
    FSeaPolynomialPool.Recycle(V);
    FSeaPolynomialPool.Recycle(R1);
    FSeaPolynomialPool.Recycle(Mu);
  end;
end;

// CnSeaAtkinPossibleTraces 的实现。FYCache、XPowPCache 非 nil 时分别是判定素数类型时
// 已经算好的 ΦL(j, Y)（已首一化）与 Y^p mod ΦL(j, Y)，这里直接拿来用，省掉一次模幂。
function SeaAtkinPossibleTraces(Traces: TCnInt64List; L: Integer;
  A, B, P: TCnBigNumber; PhiL: TCnBigNumberBiPolynomial; J: TCnBigNumber;
  FYCache, XPowPCache: TCnBigNumberPolynomial): Boolean;
var
  OwnJ: Boolean;
  OwnPhiL: Boolean;
  FY, XPowP: TCnBigNumberPolynomial;
  R: Integer;
  TotalDeg, Multiplicity: Integer;
  SplitType: Integer;
  L64: Int64;
  // 只做平方自由分解与各因子次数的判定（不做等度分解）
  SFFactors: TCnBigNumberPolynomialList;
  IdxSF, N_DDF: Integer;
  SF_p: TCnBigNumberPolynomial;
begin
  Result := False;
  if (Traces = nil) or (L < 3) or (P = nil) then Exit;
  if not CnUInt32IsPrime(L) then Exit;

  Traces.Clear;
  OwnJ := (J = nil);
  if OwnJ then
    J := FSeaBigNumberPool.Obtain;
  OwnPhiL := (PhiL = nil);
  if OwnPhiL then
    PhiL := TCnBigNumberBiPolynomial.Create;
  FY := FSeaPolynomialPool.Obtain;
  XPowP := nil;
  try
    {$IFDEF SEA_TRACE} _SeaT('[Atkin] L=%d j-inv start', [L]); {$ENDIF}
    if OwnJ then
      if not CnSeaJInvariant(J, A, B, P) then Exit;
    if OwnPhiL then
    begin
      if not CnGenerateClassicalModularPolynomial(PhiL, L) then Exit;
    end;
    {$IFDEF SEA_TRACE} _SeaT('[Atkin] L=%d eval Phi', [L]); {$ENDIF}
    if FYCache <> nil then
      BigNumberPolynomialCopy(FY, FYCache)
    else if not SeaEvaluateModularPolynomial(FY, PhiL, J, P) then Exit;
    if FY.MaxDegree <= 0 then Exit;
    if XPowPCache <> nil then
    begin
      XPowP := FSeaPolynomialPool.Obtain;
      BigNumberPolynomialCopy(XPowP, XPowPCache);
    end;
    {$IFDEF SEA_TRACE} _SeaT('[Atkin] L=%d FYdeg=%d DDF start', [L, FY.MaxDegree]); {$ENDIF}

    // ---- 只判定各因子的次数（跳过昂贵的等度分解）----
    // 平方自由分解后，每个因子的各不可约因子的次数都相同，次数的最小公倍数 R
    // 就是分裂型 1^r·…·r 中的 r（各因子次数相同时），无需等度分解。
    SFFactors := TCnBigNumberPolynomialList.Create;
    try
      if BigNumberPolynomialGaloisSquareFreeFactorization(SFFactors, FY, P) <= 0 then Exit;
      TotalDeg := 0; R := 1;

      for IdxSF := 0 to SFFactors.Count - 1 do
      begin
        SF_p := TCnBigNumberPolynomial(SFFactors[IdxSF]);
        N_DDF := SF_p.MaxDegree;
        if N_DDF > 1 then
        begin
          BigNumberPolynomialGaloisMonic(SF_p, P);
          R := SeaInt64LCM(R, SeaIrreducibleDegreeLcm(SF_p, L, P, XPowP));
        end;
        TotalDeg := TotalDeg + N_DDF;
      end;

      if TotalDeg = 0 then Exit;
      Multiplicity := 1;
      if FY.MaxDegree mod TotalDeg = 0 then
        Multiplicity := FY.MaxDegree div TotalDeg;
      R := R * Multiplicity;
    finally
      SFFactors.Free;
    end;
    if R < 1 then Exit;
    {$IFDEF SEA_TRACE} _SeaT('[Atkin] L=%d DDF done R=%d M=%d', [L, R, Multiplicity]); {$ENDIF}

    L64 := L;
    SplitType := 0;
    if (L64 - 1) mod R = 0 then
      SplitType := 1;
    if (L64 + 1) mod R = 0 then
      SplitType := SplitType or 2;
    if SplitType = 0 then Exit;

    // 当 R 同时整除 L-1 和 L+1（如 R=2, L 为奇数），尝试两种
    // 分裂类型并合并候选。正确的特征值比
    // gamma 可能位于 F_L* 或 F_{L^2}* 的范1子群中。
    if (SplitType and 1) <> 0 then
      SeaAtkinTracesRDivLm1(Traces, L64, R, P);
    if (SplitType and 2) <> 0 then
      SeaAtkinTracesRDivLp1(Traces, L64, R, P);

    Result := Traces.Count > 0;
  finally
    FSeaPolynomialPool.Recycle(XPowP);
    FSeaPolynomialPool.Recycle(FY);
    if OwnPhiL then PhiL.Free;
    if OwnJ then
      FSeaBigNumberPool.Recycle(J);
  end;
end;

function CnSeaAtkinPossibleTraces(Traces: TCnInt64List;
  L: Integer; A, B, P: TCnBigNumber;
  PhiL: TCnBigNumberBiPolynomial; J: TCnBigNumber): Boolean;
begin
  Result := SeaAtkinPossibleTraces(Traces, L, A, B, P, PhiL, J, nil, nil);
end;

// ==================== 合并阶段的另一种搜索：小步是点的表 ====================
// 合并阶段要找的是整数 k，使 t = t_E + k·M_E 通过点验证，M_E 是各 Elkies 素数的乘积，t_E 是它们
// 用中国剩余定理定出的余数。对曲线上的点 P，[p+1-t]P = O 也就是
//   [k·M_E]P = [p+1-t_E]P =: Q。
// 选出来的几个 Atkin 素数的候选集用中国剩余定理并起来之后，k mod L（L 是这些素数的乘积）只能取
// BabyRs 里的值，所以 k = r + j·L。记 S = [M_E]P、SG = [L]S，条件成为
//   [r]S = Q -/+ [j]SG。
// 这是一个离散对数问题，用大步小步解：小步把每个 r 对应的点 [r]S 的 x 坐标放进哈希表；
// 大步每走一步得到 Q -/+ [j]SG 的一个点，到表里查它的 x 坐标。查到时这个点是正或负的 [r]S，
// 对应 k = ±r ± j·L，把这几种可能都拿去检查 Hasse 区间和点验证。
// 大步是每步一次点加，不再像原来那样对筛出来的每个候选各做一次点验证：候选有几百万个时，
// 原来的做法要验证几百万次，这里只有查到的那几个才验证。
// P 取验证点表里的第一个点，所以查到的候选一定通过第一个点的验证，之后的验证只需确认别的点。
// 查到的候选与原来的搜索一样，先要求满足其余 Atkin 素数的约束（SelIdx 里是已经并进小步的素数，
// 它们的约束自动满足），再做点验证：有的曲线上有不满足约束、却能通过点验证的数，原来的搜索
// 不会把它当候选，这里也不能。

const
  // 批量求逆时一批处理多少个点
  CN_SEA_MATCH_CHUNK = 2048;
  // 新的做法估计比原来的做法省这么多倍以上的工作量时才用它，否则沿用原来的搜索
  CN_SEA_MATCH_MARGIN = 3.0;
  // 小步点分段查表时每段多少位，以及每段的表有多少个点
  CN_SEA_MATCH_SEG_BITS = 15;
  CN_SEA_MATCH_SEG_SIZE = 1 shl CN_SEA_MATCH_SEG_BITS;

{$IFDEF SEA_BSGS_DEBUG}
var
  // 只在调试时存在：0 按估计的工作量自动选择，1 强制用点的表，2 强制用原来的搜索
  SeaBsgsMatchMode: Integer = 0;
{$ENDIF}

// R := (A + B) mod P。要求 A、B 都在 0 到 P-1 之间（这里所有的量都是），
// 于是加起来最多是 2P-2，至多减一次 P。大数库的 BigNumberAddMod 不要求这一点，每次都要做除法
procedure SeaAddMod(R, A, B, P: TCnBigNumber);
begin
  BigNumberAdd(R, A, B);
  if BigNumberCompare(R, P) >= 0 then
    BigNumberSub(R, R, P);
end;

// R := (A - B) mod P，A、B 都在 0 到 P-1 之间，见 SeaAddMod
procedure SeaSubMod(R, A, B, P: TCnBigNumber);
begin
  BigNumberSub(R, A, B);
  if R.IsNegative then
    BigNumberAdd(R, R, P);
end;

// 雅可比坐标的点加法：(RX, RY, RZ) := (RX, RY, RZ) + (SX, SY)，加数是仿射点（Z = 1）。
// 累加器是无穷远点（Z = 0）时结果就是加数。两者是同一个点时通用公式会退化成无穷远点，改做倍点；
// 互为相反数时 H 为 0，结果的 Z 自然也是 0。D1 到 D9 是中间量，由调用者提供，可以是同一个对象
procedure SeaJacAddAffine(RX, RY, RZ, SX, SY, A, P, D1, D2, D3, D4, D5, D6, D7, D8, D9: TCnBigNumber);
begin
  if RZ.IsZero then
  begin
    BigNumberCopy(RX, SX);
    BigNumberCopy(RY, SY);
    RZ.SetOne;
    Exit;
  end;
  BigNumberDirectMulMod(D1, RZ, RZ, P);           // Z1^2
  BigNumberDirectMulMod(D2, SX, D1, P);           // X2·Z1^2
  SeaSubMod(D3, D2, RX, P);                 // H = X2·Z1^2 - X1
  BigNumberDirectMulMod(D4, RZ, D1, P);           // Z1^3
  BigNumberDirectMulMod(D4, D4, SY, P);           // Y2·Z1^3
  SeaSubMod(D5, D4, RY, P);                 // Y2·Z1^3 - Y1
  SeaAddMod(D5, D5, D5, P);                 // r = 2(Y2·Z1^3 - Y1)
  if D3.IsZero and D5.IsZero then
    SeaVTJacobianDouble(RX, RY, RZ, A, P)
  else
  begin
    SeaAddMod(D6, D3, D3, P);               // 2H
    BigNumberDirectMulMod(D6, D6, D6, P);         // I = (2H)^2
    BigNumberDirectMulMod(D7, D6, D3, P);         // J = H·I
    BigNumberDirectMulMod(D8, RX, D6, P);         // V = X1·I
    BigNumberDirectMulMod(D9, D5, D5, P);         // r^2
    SeaSubMod(D9, D9, D7, P);
    SeaSubMod(D9, D9, D8, P);
    SeaSubMod(D9, D9, D8, P);               // X3 = r^2 - J - 2V
    SeaSubMod(D6, D8, D9, P);               // V - X3
    BigNumberDirectMulMod(D6, D6, D5, P);         // r(V - X3)
    BigNumberDirectMulMod(D7, D7, RY, P);         // Y1·J
    SeaAddMod(D7, D7, D7, P);
    SeaSubMod(D6, D6, D7, P);               // Y3 = r(V - X3) - 2Y1·J
    BigNumberDirectMulMod(D4, RZ, D3, P);         // Z1·H
    SeaAddMod(D4, D4, D4, P);               // Z3 = 2Z1·H
    BigNumberCopy(RX, D9);
    BigNumberCopy(RY, D6);
    BigNumberCopy(RZ, D4);
  end;
end;

// (RX, RY, RZ) := [K](SX, SY)，K >= 0，(SX, SY) 是仿射点。从 K 的最高位起，左到右的二进制法。
// K 是 0 时结果是无穷远点
procedure SeaJacMulAffine(K, SX, SY, RX, RY, RZ, A, P: TCnBigNumber);
var
  D1, D2, D3, D4, D5, D6, D7, D8, D9: TCnBigNumber;
  I: Integer;
begin
  D1 := nil; D2 := nil; D3 := nil; D4 := nil;
  D5 := nil; D6 := nil; D7 := nil; D8 := nil; D9 := nil;
  try
    D1 := FSeaBigNumberPool.Obtain;
    D2 := FSeaBigNumberPool.Obtain;
    D3 := FSeaBigNumberPool.Obtain;
    D4 := FSeaBigNumberPool.Obtain;
    D5 := FSeaBigNumberPool.Obtain;
    D6 := FSeaBigNumberPool.Obtain;
    D7 := FSeaBigNumberPool.Obtain;
    D8 := FSeaBigNumberPool.Obtain;
    D9 := FSeaBigNumberPool.Obtain;

    RZ.SetZero;
    for I := BigNumberGetBitsCount(K) - 1 downto 0 do
    begin
      if not RZ.IsZero then
        SeaVTJacobianDouble(RX, RY, RZ, A, P);
      if BigNumberIsBitSet(K, I) then
        SeaJacAddAffine(RX, RY, RZ, SX, SY, A, P, D1, D2, D3, D4, D5, D6, D7, D8, D9);
    end;
  finally
    FSeaBigNumberPool.Recycle(D9);
    FSeaBigNumberPool.Recycle(D8);
    FSeaBigNumberPool.Recycle(D7);
    FSeaBigNumberPool.Recycle(D6);
    FSeaBigNumberPool.Recycle(D5);
    FSeaBigNumberPool.Recycle(D4);
    FSeaBigNumberPool.Recycle(D3);
    FSeaBigNumberPool.Recycle(D2);
    FSeaBigNumberPool.Recycle(D1);
  end;
end;

// 把一批雅可比坐标的点的 Z 坐标换成各自的逆：Zs[0..Cnt-1] 依次是这些 Z，换成 Z^(-1) mod P。
// 用前缀积做：整批只做一次模逆，其余都是模乘。Z 是 0（无穷远点）时保持是 0
procedure SeaBatchInvert(Zs: array of TCnBigNumber; StartIndex, Count: Integer; P: TCnBigNumber);
var
  Acc: array of TCnBigNumber;
  T, Inv: TCnBigNumber;
  I: Integer;
begin
  if Count <= 0 then Exit;
  T := nil;
  Inv := nil;
  SetLength(Acc, Count + 1);
  for I := 0 to High(Acc) do
    Acc[I] := nil;
  try
    for I := 0 to High(Acc) do
      Acc[I] := FSeaBigNumberPool.Obtain;
    T := FSeaBigNumberPool.Obtain;
    Inv := FSeaBigNumberPool.Obtain;

    // Acc[I] 是前 I 个 Z 的乘积
    Acc[0].SetOne;
    for I := 0 to Count - 1 do
    begin
      BigNumberCopy(Acc[I + 1], Acc[I]);
      if not Zs[StartIndex + I].IsZero then
        BigNumberDirectMulMod(Acc[I + 1], Acc[I + 1], Zs[StartIndex + I], P);
    end;
    if not BigNumberModularInverse(Inv, Acc[Count], P) then
      Exit;
    for I := Count - 1 downto 0 do
      if not Zs[StartIndex + I].IsZero then
      begin
        BigNumberCopy(T, Zs[StartIndex + I]);
        BigNumberDirectMulMod(Zs[StartIndex + I], Acc[I], Inv, P);     // (前 I 个的乘积)·(全部的乘积)^(-1)
        BigNumberDirectMulMod(Inv, Inv, T, P);            // 换成前 I 个的乘积的逆
      end;
  finally
    FSeaBigNumberPool.Recycle(Inv);
    FSeaBigNumberPool.Recycle(T);
    for I := 0 to High(Acc) do
      FSeaBigNumberPool.Recycle(Acc[I]);
  end;
end;

// x 坐标的字节串（BigNumberToBinary 的形式，高位补 0）的哈希值，只用最低的 8 个字节
function SeaHashX(Buf: PAnsiChar; NB: Integer): Cardinal;
var
  H: Cardinal;
  I, K: Integer;
begin
  K := NB;
  if K > 8 then
    K := 8;
  H := $811C9DC5;
  for I := 1 to K do
    H := (H xor Cardinal(Byte(Buf[NB - I]))) * $01000193;
  Result := H;
end;

// 用点的表做合并阶段的搜索，办法见这一段开头的说明。
// Res 带回找到的迹。返回 True 表示找到了通过点验证的迹，并且能证明没有第二个迹也通过验证；
// 没找到、或者有两个不同的迹都通过验证时返回 False；BabyRs 是空的或者 LProd 不是正数时也返回 False。
// Fallback 为 True 表示这条曲线上取到的点阶太小，这种办法用不了，调用的一方要改用原来的搜索。
// BabyRs 的每一项都在 [0, LProd) 里，由调用的一方创建和释放。验证点表按当前的曲线建好
function SeaBsgsMatchTrace(Res: TCnBigNumber; A, B, P, T_E, M_E, QMax: TCnBigNumber;
  BabyRs: TCnInt64List; LProd: Int64;
  AtkinInfos: TObjectList; const SelIdx: array of Integer; SelCount: Integer;
  var Fallback: Boolean): Boolean;
const
  CN_SEA_MATCH_SLOTS_MAX = 1 shl 25;            // 哈希表至多这么多个槽
var
  PX, PY: TCnBigNumber;                         // 匹配用的点，仿射坐标
  QX, QY, QZ, GX, GY, GZ: TCnBigNumber;         // Q、当前的点，雅可比坐标
  SaX, SaY, SGX, SGY, NSGY: TCnBigNumber;       // S、SG 的仿射坐标，NSGY 是 SG 的 y 坐标取负
  SGX2, SGY2, RZ2X, RZ2Y, RZ2: TCnBigNumber;    // 预计算分段表时用的基点与累加器
  Tmp, Tmp2, T, AbsT, K: TCnBigNumber;
  D1, D2, D3, D4, D5, D6, D7, D8, D9: TCnBigNumber;
  TabX, TabY: array of TCnBigNumber;            // [2^i]S 的仿射坐标
  SegPts: array of TCnBigNumber;                // 分段表，第 i 段第 k 个点 [k·2^(SEG·i)]S 的坐标依次是 X、Y
  Chunk: array of TCnBigNumber;                 // 一批点的坐标，依次是全部的 X、全部的 Y、全部的 Z
  BabyX: array of Byte;                         // 各小步点 x 坐标的字节串，每个 NB 字节
  Slot: array of Integer;                       // 哈希表，放小步的下标，空槽是 -1
  Buf: array[0..CN_SEA_MAX_NW * 8 - 1] of Byte;
  NB, CS, TSize, Mask, BitsL, BabyCnt, Cnt, I, M, Dir, Bit, Hit: Integer;
  SegK, KI, SegN: Integer;
  UseSeg: Boolean;
  J0, JBase: Int64;
  R, GiantSize, GiantMax: Int64;
  HasZero, VerifyFound, Done, Ambiguous, Selected: Boolean;
  LVal, TMod: Int64;
  {$IFDEF SEA_TRACE}
  T0: TDateTime;
  Hits, Tries: Integer;
  {$ENDIF}

  // 雅可比坐标的点 (X, Y, Z) 化成仿射坐标写入 OX, OY。Z 是 0 时返回 False
  function ToAffine(X, Y, Z, OX, OY: TCnBigNumber): Boolean;
  begin
    Result := False;
    if Z.IsZero then
      Exit;
    if not BigNumberModularInverse(Tmp, Z, P) then
      Exit;
    BigNumberDirectMulMod(Tmp2, Tmp, Tmp, P);
    BigNumberDirectMulMod(OX, X, Tmp2, P);
    BigNumberDirectMulMod(Tmp2, Tmp2, Tmp, P);
    BigNumberDirectMulMod(OY, Y, Tmp2, P);
    Result := True;
  end;

  // 在哈希表里找 x 坐标与 Buf 相同的小步，返回下标比 Prev 大的第一个，没有时返回 -1。
  // 开放寻址的探测序列走到空槽为止，同一个 x 坐标有几个小步就都能找到。
  // 插入时序列在表尾绕回表头，查找时也要绕，否则放到了绕回表头那一段里的小步会找不到
  function NextX(Prev: Integer): Integer;
  var
    H, Steps: Integer;
  begin
    Result := -1;
    H := Integer(SeaHashX(PAnsiChar(@Buf[0]), NB)) and Mask;
    // 表里总有空槽（槽数不少于小步数的两倍），从任何一处起至多探 TSize 次一定遇到空槽；
    // 这里数着次数，表万一满了也不会死循环
    Steps := TSize;
    while (Steps > 0) and (Slot[H] >= 0) do
    begin
      if (Slot[H] > Prev) and CompareMem(@Buf[0], @BabyX[Slot[H] * NB], NB) then
      begin
        Result := Slot[H];
        Exit;
      end;
      H := (H + 1) and Mask;
      Dec(Steps);
    end;
  end;

  // 候选 k = SignR·R + SignJ·GiantSize·L 给出迹 t = t_E + k·M_E，R 是查到的小步，GiantSize 是当前
  // 大步的序号。检查 Hasse 区间和点验证，通过验证的迹记入 Res。
  // 找到了并且能证明唯一时置 Done；有两个不同的迹都通过验证时置 Ambiguous 和 Done
  procedure TryK(SignR, SignJ: Integer);
  var
    AI, SJ: Integer;
  begin
    {$IFDEF SEA_TRACE} Inc(Tries); {$ENDIF}
    BigNumberSetInt64(Tmp, GiantSize);
    BigNumberSetInt64(Tmp2, LProd);
    BigNumberMul(Tmp, Tmp, Tmp2);
    if SignJ < 0 then
      Tmp.Negate;
    BigNumberSetInt64(Tmp2, R);
    if SignR < 0 then
      Tmp2.Negate;
    BigNumberAdd(K, Tmp, Tmp2);
    // t = t_E + K·M_E
    BigNumberMul(T, K, M_E);
    BigNumberAdd(T, T, T_E);
    BigNumberCopy(AbsT, T);
    if AbsT.IsNegative then
      AbsT.Negate;
    if BigNumberCompare(AbsT, QMax) > 0 then
      Exit;
    // 其余 Atkin 素数的约束：t mod l 要在它的候选集里（AtkinInfos 可以是 nil）
    if AtkinInfos <> nil then
    for AI := 0 to AtkinInfos.Count - 1 do
    begin
      Selected := False;
      for SJ := 0 to SelCount - 1 do
        if SelIdx[SJ] = AI then
        begin
          Selected := True;
          Break;
        end;
      if Selected then
        Continue;
      LVal := TCnSeaAtkinInfo(AtkinInfos[AI]).L;
      TMod := BigNumberModWord(T, LVal);
      if T.IsNegative then
        TMod := (LVal - TMod) mod LVal;
      if TCnSeaAtkinInfo(AtkinInfos[AI]).PossibleTraces.IndexOf(TMod) < 0 then
        Exit;
    end;
    if not SeaVerifyTrace(A, B, P, T) then
      Exit;
    if VerifyFound then
    begin
      if BigNumberCompare(Res, T) <> 0 then
      begin
        // 另一个不同的迹也通过了点验证，无法判定哪一个是真的迹
        {$IFDEF SEA_TRACE}
        _SeaT('[Match] ambiguous: both %s and %s pass verification', [Res.ToDec, T.ToDec]);
        {$ENDIF}
        Ambiguous := True;
        Done := True;
      end;
      Exit;
    end;
    BigNumberCopy(Res, T);
    VerifyFound := True;
    // 能证明没有第二个迹也通过验证时就不用再往下找了
    if SeaTraceUnique(A, B, P, T) then
      Done := True;
  end;

begin
  Result := False;
  Fallback := False;
  // 没有小步、或者 L 不是正数时无从搜索，照"没找到"返回
  if (BabyRs = nil) or (BabyRs.Count = 0) or (LProd <= 0) then
    Exit;
  PX := nil; PY := nil;
  QX := nil; QY := nil; QZ := nil;
  GX := nil; GY := nil; GZ := nil;
  SaX := nil; SaY := nil; SGX := nil; SGY := nil; NSGY := nil;
  SGX2 := nil; SGY2 := nil; RZ2X := nil; RZ2Y := nil; RZ2 := nil;
  Tmp := nil; Tmp2 := nil; T := nil; AbsT := nil; K := nil;
  D1 := nil; D2 := nil; D3 := nil; D4 := nil;
  D5 := nil; D6 := nil; D7 := nil; D8 := nil; D9 := nil;
  try
    PX := FSeaBigNumberPool.Obtain;
    PY := FSeaBigNumberPool.Obtain;
    QX := FSeaBigNumberPool.Obtain;
    QY := FSeaBigNumberPool.Obtain;
    QZ := FSeaBigNumberPool.Obtain;
    GX := FSeaBigNumberPool.Obtain;
    GY := FSeaBigNumberPool.Obtain;
    GZ := FSeaBigNumberPool.Obtain;
    SaX := FSeaBigNumberPool.Obtain;
    SaY := FSeaBigNumberPool.Obtain;
    SGX := FSeaBigNumberPool.Obtain;
    SGY := FSeaBigNumberPool.Obtain;
    NSGY := FSeaBigNumberPool.Obtain;
    SGX2 := FSeaBigNumberPool.Obtain;
    SGY2 := FSeaBigNumberPool.Obtain;
    RZ2X := FSeaBigNumberPool.Obtain;
    RZ2Y := FSeaBigNumberPool.Obtain;
    RZ2 := FSeaBigNumberPool.Obtain;
    Tmp := FSeaBigNumberPool.Obtain;
    Tmp2 := FSeaBigNumberPool.Obtain;
    T := FSeaBigNumberPool.Obtain;
    AbsT := FSeaBigNumberPool.Obtain;
    K := FSeaBigNumberPool.Obtain;
    D1 := FSeaBigNumberPool.Obtain;
    D2 := FSeaBigNumberPool.Obtain;
    D3 := FSeaBigNumberPool.Obtain;
    D4 := FSeaBigNumberPool.Obtain;
    D5 := FSeaBigNumberPool.Obtain;
    D6 := FSeaBigNumberPool.Obtain;
    D7 := FSeaBigNumberPool.Obtain;
    D8 := FSeaBigNumberPool.Obtain;
    D9 := FSeaBigNumberPool.Obtain;

    // 匹配用的点取验证点表里的第一个点
    if not (SeaVTCacheValid and (SeaVTCacheKeyA <> nil) and
            (BigNumberCompare(SeaVTCacheKeyA, A) = 0) and
            (BigNumberCompare(SeaVTCacheKeyB, B) = 0) and
            (BigNumberCompare(SeaVTCacheKeyP, P) = 0)) then
      SeaVTBuildTable(A, B, P);
    if not SeaVTCacheValid or (SeaVTPtCount = 0) then
      Exit;
    BigNumberCopy(PX, SeaVTPtTabX[0][0]);
    BigNumberCopy(PY, SeaVTPtTabY[0][0]);

    // Q = [p+1-t_E]P，S = [M_E]P，SG = [L]S
    BigNumberCopy(Tmp, P);
    BigNumberAddWord(Tmp, 1);
    BigNumberSub(Tmp, Tmp, T_E);
    if Tmp.IsNegative then
    begin
      // M_E 比 p 大时 t_E 可能大于 p+1，这时 [p+1-t_E]P = -[t_E-p-1]P
      Tmp.Negate;
      SeaJacMulAffine(Tmp, PX, PY, QX, QY, QZ, A, P);
      if not QY.IsZero then
        BigNumberSub(QY, P, QY);
    end
    else
      SeaJacMulAffine(Tmp, PX, PY, QX, QY, QZ, A, P);
    SeaJacMulAffine(M_E, PX, PY, GX, GY, GZ, A, P);
    // S 是无穷远点：P 的阶整除 M_E，所有候选在 P 上的验证结果都一样，这个办法无从区分
    if not ToAffine(GX, GY, GZ, SaX, SaY) then
    begin
      Fallback := True;
      Exit;
    end;
    BigNumberSetInt64(Tmp, LProd);
    SeaJacMulAffine(Tmp, SaX, SaY, GX, GY, GZ, A, P);
    if not ToAffine(GX, GY, GZ, SGX, SGY) then
    begin
      Fallback := True;
      Exit;
    end;
    BigNumberCopy(NSGY, SGY);
    BigNumberNegate(NSGY);
    BigNumberNonNegativeMod(NSGY, NSGY, P);

    BabyCnt := BabyRs.Count;
    HasZero := False;
    for I := 0 to BabyCnt - 1 do
      if BabyRs[I] = 0 then
        HasZero := True;
    NB := (BigNumberGetBitsCount(P) + 7) div 8;
    if NB < 8 then
      NB := 8;                                  // 哈希要用最低的 8 个字节
    TSize := 16;
    while (TSize < 2 * BabyCnt) and (TSize < CN_SEA_MATCH_SLOTS_MAX) do
      TSize := TSize * 2;
    // 小步太多，表装不下（槽数比小步数还少，开放寻址放不进去）
    if BabyCnt >= TSize then
      Exit;
    Mask := TSize - 1;
    SetLength(Slot, TSize);
    FillChar(Slot[0], TSize * SizeOf(Integer), $FF);
    SetLength(BabyX, BabyCnt * NB);
    CS := CN_SEA_MATCH_CHUNK;
    if CS > BabyCnt then
      CS := BabyCnt;
    if CS > CN_SEA_MATCH_SEG_SIZE then
      CS := CN_SEA_MATCH_SEG_SIZE;
    SetLength(Chunk, 3 * CS);
    for I := 0 to 3 * CS - 1 do
    begin
      Chunk[I] := FSeaBigNumberPool.Obtain;
      Chunk[I].SetZero;
    end;

    // 小步点 [r]S 的两种算法，r 是 BitsL 位的数：
    //   逐位累加：[r]S = Σ [2^j]S，每个点平均 BitsL/2 次点加；
    //   分段查表：把 r 按每 SEG 位分成 SegK 段，r = Σ r_i·2^(SEG·i)，预先算好
    //             SegPts[i, k] = [k·2^(SEG·i)]S（k < 2^SEG），之后每个点至多 SegK 次点加，
    //             代价是预计算要做 SegK·2^SEG 次点加。点数多时用后者
    BitsL := 0;
    while (LProd shr BitsL) > 0 do
      Inc(BitsL);
    SegN := CN_SEA_MATCH_SEG_SIZE;
    SegK := (BitsL + CN_SEA_MATCH_SEG_BITS - 1) div CN_SEA_MATCH_SEG_BITS;
    UseSeg := (SegK >= 2) and (BabyCnt * (BitsL div 2) > SegK * SegN + BabyCnt * SegK);
    if not UseSeg then
    begin
      // Tab[I] = [2^I]S
      SetLength(TabX, BitsL);
      SetLength(TabY, BitsL);
      for I := 0 to BitsL - 1 do
      begin
        TabX[I] := FSeaBigNumberPool.Obtain;
        TabY[I] := FSeaBigNumberPool.Obtain;
      end;
      BigNumberCopy(TabX[0], SaX);
      BigNumberCopy(TabY[0], SaY);
      for I := 1 to BitsL - 1 do
      begin
        BigNumberCopy(GX, TabX[I - 1]);
        BigNumberCopy(GY, TabY[I - 1]);
        GZ.SetOne;
        SeaVTJacobianDouble(GX, GY, GZ, A, P);
        if not ToAffine(GX, GY, GZ, TabX[I], TabY[I]) then
        begin
          // [2^I]S = O，S 的阶是 2 的幂，太小
          Fallback := True;
          Exit;
        end;
      end;
    end
    else
    begin
      // 分段表
      SetLength(SegPts, SegK * SegN * 2);
      for I := 0 to SegK * SegN * 2 - 1 do
      begin
        SegPts[I] := FSeaBigNumberPool.Obtain;
        SegPts[I].SetZero;
      end;
      for KI := 0 to SegK - 1 do
      begin
        // 这一段的基点 [2^(SEG·KI)]S
        if KI = 0 then
        begin
          BigNumberCopy(GX, SaX);
          BigNumberCopy(GY, SaY);
        end
        else
        begin
          BigNumberSetWord(Tmp, SegN);
          SeaJacMulAffine(Tmp, SGX2, SGY2, GX, GY, GZ, A, P);
          if not ToAffine(GX, GY, GZ, GX, GY) then
          begin
            Fallback := True;                   // 基点是无穷远点，S 的阶太小
            Exit;
          end;
        end;
        // 下一段的基点是这一段的 2^SEG 倍
        if KI = 0 then
        begin
          BigNumberCopy(SGX2, GX);
          BigNumberCopy(SGY2, GY);
        end;
        // SegPts[KI, k] = [k]·基点，k = 0, 1, ...：雅可比坐标逐步加上基点，每一批一起求逆
        RZ2.SetZero;
        J0 := 0;
        while J0 < SegN do
        begin
          Cnt := SegN - J0;
          if Cnt > CS then
            Cnt := CS;
          for M := 0 to Cnt - 1 do
          begin
            BigNumberCopy(Chunk[M], RZ2X);
            BigNumberCopy(Chunk[CS + M], RZ2Y);
            BigNumberCopy(Chunk[2 * CS + M], RZ2);
            if RZ2.IsZero then
            begin
              BigNumberCopy(RZ2X, GX);
              BigNumberCopy(RZ2Y, GY);
              RZ2.SetOne;
            end
            else
              SeaJacAddAffine(RZ2X, RZ2Y, RZ2, GX, GY, A, P, D1, D2, D3, D4, D5, D6, D7, D8, D9);
          end;
          SeaBatchInvert(Chunk, 2 * CS, Cnt, P);
          for M := 0 to Cnt - 1 do
          begin
            Hit := (KI * SegN + J0 + M) * 2;
            if Chunk[2 * CS + M].IsZero then
            begin
              if J0 + M > 0 then
              begin
                // k 不是 0 而这点是无穷远点：基点的阶太小
                Fallback := True;
                Exit;
              end;
              Continue;                          // k = 0 是无穷远点，坐标留作 (0, 0)
            end;
            BigNumberDirectMulMod(Tmp2, Chunk[2 * CS + M], Chunk[2 * CS + M], P);
            BigNumberDirectMulMod(Tmp, Chunk[M], Tmp2, P);
            BigNumberCopy(SegPts[Hit], Tmp);
            BigNumberDirectMulMod(Tmp2, Tmp2, Chunk[2 * CS + M], P);
            BigNumberDirectMulMod(Tmp, Chunk[CS + M], Tmp2, P);
            BigNumberCopy(SegPts[Hit + 1], Tmp);
          end;
          J0 := J0 + Cnt;
        end;
      end;
    end;

    // 小步表：[r]S 的 x 坐标。r = 0 对应无穷远点，不放进表，单独记下来（HasZero）
    {$IFDEF SEA_TRACE} T0 := Now; {$ENDIF}
    I := 0;
    while I < BabyCnt do
    begin
      Cnt := BabyCnt - I;
      if Cnt > CS then
        Cnt := CS;
      for M := 0 to Cnt - 1 do
      begin
        R := BabyRs[I + M];
        Chunk[2 * CS + M].SetZero;
        // r = 0 对应无穷远点，不放进表
        if R <> 0 then
        if not UseSeg then
          // [r]S = 各个 [2^j]S 之和
          for Bit := 0 to BitsL - 1 do
          begin
            if ((R shr Bit) and 1) = 0 then
              Continue;
            if Chunk[2 * CS + M].IsZero then
            begin
              BigNumberCopy(Chunk[M], TabX[Bit]);
              BigNumberCopy(Chunk[CS + M], TabY[Bit]);
              Chunk[2 * CS + M].SetOne;
            end
            else
              SeaJacAddAffine(Chunk[M], Chunk[CS + M], Chunk[2 * CS + M],
                TabX[Bit], TabY[Bit], A, P, D1, D2, D3, D4, D5, D6, D7, D8, D9);
          end
        else
          // [r]S = 各段的表点之和
          for Bit := 0 to SegK - 1 do
          begin
            Hit := ((R shr (CN_SEA_MATCH_SEG_BITS * Bit)) and (SegN - 1)) * 2;
            if Hit = 0 then
              Continue;
            if Chunk[2 * CS + M].IsZero then
            begin
              BigNumberCopy(Chunk[M], SegPts[Bit * SegN * 2 + Hit]);
              BigNumberCopy(Chunk[CS + M], SegPts[Bit * SegN * 2 + Hit + 1]);
              Chunk[2 * CS + M].SetOne;
            end
            else
              SeaJacAddAffine(Chunk[M], Chunk[CS + M], Chunk[2 * CS + M],
                SegPts[Bit * SegN * 2 + Hit], SegPts[Bit * SegN * 2 + Hit + 1],
                A, P, D1, D2, D3, D4, D5, D6, D7, D8, D9);
          end;
      end;
      SeaBatchInvert(Chunk, 2 * CS, Cnt, P);
      for M := 0 to Cnt - 1 do
      begin
        if Chunk[2 * CS + M].IsZero then
          if BabyRs[I + M] = 0 then
            Continue                        // 无穷远点，不放进表
          else
          begin
            // r 不是 0 而 [r]S = O：S 的阶小于 L，表里的 x 坐标会大量重复
            Fallback := True;
            Exit;
          end;
        BigNumberDirectMulMod(Tmp2, Chunk[2 * CS + M], Chunk[2 * CS + M], P);
        BigNumberDirectMulMod(Tmp, Chunk[M], Tmp2, P);
        BigNumberToBinary(Tmp, PAnsiChar(@BabyX[(I + M) * NB]), NB);
        Hit := Integer(SeaHashX(PAnsiChar(@BabyX[(I + M) * NB]), NB)) and Mask;
        while Slot[Hit] >= 0 do
          Hit := (Hit + 1) and Mask;
        Slot[Hit] := I + M;
      end;
      I := I + Cnt;
    end;
    {$IFDEF SEA_TRACE}
    _SeaT('[Match] baby table: %d points in %d ms', [BabyCnt, Round((Now - T0) * 86400000)]);
    T0 := Now;
    Hits := 0;
    Tries := 0;
    {$ENDIF}

    // 大步的范围与原来的搜索相同：t = t_E + (r + j·L)·M_E 要覆盖整个 Hasse 区间
    BigNumberSetInt64(Tmp, LProd);
    BigNumberMul(Tmp, Tmp, M_E);                // L·M_E
    BigNumberCopy(Tmp2, QMax);
    BigNumberAdd(Tmp2, Tmp2, Tmp2);              // 2·QMax
    BigNumberAdd(Tmp2, Tmp2, Tmp);               // + L·M_E
    BigNumberAdd(Tmp2, Tmp2, M_E);               // + M_E
    BigNumberDiv(Tmp2, nil, Tmp2, Tmp);
    GiantMax := BigNumberGetInt64(Tmp2);
    VerifyFound := False;
    Done := False;
    Ambiguous := False;
    for Dir := 0 to 1 do
    begin
      // 大步点 G = Q -/+ [j]SG。Dir 为 0 时 k = ±r + j·L，为 1 时 k = ±r - j·L
      BigNumberCopy(GX, QX);
      BigNumberCopy(GY, QY);
      BigNumberCopy(GZ, QZ);
      J0 := 0;
      if Dir = 1 then
      begin
        J0 := 1;
        SeaJacAddAffine(GX, GY, GZ, SGX, SGY, A, P, D1, D2, D3, D4, D5, D6, D7, D8, D9);
      end;
      GiantSize := J0;
      while (GiantSize <= GiantMax) and not Done do
      begin
        // 这一批的点数：至多 CS 个。先在 Int64 里比较再赋给 Cnt，GiantMax 比 MaxInt 大时
        // GiantMax - GiantSize + 1 会溢出 Integer
        if GiantMax - GiantSize >= CS then
          Cnt := CS
        else
          Cnt := GiantMax - GiantSize + 1;
        JBase := GiantSize;
        for M := 0 to Cnt - 1 do
        begin
          BigNumberCopy(Chunk[M], GX);
          BigNumberCopy(Chunk[CS + M], GY);
          BigNumberCopy(Chunk[2 * CS + M], GZ);
          if Dir = 0 then
            SeaJacAddAffine(GX, GY, GZ, SGX, NSGY, A, P, D1, D2, D3, D4, D5, D6, D7, D8, D9)
          else
            SeaJacAddAffine(GX, GY, GZ, SGX, SGY, A, P, D1, D2, D3, D4, D5, D6, D7, D8, D9);
        end;
        SeaBatchInvert(Chunk, 2 * CS, Cnt, P);
        for M := 0 to Cnt - 1 do
        begin
          if Done then
            Break;
          GiantSize := JBase + M;
          if Chunk[2 * CS + M].IsZero then
          begin
            // 无穷远点：只对应 r = 0
            if HasZero then
            begin
              R := 0;
              if Dir = 0 then
                TryK(1, 1)
              else
                TryK(1, -1);
            end;
          end
          else
          begin
            BigNumberDirectMulMod(Tmp2, Chunk[2 * CS + M], Chunk[2 * CS + M], P);
            BigNumberDirectMulMod(Tmp, Chunk[M], Tmp2, P);
            BigNumberToBinary(Tmp, PAnsiChar(@Buf[0]), NB);
            I := -1;
            while True do
            begin
              I := NextX(I);
              if I < 0 then
                Break;
              {$IFDEF SEA_TRACE} Inc(Hits); {$ENDIF}
              R := BabyRs[I];
              if Dir = 0 then
              begin
                TryK(1, 1);
                TryK(-1, 1);
              end
              else
              begin
                TryK(1, -1);
                TryK(-1, -1);
              end;
            end;
          end;
        end;
        GiantSize := JBase + Cnt;
      end;
    end;
    {$IFDEF SEA_TRACE}
    _SeaT('[Match] giant steps done: %d steps, %d hits, %d candidates checked in %d ms',
      [2 * GiantMax, Hits, Tries, Round((Now - T0) * 86400000)]);
    {$ENDIF}
    Result := VerifyFound and not Ambiguous;
  finally
    for I := 0 to High(TabX) do
      FSeaBigNumberPool.Recycle(TabX[I]);
    for I := 0 to High(SegPts) do
      FSeaBigNumberPool.Recycle(SegPts[I]);
    for I := 0 to High(TabY) do
      FSeaBigNumberPool.Recycle(TabY[I]);
    for I := 0 to High(Chunk) do
      FSeaBigNumberPool.Recycle(Chunk[I]);
    FSeaBigNumberPool.Recycle(D9);
    FSeaBigNumberPool.Recycle(D8);
    FSeaBigNumberPool.Recycle(D7);
    FSeaBigNumberPool.Recycle(D6);
    FSeaBigNumberPool.Recycle(D5);
    FSeaBigNumberPool.Recycle(D4);
    FSeaBigNumberPool.Recycle(D3);
    FSeaBigNumberPool.Recycle(D2);
    FSeaBigNumberPool.Recycle(D1);
    FSeaBigNumberPool.Recycle(K);
    FSeaBigNumberPool.Recycle(AbsT);
    FSeaBigNumberPool.Recycle(T);
    FSeaBigNumberPool.Recycle(Tmp2);
    FSeaBigNumberPool.Recycle(Tmp);
    FSeaBigNumberPool.Recycle(RZ2);
    FSeaBigNumberPool.Recycle(RZ2Y);
    FSeaBigNumberPool.Recycle(RZ2X);
    FSeaBigNumberPool.Recycle(SGY2);
    FSeaBigNumberPool.Recycle(SGX2);
    FSeaBigNumberPool.Recycle(NSGY);
    FSeaBigNumberPool.Recycle(SGY);
    FSeaBigNumberPool.Recycle(SGX);
    FSeaBigNumberPool.Recycle(SaY);
    FSeaBigNumberPool.Recycle(SaX);
    FSeaBigNumberPool.Recycle(GZ);
    FSeaBigNumberPool.Recycle(GY);
    FSeaBigNumberPool.Recycle(GX);
    FSeaBigNumberPool.Recycle(QZ);
    FSeaBigNumberPool.Recycle(QY);
    FSeaBigNumberPool.Recycle(QX);
    FSeaBigNumberPool.Recycle(PY);
    FSeaBigNumberPool.Recycle(PX);
  end;
end;

function CnSeaCombineElkiesAtkin(Res: TCnBigNumber;
  ElkiesTraces, ElkiesModuli: TCnInt64List;
  AtkinInfos: TObjectList;
  A, B, P: TCnBigNumber): Boolean;
var
  I, K: Integer;
  M_E, T_E: TCnBigNumber;
  QMax, QTmp, Tmp, T: TCnBigNumber;
  N: Integer;
  Found, Verified, VerifyFound, UseBSGS: Boolean;
  TMod: Int64;
  AtkinFilterRatio, E_fp_Log2, WorkOld, WorkNew: Double;
  GiantMax0: Int64;
  LBits: Integer;
  UseMatch, MatchFallback: Boolean;
  LVal, L1Val, InvME64: Int64;
  BestIdx, Dir: Integer;
  // 多素数 CRT 选取
  SelIdx: array[0..63] of Integer;
  SelL: array[0..63] of Int64;
  SelC: array[0..63] of Integer;
  SelCount, SelMaxLoop: Integer;
  SelMaxBaby: Int64;
  SelBestR, SelR: Double;
  SelFound: Boolean;
  SelK, SelJ: Integer;
  SelPrev: Int64;
  CRT_LProd, CRT_Lk, CRT_InvMk, CRT_TModK, CRT_R2, CRT_R1, CRT_Diff: Int64;
  CRTOldCnt: Integer;
  S1, S2: TCnInt64List;  // CRT 临时列表

  // Int64 预计算
  RmL: array of Integer;
  RmTE: array of Integer;       // T_E mod L（只读）
  RmGS: array of Integer;
  RmBaby0: array of Integer;
  RmBase: array of Integer;     // 各方向的 base_t mod L（临时变量）
  RmLUT: array of Boolean;      // 展平的一维 O(1) 成员查找表
  RmLUTOff: array of Integer;   // RmLUT 的行起始偏移
  BabyMod1D: array of Integer;  // 展平存储：[K * BabyCnt + I]
  RmOrder: array of Integer;
  TmpI, J: Integer;
  BabyCnt: Integer;
  Survive: array of Boolean;
  RmCount, RmIdx: Integer;
  RmSkp: Boolean;
  RmTModL, RmBm, RmLk, RmBaseK: Integer;
  RmBm64: Int64;

  // BSGS 变量
  BabyRs: TCnInt64List;
  GStep, BaseT, Threshold: TCnBigNumber;
  GiantSize, GiantMax {$IFDEF SEA_TRACE}, SurvCnt {$ENDIF}: Int64;
begin
  Result := False;
  VerifyFound := False;
  M_E := nil;
  T_E := nil;
  QMax := nil;
  QTmp := nil;
  Tmp := nil;
  T := nil;
  GStep := nil;
  BaseT := nil;
  Threshold := nil;
  BabyRs := nil;

  try
    M_E := FSeaBigNumberPool.Obtain;
    T_E := FSeaBigNumberPool.Obtain;
    QMax := FSeaBigNumberPool.Obtain;
    QTmp := FSeaBigNumberPool.Obtain;
    Tmp := FSeaBigNumberPool.Obtain;
    T := FSeaBigNumberPool.Obtain;
    GStep := FSeaBigNumberPool.Obtain;
    BaseT := FSeaBigNumberPool.Obtain;
    Threshold := FSeaBigNumberPool.Obtain;

    // 对 Elkies 结果做 CRT
    if ElkiesTraces.Count > 0 then
    begin
      if not BigNumberChineseRemainderTheorem(T_E, ElkiesTraces, ElkiesModuli) then
        Exit;
      M_E.SetOne;
      for I := 0 to ElkiesModuli.Count - 1 do
      begin
        QTmp.SetInt64(ElkiesModuli[I]);
        BigNumberMul(M_E, M_E, QTmp);
      end;
    end
    else
    begin
      T_E.SetZero;
      M_E.SetOne;
    end;

    // Hasse 界：|t| <= 2*sqrt(p)。用 2*(sqrt(p)+1) 作为安全冗余。
    BigNumberSqrt(QMax, P);
    QMax.AddWord(1);
    BigNumberMulWord(QMax, 2);

    if ElkiesTraces.Count > 0 then
    begin
      // Elkies 模数的乘积已经超过 Hasse 区间的长度 2*QMax 时，区间内只有一个数
      // 与 t_E 模 M_E 同余，真实的迹必然是它，不必再枚举 Atkin 候选。
      // （最终的点验证由调用者统一做。）
      BigNumberAdd(Tmp, QMax, QMax);
      if BigNumberCompare(M_E, Tmp) > 0 then
      begin
        BigNumberCopy(Res, T_E);                 // T_E 在 [0, M_E) 内
        BigNumberCopy(QTmp, Res);
        if QTmp.IsNegative then
          QTmp.Negate;
        if BigNumberCompare(QTmp, QMax) > 0 then
          BigNumberSub(Res, Res, M_E);
        Result := True;
        Exit;
      end;
    end;

    // 搜索范围：t = t_E + k*M_E 必须落在 [-QMax, QMax] 内。
    // 由于 t_E ∈ [0, M_E)，k 最多覆盖 ceil(2*QMax/M_E)+1 个值。
    // 候选总数 = floor(2*QMax / M_E) + 1
    BigNumberAdd(Tmp, QMax, QMax);         // Tmp = 2*QMax
    BigNumberDiv(Tmp, nil, Tmp, M_E);      // Tmp = floor(2*QMax / M_E)

    // 原先在预期误报 E_fp < 0.25 时跳过点验证，直接采信第一个通过 Atkin 过滤的
    // 候选。但 E_fp 只是统计估计，一旦某个素数的候选集本身有误，跳过验证就会
    // 返回错误的阶，所以现在每个通过过滤的候选都做点验证，估计值只用于跟踪输出。
    // 期望要通过点验证的候选数 E_fp：候选总数 2QMax/M_E 乘上各 Atkin 素数的候选集占的比例
    AtkinFilterRatio := 1.0;
    for I := 0 to AtkinInfos.Count - 1 do
      AtkinFilterRatio := AtkinFilterRatio *
        (TCnSeaAtkinInfo(AtkinInfos[I]).PossibleTraces.Count /
         TCnSeaAtkinInfo(AtkinInfos[I]).L);
    // log2(E_fp) ≈ bits(2*QMax) - bits(M_E) + log2(AtkinFilterRatio)
    E_fp_Log2 := (BigNumberGetBitsCount(QMax) + 1) - BigNumberGetBitsCount(M_E) +
                 Ln(AtkinFilterRatio) / Ln(2.0);
    {$IFDEF SEA_TRACE}
    _SeaT('[Combine] E_fp_log2=%.1f AtkinRatio=%.6e', [E_fp_Log2, AtkinFilterRatio]);
    {$ENDIF}

    // 用 BigNumber 比较决定暴力 vs BSGS。
    // 避免 M_E 相对 QMax 较小时 Int64 溢出。
    BigNumberSetWord(QTmp, CN_SEA_BSGS_THRESHOLD);
    if BigNumberCompare(Tmp, QTmp) > 0 then
      UseBSGS := True
    else
    begin
      N := Integer(BigNumberGetInt64(Tmp)) + 1;
      UseBSGS := False;
    end;

    {$IFDEF SEA_TRACE}
    if UseBSGS then
      _SeaT('[Combine] BSGS mode, N~%s', ['TOO_LARGE'])
    else
      _SeaT('[Combine] BruteForce mode, N=%d', [N]);
    {$ENDIF}

    {$IFDEF SEA_TRACE2} _SeaT('[Dbg] T_E=%s M_E=%s QMax=%s N=%d UseBSGS=%d', [T_E.ToDec, M_E.ToDec, QMax.ToDec, N, Ord(UseBSGS)]); {$ENDIF}
    if not UseBSGS then
    begin
      // ---- 暴力搜索：t = t_E + k*M_E，其中 k = -N..N ----
      Found := False;
      for K := -N to N do
      begin
        BigNumberSetInt64(Tmp, K);
        BigNumberMul(Tmp, Tmp, M_E);
        BigNumberAdd(T, T_E, Tmp);

        // 检查 Hasse 界
        BigNumberCopy(QTmp, T);
        if QTmp.IsNegative then QTmp.Negate;
        if BigNumberCompare(QTmp, QMax) > 0 then Continue;

        // 检查所有 Atkin 约束条件
        Found := True;
        for I := 0 to AtkinInfos.Count - 1 do
        begin
          LVal := TCnSeaAtkinInfo(AtkinInfos[I]).L;
          TMod := BigNumberModWord(T, LVal);
          if T.IsNegative then
            TMod := (LVal - TMod) mod LVal;
          if TCnSeaAtkinInfo(AtkinInfos[I]).PossibleTraces.IndexOf(TMod) < 0 then
          begin
            Found := False;
            Break;
          end;
        end;

        if Found then
        begin
          {$IFDEF SEA_TRACE2} _SeaT('[Dbg] Candidate K=%d T=%s', [K, T.ToDec]); {$ENDIF}
          Verified := SeaVerifyTrace(A, B, P, T);
          {$IFDEF SEA_TRACE2} _SeaT('[Dbg] Verify=%d', [Ord(Verified)]); {$ENDIF}
          if Verified then
          begin
            if not VerifyFound then
            begin
              BigNumberCopy(Res, T);
              VerifyFound := True;
              // 能证明没有第二个迹也通过验证时就不用再往下找了
              if SeaTraceUnique(A, B, P, T) then
                Break;
            end
            else if BigNumberCompare(Res, T) <> 0 then
            begin
              // 另一个不同的迹也通过了点验证（曲线上所有点的阶都同时整除
              // p+1-t 与 p+1-t' 时会这样），无法判定哪一个是真的迹
              {$IFDEF SEA_TRACE}
              _SeaT('[Combine] ambiguous: both %s and %s pass verification', [Res.ToDec, T.ToDec]);
              {$ENDIF}
              Result := False;
              Exit;
            end;
          end;
        end;
      end;
      Result := VerifyFound;
    end
    else
    begin
      // ---- BSGS（小步-大步）搜索 ----
      //
      // 目标：寻找满足以下条件的 k，使 t = t_E + k*M_E：
      //   (a) |t| <= QMax（Hasse 界）
      //   (b) 对每个 Atkin 素数 L_i，t mod L_i 属于 PossibleTraces[i]
      //   (c) [p+1-t]P = O（点验证）
      //
      // 选取选择率最高的 Atkin 素数 L_1（最小 |S_1|/L_1）。
      // 对 S_1 中的每个候选 s，约束 t ≡ s (mod L_1) 给出：
      //   k = (s - t_E) * M_E^{-1}  (mod L_1)
      // 令 r_s 为此值取在 [0, L_1) 中。则 k = j*L_1 + r_s，j 为整数。
      //
      // 小步：预计算 S_1 中所有 s 对应的 {r_s}（最多 |S_1| 个值，< L_1）。
      // 大步：GStep = L_1 * M_E。迭代 j = 0, ±1, ±2, ...
      //   base_t(j) = t_E + j * GStep
      //   t = base_t + r_s * M_E，对每个 r_s
      //   检查 Hasse 界 + 剩余 Atkin 约束 + 验证。
      //
      // 复杂度：O(|S_1| * 2*QMax / (L_1*M_E)) = O((|S_1|/L_1) * N)
      // 相对暴力的加速因子：L_1 / |S_1|。

      // ---- 自适应多素数 CRT BSGS ----
      // 贪心策略：选取 |S|/L 比值最小的素数。
      // 当小步 > 5000 或 L_prod > 2^60 时停止。
      SelCount := 0; CRT_LProd := 1;
      SelMaxLoop := 6; SelMaxBaby := CN_SEA_MAX_BABY_STEPS;
      // 大域（224 位及以上）：Atkin 素数较多，放宽小步上限，最多选择
      // Count-3 个素数，以大幅减少大步次数。
      // 小域（192 位及以下）：保持原有行为不变。
      if AtkinInfos.Count >= 17 then
      begin
        SelMaxLoop := AtkinInfos.Count - 3;
        SelMaxBaby := CN_SEA_MAX_BABY_STEPS_BIG;
      end;
      while (SelCount < SelMaxLoop) do
      begin
        BestIdx := -1; SelBestR := 1e99;
        for K := 0 to AtkinInfos.Count - 1 do
        begin
          SelFound := False;
          for SelJ := 0 to SelCount - 1 do
            if K = SelIdx[SelJ] then begin SelFound := True; Break; end;
          if SelFound then Continue;
          SelR := TCnSeaAtkinInfo(AtkinInfos[K]).PossibleTraces.Count /
                  TCnSeaAtkinInfo(AtkinInfos[K]).L;
          if SelR < SelBestR then begin SelBestR := SelR; BestIdx := K; end;
        end;
        if BestIdx < 0 then Break;

        // 在提交前先检查小步上限
        SelC[SelCount] := TCnSeaAtkinInfo(AtkinInfos[BestIdx]).PossibleTraces.Count;
        SelPrev := 1; for SelJ := 0 to SelCount do SelPrev := SelPrev * SelC[SelJ];
        if (SelCount > 0) and (SelPrev > SelMaxBaby) then Break;
        // Int64 安全性：L_prod < 2^60
        if (SelCount > 0) and (CRT_LProd > CN_SEA_MAX_CRT_L_PRODUCT div TCnSeaAtkinInfo(AtkinInfos[BestIdx]).L) then Break;
        // 确认提交
        SelIdx[SelCount] := BestIdx;
        SelL[SelCount] := TCnSeaAtkinInfo(AtkinInfos[BestIdx]).L;
        CRT_LProd := CRT_LProd * SelL[SelCount];
        Inc(SelCount);
      end;
      if SelCount = 0 then Exit;
      L1Val := SelL[0];
      BestIdx := SelIdx[0];

      // ---- 构建 CRT 小步表 ----
      BabyRs := TCnInt64List.Create;
      // 步骤 1：r mod L1
      QTmp.SetInt64(L1Val);
      BigNumberModularInverse(Tmp, M_E, QTmp);
      InvME64 := BigNumberModWord(Tmp, L1Val);
      TMod := BigNumberModWord(T_E, L1Val);
      if T_E.IsNegative then TMod := (L1Val - TMod) mod L1Val;
      S1 := TCnSeaAtkinInfo(AtkinInfos[BestIdx]).PossibleTraces;
      for I := 0 to S1.Count - 1 do
        BabyRs.Add( ((S1[I] - TMod + L1Val) mod L1Val * InvME64) mod L1Val );
      CRT_LProd := L1Val;

      // 步骤2..N：迭代 CRT 折叠
      for SelK := 1 to SelCount - 1 do
      begin
        CRT_Lk := SelL[SelK];
        QTmp.SetInt64(CRT_Lk);
        BigNumberModularInverse(Tmp, M_E, QTmp);
        CRT_InvMk := BigNumberModWord(Tmp, CRT_Lk);
        CRT_TModK := BigNumberModWord(T_E, CRT_Lk);
        if T_E.IsNegative then CRT_TModK := (CRT_Lk - CRT_TModK) mod CRT_Lk;

        S2 := TCnSeaAtkinInfo(AtkinInfos[SelIdx[SelK]]).PossibleTraces;
        CRTOldCnt := BabyRs.Count;
        for I := 0 to S2.Count - 1 do
        begin
          CRT_R2 := ((S2[I] - CRT_TModK + CRT_Lk) mod CRT_Lk * CRT_InvMk) mod CRT_Lk;
          for SelJ := 0 to CRTOldCnt - 1 do
          begin
            CRT_R1 := BabyRs[SelJ];
            CRT_Diff := (CRT_R2 - CRT_R1) mod CRT_Lk;
            if CRT_Diff < 0 then CRT_Diff := CRT_Diff + CRT_Lk;
            CRT_Diff := Int64NonNegativeMulMod(CRT_Diff,
              CnInt64ModularInverse2(CRT_LProd mod CRT_Lk, CRT_Lk), CRT_Lk);
            BabyRs.Add(CRT_R1 + CRT_Diff * CRT_LProd);
          end;
        end;
        BabyRs.DeleteLow(CRTOldCnt);
        CRT_LProd := CRT_LProd * CRT_Lk;
      end;

      // 大步 = CRT_LProd * M_E
      BigNumberSetInt64(Tmp, CRT_LProd);
      BigNumberMul(GStep, Tmp, M_E);

      // 阈值 = QMax + (CRT_LProd - 1) * M_E
      // 实际阈值取 2 * QMax，以覆盖完整 Hasse 范围 [-QMax, QMax] 的正、负方向。
      // 之前的 QMax + (CRT_LProd-1)*M_E
      // 只覆盖正方向；负方向少了约 T_E+M_E，
      // 导致 GiantMax 少 1 步，从而可能漏掉正确的迹。
      BigNumberAdd(Threshold, QMax, QMax);
      BigNumberSetInt64(Tmp, CRT_LProd);
      BigNumberSubWord(Tmp, 1);                   // CRT_LProd - 1
      BigNumberMul(Tmp, Tmp, M_E);                // (CRT_LProd - 1) * M_E
      BigNumberAdd(Threshold, Threshold, Tmp);    // + (CRT_LProd - 1) * M_E
      BigNumberAdd(Threshold, Threshold, M_E);    // + M_E（安全余量）

      // ---- 选择搜索方式 ----
      // 下面原来的搜索是：每个大步用剩余 Atkin 素数的约束去筛小步，筛剩下的候选逐个做点验证。
      // 候选多时这样要验证几百万次，改用点的表来做（见 SeaBsgsMatchTrace）。以模乘为单位估计
      // 两种搜索的工作量：筛的一次迭代约为 1/20 次模乘，一次点验证约 3000 次；
      // 原来的搜索找到迹并且能证明唯一时就不再往下走，平均只走一半
      BigNumberDiv(QTmp, nil, Threshold, GStep);
      GiantMax0 := BigNumberGetInt64(QTmp);
      LBits := 0;
      while (CRT_LProd shr LBits) > 0 do
        Inc(LBits);
      WorkOld := 0.0;
      WorkNew := 0.0;
      UseMatch := False;
      if BabyRs.Count > 0 then
      begin
        WorkOld := GiantMax0 * BabyRs.Count * (AtkinInfos.Count - SelCount) / 20.0 +
                   Exp(E_fp_Log2 * Ln(2.0)) * 1500.0;
        WorkNew := BabyRs.Count * (0.5 * LBits * 9.0 + 7.0) + 2.0 * GiantMax0 * 16.0;
        UseMatch := WorkNew * CN_SEA_MATCH_MARGIN < WorkOld;
      end;
      {$IFDEF SEA_BSGS_DEBUG}
      if SeaBsgsMatchMode = 1 then
        UseMatch := True
      else if SeaBsgsMatchMode = 2 then
        UseMatch := False;
      {$ENDIF}
      {$IFDEF SEA_TRACE}
      _SeaT('[Combine] work: sieve %.3g, point table %.3g -> use point table: %d',
        [WorkOld, WorkNew, Ord(UseMatch)]);
      {$ENDIF}
      if UseMatch then
      begin
        MatchFallback := False;
        Result := SeaBsgsMatchTrace(Res, A, B, P, T_E, M_E, QMax, BabyRs, CRT_LProd,
          AtkinInfos, SelIdx, SelCount, MatchFallback);
        if not MatchFallback then
          Exit;
        {$IFDEF SEA_TRACE} _SeaT('[Combine] point of low order, fall back to the sieve search', []); {$ENDIF}
      end;

      // ---- Int64 预计算：剩余 Atkin 约束 ----
      // 为每个素数构建 O(1) 查找表，以快速检查成员关系
      RmCount := 0;
      for I := 0 to AtkinInfos.Count - 1 do
      begin
        RmSkp := False;
        for SelJ := 0 to SelCount - 1 do
          if I = SelIdx[SelJ] then begin RmSkp := True; Break; end;
        if not RmSkp then Inc(RmCount);
      end;
      SetLength(RmOrder, RmCount);

      // 第一遍：填充 RmL 和候选列表
      RmIdx := 0;
      for I := 0 to AtkinInfos.Count - 1 do
      begin
        RmSkp := False;
        for SelJ := 0 to SelCount - 1 do
          if I = SelIdx[SelJ] then begin RmSkp := True; Break; end;
        if not RmSkp then begin RmOrder[RmIdx] := I; Inc(RmIdx); end;
      end;
      for J := 1 to RmCount - 1 do
      begin
        TmpI := RmOrder[J];
        K := J - 1;
        while (K >= 0) and
              (TCnSeaAtkinInfo(AtkinInfos[RmOrder[K]]).PossibleTraces.Count *
               TCnSeaAtkinInfo(AtkinInfos[TmpI]).L >
               TCnSeaAtkinInfo(AtkinInfos[TmpI]).PossibleTraces.Count *
               TCnSeaAtkinInfo(AtkinInfos[RmOrder[K]]).L) do
        begin
          RmOrder[K + 1] := RmOrder[K];
          Dec(K);
        end;
        RmOrder[K + 1] := TmpI;
      end;
      SetLength(RmL, RmCount); SetLength(RmTE, RmCount);
      SetLength(RmGS, RmCount); SetLength(RmBaby0, RmCount);
      SetLength(RmBase, RmCount);
      for SelJ := 0 to RmCount - 1 do
      begin
        I := RmOrder[SelJ];
        RmL[SelJ] := Integer(TCnSeaAtkinInfo(AtkinInfos[I]).L);
        RmTModL := Integer(BigNumberModWord(T_E, RmL[SelJ]));
        if T_E.IsNegative then RmTModL := (RmL[SelJ] - RmTModL) mod RmL[SelJ];
        RmTE[SelJ] := RmTModL;
        RmGS[SelJ] := Integer(BigNumberModWord(GStep, RmL[SelJ]));
        RmBaby0[SelJ] := Integer(BigNumberModWord(M_E, RmL[SelJ]));
      end;
      // 从已知 L 值计算一维查找表偏移
      SetLength(RmLUTOff, RmCount + 1);
      RmLUTOff[0] := 0;
      for K := 0 to RmCount - 1 do
        RmLUTOff[K + 1] := RmLUTOff[K] + RmL[K] + 1;
      SetLength(RmLUT, RmLUTOff[RmCount]);
      for K := 0 to High(RmLUT) do RmLUT[K] := False;
      // 用候选值填充查找表 LUT
      for SelJ := 0 to RmCount - 1 do
      begin
        I := RmOrder[SelJ];
        S1 := TCnSeaAtkinInfo(AtkinInfos[I]).PossibleTraces;
        SelPrev := RmLUTOff[SelJ]; // 本行的起始偏移
        for J := 0 to S1.Count - 1 do
          RmLUT[SelPrev + Integer(S1[J])] := True;
      end;
      // 预计算 (BabyRs[i] * RmBaby0[k]) mod RmL[k] → 展开为一维数组
      BabyCnt := BabyRs.Count;
      SetLength(BabyMod1D, RmCount * BabyCnt);
      for K := 0 to RmCount - 1 do
      begin
        SelPrev := K * BabyCnt; // 行偏移
        for I := 0 to BabyCnt - 1 do
          BabyMod1D[SelPrev + I] :=
            Integer((BabyRs[I] * RmBaby0[K]) mod RmL[K]);
      end;

      // ---- Int64 优化的 BSGS 循环 ----
      // 预计算 MaxGiantSize = Threshold / GStep（Int64 安全的比较）
      BigNumberDiv(QTmp, nil, Threshold, GStep);
      GiantMax := BigNumberGetInt64(QTmp);
      {$IFDEF SEA_TRACE}
      _SeaT('[Combine] CRT %d primes, %d baby, %d remAtk, ~%d giant steps',
        [SelCount, BabyRs.Count, RmCount, GiantMax]);
      {$ENDIF}
      Found := False; GiantSize := 0;
      SetLength(Survive, BabyCnt);  // 循环外部一次性预分配
      {$IFDEF SEA_TRACE}
      _SeaT('[Combine] BSGS loop start', []);
      {$ENDIF}
      while True do
      begin
        {$IFDEF SEA_TRACE}
        if GiantSize = 0 then _SeaT('[Combine] step0 dir0 start', []);
        {$ENDIF}
        for Dir := 0 to 1 do
        begin
          if (Dir = 1) and (GiantSize = 0) then Continue;
          // 将 base_t mod 各个 L（Int64）暂存到 RmTE
          {$IFDEF SEA_TRACE}
          if GiantSize = 0 then _SeaT('[Combine] baset start', []);
          {$ENDIF}
          for I := 0 to RmCount - 1 do
          begin
            RmLk := RmL[I];
            RmBm64 := ((GiantSize mod RmLk) * RmGS[I]) mod RmLk;
            if Dir = 0 then RmBm64 := (RmTE[I] + RmBm64) mod RmLk
            else begin
              RmBm64 := (RmTE[I] - RmBm64) mod RmLk;
              if RmBm64 < 0 then RmBm64 := RmBm64 + RmLk;
            end;
            RmBase[I] := Integer(RmBm64);
          end;
          {$IFDEF SEA_TRACE}
          if GiantSize = 0 then _SeaT('[Combine] baset done, baby loop start count=%d', [BabyRs.Count]);
          {$ENDIF}

          // 过滤小步：对每个剩余 Atkin 素数，淘汰不满足其约束的小步。
          // 只有通过所有素数的小步才是候选，进入完整验证。
          // Survive 数组在循环外预分配以获得最佳性能。
          for I := 0 to BabyCnt - 1 do Survive[I] := True;

          for K := 0 to RmCount - 1 do
          begin
            RmLk := RmL[K];
            SelPrev := K * BabyCnt; // BabyMod1D 中本行的起始位置
            RmBaseK := RmBase[K];  // 对当前素数取模后的 base
            RmTModL := RmLUTOff[K];
            for I := 0 to BabyCnt - 1 do
            begin
              if not Survive[I] then Continue;
              RmBm := RmBaseK + BabyMod1D[SelPrev + I];
              if RmBm >= RmLk then
                RmBm := RmBm - RmLk;
              if not RmLUT[RmTModL + RmBm] then
                Survive[I] := False;
            end;
          end;

          // 统计存活候选数，供跟踪输出
          {$IFDEF SEA_TRACE}
          if (GiantSize > 0) and (GiantSize mod 1000 = 0) then
          begin
            SurvCnt := 0;
            for I := 0 to BabyCnt - 1 do
              if Survive[I] then Inc(SurvCnt);
            _SeaT('[Combine] step %d/%d dir%d  survivors=%d', [GiantSize, GiantMax, Dir, SurvCnt]);
          end;
          {$ENDIF}

          // 检查存活的小步候选（极少发生）
          for I := 0 to BabyCnt - 1 do
          begin
            if not Survive[I] then
              Continue;
            BigNumberCopy(BaseT, T_E);
            BigNumberSetInt64(Tmp, GiantSize);
            BigNumberMul(Tmp, Tmp, GStep);
            if Dir = 0 then
              BigNumberAdd(BaseT, BaseT, Tmp)
            else
              BigNumberSub(BaseT, BaseT, Tmp);

            BigNumberSetInt64(Tmp, BabyRs[I]);
            BigNumberMul(Tmp, Tmp, M_E);
            BigNumberAdd(T, BaseT, Tmp);
            BigNumberCopy(QTmp, T);
            if QTmp.IsNegative then
              QTmp.Negate;

            if BigNumberCompare(QTmp, QMax) <= 0 then
            begin
              {$IFDEF SEA_TRACE}
              // _SeaT('[Combine] step %d verifying candidate...', [GiantSize]);
              {$ENDIF}
              if SeaVerifyTrace(A, B, P, T) then
              begin
                if not VerifyFound then
                begin
                  BigNumberCopy(Res, T);
                  {$IFDEF SEA_TRACE}
                  _SeaT('[Combine] step %d candidate OK.', [GiantSize]);
                  {$ENDIF}
                  VerifyFound := True;
                  // 能证明没有第二个迹也通过验证时就不用再往下找了
                  if SeaTraceUnique(A, B, P, T) then
                  begin
                    Result := True;
                    Exit;
                  end;
                end
                else if BigNumberCompare(Res, T) <> 0 then
                begin
                  // 另一个不同的迹也通过了点验证，无法判定哪一个是真的迹
                  {$IFDEF SEA_TRACE}
                  _SeaT('[Combine] ambiguous: both %s and %s pass verification', [Res.ToDec, T.ToDec]);
                  {$ENDIF}
                  Result := False;
                  Exit;
                end;
              end;

            end;
          end;
          {$IFDEF SEA_TRACE}
          if GiantSize = 0 then
            _SeaT('[Combine] baby loop done', []);
          {$ENDIF}
        end;
        {$IFDEF SEA_TRACE}
        if GiantSize = 0 then
          _SeaT('[Combine] step0 done, now loop', []);
        {$ENDIF}
        if GiantSize >= GiantMax then
          Break;
        Inc(GiantSize);
      end;
      Result := VerifyFound;
    end;
  finally
    BabyRs.Free;
    FSeaBigNumberPool.Recycle(Threshold);
    FSeaBigNumberPool.Recycle(BaseT);
    FSeaBigNumberPool.Recycle(GStep);
    FSeaBigNumberPool.Recycle(T);
    FSeaBigNumberPool.Recycle(Tmp);
    FSeaBigNumberPool.Recycle(QTmp);
    FSeaBigNumberPool.Recycle(QMax);
    FSeaBigNumberPool.Recycle(T_E);
    FSeaBigNumberPool.Recycle(M_E);
  end;
end;

initialization
  FSeaBigNumberPool := TCnBigNumberPool.Create;
  FSeaPolynomialPool := TCnBigNumberPolynomialPool.Create;
  FSeaRationalPolynomialPool := TCnBigNumberRationalPolynomialPool.Create;

finalization
  SeaVTFreeCache;
  FSeaRationalPolynomialPool.Free;
  FSeaPolynomialPool.Free;
  FSeaBigNumberPool.Free;

end.
