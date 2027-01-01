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

unit CnPaillier;
{* |<PRE>
================================================================================
* 软件名称：开发包基础库
* 单元名称：Paillier 算法实现单元
* 单元作者：CnPack 开发组 (master@cnpack.org)
* 备    注：本单元实现了 Int64 范围内以及大整数范围内的加法同态 Paillier 算法。
*
*           Paillier 加密的特性：俩明文各自加密后的结果相乘，乘积作为密文解开后
*           得到的结果是原始俩明文相加（加法同态），是协同密钥体制的基础。
*
*           概念：某整数针对 N 的阶，是该整数最小次方模 N 为 1 的那个次方数
*           阶必然能够整除和 N 互素的数量（欧拉函数），求阶可枚举欧拉函数的素因数。
*           如果阶等于 N 的欧拉函数，则说明该整数一路乘方模 N 下去能够覆盖 N 下
*           的所有互素内容，这个阶就是原根。

* 开发平台：Win7 + Delphi 5.0
* 兼容测试：暂未进行
* 本 地 化：该单元无需本地化处理
* 修改记录：2022.05.22 V1.0
*               创建单元
================================================================================
|</PRE>}

interface

{$I CnPack.inc}

uses
  SysUtils, Classes {$IFDEF MSWINDOWS}, Windows {$ENDIF},
  CnConsts, CnNative, CnBigNumber;

const
  CN_PAILLIER_DEFAULT_PRIMEBITS = 2048;
  {* Paillier 算法的默认素数位数}

  // 错误码
  ECN_PAILLIER_OK                      = ECN_OK;
  {* Paillier 系列错误码：无错误，值为 0}

  ECN_PAILLIER_ERROR_BASE              = ECN_CUSTOM_ERROR_BASE + $300;
  {* Paillier 系列错误码的基准起始值，为 ECN_CUSTOM_ERROR_BASE 加上 $300}

  ECN_PAILLIER_INVALID_INPUT           = ECN_PAILLIER_ERROR_BASE + 1;
  {* Paillier 错误码之输入为空或长度错误}
  ECN_PAILLIER_RANDOM_ERROR            = ECN_PAILLIER_ERROR_BASE + 2;
  {* Paillier 错误码之随机数相关错误}
  ECN_PAILLIER_INVALID_KEY             = ECN_PAILLIER_ERROR_BASE + 3;
  {* Paillier 错误码之密钥为空、非法或不匹配}
  ECN_PAILLIER_INTERNAL_ERROR          = ECN_PAILLIER_ERROR_BASE + 4;
  {* Paillier 错误码之内部大数运算失败}

type
  TCnInt64PaillierPrivateKey = packed record
  {* Int64 范围内的 Paillier 私钥}
    P: TUInt64;
    Q: TUInt64;              // 两个素数，为避免溢出，范围控制在 Integer 内
    Lambda: TUInt64;
    Mu: TUInt64;
  end;
  PCnInt64PaillierPrivateKey = ^TCnInt64PaillierPrivateKey;

  TCnInt64PaillierPublicKey = packed record
  {* Int64 范围内的 Paillier 公钥}
    N: TUInt64;              // 俩素数乘积
    G: TUInt64;
  end;
  PCnInt64PaillierPublicKey = ^TCnInt64PaillierPublicKey;

  TCnPaillierPrivateKey = class(TPersistent)
  {* 大数范围内的 Paillier 私钥}
  private
    FP: TCnBigNumber;
    FQ: TCnBigNumber;
    FMu: TCnBigNumber;
    FLambda: TCnBigNumber;
  public
    constructor Create; virtual;
    {* 构造函数}
    destructor Destroy; override;
    {* 析构函数}

    procedure Assign(Source: TPersistent); override;
    {* 从其他对象赋值而来。

       参数：
         Source: TPersistent                  - 欲从之赋值的源对象

       返回值：（无）
    }

    property P: TCnBigNumber read FP;
    {* 大素数一}
    property Q: TCnBigNumber read FQ;
    {* 大素数二}
    property Lambda: TCnBigNumber read FLambda;
    {* 大素数各自减一的乘积}
    property Mu: TCnBigNumber read FMu;
    {* 通过模逆元计算而来的 Mu}
  end;

  TCnPaillierPublicKey = class(TPersistent)
  {* 大数范围内的 Paillier 公钥}
  private
    FG: TCnBigNumber;
    FN: TCnBigNumber;
    FN2: TCnBigNumber;
  public
    constructor Create; virtual;
    {* 构造函数}
    destructor Destroy; override;
    {* 析构函数}

    procedure Assign(Source: TPersistent); override;
    {* 从其他对象赋值而来。

       参数：
         Source: TPersistent                  - 欲从之赋值的源对象

       返回值：（无）
    }

    property N: TCnBigNumber read FN;
    {* 俩素数乘积}
    property G: TCnBigNumber read FG;
    {* 俩素数乘积加一}
    property N2: TCnBigNumber read FN2;
    {* N 的平方，存着方便计算}
  end;

function CnGenerateInt64PaillierKeys(var PrivateKey: TCnInt64PaillierPrivateKey;
  var PublicKey: TCnInt64PaillierPublicKey): Boolean;
  {$IFDEF SUPPORT_DEPRECATED} deprecated; {$ENDIF}
{* 随机生成一对 Int64 范围内的 Paillier 公私钥，返回生成是否成功。

   参数：
     var PrivateKey: TCnInt64PaillierPrivateKey - 生成的 Paillier 私钥
     var PublicKey: TCnInt64PaillierPublicKey   - 生成的 Paillier 公钥

   返回值：Boolean                        - 返回生成是否成功
}

function CnInt64PaillierEncrypt(var PublicKey: TCnInt64PaillierPublicKey;
  Data: Int64; out Res: Int64; RandFactor: Int64 = 0): Boolean;
  {$IFDEF SUPPORT_DEPRECATED} deprecated; {$ENDIF}
{* Int64 范围内的 Paillier 公钥加密明文数据得到密文，返回加密是否成功。
   允许外部传入随机数，0 表示内部生成。

   参数：
     var PublicKey: TCnInt64PaillierPublicKey   - Paillier 公钥
     Data: Int64                                - 待加密的明文数据
     out Res: Int64                             - 输出的密文
     RandFactor: Int64                          - 随机数

   返回值：Boolean                        - 返回加密是否成功
}

function CnInt64PaillierDecrypt(var PrivateKey: TCnInt64PaillierPrivateKey;
  var PublicKey: TCnInt64PaillierPublicKey; EnData: Int64; out Res: Int64): Boolean;
  {$IFDEF SUPPORT_DEPRECATED} deprecated; {$ENDIF}
{* Int64 范围内的 Paillier 私钥解密密文数据得到明文，返回解密是否成功。

   参数：
     var PrivateKey: TCnInt64PaillierPrivateKey - Paillier 私钥
     var PublicKey: TCnInt64PaillierPublicKey   - Paillier 公钥
     EnData: Int64                              - 待解密的密文数据
     out Res: Int64                             - 输出的明文

   返回值：Boolean                        - 返回解密是否成功
}

function CnInt64PaillierAddPlain(Data1: Int64; Data2: Int64;
  var PublicKey: TCnInt64PaillierPublicKey): Int64;
  {$IFDEF SUPPORT_DEPRECATED} deprecated; {$ENDIF}
{* Int64 范围内 Paillier 加法同态的明文加法，内部是模 N 加。

   参数：
     Data1: Int64                               - 明文加数一
     Data2: Int64                               - 明文加数二
     var PublicKey: TCnInt64PaillierPublicKey   - Paillier 公钥

   返回值：Int64                          - 返回和
}

function CnInt64PaillierAddCipher(EnData1: Int64; EnData2: Int64;
  var PublicKey: TCnInt64PaillierPublicKey): Int64;
  {$IFDEF SUPPORT_DEPRECATED} deprecated; {$ENDIF}
{* Int64 范围内 Paillier 加法同态的密文加法，内部是模 N^2 乘。

   参数：
     EnData1: Int64                             - 密文乘数一
     EnData2: Int64                             - 密文乘数二
     var PublicKey: TCnInt64PaillierPublicKey   - Paillier 公钥

   返回值：Int64                          - 返回积
}

function CnGeneratePaillierKeys(PrivateKey: TCnPaillierPrivateKey;
  PublicKey: TCnPaillierPublicKey; PrimeBits: Integer = CN_PAILLIER_DEFAULT_PRIMEBITS): Boolean;
{* 随机生成一对大数范围内的 Paillier 公私钥，返回生成是否成功。

   参数：
     PrivateKey: TCnPaillierPrivateKey    - 生成的 Paillier 私钥
     PublicKey: TCnPaillierPublicKey      - 生成的 Paillier 公钥
     PrimeBits: Integer                   - 素数位数

   返回值：Boolean                        - 返回生成是否成功
}

function CnPaillierValidatePublicKey(PublicKey: TCnPaillierPublicKey): Boolean;
{* 校验大数 Paillier 公钥的基础合法性：N 为大于 1 的奇数，N2 等于 N 的平方，
   0 < G < N2 且 gcd(G, N) = 1。不验证 N 的半素数结构及 G 的阶条件。

   参数：
     PublicKey: TCnPaillierPublicKey    - 待校验的公钥

   返回值：Boolean                        - 返回校验是否通过
}

function CnPaillierValidatePrivateKey(PrivateKey: TCnPaillierPrivateKey;
  PublicKey: TCnPaillierPublicKey): Boolean;
{* 校验大数 Paillier 私钥与公钥的一致性：P、Q 为大于 1 的奇整数且互不相同，
   P*Q = N，Lambda 为 lcm(P-1, Q-1) 的倍数，且 Mu 与 L(G^Lambda mod N2) 互逆。
   本函数不重复进行素性检测。

   参数：
     PrivateKey: TCnPaillierPrivateKey  - 待校验的私钥
     PublicKey: TCnPaillierPublicKey    - 待校验的公钥

   返回值：Boolean                        - 返回校验是否通过
}

function CnPaillierEncrypt(PublicKey: TCnPaillierPublicKey;
  Data: TCnBigNumber; Res: TCnBigNumber; RandFactor: TCnBigNumber = nil): Boolean;
{* 大数范围内的 Paillier 公钥加密明文数据得到密文，返回加密是否成功。

   参数：
     PublicKey: TCnPaillierPublicKey      - Paillier 公钥
     Data: TCnBigNumber                   - 待加密的明文大数
     Res: TCnBigNumber                    - 输出的密文大数
     RandFactor: TCnBigNumber             - 随机数

   返回值：Boolean                        - 返回加密是否成功
}

function CnPaillierDecrypt(PrivateKey: TCnPaillierPrivateKey;
  PublicKey: TCnPaillierPublicKey; EnData: TCnBigNumber; Res: TCnBigNumber): Boolean;
{* 大数范围内的 Paillier 私钥解密密文数据得到明文，返回解密是否成功。

   参数：
     PrivateKey: TCnPaillierPrivateKey    - Paillier 私钥
     PublicKey: TCnPaillierPublicKey      - Paillier 公钥
     EnData: TCnBigNumber                 - 待解密的密文大数
     Res: TCnBigNumber                    - 输出的明文大数

   返回值：Boolean                        - 返回解密是否成功
}

function CnPaillierAddPlain(Res: TCnBigNumber; Data1: TCnBigNumber; Data2: TCnBigNumber;
  PublicKey: TCnPaillierPublicKey): Boolean;
{* 大数范围内 Paillier 加法同态的明文加法，内部是模 N 加。

   参数：
     Res: TCnBigNumber                    - 返回和
     Data1: TCnBigNumber                  - 明文加数一
     Data2: TCnBigNumber                  - 明文加数二
     PublicKey: TCnPaillierPublicKey      - Paillier 公钥

   返回值：Boolean                        - 返回运算是否成功
}

function CnPaillierAddCipher(Res: TCnBigNumber; EnData1: TCnBigNumber; EnData2: TCnBigNumber;
  PublicKey: TCnPaillierPublicKey): Boolean;
{* 大数范围内 Paillier 加法同态的密文加法，内部是模 N^2 乘。

   参数：
     Res: TCnBigNumber                    - 返回积
     EnData1: TCnBigNumber                - 密文乘数一
     EnData2: TCnBigNumber                - 密文乘数二
     PublicKey: TCnPaillierPublicKey      - Paillier 公钥

   返回值：Boolean                        - 返回运算是否成功
}

implementation

uses
  CnPrime, CnRandom;

function PaillierCheckPublicKeyLite(PublicKey: TCnPaillierPublicKey;
  NeedN2: Boolean): Boolean;
begin
  Result := False;
  if (PublicKey = nil) or (PublicKey.N = nil) or (PublicKey.N2 = nil) or
    (PublicKey.G = nil) then
    Exit;
  if PublicKey.N.IsNegative or (BigNumberCompareInteger(PublicKey.N, 1) <= 0) or
    (not PublicKey.N.IsOdd) then
    Exit;
  if NeedN2 and (PublicKey.N2.IsNegative or
    (BigNumberCompareInteger(PublicKey.N2, 1) <= 0)) then
    Exit;

  Result := True;
end;

function CnGenerateInt64PaillierKeys(var PrivateKey: TCnInt64PaillierPrivateKey;
  var PublicKey: TCnInt64PaillierPublicKey): Boolean;
var
  AN, Lam: Int64;
  AP, AQ: Integer;
begin
  Result := False;
  // 先安全随机生成两个 Integer 范围内的素数
  repeat
    try
      repeat
        AP := CnPickRandomSmallPrime;
        AQ := CnPickRandomSmallPrime;
      until (AP > 0) and (AQ > 0) and (AP <> AQ);
    except
      on E: Exception do
      begin
        _CnSetLastError(ECN_PAILLIER_RANDOM_ERROR);
        Exit;
      end;
    end;

    // 得到俩素数后检查互质
    AN := CnInt64GreatestCommonDivisor(Int64(AP) * Int64(AQ), Int64(AP - 1) * Int64(AQ - 1));
  until AN = 1;

  AN := Int64(AP) * Int64(AQ);
  Lam := CnInt64LeastCommonMultiple(AP - 1, AQ - 1);
  // 得到了 N 和 Lambda，下面选择 G，G 要和 N^2 互素，且其对 N^2 的阶要能被 N 整除，且运算一阵后得到的值对 N 有逆元
  // 直接用 N + 1 貌似可以？
  // 因为：1、N 是 N + 1 模 N^2 的阶（原因： (N + 1)^N mod N^2 用二项式展开消去得到 = N^2 + 1 mod N^2 = 1），因而满足被 N 整除条件。
  // 求 Mu 的话，公式可以简化
  // (N + 1)^((P-1)*(Q-1)) mod N^2 二项式展开消去最后得到 1 + (P-1)*(Q-1)*N，代入 L 函数（减一除 N 那个），得到 (P-1)*(Q-1)
  // 所以当 G 取 N + 1 时，Mu 是 (P-1)*(Q-1) 对 N 的逆元

  PrivateKey.P := AP;
  PrivateKey.Q := AQ;
  PrivateKey.Lambda := Lam;

  PublicKey.N := AN;
  PublicKey.G := AN + 1;

  PrivateKey.Mu := CnInt64ModularInverse2(Lam, AN);
  if PrivateKey.Mu = 0 then
  begin
    _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
    Exit;
  end;

  Result := True;
  _CnSetLastError(ECN_PAILLIER_OK);
end;

function CnInt64PaillierEncrypt(var PublicKey: TCnInt64PaillierPublicKey;
  Data: Int64; out Res: Int64; RandFactor: Int64): Boolean;
var
  T1, T2, R, N2, G: TUInt64;
begin
  // 公钥加密：随机生成 R < N，然后密文 = (G^M * R^N) mod N^2
  Result := False;
  if (UInt64Compare(PublicKey.N, TUInt64(1)) <= 0) or
    ((PublicKey.N and 1) = 0) or
    (UInt64Compare(PublicKey.N, CN_MAX_UINT32) > 0) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
    Exit;
  end;
  if (Data < 0) or (UInt64Compare(TUInt64(Data), PublicKey.N) >= 0) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_INPUT);
    Exit;
  end;
  if RandFactor < 0 then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_INPUT);
    Exit;
  end;

  N2 := UInt64Mul(PublicKey.N, PublicKey.N);
  if (UInt64Compare(PublicKey.G, TUInt64(1)) <= 0) or
    (UInt64Compare(PublicKey.G, N2) >= 0) or
    (CnInt64GreatestCommonDivisor(PublicKey.G, PublicKey.N) <> 1) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
    Exit;
  end;

  R := TUInt64(RandFactor);
  if R = 0 then
  begin
    try
      R := TUInt64(RandomInt64LessThan(Int64(PublicKey.N - 2)));
    except
      on ECnRandomAPIError do
      begin
        _CnSetLastError(ECN_PAILLIER_RANDOM_ERROR);
        Exit;
      end;
    end;
  end
  else
    R := UInt64Mod(R, PublicKey.N - 2); // 如果外面传的太大

  //  照理最多加 2 就能规避
  G := CnInt64GreatestCommonDivisor(R, PublicKey.N);
  if G > 1 then
  begin
    R := R + 1;
    G := CnInt64GreatestCommonDivisor(R, PublicKey.N);
    if G > 1 then
    begin
      R := R + 1;
      G := CnInt64GreatestCommonDivisor(R, PublicKey.N);
      if G <> 1 then
      begin
        _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
        Exit;
      end;
    end;
  end;

{$IFDEF SUPPORT_UINT64}
  T1 := PowerMod(PublicKey.G, UInt64(Data), N2);
{$ELSE}
  T1 := PowerMod(PublicKey.G, Data, N2);
{$ENDIF}
  T2 := PowerMod(R, PublicKey.N, N2);
  Res := UInt64NonNegativeMulMod(T1, T2, N2); // 不怕溢出，变负也行

  Result := True;
  _CnSetLastError(ECN_PAILLIER_OK);
end;

function CnInt64PaillierDecrypt(var PrivateKey: TCnInt64PaillierPrivateKey;
  var PublicKey: TCnInt64PaillierPublicKey; EnData: Int64; out Res: Int64): Boolean;
var
  T, N2, U: TUInt64;
begin
  // 私钥解密：明文 = ((((密文^Lambda mod N^2) - 1) / N) * Mu) mod N
  Result := False;
  if (UInt64Compare(PublicKey.N, TUInt64(1)) <= 0) or
    ((PublicKey.N and 1) = 0) or
    (UInt64Compare(PublicKey.N, CN_MAX_UINT32) > 0) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
    Exit;
  end;
  if (PrivateKey.Lambda = 0) or (PrivateKey.Mu = 0) or
    (UInt64Compare(PrivateKey.Mu, PublicKey.N) >= 0) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
    Exit;
  end;
  N2 := UInt64Mul(PublicKey.N, PublicKey.N);
  U := TUInt64(EnData);
  if (U = 0) or (UInt64Compare(U, N2) >= 0) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_INPUT);
    Exit;
  end;

  T := PowerMod(U, PrivateKey.Lambda, N2);
  if T = 0 then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_INPUT);
    Exit;
  end;
  if UInt64Mod(T - 1, PublicKey.N) <> 0 then // 明文域要求 T - 1 被 N 整除
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_INPUT);
    Exit;
  end;
  T := UInt64Div(T - 1, PublicKey.N);
  Res := Int64NonNegativeMulMod(T, PrivateKey.Mu, PublicKey.N);

  Result := True;
  _CnSetLastError(ECN_PAILLIER_OK);
end;

function CnInt64PaillierAddPlain(Data1, Data2: Int64;
  var PublicKey: TCnInt64PaillierPublicKey): Int64;
begin
  if (UInt64Compare(PublicKey.N, TUInt64(1)) <= 0) or
    ((PublicKey.N and 1) = 0) or
    (UInt64Compare(PublicKey.N, CN_MAX_UINT32) > 0) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
    Result := 0;
    Exit;
  end;
  if (Data1 < 0) or (Data2 < 0) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_INPUT);
    Result := 0;
    Exit;
  end;
  Result := Int64(UInt64NonNegativeAddMod(TUInt64(Data1), TUInt64(Data2), PublicKey.N));
  _CnSetLastError(ECN_PAILLIER_OK);
end;

function CnInt64PaillierAddCipher(EnData1, EnData2: Int64;
  var PublicKey: TCnInt64PaillierPublicKey): Int64;
var
  N2, U1, U2: TUInt64;
begin
  if (UInt64Compare(PublicKey.N, TUInt64(1)) <= 0) or
    ((PublicKey.N and 1) = 0) or
    (UInt64Compare(PublicKey.N, CN_MAX_UINT32) > 0) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
    Result := 0;
    Exit;
  end;
  N2 := UInt64Mul(PublicKey.N, PublicKey.N);
  U1 := TUInt64(EnData1);
  U2 := TUInt64(EnData2);
  if (U1 = 0) or (U2 = 0) or (UInt64Compare(U1, N2) >= 0) or
    (UInt64Compare(U2, N2) >= 0) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_INPUT);
    Result := 0;
    Exit;
  end;
  Result := Int64(UInt64NonNegativeMulMod(U1, U2, N2));
  _CnSetLastError(ECN_PAILLIER_OK);
end;

{ TCnPaillierPrivateKey }

procedure TCnPaillierPrivateKey.Assign(Source: TPersistent);
begin
  if Source is TCnPaillierPrivateKey then
  begin
    BigNumberCopy(FP, (Source as TCnPaillierPrivateKey).P);
    BigNumberCopy(FQ, (Source as TCnPaillierPrivateKey).Q);
    BigNumberCopy(FMu, (Source as TCnPaillierPrivateKey).Mu);
    BigNumberCopy(FLambda, (Source as TCnPaillierPrivateKey).Lambda);
  end
  else
    inherited;
end;

constructor TCnPaillierPrivateKey.Create;
begin
  inherited;
  FP := TCnBigNumber.Create;
  FQ := TCnBigNumber.Create;
  FLambda := TCnBigNumber.Create;
  FMu := TCnBigNumber.Create;
end;

destructor TCnPaillierPrivateKey.Destroy;
begin
  FMu.Free;
  FLambda.Free;
  FQ.Free;
  FP.Free;
  inherited;
end;

{ TCnPaillierPublicKey }

procedure TCnPaillierPublicKey.Assign(Source: TPersistent);
begin
  if Source is TCnPaillierPublicKey then
  begin
    BigNumberCopy(FN, (Source as TCnPaillierPublicKey).N);
    BigNumberCopy(FG, (Source as TCnPaillierPublicKey).G);
    BigNumberCopy(FN2, (Source as TCnPaillierPublicKey).N2);
  end
  else
    inherited;
end;

constructor TCnPaillierPublicKey.Create;
begin
  inherited;
  FN := TCnBigNumber.Create;
  FG := TCnBigNumber.Create;
  FN2 := TCnBigNumber.Create;
end;

destructor TCnPaillierPublicKey.Destroy;
begin
  FN2.Free;
  FG.Free;
  FN.Free;
  inherited;
end;

function CnPaillierValidatePublicKey(PublicKey: TCnPaillierPublicKey): Boolean;
var
  TmpN2, GcdV: TCnBigNumber;
begin
  Result := False;
  if (PublicKey = nil) or (PublicKey.N = nil) or (PublicKey.N2 = nil) or
    (PublicKey.G = nil) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
    Exit;
  end;
  if PublicKey.N.IsNegative or (BigNumberCompareInteger(PublicKey.N, 1) <= 0) or
    (not PublicKey.N.IsOdd) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
    Exit;
  end;
  if PublicKey.N2.IsNegative or (BigNumberCompareInteger(PublicKey.N2, 1) <= 0) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
    Exit;
  end;
  if (BigNumberCompareInteger(PublicKey.G, 1) <= 0) or
    (BigNumberCompare(PublicKey.G, PublicKey.N2) >= 0) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
    Exit;
  end;

  TmpN2 := nil;
  GcdV := nil;
  try
    TmpN2 := TCnBigNumber.Create;
    GcdV := TCnBigNumber.Create;
    if not BigNumberMul(TmpN2, PublicKey.N, PublicKey.N) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if not BigNumberEqual(TmpN2, PublicKey.N2) then
    begin
      _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
      Exit;
    end;
    if not BigNumberGcd(GcdV, PublicKey.G, PublicKey.N) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if not GcdV.IsOne then
    begin
      _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
      Exit;
    end;
    Result := True;
    _CnSetLastError(ECN_PAILLIER_OK);
  finally
    GcdV.Free;
    TmpN2.Free;
  end;
end;

function CnPaillierValidatePrivateKey(PrivateKey: TCnPaillierPrivateKey;
  PublicKey: TCnPaillierPublicKey): Boolean;
var
  Tmp, P1, Q1, GcdV, LcmV, Quot, Remain, PowV: TCnBigNumber;
begin
  Result := False;
  if (PrivateKey = nil) or (PrivateKey.P = nil) or (PrivateKey.Q = nil) or
    (PrivateKey.Lambda = nil) or (PrivateKey.Mu = nil) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
    Exit;
  end;
  if not CnPaillierValidatePublicKey(PublicKey) then
    Exit;
  if PrivateKey.P.IsNegative or (BigNumberCompareInteger(PrivateKey.P, 1) <= 0) or
    (not PrivateKey.P.IsOdd) or
    PrivateKey.Q.IsNegative or (BigNumberCompareInteger(PrivateKey.Q, 1) <= 0) or
    (not PrivateKey.Q.IsOdd) or BigNumberEqual(PrivateKey.P, PrivateKey.Q) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
    Exit;
  end;
  if PrivateKey.Lambda.IsNegative or PrivateKey.Lambda.IsZero or
    PrivateKey.Mu.IsNegative or PrivateKey.Mu.IsZero or
    (BigNumberCompare(PrivateKey.Mu, PublicKey.N) >= 0) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
    Exit;
  end;

  Tmp := nil;
  P1 := nil;
  Q1 := nil;
  GcdV := nil;
  LcmV := nil;
  Quot := nil;
  Remain := nil;
  PowV := nil;
  try
    Tmp := TCnBigNumber.Create;
    P1 := TCnBigNumber.Create;
    Q1 := TCnBigNumber.Create;
    GcdV := TCnBigNumber.Create;
    LcmV := TCnBigNumber.Create;
    Quot := TCnBigNumber.Create;
    Remain := TCnBigNumber.Create;
    PowV := TCnBigNumber.Create;

    if not BigNumberMul(Tmp, PrivateKey.P, PrivateKey.Q) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if not BigNumberEqual(Tmp, PublicKey.N) then
    begin
      _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
      Exit;
    end;

    if BigNumberCopy(P1, PrivateKey.P) = nil then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if BigNumberCopy(Q1, PrivateKey.Q) = nil then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if (not P1.SubWord(1)) or (not Q1.SubWord(1)) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if not BigNumberGcd(GcdV, P1, Q1) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if GcdV.IsZero then
    begin
      _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
      Exit;
    end;
    if not BigNumberDiv(Quot, nil, P1, GcdV) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if not BigNumberMul(LcmV, Quot, Q1) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if not BigNumberMod(Remain, PrivateKey.Lambda, LcmV) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if not Remain.IsZero then
    begin
      _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
      Exit;
    end;

    if not BigNumberPowerMod(PowV, PublicKey.G, PrivateKey.Lambda,
      PublicKey.N2) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if PowV.IsNegative or PowV.IsZero then
    begin
      _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
      Exit;
    end;
    if not PowV.SubWord(1) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if not BigNumberDiv(Quot, Remain, PowV, PublicKey.N) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if not Remain.IsZero then
    begin
      _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
      Exit;
    end;
    if not BigNumberDirectMulMod(Tmp, PrivateKey.Mu, Quot, PublicKey.N) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if not Tmp.IsOne then
    begin
      _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
      Exit;
    end;

    Result := True;
    _CnSetLastError(ECN_PAILLIER_OK);
  finally
    PowV.Free;
    Remain.Free;
    Quot.Free;
    LcmV.Free;
    GcdV.Free;
    Q1.Free;
    P1.Free;
    Tmp.Free;
  end;
end;

function CnGeneratePaillierKeys(PrivateKey: TCnPaillierPrivateKey;
  PublicKey: TCnPaillierPublicKey; PrimeBits: Integer): Boolean;
var
  Suc: Boolean;
  AN, T, Lam, AP, AQ: TCnBigNumber;
  TmpPriv: TCnPaillierPrivateKey;
  TmpPub: TCnPaillierPublicKey;
begin
  Result := False;
  if (PrivateKey = nil) or (PublicKey = nil) or (PrimeBits < 128) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_INPUT);
    Exit;
  end;

  AP := nil;
  AQ := nil;
  AN := nil;
  T := nil;
  Lam := nil;
  TmpPriv := nil;
  TmpPub := nil;

  try
    try
      TmpPriv := TCnPaillierPrivateKey.Create;
      TmpPub := TCnPaillierPublicKey.Create;
      AP := TCnBigNumber.Create;
      AQ := TCnBigNumber.Create;
      AN := TCnBigNumber.Create;
      T := TCnBigNumber.Create;
      Lam := TCnBigNumber.Create;

      Suc := False;
      repeat
        if not BigNumberGeneratePrimeByBitsCount(TmpPriv.P, PrimeBits) then
        begin
          _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
          Exit;
        end;
        if not BigNumberGeneratePrimeByBitsCount(TmpPriv.Q, PrimeBits) then
        begin
          _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
          Exit;
        end;

        if BigNumberEqual(TmpPriv.P, TmpPriv.Q) then // 不能相等
          Continue;

        if not BigNumberMul(AN, TmpPriv.P, TmpPriv.Q) then // 计算 P * Q
        begin
          _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
          Exit;
        end;

        if BigNumberCopy(AP, TmpPriv.P) = nil then
        begin
          _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
          Exit;
        end;
        if BigNumberCopy(AQ, TmpPriv.Q) = nil then
        begin
          _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
          Exit;
        end;

        if (not AP.SubWord(1)) or (not AQ.SubWord(1)) then
        begin
          _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
          Exit;
        end;

        if not BigNumberMul(Lam, AP, AQ) then // 计算 (P - 1) * (Q - 1)
        begin
          _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
          Exit;
        end;

        if not BigNumberGcd(T, AN, Lam) then
        begin
          _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
          Exit;
        end;

        if T.IsOne then // PQ 与 (P-1)*(Q-1) 互素
          Suc := True;
      until Suc;

      if BigNumberCopy(TmpPub.N, AN) = nil then
      begin
        _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
        Exit;
      end;

      if not BigNumberMul(TmpPub.N2, TmpPub.N, TmpPub.N) then // 计算 N2
      begin
        _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
        Exit;
      end;

      if BigNumberCopy(TmpPub.G, AN) = nil then
      begin
        _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
        Exit;
      end;

      if not TmpPub.G.AddWord(1) then // G := N + 1
      begin
        _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
        Exit;
      end;

      if BigNumberCopy(TmpPriv.Lambda, Lam) = nil then
      begin
        _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
        Exit;
      end;

      // 再求 Mu，计算逆元
      if not BigNumberModularInverse(TmpPriv.Mu, Lam, AN, True) then
      begin
        _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
        Exit;
      end;

      PrivateKey.Assign(TmpPriv);
      PublicKey.Assign(TmpPub);
      Result := True;
      _CnSetLastError(ECN_PAILLIER_OK);
    except
      on ECnRandomAPIError do
      begin
        Result := False;
        _CnSetLastError(ECN_PAILLIER_RANDOM_ERROR);
        Exit;
      end;
    end;
  finally
    TmpPub.Free;
    TmpPriv.Free;
    Lam.Free;
    T.Free;
    AN.Free;
    AQ.Free;
    AP.Free;
  end;
end;

function CnPaillierEncrypt(PublicKey: TCnPaillierPublicKey;
  Data: TCnBigNumber; Res: TCnBigNumber; RandFactor: TCnBigNumber): Boolean;
var
  R, T1, T2, G, M: TCnBigNumber;
begin
  // 公钥加密：随机生成 R < N，然后密文 = (G^M * R^N) mod N^2
  Result := False;
  if (PublicKey = nil) or (Data = nil) or (Res = nil) then
  begin
    if PublicKey = nil then
      _CnSetLastError(ECN_PAILLIER_INVALID_KEY)
    else
      _CnSetLastError(ECN_PAILLIER_INVALID_INPUT);
    Exit;
  end;
  if not CnPaillierValidatePublicKey(PublicKey) then
    Exit;
  if Data.IsNegative or (BigNumberCompare(Data, PublicKey.N) >= 0) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_INPUT);
    Exit;
  end;

  T1 := nil;
  R := nil;
  M := nil;
  G := nil;
  T2 := nil;

  try
    T1 := TCnBigNumber.Create;

    // 可以简化。g = n + 1 的情况下，g^m mod n^2 = m*n + 1 mod n^2
    if BigNumberCopy(T1, PublicKey.G) = nil then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;

    if not T1.SubWord(1) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if BigNumberEqual(T1, PublicKey.N) then // 判断 g = n + 1
    begin
      if not BigNumberMul(T1, Data, PublicKey.N) then // Data * N
      begin
        _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
        Exit;
      end;

      if not T1.AddWord(1) then                                     // Data * N + 1
      begin
        _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
        Exit;
      end;
      if not BigNumberMod(T1, T1, PublicKey.N2) then     // 再 mod N^2
      begin
        _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
        Exit;
      end;
    end
    else
    begin
      if not BigNumberPowerMod(T1, PublicKey.G, Data, PublicKey.N2) then
      begin
        _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
        Exit;
      end;
    end;

    // 生成随机值。注意！R 必须和 N 互质！也就是不能是 P 或 Q 的倍数！
    R := TCnBigNumber.Create;
    M := TCnBigNumber.Create;
    if BigNumberCopy(M, PublicKey.N) = nil then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;

    if not M.SubWord(2) then // 以备万一不互质时加二处理
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;

    if (RandFactor <> nil) and not RandFactor.IsZero then // 有外界传入的随机数
    begin
      if BigNumberCopy(R, RandFactor) = nil then
      begin
        _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
        Exit;
      end;

      if R.IsNegative then // 预防为负
        R.Negate;

      if not BigNumberMod(R, R, M) then // 预防随机数过大
      begin
        _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
        Exit;
      end;
    end
    else
    begin
      try
        if not BigNumberRandRange(R, M) then
        begin
          _CnSetLastError(ECN_PAILLIER_RANDOM_ERROR);
          Exit;
        end;
      except
        on ECnRandomAPIError do
        begin
          _CnSetLastError(ECN_PAILLIER_RANDOM_ERROR);
          Exit;
        end;
      end;
    end;

    G := TCnBigNumber.Create;
    if not BigNumberGcd(G, R, PublicKey.N) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;

    // 判断互质，照理加两次 1 就足够了
    if not G.IsOne then
    begin
      if not R.AddWord(1) then
      begin
        _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
        Exit;
      end;
      if not BigNumberGcd(G, R, PublicKey.N) then
      begin
        _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
        Exit;
      end;

      if not G.IsOne then
      begin
        if not R.AddWord(1) then
        begin
          _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
          Exit;
        end;
        if not BigNumberGcd(G, R, PublicKey.N) then
        begin
          _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
          Exit;
        end;
        if not G.IsOne then
        begin
          _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
          Exit;
        end;
      end;
    end;

    T2 := TCnBigNumber.Create;
    if not BigNumberPowerMod(T2, R, PublicKey.N, PublicKey.N2) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;

    if not BigNumberDirectMulMod(Res, T1, T2, PublicKey.N2) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;

    Result := True;
    _CnSetLastError(ECN_PAILLIER_OK);
  finally
    T2.Free;
    G.Free;
    M.Free;
    R.Free;
    T1.Free;
  end;
end;

function CnPaillierDecrypt(PrivateKey: TCnPaillierPrivateKey;
  PublicKey: TCnPaillierPublicKey; EnData: TCnBigNumber; Res: TCnBigNumber): Boolean;
var
  T, Remain: TCnBigNumber;
begin
  // 私钥解密：明文 = ((((密文^Lambda mod N^2) - 1) / N) * Mu) mod N
  Result := False;
  if (PrivateKey = nil) or (PublicKey = nil) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
    Exit;
  end;
  if (EnData = nil) or (Res = nil) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_INPUT);
    Exit;
  end;
  if not CnPaillierValidatePublicKey(PublicKey) then
    Exit;
  if PrivateKey.Lambda.IsNegative or PrivateKey.Lambda.IsZero or
    PrivateKey.Mu.IsNegative or PrivateKey.Mu.IsZero or
    (BigNumberCompare(PrivateKey.Mu, PublicKey.N) >= 0) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
    Exit;
  end;
  if EnData.IsNegative or EnData.IsZero or
    (BigNumberCompare(EnData, PublicKey.N2) >= 0) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_INPUT);
    Exit;
  end;

  T := nil;
  Remain := nil;

  try
    T := TCnBigNumber.Create;
    Remain := TCnBigNumber.Create;
    if not BigNumberPowerMod(T, EnData, PrivateKey.Lambda, PublicKey.N2) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if T.IsNegative or T.IsZero then
    begin
      _CnSetLastError(ECN_PAILLIER_INVALID_INPUT);
      Exit;
    end;

    if not T.SubWord(1) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if not BigNumberDiv(T, Remain, T, PublicKey.N) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;
    if not Remain.IsZero then
    begin
      _CnSetLastError(ECN_PAILLIER_INVALID_INPUT);
      Exit;
    end;

    if not BigNumberDirectMulMod(Res, T, PrivateKey.Mu, PublicKey.N) then
    begin
      _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
      Exit;
    end;

    Result := True;
    _CnSetLastError(ECN_PAILLIER_OK);
  finally
    Remain.Free;
    T.Free;
  end;
end;

function CnPaillierAddPlain(Res: TCnBigNumber; Data1: TCnBigNumber; Data2: TCnBigNumber;
  PublicKey: TCnPaillierPublicKey): Boolean;
begin
  Result := False;
  if (PublicKey = nil) or (Res = nil) or (Data1 = nil) or (Data2 = nil) then
  begin
    if PublicKey = nil then
      _CnSetLastError(ECN_PAILLIER_INVALID_KEY)
    else
      _CnSetLastError(ECN_PAILLIER_INVALID_INPUT);
    Exit;
  end;
  if not PaillierCheckPublicKeyLite(PublicKey, False) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
    Exit;
  end;
  if BigNumberAddMod(Res, Data1, Data2, PublicKey.N) then
  begin
    Result := True;
    _CnSetLastError(ECN_PAILLIER_OK);
  end
  else
    _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
end;

function CnPaillierAddCipher(Res: TCnBigNumber; EnData1: TCnBigNumber; EnData2: TCnBigNumber;
  PublicKey: TCnPaillierPublicKey): Boolean;
begin
  Result := False;
  if (PublicKey = nil) or (Res = nil) or (EnData1 = nil) or (EnData2 = nil) then
  begin
    if PublicKey = nil then
      _CnSetLastError(ECN_PAILLIER_INVALID_KEY)
    else
      _CnSetLastError(ECN_PAILLIER_INVALID_INPUT);
    Exit;
  end;
  if not PaillierCheckPublicKeyLite(PublicKey, True) then
  begin
    _CnSetLastError(ECN_PAILLIER_INVALID_KEY);
    Exit;
  end;
  if BigNumberDirectMulMod(Res, EnData1, EnData2, PublicKey.N2) then
  begin
    Result := True;
    _CnSetLastError(ECN_PAILLIER_OK);
  end
  else
    _CnSetLastError(ECN_PAILLIER_INTERNAL_ERROR);
end;

end.
