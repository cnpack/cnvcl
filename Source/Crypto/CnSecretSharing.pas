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

unit CnSecretSharing;
{* |<PRE>
================================================================================
* 软件名称：开发包基础库
* 单元名称：秘密共享算法实现单元，
* 单元作者：CnPack 开发组 (master@cnpack.org)
* 备    注：本单元实现了密码共享相关算法，目前包括 Shamir 门限方案与 Feldman VSS 方案。
*
*           Shamir 门限方案是利用构造多项式生成多个点坐标并利用插值还原点的秘密共享方案，
*           其问题是拆分后的秘密没有验证是否正确的机制，因而有了改进版的 Feldman VSS 方案。
*           后者需要用到素数 P 满足 P = 2*Q + 1 且 Q 也是素数，内嵌的 Shamir 模 Q，
*           用于验证的计算则模 P
*
*           Shamir 门限方案包括 Split 和 Reconstruct 两个场合。
*
*           Feldman VSS 加了验证，包括 Split、Verify 和 Reconstruct 三个场合。
* 开发平台：Win7 + Delphi 5.0
* 兼容测试：暂未进行
* 本 地 化：该单元无需本地化处理
* 修改记录：2026.10.24 V1.2
*               Feldman VSS 拆分入口增加秘密小于 Q=(P-1)/2 的校验，
*               防止 Secret 在 [Q,P) 时重构结果静默截断为 Secret mod Q
*           2022.05.28 V1.1
*               在 Shamir 的基础上实现 Feldman's VSS 方案
*           2022.05.24 V1.0
*               创建单元
================================================================================
|</PRE>}

interface

{$I CnPack.inc}

uses
  Classes, SysUtils, CnConsts, CnNative, CnPrime, CnContainers,
  CnPolynomial, CnRandom, CnBigNumber;

const
  CN_SHAMIR_DEFAULT_PRIME_BITS         = 1024;
  {* Shamir 算法的素数默认位数}

  // 错误码
  ECN_SECRET_OK                        = ECN_OK;
  {* 秘密共享系列错误码：无错误，值为 0}

  ECN_SECRET_ERROR_BASE                = ECN_CUSTOM_ERROR_BASE + $400;
  {* 秘密共享系列错误码的基准起始值，为 ECN_CUSTOM_ERROR_BASE 加上 $400}

  ECN_SECRET_INVALID_INPUT             = ECN_SECRET_ERROR_BASE + 1;
  {* 秘密共享错误码之输入为空或长度错误}
  ECN_SECRET_RANDOM_ERROR              = ECN_SECRET_ERROR_BASE + 2;
  {* 秘密共享错误码之随机数相关错误}
  ECN_SECRET_FELDMAN_CHECKERROR        = ECN_SECRET_ERROR_BASE + 3;
  {* 秘密共享错误码之 Feldman VSS 检查错误}
  ECN_SECRET_PRIME_ERROR               = ECN_SECRET_ERROR_BASE + 4;
  {* 秘密共享错误码之素数相关错误}
  ECN_SECRET_INTERNAL_ERROR            = ECN_SECRET_ERROR_BASE + 5;
  {* 秘密共享错误码之内部大数运算失败}

//==============================================================================
//
//  RFC 7919 中推荐的 Diffie-Hellman 使用的素数，减一除 2 也是素数，生成元均为 2
//  注意此处的生成元 2 并不符合原根的 G^q mod p <> 1 的要求，
//  相反，竟然等于 1，满足 Feldman VSS 的要求
//
//==============================================================================

  CN_PRIME_FFDHE_2048 =
    'FFFFFFFFFFFFFFFFADF85458A2BB4A9AAFDC5620273D3CF1' +
    'D8B9C583CE2D3695A9E13641146433FBCC939DCE249B3EF9' +
    '7D2FE363630C75D8F681B202AEC4617AD3DF1ED5D5FD6561' +
    '2433F51F5F066ED0856365553DED1AF3B557135E7F57C935' +
    '984F0C70E0E68B77E2A689DAF3EFE8721DF158A136ADE735' +
    '30ACCA4F483A797ABC0AB182B324FB61D108A94BB2C8E3FB' +
    'B96ADAB760D7F4681D4F42A3DE394DF4AE56EDE76372BB19' +
    '0B07A7C8EE0A6D709E02FCE1CDF7E2ECC03404CD28342F61' +
    '9172FE9CE98583FF8E4F1232EEF28183C3FE3B1B4C6FAD73' +
    '3BB5FCBC2EC22005C58EF1837D1683B2C6F34A26C1B2EFFA' +
    '886B423861285C97FFFFFFFFFFFFFFFF';
  {* RFC 7919 中推荐的 Diffie-Hellman 使用的 2048 位素数}

  CN_PRIME_FFDHE_3072 =
    'FFFFFFFFFFFFFFFFADF85458A2BB4A9AAFDC5620273D3CF1' +
    'D8B9C583CE2D3695A9E13641146433FBCC939DCE249B3EF9' +
    '7D2FE363630C75D8F681B202AEC4617AD3DF1ED5D5FD6561' +
    '2433F51F5F066ED0856365553DED1AF3B557135E7F57C935' +
    '984F0C70E0E68B77E2A689DAF3EFE8721DF158A136ADE735' +
    '30ACCA4F483A797ABC0AB182B324FB61D108A94BB2C8E3FB' +
    'B96ADAB760D7F4681D4F42A3DE394DF4AE56EDE76372BB19' +
    '0B07A7C8EE0A6D709E02FCE1CDF7E2ECC03404CD28342F61' +
    '9172FE9CE98583FF8E4F1232EEF28183C3FE3B1B4C6FAD73' +
    '3BB5FCBC2EC22005C58EF1837D1683B2C6F34A26C1B2EFFA' +
    '886B4238611FCFDCDE355B3B6519035BBC34F4DEF99C0238' +
    '61B46FC9D6E6C9077AD91D2691F7F7EE598CB0FAC186D91C' +
    'AEFE130985139270B4130C93BC437944F4FD4452E2D74DD3' +
    '64F2E21E71F54BFF5CAE82AB9C9DF69EE86D2BC522363A0D' +
    'ABC521979B0DEADA1DBF9A42D5C4484E0ABCD06BFA53DDEF' +
    '3C1B20EE3FD59D7C25E41D2B66C62E37FFFFFFFFFFFFFFFF';
  {* RFC 7919 中推荐的 Diffie-Hellman 使用的 3072 位素数}

  CN_PRIME_FFDHE_4096 =
    'FFFFFFFFFFFFFFFFADF85458A2BB4A9AAFDC5620273D3CF1' +
    'D8B9C583CE2D3695A9E13641146433FBCC939DCE249B3EF9' +
    '7D2FE363630C75D8F681B202AEC4617AD3DF1ED5D5FD6561' +
    '2433F51F5F066ED0856365553DED1AF3B557135E7F57C935' +
    '984F0C70E0E68B77E2A689DAF3EFE8721DF158A136ADE735' +
    '30ACCA4F483A797ABC0AB182B324FB61D108A94BB2C8E3FB' +
    'B96ADAB760D7F4681D4F42A3DE394DF4AE56EDE76372BB19' +
    '0B07A7C8EE0A6D709E02FCE1CDF7E2ECC03404CD28342F61' +
    '9172FE9CE98583FF8E4F1232EEF28183C3FE3B1B4C6FAD73' +
    '3BB5FCBC2EC22005C58EF1837D1683B2C6F34A26C1B2EFFA' +
    '886B4238611FCFDCDE355B3B6519035BBC34F4DEF99C0238' +
    '61B46FC9D6E6C9077AD91D2691F7F7EE598CB0FAC186D91C' +
    'AEFE130985139270B4130C93BC437944F4FD4452E2D74DD3' +
    '64F2E21E71F54BFF5CAE82AB9C9DF69EE86D2BC522363A0D' +
    'ABC521979B0DEADA1DBF9A42D5C4484E0ABCD06BFA53DDEF' +
    '3C1B20EE3FD59D7C25E41D2B669E1EF16E6F52C3164DF4FB' +
    '7930E9E4E58857B6AC7D5F42D69F6D187763CF1D55034004' +
    '87F55BA57E31CC7A7135C886EFB4318AED6A1E012D9E6832' +
    'A907600A918130C46DC778F971AD0038092999A333CB8B7A' +
    '1A1DB93D7140003C2A4ECEA9F98D0ACC0A8291CDCEC97DCF' +
    '8EC9B55A7F88A46B4DB5A851F44182E1C68A007E5E655F6A' +
    'FFFFFFFFFFFFFFFF';
  {* RFC 7919 中推荐的 Diffie-Hellman 使用的 4096 位素数}

  CN_PRIME_FFDHE_6144 =
    'FFFFFFFFFFFFFFFFADF85458A2BB4A9AAFDC5620273D3CF1' +
    'D8B9C583CE2D3695A9E13641146433FBCC939DCE249B3EF9' +
    '7D2FE363630C75D8F681B202AEC4617AD3DF1ED5D5FD6561' +
    '2433F51F5F066ED0856365553DED1AF3B557135E7F57C935' +
    '984F0C70E0E68B77E2A689DAF3EFE8721DF158A136ADE735' +
    '30ACCA4F483A797ABC0AB182B324FB61D108A94BB2C8E3FB' +
    'B96ADAB760D7F4681D4F42A3DE394DF4AE56EDE76372BB19' +
    '0B07A7C8EE0A6D709E02FCE1CDF7E2ECC03404CD28342F61' +
    '9172FE9CE98583FF8E4F1232EEF28183C3FE3B1B4C6FAD73' +
    '3BB5FCBC2EC22005C58EF1837D1683B2C6F34A26C1B2EFFA' +
    '886B4238611FCFDCDE355B3B6519035BBC34F4DEF99C0238' +
    '61B46FC9D6E6C9077AD91D2691F7F7EE598CB0FAC186D91C' +
    'AEFE130985139270B4130C93BC437944F4FD4452E2D74DD3' +
    '64F2E21E71F54BFF5CAE82AB9C9DF69EE86D2BC522363A0D' +
    'ABC521979B0DEADA1DBF9A42D5C4484E0ABCD06BFA53DDEF' +
    '3C1B20EE3FD59D7C25E41D2B669E1EF16E6F52C3164DF4FB' +
    '7930E9E4E58857B6AC7D5F42D69F6D187763CF1D55034004' +
    '87F55BA57E31CC7A7135C886EFB4318AED6A1E012D9E6832' +
    'A907600A918130C46DC778F971AD0038092999A333CB8B7A' +
    '1A1DB93D7140003C2A4ECEA9F98D0ACC0A8291CDCEC97DCF' +
    '8EC9B55A7F88A46B4DB5A851F44182E1C68A007E5E0DD902' +
    '0BFD64B645036C7A4E677D2C38532A3A23BA4442CAF53EA6' +
    '3BB454329B7624C8917BDD64B1C0FD4CB38E8C334C701C3A' +
    'CDAD0657FCCFEC719B1F5C3E4E46041F388147FB4CFDB477' +
    'A52471F7A9A96910B855322EDB6340D8A00EF092350511E3' +
    '0ABEC1FFF9E3A26E7FB29F8C183023C3587E38DA0077D9B4' +
    '763E4E4B94B2BBC194C6651E77CAF992EEAAC0232A281BF6' +
    'B3A739C1226116820AE8DB5847A67CBEF9C9091B462D538C' +
    'D72B03746AE77F5E62292C311562A846505DC82DB854338A' +
    'E49F5235C95B91178CCF2DD5CACEF403EC9D1810C6272B04' +
    '5B3B71F9DC6B80D63FDD4A8E9ADB1E6962A69526D43161C1' +
    'A41D570D7938DAD4A40E329CD0E40E65FFFFFFFFFFFFFFFF';
  {* RFC 7919 中推荐的 Diffie-Hellman 使用的 6144 位素数}

  CN_PRIME_FFDHE_8192 =
    'FFFFFFFFFFFFFFFFADF85458A2BB4A9AAFDC5620273D3CF1' +
    'D8B9C583CE2D3695A9E13641146433FBCC939DCE249B3EF9' +
    '7D2FE363630C75D8F681B202AEC4617AD3DF1ED5D5FD6561' +
    '2433F51F5F066ED0856365553DED1AF3B557135E7F57C935' +
    '984F0C70E0E68B77E2A689DAF3EFE8721DF158A136ADE735' +
    '30ACCA4F483A797ABC0AB182B324FB61D108A94BB2C8E3FB' +
    'B96ADAB760D7F4681D4F42A3DE394DF4AE56EDE76372BB19' +
    '0B07A7C8EE0A6D709E02FCE1CDF7E2ECC03404CD28342F61' +
    '9172FE9CE98583FF8E4F1232EEF28183C3FE3B1B4C6FAD73' +
    '3BB5FCBC2EC22005C58EF1837D1683B2C6F34A26C1B2EFFA' +
    '886B4238611FCFDCDE355B3B6519035BBC34F4DEF99C0238' +
    '61B46FC9D6E6C9077AD91D2691F7F7EE598CB0FAC186D91C' +
    'AEFE130985139270B4130C93BC437944F4FD4452E2D74DD3' +
    '64F2E21E71F54BFF5CAE82AB9C9DF69EE86D2BC522363A0D' +
    'ABC521979B0DEADA1DBF9A42D5C4484E0ABCD06BFA53DDEF' +
    '3C1B20EE3FD59D7C25E41D2B669E1EF16E6F52C3164DF4FB' +
    '7930E9E4E58857B6AC7D5F42D69F6D187763CF1D55034004' +
    '87F55BA57E31CC7A7135C886EFB4318AED6A1E012D9E6832' +
    'A907600A918130C46DC778F971AD0038092999A333CB8B7A' +
    '1A1DB93D7140003C2A4ECEA9F98D0ACC0A8291CDCEC97DCF' +
    '8EC9B55A7F88A46B4DB5A851F44182E1C68A007E5E0DD902' +
    '0BFD64B645036C7A4E677D2C38532A3A23BA4442CAF53EA6' +
    '3BB454329B7624C8917BDD64B1C0FD4CB38E8C334C701C3A' +
    'CDAD0657FCCFEC719B1F5C3E4E46041F388147FB4CFDB477' +
    'A52471F7A9A96910B855322EDB6340D8A00EF092350511E3' +
    '0ABEC1FFF9E3A26E7FB29F8C183023C3587E38DA0077D9B4' +
    '763E4E4B94B2BBC194C6651E77CAF992EEAAC0232A281BF6' +
    'B3A739C1226116820AE8DB5847A67CBEF9C9091B462D538C' +
    'D72B03746AE77F5E62292C311562A846505DC82DB854338A' +
    'E49F5235C95B91178CCF2DD5CACEF403EC9D1810C6272B04' +
    '5B3B71F9DC6B80D63FDD4A8E9ADB1E6962A69526D43161C1' +
    'A41D570D7938DAD4A40E329CCFF46AAA36AD004CF600C838' +
    '1E425A31D951AE64FDB23FCEC9509D43687FEB69EDD1CC5E' +
    '0B8CC3BDF64B10EF86B63142A3AB8829555B2F747C932665' +
    'CB2C0F1CC01BD70229388839D2AF05E454504AC78B758282' +
    '2846C0BA35C35F5C59160CC046FD8251541FC68C9C86B022' +
    'BB7099876A460E7451A8A93109703FEE1C217E6C3826E52C' +
    '51AA691E0E423CFC99E9E31650C1217B624816CDAD9A95F9' +
    'D5B8019488D9C0A0A1FE3075A577E23183F81D4A3F2FA457' +
    '1EFC8CE0BA8A4FE8B6855DFE72B0A66EDED2FBABFBE58A30' +
    'FAFABE1C5D71A87E2F741EF8C1FE86FEA6BBFDE530677F0D' +
    '97D11D49F7A8443D0822E506A9F4614E011E2A94838FF88C' +
    'D68C8BB7C5C6424CFFFFFFFFFFFFFFFF';
  {* RFC 7919 中推荐的 Diffie-Hellman 使用的 8192 位素数}

type
  TCnFeldmanVssPiece = class
  {* Feldman VSS 分片实现类}
  private
    FOrder: TCnBigNumber;
    FShare: TCnBigNumber;
    FCommitments: TCnBigNumberList;
    function GetCommitment(Index: Integer): TCnBigNumber;
    function GetCommitmentCount: Integer;
  public
    constructor Create; virtual;
    {* 构造函数}
    destructor Destroy; override;
    {* 析构函数}

    property Order: TCnBigNumber read FOrder;
    {* 自变量 X}
    property Share: TCnBigNumber read FShare;
    {* 对应的秘密分片}
    property CommitmentCount: Integer read GetCommitmentCount;
    {* 公开的验证值列表数量}
    property Commitments[Index: Integer]: TCnBigNumber read GetCommitment;
    {* 公开的验证值列表}
  end;

// ====================== Shamir 门限方案实现秘密共享 ==========================

function CnInt64ShamirSplit(Secret: Int64; ShareCount: Integer; Threshold: Integer;
  OutShares: TCnInt64List; var Prime: Int64): Boolean;
{* 用 Shamir 门限方案实现 Int64 的秘密共享。将一 Int64 值拆分为 ShareCount 个 Int64 值
   只需要其中 Threshold 个值及其顺序就能还原 Secret，返回是否拆分成功。
   拆分值放 OutShares 中，对应顺序值为其下标 + 1（如第 0 项对应 1）。
   相关素数可以在 Prime 中指定，如为 0，则生成符合要求的素数值返回；
   如传入的 Prime 非素数或不大于 Secret，内部会重新生成；若 Secret 过大导致
   Int64 范围内不存在更大的素数，则拆分直接失败并返回 ECN_SECRET_PRIME_ERROR。

   参数：
     Secret: Int64                        - 待拆分的秘密数据
     ShareCount: Integer                  - 拆分的分片数量
     Threshold: Integer                   - 还原的分片数量
     OutShares: TCnInt64List              - 输出的拆分值列表
     var Prime: Int64                     - 可指定素数，如果非素数或过小，内部会重新生成

   返回值：Boolean                        - 返回拆分是否成功
}

function CnInt64ShamirReconstruct(Prime: Int64; InOrders: TCnInt64List;
  InShares: TCnInt64List; out Secret: Int64): Boolean;
{* 用 Shamir 门限方案实现 Int64 的秘密共享。将 Threshold 个拆分后的 Int64 值与其对应序号并结合
   大素数重组成 Secret，返回是否重组成功。成功则秘密值放 Secret 中返回。


   参数：
     Prime: Int64                         - 拆分时使用的素数
     InOrders: TCnInt64List               - 分片序号列表
     InShares: TCnInt64List               - 分片对应的拆分值列表
     out Secret: Int64                    - 输出重组的秘密数据

   返回值：Boolean                        - 返回重组是否成功
}

function CnShamirSplit(Secret: TCnBigNumber; ShareCount: Integer; Threshold: Integer;
  OutOrders: TCnBigNumberList; OutShares: TCnBigNumberList; Prime: TCnBigNumber): Boolean;
{* 用 Shamir 门限方案实现大数范围内的秘密共享。将一大数 Secret 拆分为 ShareCount 个大数值
   只需要其中 Threshold 个值及其顺序就能还原 Secret，返回是否拆分成功。
   拆分顺序放 InOrders 中（其内容是 1 2 3 4 ……），拆分值放 OutShares 中
   如 Prime 值不为 0 且大于 Secret 的话，调用者需自行保证 Prime 为素数。

   参数：
     Secret: TCnBigNumber                 - 待拆分的秘密数据
     ShareCount: Integer                  - 拆分的分片数量
     Threshold: Integer                   - 还原的分片数量
     OutOrders: TCnBigNumberList          - 输出的分片序号列表
     OutShares: TCnBigNumberList          - 输出的拆分值列表
     Prime: TCnBigNumber                  - 可指定素数，0 则内部生成

   返回值：Boolean                        - 返回拆分是否成功
}

function CnShamirReconstruct(Prime: TCnBigNumber; InOrders: TCnBigNumberList;
  InShares: TCnBigNumberList; OutSecret: TCnBigNumber): Boolean;
{* 用 Shamir 门限方案实现大数范围内的秘密共享。将 Threshold 个拆分后的大数值与其对应序号并结合
   大素数重组成 Secret，返回是否重组成功。成功则秘密值放 Secret 中返回。
   注意：InOrders 中每个 x 坐标必须在 [1, Prime) 范围内且两两互异，
   否则返回 False 并设置错误码 ECN_SECRET_INVALID_INPUT。

   参数：
     Prime: TCnBigNumber                  - 拆分时使用的素数
     InOrders: TCnBigNumberList           - 分片序号列表
     InShares: TCnBigNumberList           - 分片序号对应的拆分值列表
     OutSecret: TCnBigNumber              - 输出重组的秘密数据

   返回值：Boolean                        - 返回重组是否成功
}

// =============== Feldman's VSS 扩展 Shamir 门限方案实现秘密共享 ==============

function CnInt64FeldmanVssGeneratePrime(out Prime: Int64; out Generator: Int64): Boolean;
{* 生成 Feldman VSS 所需的素数和生成元，返回是否生成成功。（注意不同于 DH 的要求）
   其中素数（大）减一的一半也是素数（小），生成元的小素数幂模大素数值为 1。

   参数：
     out Prime: Int64                     - 生成的素数
     out Generator: Int64                 - 生成的生成元

   返回值：Boolean                        - 返回生成是否成功
}

function CnInt64FeldmanVssSplit(Secret: Int64; ShareCount: Integer; Threshold: Integer;
  OutShares: TCnInt64List; OutCommitments: TCnInt64List; var Prime: Int64; var Generator: Int64): Boolean;
{* Feldman 扩展的 Shamir 门限方案实现 Int64 的秘密共享。
   将一 Int64 值拆分为 ShareCount 个 Int64 值，并生成验证值（Commitment）。
   只需要其中 Threshold 个值及其顺序就能还原 Secret，返回是否拆分成功。
   拆分值放 OutShares 中，对应顺序值为其下标 + 1（如第 0 项对应 1）。
   拆分的 Share 值可通过 CnInt64FeldmanVssVerify 用公开的验证值来验证其是否合法。
   相关素数可以在 Prime 中指定，如为 0，则生成符合要求的素数值返回；
   若 Prime 已指定而 Generator 为 0，则针对该 Prime 生成对应生成元。
   指定值不符合安全素数/生成元要求时返回 False 并设置 ECN_SECRET_PRIME_ERROR。
   注意内部封装的 Shamir 使用的素数是 (Prime - 1) / 2，并非 Prime。

   参数：
     Secret: Int64                        - 待拆分的秘密数据
     ShareCount: Integer                  - 拆分的分片数量
     Threshold: Integer                   - 还原的分片数量
     OutShares: TCnInt64List              - 输出的拆分值列表
     OutCommitments: TCnInt64List         - 输出的验证值列表
     var Prime: Int64                     - 可指定素数，0 则内部生成
     var Generator: Int64                 - 可指定生成元，0 则内部生成

   返回值：Boolean                        - 返回拆分是否成功
}

function CnInt64FeldmanVssVerify(Prime: Int64; Generator: Int64; InOrder: Int64;
  InShare: Int64; Commitments: TCnInt64List): Boolean;
{* Feldman 扩展的 Shamir 门限方案实现 Int64 的秘密共享，返回验证是否通过。
   用公开的验证值来验证某序号的秘密分片是否合法。

   参数：
     Prime: Int64                         - 拆分时使用的素数
     Generator: Int64                     - 拆分时使用的生成元
     InOrder: Int64                       - 待验证的分片序号
     InShare: Int64                       - 待验证的分片序号对应的拆分值
     Commitments: TCnInt64List            - 待验证的验证值列表

   返回值：Boolean                        - 返回验证是否成功
}

function CnInt64FeldmanVssReconstruct(Prime: Int64; Generator: Int64; InOrders: TCnInt64List;
  InShares: TCnInt64List; Commitments: TCnInt64List; out Secret: Int64; Verify: Boolean = True): Boolean;
{* Feldman 扩展的 Shamir 门限方案实现 Int64 的秘密共享。Verify 表示重组前是否进行验证。
   将 Threshold 个拆分后的 Int64 值与其对应序号并结合大素数重组成 Secret，
   返回是否重组成功，成功则秘密值放 Secret 中返回。

   参数：
     Prime: Int64                         - 拆分时使用的素数
     Generator: Int64                     - 拆分时使用的生成元
     InOrders: TCnInt64List               - 待重组的分片序号列表
     InShares: TCnInt64List               - 待重组的分片序号对应的拆分值列表
     Commitments: TCnInt64List            - 待重组的验证值列表
     out Secret: Int64                    - 输出重组的秘密数据
     Verify: Boolean                      - 重组前是否进行验证

   返回值：Boolean                        - 返回重组是否成功
}

function CnFeldmanVssSplit(Secret: TCnBigNumber; ShareCount: Integer; Threshold: Integer;
  OutOrders: TCnBigNumberList; OutShares: TCnBigNumberList; OutCommitments: TCnBigNumberList;
  Prime: TCnBigNumber; Generator: TCnBigNumber): Boolean;
{* Feldman 扩展的 Shamir 门限方案实现大数范围内的秘密共享，
   将 Threshold 个拆分后的大数值与其对应序号并结合，并生成验证值（Commitment），返回拆分是否成功。
   拆分出的值可通过 CnFeldmanVssVerify 用公开的验证值来验证其是否合法。
   相关素数因生成困难，须由外界传入，可使用 CN_PRIME_FFDHE_* 系列符合 2q + 1 的素数，
   生成元均为 2。Prime 必须为安全素数（Prime 与 (Prime - 1) / 2 均为素数），
   Generator 必须满足 1 < Generator < Prime 且 Generator^((Prime - 1) / 2) mod Prime = 1，
   且 (Prime - 1) / 2 须大于 Secret 和 ShareCount；内部封装的 Shamir 使用的素数是 (Prime - 1) / 2，并非 Prime。
   不满足上述条件时返回 False 并设置 ECN_SECRET_PRIME_ERROR。
   拆分后，Orders 与 Shares 一一对应各自分配给秘密持有方，Commitments 和 Prime、Generator 则全部公开。

   参数：
     Secret: TCnBigNumber                 - 待拆分的秘密数据
     ShareCount: Integer                  - 拆分的分片数量
     Threshold: Integer                   - 还原的分片数量
     OutOrders: TCnBigNumberList          - 输出的分片序号列表
     OutShares: TCnBigNumberList          - 输出的拆分值列表
     OutCommitments: TCnBigNumberList     - 输出的验证值
     Prime: TCnBigNumber                  - 必须传入符合要求的安全素数，不能为 0
     Generator: TCnBigNumber              - 必须传入符合要求的生成元，不能为 0

   返回值：Boolean                        - 返回拆分是否成功
}

function CnFeldmanVssVerify(Prime: TCnBigNumber; Generator: TCnBigNumber; InOrder: TCnBigNumber;
  InShare: TCnBigNumber; Commitments: TCnBigNumberList): Boolean;
{* Feldman 扩展的 Shamir 门限方案实现大数范围内的秘密共享分片数据验证，返回验证是否通过。
   用公开的验证值以及 Prime、Generator 来验证某序号的秘密分片是否合法。

   参数：
     Prime: TCnBigNumber                  - 拆分时使用的素数
     Generator: TCnBigNumber              - 拆分时使用的生成元
     InOrder: TCnBigNumber                - 待验证的分片序号
     InShare: TCnBigNumber                - 待验证的分片序号对应的拆分值
     Commitments: TCnBigNumberList        - 待验证的验证值列表

   返回值：Boolean                        - 返回验证是否成功
}

function CnFeldmanVssReconstruct(Prime: TCnBigNumber; Generator: TCnBigNumber;
  InOrders: TCnBigNumberList; InShares: TCnBigNumberList; Commitments: TCnBigNumberList;
  OutSecret: TCnBigNumber; Verify: Boolean = True): Boolean;
{* Feldman 扩展的 Shamir 门限方案实现大数范围内的秘密共享。Verify 表示重组前是否验证。
   将 Threshold 个拆分后的大数值与其对应序号并结合大素数重组成 Secret，返回是否重组成功。
   成功则秘密值放 Secret 中返回。

   参数：
     Prime: TCnBigNumber                  - 拆分时使用的素数
     Generator: TCnBigNumber              - 拆分时使用的生成元
     InOrders: TCnBigNumberList           - 待重组的分片序号列表
     InShares: TCnBigNumberList           - 待重组的分片序号对应的拆分值列表
     Commitments: TCnBigNumberList        - 待重组的验证值列表
     OutSecret: TCnBigNumber              - 输出重组的秘密数据
     Verify: Boolean                      - 重组前是否进行验证

   返回值：Boolean                        - 返回重组是否成功
}

implementation

function Int64FeldmanValidateParams(Prime, Generator: Int64; out Q: Int64): Boolean;
begin
  Result := False;
  Q := 0;
  if (Prime <= 2) or ((Prime and 1) = 0) then
    Exit;
  Q := (Prime - 1) shr 1;
  if (Q <= 1) or (Generator <= 1) or (Generator >= Prime) then
    Exit;
  if not CnInt64IsPrime(TUInt64(Prime)) then
    Exit;
  if not CnInt64IsPrime(TUInt64(Q)) then
    Exit;
  if PowerMod(TUInt64(Generator), TUInt64(Q), TUInt64(Prime)) <> 1 then
    Exit;
  Result := True;
end;

function Int64FeldmanFindGenerator(Prime, Q: Int64; out Generator: Int64): Boolean;
var
  I: Int64;
begin
  Result := False;
  Generator := 0;
  I := 2;
  while I < Prime do
  begin
    if PowerMod(TUInt64(I), TUInt64(Q), TUInt64(Prime)) = 1 then
    begin
      Generator := I;
      Result := True;
      Exit;
    end;
    if I >= High(Int64) then
      Break;
    Inc(I);
  end;
end;

function BigFeldmanValidateParams(Prime, Generator, Q: TCnBigNumber;
  CheckPrime: Boolean): Boolean;
var
  PowV: TCnBigNumber;
begin
  Result := False;
  if (Prime = nil) or (Generator = nil) or (Q = nil) then
    Exit;
  if Prime.IsNegative or (BigNumberCompareInteger(Prime, 2) <= 0) or
    (not Prime.IsOdd) then
    Exit;
  if Generator.IsNegative or (BigNumberCompareInteger(Generator, 1) <= 0) or
    (BigNumberCompare(Generator, Prime) >= 0) then
    Exit;
  if BigNumberCopy(Q, Prime) = nil then
    Exit;
  if not Q.SubWord(1) then
    Exit;
  Q.ShiftRightOne;
  if Q.IsNegative or (BigNumberCompareInteger(Q, 1) <= 0) then
    Exit;
  if CheckPrime then
  begin
    if not BigNumberBPSWIsPrime(Prime) then
      Exit;
    if not BigNumberBPSWIsPrime(Q) then
      Exit;
  end;
  PowV := nil;
  try
    PowV := TCnBigNumber.Create;
    if not BigNumberPowerMod(PowV, Generator, Q, Prime) then
      Exit;
    Result := PowV.IsOne;
  finally
    PowV.Free;
  end;
end;

function CnInt64ShamirSplit(Secret: Int64; ShareCount, Threshold: Integer;
  OutShares: TCnInt64List; var Prime: Int64): Boolean;
var
  Poly: TCnInt64Polynomial;
  I: Integer;
  J: Int64;
begin
  Result := False;

  if (OutShares = nil) or (Secret < 0) or (ShareCount < 3) or (Threshold < 2) or
    (ShareCount < Threshold) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;

  if (Prime <= 0) or (Prime <= Secret) or not CnInt64IsPrime(Prime) then // 如果非素数或过小，则重新生成
  begin
    if Secret < CN_PRIME_NUMBERS_SQRT_UINT32[High(CN_PRIME_NUMBERS_SQRT_UINT32)] then
      Prime := CN_PRIME_NUMBERS_SQRT_UINT32[High(CN_PRIME_NUMBERS_SQRT_UINT32)]
    else
    begin
      // 寻找一个比 Secret 大的素数：从 Secret + 1 起向上逐个测试。
      // Int64 范围内素数间隙远小于此搜索代价，必然很快找到；
      // 但 Secret 太接近 High(Int64) 时可能不存在更大的正素数，此时必须直接报错失败，
      // 绝不能带着 <= Secret 的 Prime 继续计算，否则 Poly[0] := Secret 会被 mod Prime 静默截断。
      Prime := 0;
      if Secret < High(Int64) then
      begin
        J := Secret + 1;
        while Prime = 0 do
        begin
          if CnInt64IsPrime(J) then
            Prime := J
          else if J < High(Int64) then
            Inc(J)
          else
            Break; // 已到 High(Int64) 仍非素数，范围内无更大的素数
        end;
      end;

      if Prime <= 0 then
      begin
        _CnSetLastError(ECN_SECRET_PRIME_ERROR);
        Exit;
      end;
    end;
  end;

  // 最终防线：无论如何进入多项式生成前必须保证 Prime 是大于 Secret 的素数
  if (Prime <= Secret) or not CnInt64IsPrime(Prime) then
  begin
    _CnSetLastError(ECN_SECRET_PRIME_ERROR);
    Exit;
  end;
  // 份额序号为 1..ShareCount，必须全部落在模 Prime 的不同非零余数中，
  // 否则会出现 x 坐标重复甚至 x mod Prime = 0 直接等于 Secret 的情况。
  if Prime <= Int64(ShareCount) then
  begin
    _CnSetLastError(ECN_SECRET_PRIME_ERROR);
    Exit;
  end;

  Poly := nil;
  try
    Poly := TCnInt64Polynomial.Create;

    Poly.MaxDegree := Threshold - 1;
    Poly[0] := Secret;
    for I := 1 to Poly.MaxDegree do
    begin
      try
        Poly[I] := RandomInt64LessThan(Prime);
      except
        on ECnRandomAPIError do
        begin
          _CnSetLastError(ECN_SECRET_RANDOM_ERROR);
          Exit;
        end;
      end;
      if Poly[I] = 0 then  // 避免出现 0 系数造成负面影响
        Poly[I] := 1;
    end;

    // 生成了随机多项式
    OutShares.Clear;
    for I := 1 to ShareCount do
      OutShares.Add(Int64PolynomialGaloisGetValue(Poly, I, Prime));

    Result := True;
    _CnSetLastError(ECN_SECRET_OK);
  finally
    Poly.Free;
  end;
end;

function CnInt64ShamirReconstruct(Prime: Int64; InOrders, InShares: TCnInt64List;
  out Secret: Int64): Boolean;
var
  I, J: Integer;
  X, Y, N, D: Int64;
begin
  Result := False;
  Secret := 0;
  if (InOrders = nil) or (InShares = nil) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;
  if (Prime < 2) or (InOrders.Count < 2) or (InOrders.Count <> InShares.Count) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;
  if not CnInt64IsPrime(TUInt64(Prime)) then
  begin
    _CnSetLastError(ECN_SECRET_PRIME_ERROR);
    Exit;
  end;

  // 份额索引必须两两互异且均落在 [1, Prime) 内。
  // 旧实现不做校验：重复索引会导致拉格朗日分母连乘出 0，而底层 CnInt64ModularInverse2
  // 对 gcd<>1 静默返回 0，函数最终仍返回 True 并输出一个看似合法的错误秘密；
  // 索引 0 则等价于允许注入伪造点 (0, Y)，可直接把秘密改写为攻击者指定的值。
  // 注：大数版 BigNumberModularInverse 默认不检查 gcd，D 为 0 时同样静默返回错误逆值，
  //     因此大数版 CnShamirReconstruct 也必须做相同的预检。
  for I := 0 to InOrders.Count - 1 do
  begin
    if (InOrders[I] < 1) or (InOrders[I] >= Prime) then
    begin
      _CnSetLastError(ECN_SECRET_INVALID_INPUT);
      Exit;
    end;

    // 份额值也必须已约化到 [0, Prime) 内，未约化时底层乘法有溢出风险
    if (InShares[I] < 0) or (InShares[I] >= Prime) then
    begin
      _CnSetLastError(ECN_SECRET_INVALID_INPUT);
      Exit;
    end;

    for J := I + 1 to InOrders.Count - 1 do
    begin
      if InOrders[J] = InOrders[I] then
      begin
        _CnSetLastError(ECN_SECRET_INVALID_INPUT);
        Exit;
      end;
    end;
  end;

  // 拉格朗日插值公式，InOrder 是一堆 X 坐标，InShares 是一堆 Y 坐标
  // 有 T 个 Shares，则要累加 T 项，每项针对一个 X Y 坐标，有以下计算方法：
  // 每项 = 本Y * (-其他所有 X 的积) / (本X - 其他所有X) 的积)

  Secret := 0;
  for I := 0 to InOrders.Count - 1 do
  begin
    X := InOrders[I];
    Y := InShares[I];

    //  连乘的放到分子 N 中，连除的放到分母 D 中再求模逆元
    N := Y;
    D := 1;
    for J := 0 to InOrders.Count - 1 do
    begin
      if J <> I then
      begin
        // 分子须连乘 (0 - X_j) 即 -X_j。原先误乘 +X_j，会漏掉 (-1)^(n-1) 因子，
        // 导致偶数份重构静默返回 -Secret mod Prime 且仍报成功。
        N := Int64NonNegativeMulMod(N, Int64AddMod(0, -InOrders[J], Prime), Prime);
        D := Int64NonNegativeMulMod(D, Int64AddMod(X, -InOrders[J], Prime), Prime);
      end;
    end;
    D := CnInt64ModularInverse2(D, Prime);
    if D = 0 then  // 模逆失败按输入非法处理，不再静默产出错误结果
    begin
      Secret := 0;
      _CnSetLastError(ECN_SECRET_INVALID_INPUT);
      Exit;
    end;

    N := Int64NonNegativeMulMod(N, D, Prime);
    Secret := Int64AddMod(Secret, N, Prime);
  end;

  Result := True;
  _CnSetLastError(ECN_SECRET_OK);
end;

function CnShamirSplit(Secret: TCnBigNumber; ShareCount, Threshold: Integer;
  OutOrders, OutShares: TCnBigNumberList; Prime: TCnBigNumber): Boolean;
var
  Poly: TCnBigNumberPolynomial;
  T: TCnBigNumber;
  I, Bits: Integer;
begin
  Result := False;

  if (Secret = nil) or (OutOrders = nil) or (OutShares = nil) or (Prime = nil) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;
  if (Secret.IsNegative) or (ShareCount < 3) or (Threshold < 2) or (ShareCount < Threshold) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;

  // 如果传进来的素数为空、比 Secret 小或根本不是素数，则重新生成。
  // 合数模下不同份额的 x 坐标之差的模逆可能不存在，会让重构静默返回错误的秘密，故须校验素性。
  if Prime.IsZero or Prime.IsNegative or (BigNumberCompare(Prime, Secret) <= 0) or
    not BigNumberBPSWIsPrime(Prime) then
  begin
    // 寻找一个比 Secret 大的素数，以 Bits 为媒介
    Bits := Secret.GetBitsCount + 1;
    if Bits < CN_SHAMIR_DEFAULT_PRIME_BITS then
      Bits := CN_SHAMIR_DEFAULT_PRIME_BITS;

    try
      if not BigNumberGeneratePrimeByBitsCount(Prime, Bits) then
      begin
        _CnSetLastError(ECN_SECRET_PRIME_ERROR);
        Exit;
      end;
    except
      on ECnRandomAPIError do
      begin
        _CnSetLastError(ECN_SECRET_RANDOM_ERROR);
        Exit;
      end;
    end;
  end;

  // 份额序号为 1..ShareCount，必须全部落在模 Prime 的不同非零余数中
  if BigNumberCompareInteger(Prime, ShareCount) <= 0 then
  begin
    _CnSetLastError(ECN_SECRET_PRIME_ERROR);
    Exit;
  end;

  Poly := nil;
  T := nil;

  try
    Poly := TCnBigNumberPolynomial.Create;

    Poly.MaxDegree := Threshold - 1;
    if BigNumberCopy(Poly[0], Secret) = nil then
    begin
      _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
      Exit;
    end;

    for I := 1 to Poly.MaxDegree do
    begin
      try
        if not BigNumberRandRange(Poly[I], Prime) then
        begin
          _CnSetLastError(ECN_SECRET_RANDOM_ERROR);
          Exit;
        end;
      except
        on ECnRandomAPIError do
        begin
          _CnSetLastError(ECN_SECRET_RANDOM_ERROR);
          Exit;
        end;
      end;

      if Poly[I].IsZero then // 避免系数出现 0
        if not Poly[I].SetOne then
        begin
          _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
          Exit;
        end;
    end;

    // 生成了随机多项式，用 1 到 ShareCount 代入分别求值
    OutOrders.Clear;
    OutShares.Clear;

    T := TCnBigNumber.Create;
    for I := 1 to ShareCount do
    begin
      if not OutOrders.Add.SetWord(I) then
      begin
        _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
        Exit;
      end;
      if not T.SetWord(I) then
      begin
        _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
        Exit;
      end;
      if not BigNumberPolynomialGaloisGetValue(OutShares.Add, Poly, T, Prime) then
      begin
        _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
        Exit;
      end;
    end;

    Result := True;
    _CnSetLastError(ECN_SECRET_OK);
  finally
    T.Free;
    Poly.Free;
  end;
end;

function CnShamirReconstruct(Prime: TCnBigNumber; InOrders, InShares: TCnBigNumberList;
  OutSecret: TCnBigNumber): Boolean;
var
  I, J: Integer;
  X, Y, T, N, D, NegX: TCnBigNumber;
begin
  Result := False;
  if (Prime = nil) or (InOrders = nil) or (InShares = nil) or (OutSecret = nil) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;
  if Prime.IsNegative or (BigNumberCompareInteger(Prime, 1) <= 0) or
    (InOrders.Count < 2) or (InOrders.Count <> InShares.Count) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;
  if not BigNumberBPSWIsPrime(Prime) then
  begin
    _CnSetLastError(ECN_SECRET_PRIME_ERROR);
    Exit;
  end;

  // 预检：每个份额的 x 坐标必须在 [1, Prime) 内且两两互异。
  // x 坐标重复时拉格朗日插值分母 D 为 0，BigNumberModularInverse 默认不检查
  // gcd，会静默返回错误逆值，导致本函数返回 True 并输出看似合法实则错误的
  // 秘密；x 为 0 时等价于把份额值 (0, Y) 直接当作插值点秘密，同样错误，均需拦截。
  for I := 0 to InOrders.Count - 1 do
  begin
    if InOrders[I].IsNegative or InOrders[I].IsZero or
      (BigNumberCompare(InOrders[I], Prime) >= 0) then
    begin
      _CnSetLastError(ECN_SECRET_INVALID_INPUT);
      Exit;
    end;

    // 份额值本身也必须已约化到 [0, Prime) 内。未约化的份额虽然在当前算法下多数仍能算出
    // 正确结果，但它破坏了份额的取值契约，且会让非法输入静默通过，故一并拦截。
    if InShares[I].IsNegative or (BigNumberCompare(InShares[I], Prime) >= 0) then
    begin
      _CnSetLastError(ECN_SECRET_INVALID_INPUT);
      Exit;
    end;

    for J := I + 1 to InOrders.Count - 1 do
    begin
      if BigNumberCompare(InOrders[I], InOrders[J]) = 0 then
      begin
        _CnSetLastError(ECN_SECRET_INVALID_INPUT);
        Exit;
      end;
    end;
  end;

  // 拉格朗日插值公式，InOrder 是一堆 X 坐标，InShares 是一堆 Y 坐标
  // 有 T 个 Shares，则要累加 T 项，每项针对一个 X Y 坐标，有以下计算方法：
  // 每项 = 本Y * (-其他所有 X 的积) / (本X - 其他所有X) 的积)

  N := nil;
  D := nil;
  T := nil;
  NegX := nil;

  try
    if not OutSecret.SetZero then
    begin
      _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
      Exit;
    end;

    T := TCnBigNumber.Create;
    N := TCnBigNumber.Create;
    D := TCnBigNumber.Create;
    NegX := TCnBigNumber.Create;

    for I := 0 to InOrders.Count - 1 do
    begin
      X := InOrders[I];
      Y := InShares[I];

      //  连乘的放到分子 N 中，连除的放到分母 D 中再求模逆元
      if BigNumberCopy(N, Y) = nil then
      begin
        _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
        Exit;
      end;
      D.SetOne;

      for J := 0 to InOrders.Count - 1 do
      begin
        if J <> I then
        begin
          // 分子须连乘 (0 - X_j) 即 -X_j。原先误乘 +X_j，会漏掉 (-1)^(n-1) 因子，
          // 导致偶数份重构静默返回 -Secret mod Prime 且仍报成功。
          if not BigNumberSubMod(NegX, Prime, InOrders[J], Prime) then  // NegX = -X_j mod Prime
          begin
            _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
            Exit;
          end;

          if not BigNumberDirectMulMod(N, N, NegX, Prime) then
          begin
            _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
            Exit;
          end;

          if not BigNumberSubMod(T, X, InOrders[J], Prime) then
          begin
            _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
            Exit;
          end;

          if not BigNumberDirectMulMod(D, D, T, Prime) then
          begin
            _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
            Exit;
          end;
        end;
      end;

      // 分母 D 必须真正可逆。传入 True 以校验 gcd，合数模或非法输入下 D 与 Prime 不互素时
      // 这里会失败并返回 False，不再像默认那样静默给出一个错误的逆值。
      if not BigNumberModularInverse(T, D, Prime, True) then
      begin
        _CnSetLastError(ECN_SECRET_INVALID_INPUT);
        Exit;
      end;

      if not BigNumberDirectMulMod(N, T, N, Prime) then
      begin
        _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
        Exit;
      end;

      if not BigNumberAddMod(OutSecret, OutSecret, N, Prime) then
      begin
        _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
        Exit;
      end;
    end;

    Result := True;
    _CnSetLastError(ECN_SECRET_OK);
  finally
    T.Free;
    D.Free;
    N.Free;
    NegX.Free;
  end;
end;

function CnInt64FeldmanVssGeneratePrime(out Prime, Generator: Int64): Boolean;
var
  I: Integer;
  Q: Int64;
begin
  Result := False;
  Prime := 0;
  Generator := 0;
  try
    for I := 1 to 1000 do
    begin
      Prime := CnGenerateInt64Prime2;
      if Prime <= 2 then
        Continue;
      Q := (Prime - 1) shr 1;

      if not CnInt64IsPrime(TUInt64(Q)) then
        Continue;

      if Int64FeldmanFindGenerator(Prime, Q, Generator) then
      begin
        Result := True;
        _CnSetLastError(ECN_SECRET_OK);
        Exit;
      end;
    end;
  except
    on ECnRandomAPIError do
    begin
      Prime := 0;
      Generator := 0;
      _CnSetLastError(ECN_SECRET_RANDOM_ERROR);
      Exit;
    end;
  end;
  Prime := 0;
  Generator := 0;
  _CnSetLastError(ECN_SECRET_PRIME_ERROR);
end;

function CnInt64FeldmanVssSplit(Secret: Int64; ShareCount, Threshold: Integer;
  OutShares, OutCommitments: TCnInt64List; var Prime, Generator: Int64): Boolean;
var
  Poly: TCnInt64Polynomial;
  Q: Int64;
  I: Integer;
begin
  Result := False;
  if (OutShares = nil) or (OutCommitments = nil) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;
  if (Secret < 0) or (ShareCount < 3) or (Threshold < 2) or (ShareCount < Threshold) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;

  if Prime = 0 then
  begin
    if not CnInt64FeldmanVssGeneratePrime(Prime, Generator) then
      Exit;
  end
  else if Generator = 0 then
  begin
    if (Prime <= 2) or ((Prime and 1) = 0) then
    begin
      _CnSetLastError(ECN_SECRET_PRIME_ERROR);
      Exit;
    end;
    Q := (Prime - 1) shr 1;
    if (Q <= 1) or not CnInt64IsPrime(TUInt64(Prime)) or
      not CnInt64IsPrime(TUInt64(Q)) then
    begin
      _CnSetLastError(ECN_SECRET_PRIME_ERROR);
      Exit;
    end;
    if not Int64FeldmanFindGenerator(Prime, Q, Generator) then
    begin
      _CnSetLastError(ECN_SECRET_PRIME_ERROR);
      Exit;
    end;
  end;

  if not Int64FeldmanValidateParams(Prime, Generator, Q) then
  begin
    _CnSetLastError(ECN_SECRET_PRIME_ERROR);
    Exit;
  end;

  // 拆分域为 Q，秘密和份额序号都必须落在 [0, Q) / [1, Q) 内，
  // 否则重构结果静默截断或产生重复份额。
  if Secret >= Q then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;
  if Int64(ShareCount) >= Q then
  begin
    _CnSetLastError(ECN_SECRET_PRIME_ERROR);
    Exit;
  end;

  // 开始照搬 Shamir 门限方案拆分，但拆分用 Q，算 Commits 用 Prime
  Poly := nil;
  try
    Poly := TCnInt64Polynomial.Create;

    Poly.MaxDegree := Threshold - 1;
    Poly[0] := Secret;
    for I := 1 to Poly.MaxDegree do
    begin
      try
        Poly[I] := RandomInt64LessThan(Q);
      except
        on ECnRandomAPIError do
        begin
          _CnSetLastError(ECN_SECRET_RANDOM_ERROR);
          Exit;
        end;
      end;
      if Poly[I] = 0 then  // 避免出现 0 系数造成负面影响
        Poly[I] := 1;
    end;

    // 生成了随机多项式
    OutShares.Clear;
    for I := 1 to ShareCount do
      OutShares.Add(Int64PolynomialGaloisGetValue(Poly, I, Q));

    // 生成系数的验证值
    OutCommitments.Clear;
    for I := 1 to Threshold do
      OutCommitments.Add(Int64(PowerMod(TUInt64(Generator), TUInt64(Poly[I - 1]),
        TUInt64(Prime))));

    Result := True;
    _CnSetLastError(ECN_SECRET_OK);
  finally
    Poly.Free;
  end;
end;

function CnInt64FeldmanVssVerify(Prime, Generator: Int64; InOrder, InShare: Int64;
  Commitments: TCnInt64List): Boolean;
var
  I: Integer;
  L, R, T, Q: Int64;
begin
  Result := False;
  if Commitments = nil then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;
  if not Int64FeldmanValidateParams(Prime, Generator, Q) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;
  if Commitments.Count < 2 then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;
  if (InOrder < 1) or (InOrder >= Q) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;
  if (InShare < 0) or (InShare >= Q) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;
  for I := 0 to Commitments.Count - 1 do
  begin
    if (Commitments[I] < 1) or (Commitments[I] >= Prime) then
    begin
      _CnSetLastError(ECN_SECRET_INVALID_INPUT);
      Exit;
    end;
  end;

  // 验证某分片是否正确，先计算 Generator^InShare mod Prime
  L := Int64(PowerMod(TUInt64(Generator), TUInt64(InShare), TUInt64(Prime)));

  // 再计算多项的积，每项序数 I，是 Commitments[I]^(InOrder^I) mod Prime
  R := 1;
  for I := 0 to Commitments.Count - 1 do
  begin
    T := Int64(PowerPowerMod(TUInt64(Commitments[I]), TUInt64(InOrder), TUInt64(I),
      TUInt64(Prime)));
    R := Int64(MultipleMod(TUInt64(R), TUInt64(T), TUInt64(Prime)));
  end;

  Result := L = R;
  if Result then
    _CnSetLastError(ECN_SECRET_OK)
  else
    _CnSetLastError(ECN_SECRET_FELDMAN_CHECKERROR);
end;

function CnInt64FeldmanVssReconstruct(Prime, Generator: Int64; InOrders, InShares,
  Commitments: TCnInt64List; out Secret: Int64; Verify: Boolean): Boolean;
var
  I: Integer;
  Q: Int64;
begin
  Result := False;
  Secret := 0;
  if (InOrders = nil) or (InShares = nil) or (Commitments = nil) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;
  if (Prime < 2) or (Generator < 2) or (InOrders.Count <> InShares.Count)
    or (InOrders.Count < 2) or (Commitments.Count <= 1) or
    (InOrders.Count < Commitments.Count) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;
  if not Int64FeldmanValidateParams(Prime, Generator, Q) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;

  if Verify then
  begin
    for I := 0 to InOrders.Count - 1 do
    begin
      if not CnInt64FeldmanVssVerify(Prime, Generator, InOrders[I],
        InShares[I], Commitments) then
      begin
        _CnSetLastError(ECN_SECRET_FELDMAN_CHECKERROR);
        Exit;
      end;
    end;
  end;

  Result := CnInt64ShamirReconstruct(Q, InOrders, InShares, Secret);
end;

function CnFeldmanVssSplit(Secret: TCnBigNumber; ShareCount, Threshold: Integer;
  OutOrders, OutShares, OutCommitments: TCnBigNumberList; Prime, Generator: TCnBigNumber): Boolean;
var
  Poly: TCnBigNumberPolynomial;
  T, Q: TCnBigNumber;
  I: Integer;
begin
  Result := False;

  if (Secret = nil) or (OutOrders = nil) or (OutShares = nil) or
    (OutCommitments = nil) or (Prime = nil) or (Generator = nil) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;
  if (Secret.IsNegative) or (ShareCount < 3) or (Threshold < 2) or (ShareCount < Threshold) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;

  Q := nil;
  Poly := nil;
  T := nil;

  try
    Q := TCnBigNumber.Create;
    // 校验 Prime 为安全素数、Generator 为阶 Q 的生成元
    if not BigFeldmanValidateParams(Prime, Generator, Q, True) then
    begin
      _CnSetLastError(ECN_SECRET_PRIME_ERROR);
      Exit;
    end;

    // 多项式定义在 GF(Q) 上，秘密必须小于 Q = (P-1)/2，
    // 否则拆分与验证全部自洽，但重构返回的是 Secret mod Q，静默截断
    if BigNumberCompare(Q, Secret) <= 0 then
    begin
      _CnSetLastError(ECN_SECRET_PRIME_ERROR);
      Exit;
    end;
    if BigNumberCompareInteger(Q, ShareCount) <= 0 then
    begin
      _CnSetLastError(ECN_SECRET_PRIME_ERROR);
      Exit;
    end;

    Poly := TCnBigNumberPolynomial.Create;
    Poly.MaxDegree := Threshold - 1;
    if BigNumberCopy(Poly[0], Secret) = nil then
    begin
      _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
      Exit;
    end;

    for I := 1 to Poly.MaxDegree do
    begin
      try
        if not BigNumberRandRange(Poly[I], Q) then
        begin
          _CnSetLastError(ECN_SECRET_RANDOM_ERROR);
          Exit;
        end;
      except
        on ECnRandomAPIError do
        begin
          _CnSetLastError(ECN_SECRET_RANDOM_ERROR);
          Exit;
        end;
      end;

      if Poly[I].IsZero then // 避免系数出现 0
        if not Poly[I].SetOne then
        begin
          _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
          Exit;
        end;
    end;

    // 生成了随机多项式，用 1 到 ShareCount 代入分别求值
    OutOrders.Clear;
    OutShares.Clear;

    T := TCnBigNumber.Create;
    for I := 1 to ShareCount do
    begin
      if not OutOrders.Add.SetWord(I) then
      begin
        _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
        Exit;
      end;
      if not T.SetWord(I) then
      begin
        _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
        Exit;
      end;
      if not BigNumberPolynomialGaloisGetValue(OutShares.Add, Poly, T, Q) then
      begin
        _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
        Exit;
      end;
    end;

    // 生成系数的验证值
    OutCommitments.Clear;
    for I := 1 to Threshold do
    begin
      if not BigNumberPowerMod(OutCommitments.Add, Generator, Poly[I - 1], Prime) then
      begin
        _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
        Exit;
      end;
    end;

    Result := True;
    _CnSetLastError(ECN_SECRET_OK);
  finally
    T.Free;
    Poly.Free;
    Q.Free;
  end;
end;

function CnFeldmanVssVerify(Prime, Generator: TCnBigNumber; InOrder, InShare: TCnBigNumber;
  Commitments: TCnBigNumberList): Boolean;
var
  I: Integer;
  L, R, T, D, Q: TCnBigNumber;
begin
  Result := False;

  if (Prime = nil) or (Generator = nil) or (InOrder = nil) or
    (InShare = nil) or (Commitments = nil) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;

  L := nil;
  R := nil;
  T := nil;
  D := nil;
  Q := nil;

  try
    Q := TCnBigNumber.Create;
    if not BigFeldmanValidateParams(Prime, Generator, Q, False) then
    begin
      _CnSetLastError(ECN_SECRET_INVALID_INPUT);
      Exit;
    end;
    if Commitments.Count < 2 then
    begin
      _CnSetLastError(ECN_SECRET_INVALID_INPUT);
      Exit;
    end;
    if InOrder.IsNegative or InOrder.IsZero or
      (BigNumberCompare(InOrder, Q) >= 0) then
    begin
      _CnSetLastError(ECN_SECRET_INVALID_INPUT);
      Exit;
    end;
    if InShare.IsNegative or (BigNumberCompare(InShare, Q) >= 0) then
    begin
      _CnSetLastError(ECN_SECRET_INVALID_INPUT);
      Exit;
    end;
    for I := 0 to Commitments.Count - 1 do
    begin
      if (Commitments[I] = nil) or Commitments[I].IsNegative or
        Commitments[I].IsZero or
        (BigNumberCompare(Commitments[I], Prime) >= 0) then
      begin
        _CnSetLastError(ECN_SECRET_INVALID_INPUT);
        Exit;
      end;
    end;

    // 验证某分片是否正确，先计算 Generator^InShare mod Prime
    L := TCnBigNumber.Create;
    if not BigNumberPowerMod(L, Generator, InShare, Prime) then
    begin
      _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
      Exit;
    end;

    // 再计算多项的积，每项序数 I，是 Commitments[I]^(InOrder^I) mod Prime
    R := TCnBigNumber.Create;
    if not R.SetOne then
    begin
      _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
      Exit;
    end;

    T := TCnBigNumber.Create;
    D := TCnBigNumber.Create;

    for I := 0 to Commitments.Count - 1 do
    begin
      if not D.SetWord(I) then
      begin
        _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
        Exit;
      end;
      if not BigNumberPowerPowerMod(T, Commitments[I], InOrder, D, Prime) then
      begin
        _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
        Exit;
      end;

      if not BigNumberDirectMulMod(R, R, T, Prime) then
      begin
        _CnSetLastError(ECN_SECRET_INTERNAL_ERROR);
        Exit;
      end;
    end;

    Result := BigNumberEqual(L, R);
    if Result then
      _CnSetLastError(ECN_SECRET_OK)
    else
      _CnSetLastError(ECN_SECRET_FELDMAN_CHECKERROR);
  finally
    Q.Free;
    D.Free;
    T.Free;
    R.Free;
    L.Free;
  end;
end;

function CnFeldmanVssReconstruct(Prime, Generator: TCnBigNumber; InOrders, InShares,
  Commitments: TCnBigNumberList; OutSecret: TCnBigNumber; Verify: Boolean = True): Boolean;
var
  I: Integer;
  Q: TCnBigNumber;
begin
  Result := False;
  if (Prime = nil) or (Generator = nil) or (InOrders = nil) or (InShares = nil) or
    (Commitments = nil) or (OutSecret = nil) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;
  if (InOrders.Count <> InShares.Count) or (InOrders.Count < 2) or
    (Commitments.Count <= 1) or (InOrders.Count < Commitments.Count) then
  begin
    _CnSetLastError(ECN_SECRET_INVALID_INPUT);
    Exit;
  end;

  Q := nil;
  try
    Q := TCnBigNumber.Create;
    if not BigFeldmanValidateParams(Prime, Generator, Q, False) then
    begin
      _CnSetLastError(ECN_SECRET_INVALID_INPUT);
      Exit;
    end;

    if Verify then
    begin
      for I := 0 to InOrders.Count - 1 do
      begin
        if not CnFeldmanVssVerify(Prime, Generator, InOrders[I],
          InShares[I], Commitments) then
        begin
          _CnSetLastError(ECN_SECRET_FELDMAN_CHECKERROR);
          Exit;
        end;
      end;
    end;

    Result := CnShamirReconstruct(Q, InOrders, InShares, OutSecret);
  finally
    Q.Free;
  end;
end;

{ TCnFeldmanVssPiece }

constructor TCnFeldmanVssPiece.Create;
begin
  inherited;
  FOrder := TCnBigNumber.Create;
  FShare := TCnBigNumber.Create;
  FCommitments := TCnBigNumberList.Create;
end;

destructor TCnFeldmanVssPiece.Destroy;
begin
  FCommitments.Free;
  FShare.Free;
  FOrder.Free;
  inherited;
end;

function TCnFeldmanVssPiece.GetCommitment(Index: Integer): TCnBigNumber;
begin
  Result := FCommitments[Index];
end;

function TCnFeldmanVssPiece.GetCommitmentCount: Integer;
begin
  Result := FCommitments.Count;
end;

end.
