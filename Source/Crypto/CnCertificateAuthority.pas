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

unit CnCertificateAuthority;
{* |<PRE>
================================================================================
* 软件名称：开发包基础库
* 单元名称：基于 RSA 与 ECC 的 CA 证书认证单元
* 单元作者：CnPack 开发组
* 备    注：生成客户端 CSR 文件做证书签名请求，类似于命令：
*
*               openssl req -new -key clientkey.pem -out client.csr -config /c/Program\ Files/Git/ssl/openssl.cnf
*
*               其中 clientkey.pem 是预先生成的 RSA 或 ECC 私钥
*
*           一次性生成自签名的 crt 证书：
*
*               openssl req -new -x509 -keyout ca.key -out ca.crt -config /c/Program\ Files/Git/ssl/openssl.cnf
*
*           或利用现有 Key 对此 Key 生成的 CSR 请求文件进行自签名：
*
*               openssl x509 -req -days 365 -in client.csr -signkey clientkey.pem -out selfsigned.crt
*
*           或利用 openssl ca 命令，用根私钥与根证书签发其他的 CSR 生成 CRT 证书
*
*           证书 CRT 文件解析字段说明，杂凑算法以 SHA256 为例：
*                        RSA 签 RSA                RSA 签 ECC                ECC 签 RSA           ECC 签 ECC
*     靠近签发者的类型： sha256WithRSAEncryption   sha256WithRSAEncryption   ecdsaWithSHA256      ecdsaWithSHA256
*     被签发者的类型：   rsaEncryption             ecPublicKey + 曲线类型    rsaEncryption        ecPublicKey + 曲线类型
*     最下面的总类型：   sha256WithRSAEncryption   sha256WithRSAEncryption   ecdsaWithSHA256      ecdsaWithSHA256
*
*           注意：签发者类型和总类型俩字段总是相同的，被签发者的类型不包括杂凑算法
*
*           逐级验证证书时，是拿父证书里的被签发者公钥来验证子证书的内容的杂凑值与子证书的签名内容是否对得上号
*           注：不支持 PKCS12 规范的证书及密钥包装格式
*
* 开发平台：WinXP + Delphi 5.0
* 兼容测试：暂未进行
* 本 地 化：该单元无需本地化处理
* 修改记录：2026.10.24 V1.11
*               修正加载畸形证书时的单文件 DoS：证书的签名值节点必须是内容长度
*               足够的 BIT STRING，否则拒绝；避免 BerDataLength - 1 得到负长度
*               导致 GetMemory(负数) 抛异常逸出到调用方
*               修正签发证书时签发者字段的取值：被签发证书的 issuer 应取上级证书
*               的 subject（签发者名字），原实现误取上级证书自身的 issuer，在多层
*               CA 链中会造成签发者名字链断裂
*           2026.10.22 V1.10
*               增加 IsSelfIssued 属性，仅比较签发者与被签发者的全部 DN 字段
*               是否相同；IsSelfSigned 改为加载证书时用其自身公钥验签的结果，
*               验签失败不影响证书结构解析；自签名验证复用加载结果，并增加外层
*               与内层签名算法一致、签名算法与公钥类型一致的校验
*               签发证书前校验上级证书的 Basic Constraints 与 Key Usage，上级
*               证书明确为非 CA 或 Key Usage 不含 keyCertSign 时拒绝签发；
*               修正 Key Usage 扩展解析时取错字节及位序映射错误的问题；
*               修正 KeyUsage 为空时提前退出导致 BasicConstraints 无法写入证书的问题
*           2026.10.16 V1.9
*               修正生成的证书序列号 DER 编码，最高字节不小于 $80 时补前导 0
*               字节，避免被解析为负数；证书序列号必须为大于 0 的十进制整数，
*               非法时相应函数返回 False（RFC 5280 的 4.1.2.2 要求证书序列号
*               为正整数）
*           2026.01.12 V1.8
*               增加签 v2 证书的函数，允许指定标准扩展与私有互联网扩展
*           2025.11.03 V1.7
*               增加两个从字节数组中读证书及证书请求的封装函数
*           2023.11.27 V1.6
*               读 PEM 格式的 CRT 证书时也支持二进制 ASN.1 格式的 CER 证书
*           2021.12.09 V1.5
*               加入 SM2/SM3 证书类型的解析支持
*           2020.04.17 V1.4
*               支持 ECC/RSA 证书父子校验
*           2020.04.08 V1.3
*               支持 ECC 证书请求、自签名、自签名校验与证书签发等
*           2019.05.06 V1.2
*               支持 Win32/Win64/MacOS
*           2018.07.22 V1.1
*               初步完成签发证书的功能
*           2018.06.15 V1.0
*               创建单元
================================================================================
|</PRE>}

interface

{$I CnPack.inc}

uses
  SysUtils, Classes, TypInfo, {$IFDEF MSWINDOWS} Windows, {$ELSE}
  {$IFDEF FPC} BaseUnix, Unix, {$ELSE}
  {$IFNDEF LINUX} DateUtils, {$ENDIF}
  {$ENDIF} {$ENDIF} CnNative,
  CnBigNumber, CnRSA, CnECC, CnBerUtils, CnPemUtils, CnMD5, CnSHA1, CnSHA2,
  CnSM3, CnSM2;

const
  CN_CRT_BASIC_VERSION_1 = 0;
  {* 证书规范版本号 0}
  CN_CRT_BASIC_VERSION_2 = 1;
  {* 证书规范版本号 1}
  CN_CRT_BASIC_VERSION_3 = 2;
  {* 证书规范版本号 2}

type
  ECnCAException = class(Exception);
  {* 证书相关异常}

  TCnCASignType = (ctMd5RSA, ctSha1RSA, ctSha256RSA, ctMd5Ecc, ctSha1Ecc,
    ctSha256Ecc, ctSM2withSM3, ctSha384Ecc, ctSha512Ecc);
  {* 证书签名使用的杂凑签名算法，ctSha1RSA 表示先 Sha1 再 RSA，但 ctSM2withSM3 表示先 SM3 再 SM2}

  TCnCASignTypes = set of TCnCASignType;
  {* 证书签名使用的杂凑签名算法集合}

  TCnCertificateBaseInfo = class(TPersistent)
  {* 描述证书中包含的普通字段信息}
  private
    FCountryName: string;
    FOrganizationName: string;
    FEmailAddress: string;
    FLocalityName: string;
    FCommonName: string;
    FOrganizationalUnitName: string;
    FStateOrProvinceName: string;
  public
    procedure Assign(Source: TPersistent); override;
    {* 从其他对象赋值而来。

       参数：
         Source: TPersistent              - 欲从之赋值的源对象

       返回值：（无）
    }

    function ToString: string; {$IFDEF OBJECT_HAS_TOSTRING} override; {$ENDIF}
    {* 转换为字符串

       参数：
         （无）

       返回值：string                     - 返回证书字段字符串
    }

  published
    property CountryName: string read FCountryName write FCountryName;
    {* 国家名}
    property StateOrProvinceName: string read FStateOrProvinceName write
      FStateOrProvinceName;
    {* 州名或省名}
    property LocalityName: string read FLocalityName write FLocalityName;
    {* 地区名或城市名}
    property OrganizationName: string read FOrganizationName write FOrganizationName;
    {* 组织名}
    property OrganizationalUnitName: string read FOrganizationalUnitName write
      FOrganizationalUnitName;
    {* 组织单位名}
    property CommonName: string read FCommonName write FCommonName;
    {* 域名}
    property EmailAddress: string read FEmailAddress write FEmailAddress;
    {* 电子邮件地址}
  end;

  // 以下是证书请求的声明

  TCnCertificateRequestInfo = class(TCnCertificateBaseInfo);
  {* 证书请求中包含的基本信息}

  TCnCertificateRequest = class(TObject)
  {* 描述证书请求中的信息，包括普通字段、公钥、摘要类型与签名等，兼容 RSA 与 ECC}
  private
    FIsRSA: Boolean;
    FCertificateRequestInfo: TCnCertificateRequestInfo;
    FRSAPublicKey: TCnRSAPublicKey;
    FEccPublicKey: TCnEccPublicKey;
    FCASignType: TCnCASignType;
    FSignValue: Pointer;
    FSignLength: Integer;
    FDigestLength: Integer;
    FDigestValue: Pointer;
    FRSADigestType: TCnRSASignDigestType;
    FEccCurveType: TCnEccCurveType;
    FEccDigestType: TCnEccSignDigestType;
    procedure SetCertificateRequestInfo(const Value: TCnCertificateRequestInfo);
    procedure SetRSAPublicKey(const Value: TCnRSAPublicKey);
    procedure SetEccPublicKey(const Value: TCnEccPublicKey);
    // 签名 Length 为 Key 的 Bit 数如 2048 Bit。
  public
    constructor Create; virtual;
    {* 构造函数}
    destructor Destroy; override;
    {* 析构函数}
    function ToString: string; {$IFDEF OBJECT_HAS_TOSTRING} override; {$ENDIF}
    {* 转换为字符串

       参数：
         （无）

       返回值：string                     - 返回证书请求字符串
    }

    property IsRSA: Boolean read FIsRSA write FIsRSA;
    {* 类型是 RSA 还是 ECC}
    property CertificateRequestInfo: TCnCertificateRequestInfo read
      FCertificateRequestInfo write SetCertificateRequestInfo;
    {* 证书 DN 信息}
    property RSAPublicKey: TCnRSAPublicKey read FRSAPublicKey write SetRSAPublicKey;
    {* 客户端 RSA 公钥}
    property EccPublicKey: TCnEccPublicKey read FEccPublicKey write SetEccPublicKey;
    {* 客户端 Ecc 公钥}
    property EccCurveType: TCnEccCurveType read FEccCurveType write FEccCurveType;
    {* ECC 曲线类型，不支持自定义曲线}
    property CASignType: TCnCASignType read FCASignType write FCASignType;
    {* 客户端使用的杂凑与签名算法}
    property SignValue: Pointer read FSignValue write FSignValue;
    {* 杂凑后签名的结果，析构时需释放}
    property SignLength: Integer read FSignLength write FSignLength;
    {* 杂凑后签名的结果长度}
    property RSADigestType: TCnRSASignDigestType read FRSADigestType write
      FRSADigestType;
    {* 客户端 RSA 杂凑使用的杂凑算法，应与 CASignType 意义相等}
    property EccDigestType: TCnEccSignDigestType read FEccDigestType write
      FEccDigestType;
    {* 客户端 Ecc 杂凑使用的杂凑算法，应与 CASignType 意义相等}
    property DigestValue: Pointer read FDigestValue write FDigestValue;
    {* 杂凑值，中间结果，不直接存储于 CSR 文件中，析构时需释放}
    property DigestLength: Integer read FDigestLength write FDigestLength;
    {* 杂凑值的长度}
  end;

  // 以上是证书请求的声明，以下是证书认证的声明

{
   Name ::= CHOICE
     rdnSequence  RDNSequence

   RDNSequence ::= SEQUENCE OF RelativeDistinguishedName

   RelativeDistinguishedName ::=
     SET SIZE (1..MAX) OF AttributeTypeAndValue

   AttributeTypeAndValue ::= SEQUENCE
     type     AttributeType,
     value    AttributeValue

   AttributeType ::= OBJECT IDENTIFIER

   AttributeValue ::= ANY -- DEFINED BY AttributeType

   DirectoryString ::= CHOICE
         teletexString           TeletexString (SIZE (1..MAX)),
         printableString         PrintableString (SIZE (1..MAX)),
         universalString         UniversalString (SIZE (1..MAX)),
         utf8String              UTF8String (SIZE (1..MAX)),
         bmpString               BMPString (SIZE (1..MAX))
}

  TCnCertificateNameInfo = class(TCnCertificateBaseInfo)
  {* 用于 Subject 与 Issuer 的基本信息描述类}
  private
    FSurName: string;
    FTitle: string;
    FGivenName: string;
    FInitials: string;
    FSerialNumber: string;
    FPseudonym: string;
    FGenerationQualifier: string;
  public
    property SerialNumber: string read FSerialNumber write FSerialNumber;
    {* 序列号}
    property Title: string read FTitle write FTitle;
    {* 标题}
    property SurName: string read FSurName write FSurName;
    {* 姓}
    property GivenName: string read FGivenName write FGivenName;
    {* 名}
    property Initials: string read FInitials write FInitials;
    {* 首字母}
    property Pseudonym: string read FPseudonym write FPseudonym;
    {* 化名}
    property GenerationQualifier: string read FGenerationQualifier write
      FGenerationQualifier;
    {* 世代信息}
  end;

  TCnCertificateSubjectInfo = class(TCnCertificateNameInfo);
  {* 证书请求中包含的被签发者的基本信息，也即上面的 Name}

  TCnCertificateIssuerInfo = class(TCnCertificateNameInfo);
  {* 证书请求中包含的签发者的基本信息，也即上面的 Name}

  TCnUTCTime = class(TObject)
  {* 证书中代表过期时间的解析类}
  private
    FUTCTimeString: string;
    FDateTime: TDateTime;
    FUseGeneralizedTime: Boolean;
    procedure SetDateTime(const Value: TDateTime);
    procedure SetUTCTimeString(const Value: string);
    procedure ParseTimeString(const Value: string; IsGeneralizedTime: Boolean);
  public
    property DateTime: TDateTime read FDateTime write SetDateTime;
    {* UTC 日期时间类型。写入时按 RFC 5280 生成带秒且以 Z 结尾的 DER 时间字符串。}
    property UTCTimeString: string read FUTCTimeString write SetUTCTimeString;
    {* RFC 5280 UTC 时间字符串。直接赋值按 UTCTime 严格解析，格式错误抛 ECnBerException。}
    property UseGeneralizedTime: Boolean read FUseGeneralizedTime;
    {* 写入时是否使用 GeneralizedTime 格式（年份不在 1950 至 2049 时为 True）。}
    procedure SetTimeStringWithTag(const Value: string; BerTag: Integer);
    {* 根据 BER Tag 严格设置证书时间字符串。BerTag 只能为 CN_BER_TAG_UTCTIME 或
       CN_BER_TAG_GENERALIZEDTIME；格式或 Tag 错误抛 ECnBerException。}
  end;

{
   Extension  ::=  SEQUENCE
        extnID      OBJECT IDENTIFIER,
        critical    BOOLEAN DEFAULT FALSE,
        extnValue   OCTET STRING
                    -- contains the DER encoding of an ASN.1 value
                    -- corresponding to the extension type identified
                    -- by extnID
}

  TCnCerKeyUsage = (kuDigitalSignature, kuContentCommitment, kuKeyEncipherment,
    kuDataEncipherment, kuKeyAgreement, kuKeyCertSign, kuCRLSign, kuEncipherOnly,
    kuDecipherOnly);
  {* 密钥用法}

  TCnCerKeyUsages = set of TCnCerKeyUsage;
  {* 密钥用法集合}

  TCnExtendedKeyUsage = (ekuServerAuth, ekuClientAuth, ekuCodeSigning, ekuEmailProtection,
    ekuTimeStamping, ekuOCSPSigning);
  {* 扩展密钥用法}

  TCnExtendedKeyUsages = set of TCnExtendedKeyUsage;
  {* 扩展密钥用法集合}

{
  标准扩展包括以下内容：
  // Authority Key Identifier       签发者密钥标识符，字节数组
  // Subject Key Identifier         被签发者公钥标记，字节数组
  // Key Usage                      密钥用法集合 TCnCerKeyUsages
  // Certificate Policies
  // Policy Mappings
  // Subject Alternative Name       被签发者的替代名称，字符串列表
  // Issuer Alternative Name        签发者的替代名称，字符串列表
  // Subject Directory Attributes
  // Basic Constraints              基本限制：是否 CA 以及嵌套层数
  // Name Constraints
  // Policy Constraints
  // Extended Key Usage             增强型密钥用法集合
  // CRL Distribution Points        CRL 发布 URL，字符串列表
  // Inhibit anyPolicy
  // Freshest CRL (a.k.a. Delta CRL Distribution Point)
}

  TCnCertificateStandardExtensions = class(TObject)
  {* 证书标准扩展内容}
  private
    FKeyUsage: TCnCerKeyUsages;
    FSubjectAltName: TStrings;
    FIssuerAltName: TStrings;
    FAuthorityKeyIdentifier: AnsiString;
    FSubjectKeyIdentifier: AnsiString;
    FCRLDistributionPoints: TStrings;
    FExtendedKeyUsage: TCnExtendedKeyUsages;
    FBasicConstraintsCA: Boolean;
    FBasicConstraintsPathLen: Integer;
    FKeyUsagePresent: Boolean;
    FBasicConstraintsPresent: Boolean;
  public
    constructor Create; virtual;
    {* 构造函数}
    destructor Destroy; override;
    {* 析构函数}
    function ToString: string; {$IFDEF OBJECT_HAS_TOSTRING} override; {$ENDIF}
    {* 转换为字符串

       参数：
         （无）

       返回值：string                     - 返回证书标准扩展字符串
    }

    property KeyUsage: TCnCerKeyUsages read FKeyUsage write FKeyUsage;
    {* 限定的可执行操作}
    property KeyUsagePresent: Boolean read FKeyUsagePresent;
    {* 证书中是否存在 Key Usage 扩展}
    property ExtendedKeyUsage: TCnExtendedKeyUsages read FExtendedKeyUsage write
      FExtendedKeyUsage;
    {* 扩展的限定可执行操作}
    property BasicConstraintsCA: Boolean read FBasicConstraintsCA write
      FBasicConstraintsCA;
    {* 能否用于签发其他证书}
    property BasicConstraintsPresent: Boolean read FBasicConstraintsPresent;
    {* 证书中是否存在 Basic Constraints 扩展}
    property BasicConstraintsPathLen: Integer read FBasicConstraintsPathLen
      write FBasicConstraintsPathLen;
    {* 能用于签发其他证书时限制下级证书的路径长度}
    property SubjectAltName: TStrings read FSubjectAltName;
    {* 被签发主体替代名称}
    property IssuerAltName: TStrings read FIssuerAltName;
    {* 签发者替代名称}
    property CRLDistributionPoints: TStrings read FCRLDistributionPoints;
    {* 证书吊销列表分发点}
    property AuthorityKeyIdentifier: AnsiString read FAuthorityKeyIdentifier
      write FAuthorityKeyIdentifier;
    {* 标识颁发证书的证书颁发机构的公钥}
    property SubjectKeyIdentifier: AnsiString read FSubjectKeyIdentifier write
      FSubjectKeyIdentifier;
    {* 唯一标识证书中包含的公钥的杂凑值}
  end;

{
  私有互联网扩展包括以下内容：
  // Authority Information Access   签发者的信息，包括 ocsp 与 caIssuers 俩 URL
  // Subject Information Access     没啥东西
}

  TCnCertificatePrivateInternetExtensions = class(TObject)
  {* 证书私有互联网扩展}
  private
    FAuthorityInformationAccessCaIssuers: string;
    FAuthorityInformationAccessOcsp: string;
  public
    function ToString: string; {$IFDEF OBJECT_HAS_TOSTRING} override; {$ENDIF}
    {* 转换为字符串

       参数：
         （无）

       返回值：string                     - 返回证书私有互联网扩展字符串
    }

    property AuthorityInformationAccessOcsp: string read
      FAuthorityInformationAccessOcsp write FAuthorityInformationAccessOcsp;
    {* 上级签发证书 Ocsp 的 URL}

    property AuthorityInformationAccessCaIssuers: string read
      FAuthorityInformationAccessCaIssuers write FAuthorityInformationAccessCaIssuers;
    {* 上级签发机构证书访问 URL}
  end;

  TCnCertificateExtensionCriticals = record
    KeyUsage: Boolean;
    BasicConstraints: Boolean;
    SubjectAltName: Boolean;
    ExtendedKeyUsage: Boolean;
    CRLDistributionPoints: Boolean;
    AuthorityKeyIdentifier: Boolean;
    AuthorityInformationAccess: Boolean;
  end;

{
  TBSCertificate  ::=  SEQUENCE
    version         [0]  EXPLICIT Version DEFAULT v1,
    serialNumber         CertificateSerialNumber,
    signature            AlgorithmIdentifier,
    issuer               Name,
    validity             Validity,
    subject              Name,
    subjectPublicKeyInfo SubjectPublicKeyInfo,
    issuerUniqueID  [1]  IMPLICIT UniqueIdentifier OPTIONAL,
                         -- If present, version MUST be v2 or v3
    subjectUniqueID [2]  IMPLICIT UniqueIdentifier OPTIONAL,
                         -- If present, version MUST be v2 or v3
    extensions      [3]  EXPLICIT Extensions OPTIONAL
                         -- If present, version MUST be v3
}

  TCnBasicCertificate = class(TObject)
  {* 证书中的基本信息域，包括签发者与被签发者的信息}
  private
    FSerialNumber: string;
    FNotAfter: TCnUTCTime;
    FNotBefore: TCnUTCTime;
    FVersion: Integer;
    FSubject: TCnCertificateSubjectInfo;
    FSubjectDer: TBytes;
    FSubjectUniqueID: string;
    FIssuer: TCnCertificateIssuerInfo;
    FIssuerUniqueID: string;
    FSubjectRSAPublicKey: TCnRSAPublicKey;
    FSubjectEccPublicKey: TCnEccPublicKey;
    FPrivateInternetExtension: TCnCertificatePrivateInternetExtensions;
    FStandardExtension: TCnCertificateStandardExtensions;
    FSubjectEccCurveType: TCnEccCurveType;
    FSubjectIsRSA: Boolean;
  public
    constructor Create; virtual;
    {* 构造函数}
    destructor Destroy; override;
    {* 析构函数}
    function ToString: string; {$IFDEF OBJECT_HAS_TOSTRING} override; {$ENDIF}
    {* 转换为字符串

       参数：
         （无）

       返回值：string                     - 返回证书基本信息字符串
    }

    property Version: Integer read FVersion write FVersion;
    {* 版本号，值 0、1、2 表示版本号为 v1、v2、v3，默认 v1 时可省略
       有 extensions 时必须是 v3，无 extensions 但有 UniqueIdentifier 时 v2
       建议生成版本 v3 的}
    property SerialNumber: string read FSerialNumber write FSerialNumber;
    {* 序列号，本来应该是整型，但当作字符串处理}
    property SubjectIsRSA: Boolean read FSubjectIsRSA write FSubjectIsRSA;
    {* 被签发者是 RSA 还是 ECC，注意没有杂凑算法类型，杂凑算法由签发者决定}
    property Subject: TCnCertificateSubjectInfo read FSubject write FSubject;
    {* 被签发者的基本信息}
    property SubjectDer: TBytes read FSubjectDer write FSubjectDer;
    {* 加载证书时保留的 Subject 原始 DER（含 SEQUENCE 头），签发时原样用作 Issuer}
    property SubjectRSAPublicKey: TCnRSAPublicKey read FSubjectRSAPublicKey
      write FSubjectRSAPublicKey;
    {* 被签发者的 RSA 公钥}
    property SubjectEccPublicKey: TCnEccPublicKey read FSubjectEccPublicKey
      write FSubjectEccPublicKey;
    {* 被签发者的 ECC 公钥}
    property SubjectEccCurveType: TCnEccCurveType read FSubjectEccCurveType
      write FSubjectEccCurveType;
    {* 被签发者的 ECC 曲线类型}
    property SubjectUniqueID: string read FSubjectUniqueID write FSubjectUniqueID;
    {* v2 时被签发者的唯一 ID}
    property Issuer: TCnCertificateIssuerInfo read FIssuer write FIssuer;
    {* 签发者的基本信息}
    property IssuerUniqueID: string read FIssuerUniqueID write FIssuerUniqueID;
    {* v2 时签发者的唯一 ID}
    property NotBefore: TCnUTCTime read FNotBefore;
    {* 有效期起始}
    property NotAfter: TCnUTCTime read FNotAfter;
    {* 有效期结束}

    property StandardExtension: TCnCertificateStandardExtensions read FStandardExtension;
    {* 标准扩展对象集合}
    property PrivateInternetExtension: TCnCertificatePrivateInternetExtensions
      read FPrivateInternetExtension;
    {* 私有互联网扩展对象集合}
  end;

{
  Certificate  ::=  SEQUENCE
    tbsCertificate       TBSCertificate,
    signatureAlgorithm   AlgorithmIdentifier,
    signatureValue       BIT STRING
}

  TCnCertificate = class(TObject)
  {* 描述一完整的证书，注意其中并无签发者的公钥，公钥只有被签发者的}
  private
    FDigestLength: Integer;
    FSignLength: Integer;
    FDigestValue: Pointer;
    FSignValue: Pointer;
    FCASignType: TCnCASignType;
    FOuterSignType: TCnCASignType;
    FRSADigestType: TCnRSASignDigestType;
    FBasicCertificate: TCnBasicCertificate;
    FIsRSA: Boolean;
    FIsSelfSigned: Boolean;
    FEccDigestType: TCnEccSignDigestType;
    function GetIsSelfIssued: Boolean;
  public
    constructor Create; virtual;
    {* 构造函数}
    destructor Destroy; override;
    {* 析构函数}
    function ToString: string; {$IFDEF OBJECT_HAS_TOSTRING} override; {$ENDIF}
    {* 转换为字符串

       参数：
         （无）

       返回值：string                     - 返回证书字符串
    }

    property IsSelfIssued: Boolean read GetIsSelfIssued;
    {* 是否自颁发证书，即签发者与被签发者 DN 是否相同。该属性只比较名字，不验签名}
    property IsSelfSigned: Boolean read FIsSelfSigned;
    {* 是否自签名证书，即加载证书时用其自身公钥验证签名是否通过，未加载或验签失败均为 False}
    property IsRSA: Boolean read FIsRSA write FIsRSA;
    {* 是否是 RSA 证书，否则是 ECC 证书。这个字段指签发者的证书类型}

    property BasicCertificate: TCnBasicCertificate read FBasicCertificate;
    {* 证书基本信息类，包括签发者与被签发者的信息}
    property CASignType: TCnCASignType read FCASignType write FCASignType;
    {* 签发者使用的杂凑与签名算法，加载证书时取自 TBS 内层被签名保护的 signature 字段}
    property OuterSignType: TCnCASignType read FOuterSignType write FOuterSignType;
    {* 外层不受签名保护的 signatureAlgorithm 算法，与 CASignType 不一致说明证书被篡改}
    property SignValue: Pointer read FSignValue write FSignValue;
    {* 杂凑后签名的结果}
    property SignLength: Integer read FSignLength write FSignLength;
    {* 杂凑后签名的结果长度}
    property RSADigestType: TCnRSASignDigestType read FRSADigestType write
      FRSADigestType;
    {* 客户端杂凑使用的杂凑算法，应与 CASignType 意义相等}
    property EccDigestType: TCnEccSignDigestType read FEccDigestType write
      FEccDigestType;
    {* 客户端 Ecc 杂凑使用的杂凑算法，应与 CASignType 意义相等}
    property DigestValue: Pointer read FDigestValue write FDigestValue;
    {* 杂凑值，中间结果，不直接存储于 CRT 文件中}
    property DigestLength: Integer read FDigestLength write FDigestLength;
    {* 杂凑值的长度}
  end;

function CnCANewCertificateSignRequest(PrivateKey: TCnRSAPrivateKey; PublicKey:
  TCnRSAPublicKey; const OutCSRFile: string; const CountryName: string; const
  StateOrProvinceName: string; const LocalityName: string; const
  OrganizationName: string; const OrganizationalUnitName: string; const
  CommonName: string; const EmailAddress: string; CASignType: TCnCASignType =
  ctSha256RSA): Boolean; overload;
{* 根据公私钥与一些 DN 信息以及指定杂凑算法生成 CSR 格式的 RSA 证书请求文件。

   参数：
     PrivateKey: TCnRSAPrivateKey         - 用于生成证书请求文件的 RSA 私钥
     PublicKey: TCnRSAPublicKey           - 用于生成证书请求文件的 RSA 公钥
     const OutCSRFile: string             - 输出的证书请求文件名
     const CountryName: string            - 国家名
     const StateOrProvinceName: string    - 州名或省名
     const LocalityName: string           - 地区名或城市名
     const OrganizationName: string       - 组织名
     const OrganizationalUnitName: string - 组织单位名
     const CommonName: string             - 域名
     const EmailAddress: string           - 电子邮件地址
     CASignType: TCnCASignType            - 签名杂凑算法类型

   返回值：Boolean                        - 返回生成是否成功
}

function CnCANewCertificateSignRequestStream(PrivateKey: TCnRSAPrivateKey; PublicKey:
  TCnRSAPublicKey; OutCSRStream: TStream; const CountryName: string; const
  StateOrProvinceName: string; const LocalityName: string; const
  OrganizationName: string; const OrganizationalUnitName: string; const
  CommonName: string; const EmailAddress: string; CASignType: TCnCASignType =
  ctSha256RSA): Boolean; overload;
{* 根据公私钥与一些 DN 信息以及指定杂凑算法生成 CSR 格式的 RSA 证书请求流。

   参数：
     PrivateKey: TCnRSAPrivateKey         - 用于生成证书请求流的 RSA 私钥
     PublicKey: TCnRSAPublicKey           - 用于生成证书请求流的 RSA 公钥
     OutCSRStream: TStream                - 输出的证书请求流
     const CountryName: string            - 国家名
     const StateOrProvinceName: string    - 州名或省名
     const LocalityName: string           - 地区名或城市名
     const OrganizationName: string       - 组织名
     const OrganizationalUnitName: string - 组织单位名
     const CommonName: string             - 域名
     const EmailAddress: string           - 电子邮件地址
     CASignType: TCnCASignType            - 签名杂凑算法类型

   返回值：Boolean                        - 返回生成是否成功
}

function CnCANewCertificateSignRequest(PrivateKey: TCnEccPrivateKey; PublicKey:
  TCnEccPublicKey; CurveType: TCnEccCurveType; const OutCSRFile: string; const
  CountryName: string; const StateOrProvinceName: string; const LocalityName:
  string; const OrganizationName: string; const OrganizationalUnitName: string;
  const CommonName: string; const EmailAddress: string; CASignType:
  TCnCASignType = ctSha256Ecc; const UserID: AnsiString = ''): Boolean; overload;
{* 根据公私钥与一些 DN 信息以及指定杂凑算法生成 CSR 格式的 ECC 证书请求文件。

   参数：
     PrivateKey: TCnEccPrivateKey         - 用于生成证书请求文件的 ECC 私钥
     PublicKey: TCnEccPublicKey           - 用于生成证书请求文件的 ECC 公钥
     CurveType: TCnEccCurveType           - 用于生成证书请求文件的椭圆曲线类型
     const OutCSRFile: string             - 输出的证书请求文件名
     const CountryName: string            - 国家名
     const StateOrProvinceName: string    - 州名或省名
     const LocalityName: string           - 地区名或城市名
     const OrganizationName: string       - 组织名
     const OrganizationalUnitName: string - 组织单位名
     const CommonName: string             - 域名
     const EmailAddress: string           - 电子邮件地址
     CASignType: TCnCASignType            - 签名杂凑算法类型
     const UserID: AnsiString             - SM2 用户标识，空串表示使用默认值 1234567812345678

   返回值：Boolean                        - 返回生成是否成功
}

function CnCANewCertificateSignRequestStream(PrivateKey: TCnEccPrivateKey; PublicKey:
  TCnEccPublicKey; CurveType: TCnEccCurveType; OutCSRStream: TStream; const
  CountryName: string; const StateOrProvinceName: string; const LocalityName:
  string; const OrganizationName: string; const OrganizationalUnitName: string;
  const CommonName: string; const EmailAddress: string; CASignType:
  TCnCASignType = ctSha256Ecc; const UserID: AnsiString = ''): Boolean; overload;
{* 根据公私钥与一些 DN 信息以及指定杂凑算法生成 CSR 格式的 ECC 证书请求流。

   参数：
     PrivateKey: TCnEccPrivateKey         - 用于生成证书请求流的 ECC 私钥
     PublicKey: TCnEccPublicKey           - 用于生成证书请求流的 ECC 公钥
     CurveType: TCnEccCurveType           - 用于生成证书请求流的椭圆曲线类型
     OutCSRStream: TStream                - 输出的证书请求流
     const CountryName: string            - 国家名
     const StateOrProvinceName: string    - 州名或省名
     const LocalityName: string           - 地区名或城市名
     const OrganizationName: string       - 组织名
     const OrganizationalUnitName: string - 组织单位名
     const CommonName: string             - 域名
     const EmailAddress: string           - 电子邮件地址
     CASignType: TCnCASignType            - 签名杂凑算法类型
     const UserID: AnsiString             - SM2 用户标识，空串表示使用默认值 1234567812345678

   返回值：Boolean                        - 返回生成是否成功
}

function CnCANewSelfSignedCertificate(PrivateKey: TCnRSAPrivateKey; PublicKey:
  TCnRSAPublicKey; const OutCRTFile: string; const CountryName: string; const
  StateOrProvinceName: string; const LocalityName: string; const
  OrganizationName: string; const OrganizationalUnitName: string; const
  CommonName: string; const EmailAddress: string; const IntSerialNum: string;
  NotBefore: TDateTime; NotAfter: TDateTime; CASignType: TCnCASignType =
  ctSha256RSA): Boolean; overload;
{* 根据公私钥与一些 DN 信息以及指定杂凑算法生成 RSA CRT 格式的自签名证书，使用 v1 格式。

   参数：
     PrivateKey: TCnRSAPrivateKey         - 用于生成自签名证书的 RSA 私钥
     PublicKey: TCnRSAPublicKey           - 用于生成自签名证书的 RSA 公钥
     const OutCRTFile: string             - 输出的证书文件名
     const CountryName: string            - 国家名
     const StateOrProvinceName: string    - 州名或省名
     const LocalityName: string           - 地区名或城市名
     const OrganizationName: string       - 组织名
     const OrganizationalUnitName: string - 组织单位名
     const CommonName: string             - 域名
     const EmailAddress: string           - 电子邮件地址
     const IntSerialNum: string           - 序列号，须为大于 0 的十进制整数，非法时函数返回 False
     NotBefore: TDateTime                 - 证书有效期开始的 UTC 日期时间
     NotAfter: TDateTime                  - 证书有效期结束的 UTC 日期时间
     CASignType: TCnCASignType            - 签名杂凑算法类型

   返回值：Boolean                        - 返回生成是否成功
}

function CnCANewSelfSignedCertificateStream(PrivateKey: TCnRSAPrivateKey; PublicKey:
  TCnRSAPublicKey; OutCRTStream: TStream; const CountryName: string; const
  StateOrProvinceName: string; const LocalityName: string; const
  OrganizationName: string; const OrganizationalUnitName: string; const
  CommonName: string; const EmailAddress: string; const IntSerialNum: string;
  NotBefore: TDateTime; NotAfter: TDateTime; CASignType: TCnCASignType =
  ctSha256RSA): Boolean; overload;
{* 根据公私钥与一些 DN 信息以及指定杂凑算法生成 RSA CRT 格式的自签名证书流，使用 v1 格式。

   参数：
     PrivateKey: TCnRSAPrivateKey         - 用于生成自签名证书流的 RSA 私钥
     PublicKey: TCnRSAPublicKey           - 用于生成自签名证书流的 RSA 公钥
     OutCRTStream: TStream                - 输出的证书流
     const CountryName: string            - 国家名
     const StateOrProvinceName: string    - 州名或省名
     const LocalityName: string           - 地区名或城市名
     const OrganizationName: string       - 组织名
     const OrganizationalUnitName: string - 组织单位名
     const CommonName: string             - 域名
     const EmailAddress: string           - 电子邮件地址
     const IntSerialNum: string           - 序列号，须为大于 0 的十进制整数，非法时函数返回 False
     NotBefore: TDateTime                 - 证书有效期开始的 UTC 日期时间
     NotAfter: TDateTime                  - 证书有效期结束的 UTC 日期时间
     CASignType: TCnCASignType            - 签名杂凑算法类型

   返回值：Boolean                        - 返回生成是否成功
}

function CnCANewSelfSignedCertificate(PrivateKey: TCnEccPrivateKey; PublicKey:
  TCnEccPublicKey; CurveType: TCnEccCurveType; const OutCRTFile: string; const
  CountryName: string; const StateOrProvinceName: string; const LocalityName:
  string; const OrganizationName: string; const OrganizationalUnitName: string;
  const CommonName: string; const EmailAddress: string; const IntSerialNum:
  string; NotBefore: TDateTime; NotAfter: TDateTime; CASignType: TCnCASignType =
  ctSha256Ecc; const UserID: AnsiString = ''): Boolean; overload;
{* 根据公私钥与一些 DN 信息以及指定杂凑算法生成 ECC CRT 格式的自签名证书，使用 v1 格式。

   参数：
     PrivateKey: TCnEccPrivateKey         - 用于生成自签名证书的 ECC 私钥
     PublicKey: TCnEccPublicKey           - 用于生成自签名证书的 ECC 公钥
     CurveType: TCnEccCurveType           - 用于生成自签名证书的椭圆曲线类型
     const OutCRTFile: string             - 输出的证书文件名
     const CountryName: string            - 国家名
     const StateOrProvinceName: string    - 州名或省名
     const LocalityName: string           - 地区名或城市名
     const OrganizationName: string       - 组织名
     const OrganizationalUnitName: string - 组织单位名
     const CommonName: string             - 域名
     const EmailAddress: string           - 电子邮件地址
     const IntSerialNum: string           - 序列号，须为大于 0 的十进制整数，非法时函数返回 False
     NotBefore: TDateTime                 - 证书有效期开始的 UTC 日期时间
     NotAfter: TDateTime                  - 证书有效期结束的 UTC 日期时间
     CASignType: TCnCASignType            - 签名杂凑算法类型
     const UserID: AnsiString             - SM2 用户标识，空串表示使用默认值 1234567812345678

   返回值：Boolean                        - 返回生成是否成功
}

function CnCANewSelfSignedCertificateStream(PrivateKey: TCnEccPrivateKey; PublicKey:
  TCnEccPublicKey; CurveType: TCnEccCurveType; OutCRTStream: TStream; const
  CountryName: string; const StateOrProvinceName: string; const LocalityName:
  string; const OrganizationName: string; const OrganizationalUnitName: string;
  const CommonName: string; const EmailAddress: string; const IntSerialNum:
  string; NotBefore: TDateTime; NotAfter: TDateTime; CASignType: TCnCASignType =
  ctSha256Ecc; const UserID: AnsiString = ''): Boolean; overload;
{* 根据公私钥与一些 DN 信息以及指定杂凑算法生成 ECC CRT 格式的自签名证书，使用 v1 格式。

   参数：
     PrivateKey: TCnEccPrivateKey         - 用于生成自签名证书流的 ECC 私钥
     PublicKey: TCnEccPublicKey           - 用于生成自签名证书流的 ECC 公钥
     CurveType: TCnEccCurveType           - 用于生成自签名证书流的椭圆曲线类型
     OutCRTStream: TStream                - 输出的证书流
     const CountryName: string            - 国家名
     const StateOrProvinceName: string    - 州名或省名
     const LocalityName: string           - 地区名或城市名
     const OrganizationName: string       - 组织名
     const OrganizationalUnitName: string - 组织单位名
     const CommonName: string             - 域名
     const EmailAddress: string           - 电子邮件地址
     const IntSerialNum: string           - 序列号，须为大于 0 的十进制整数，非法时函数返回 False
     NotBefore: TDateTime                 - 证书有效期开始的 UTC 日期时间
     NotAfter: TDateTime                  - 证书有效期结束的 UTC 日期时间
     CASignType: TCnCASignType            - 签名杂凑算法类型
     const UserID: AnsiString             - SM2 用户标识，空串表示使用默认值 1234567812345678

   返回值：Boolean                        - 返回生成是否成功
}

function CnCANewSelfSignedCertificate2(PrivateKey: TCnRSAPrivateKey; PublicKey:
  TCnRSAPublicKey; const OutCRTFile: string; const CountryName: string; const
  StateOrProvinceName: string; const LocalityName: string; const
  OrganizationName: string; const OrganizationalUnitName: string; const
  CommonName: string; const EmailAddress: string; const IntSerialNum: string;
  NotBefore: TDateTime; NotAfter: TDateTime; StandardExt:
  TCnCertificateStandardExtensions; PrivateInternetExt:
  TCnCertificatePrivateInternetExtensions; CASignType: TCnCASignType =
  ctSha256RSA): Boolean; overload;
{* 根据公私钥与一些 DN 信息以及指定杂凑算法生成 RSA CRT 格式的自签名证书，使用 v2 格式。

   参数：
     PrivateKey: TCnRSAPrivateKey                                         - 用于生成自签名证书的 RSA 私钥
     PublicKey: TCnRSAPublicKey                                           - 用于生成自签名证书的 RSA 公钥
     const OutCRTFile: string                                             - 输出的证书文件名
     const CountryName: string                                            - 国家名
     const StateOrProvinceName: string                                    - 州名或省名
     const LocalityName: string                                           - 地区名或城市名
     const OrganizationName: string                                       - 组织名
     const OrganizationalUnitName: string                                 - 组织单位名
     const CommonName: string                                             - 域名
     const EmailAddress: string                                           - 电子邮件地址
     const IntSerialNum: string                                           - 序列号，须为大于 0 的十进制整数，非法时函数返回 False
     NotBefore: TDateTime                                                 - 证书有效期开始的 UTC 日期时间
     NotAfter: TDateTime                                                  - 证书有效期结束的 UTC 日期时间
     StandardExt: TCnCertificateStandardExtensions                        - 待写入证书的标准扩展内容
     PrivateInternetExt: TCnCertificatePrivateInternetExtensions          - 待写入证书的私有互联网扩展内容
     CASignType: TCnCASignType                                            - 签名杂凑算法类型

   返回值：Boolean                                                        - 返回生成是否成功
}

function CnCANewSelfSignedCertificate2Stream(PrivateKey: TCnRSAPrivateKey; PublicKey:
  TCnRSAPublicKey; OutCRTStream: TStream; const CountryName: string; const
  StateOrProvinceName: string; const LocalityName: string; const
  OrganizationName: string; const OrganizationalUnitName: string; const
  CommonName: string; const EmailAddress: string; const IntSerialNum: string;
  NotBefore: TDateTime; NotAfter: TDateTime; StandardExt:
  TCnCertificateStandardExtensions; PrivateInternetExt:
  TCnCertificatePrivateInternetExtensions; CASignType: TCnCASignType =
  ctSha256RSA): Boolean; overload;
{* 根据公私钥与一些 DN 信息以及指定杂凑算法生成 RSA CRT 格式的自签名证书流，使用 v2 格式。

   参数：
     PrivateKey: TCnRSAPrivateKey                                         - 用于生成自签名证书流的 RSA 私钥
     PublicKey: TCnRSAPublicKey                                           - 用于生成自签名证书流的 RSA 公钥
     OutCRTStream: TStream                                                - 输出的证书文件流
     const CountryName: string                                            - 国家名
     const StateOrProvinceName: string                                    - 州名或省名
     const LocalityName: string                                           - 地区名或城市名
     const OrganizationName: string                                       - 组织名
     const OrganizationalUnitName: string                                 - 组织单位名
     const CommonName: string                                             - 域名
     const EmailAddress: string                                           - 电子邮件地址
     const IntSerialNum: string                                           - 序列号，须为大于 0 的十进制整数，非法时函数返回 False
     NotBefore: TDateTime                                                 - 证书有效期开始的 UTC 日期时间
     NotAfter: TDateTime                                                  - 证书有效期结束的 UTC 日期时间
     StandardExt: TCnCertificateStandardExtensions                        - 待写入证书的标准扩展内容
     PrivateInternetExt: TCnCertificatePrivateInternetExtensions          - 待写入证书的私有互联网扩展内容
     CASignType: TCnCASignType                                            - 签名杂凑算法类型

   返回值：Boolean                                                        - 返回生成是否成功
}

function CnCANewSelfSignedCertificate2(PrivateKey: TCnEccPrivateKey; PublicKey:
  TCnEccPublicKey; CurveType: TCnEccCurveType; const OutCRTFile: string; const
  CountryName: string; const StateOrProvinceName: string; const LocalityName:
  string; const OrganizationName: string; const OrganizationalUnitName: string;
  const CommonName: string; const EmailAddress: string; const IntSerialNum:
  string; NotBefore: TDateTime; NotAfter: TDateTime; StandardExt:
  TCnCertificateStandardExtensions; PrivateInternetExt:
  TCnCertificatePrivateInternetExtensions; CASignType: TCnCASignType =
  ctSha256Ecc; const UserID: AnsiString = ''): Boolean; overload;
{* 根据公私钥与一些 DN 信息以及指定杂凑算法生成 ECC CRT 格式的自签名证书，使用 v2 格式。

   参数：
     PrivateKey: TCnEccPrivateKey                                         - 用于生成自签名证书的 ECC 私钥
     PublicKey: TCnEccPublicKey                                           - 用于生成自签名证书的 ECC 公钥
     CurveType: TCnEccCurveType                                           - 用于生成自签名证书的椭圆曲线类型
     const OutCRTFile: string                                             - 输出的证书文件名
     const CountryName: string                                            - 国家名
     const StateOrProvinceName: string                                    - 州名或省名
     const LocalityName: string                                           - 地区名或城市名
     const OrganizationName: string                                       - 组织名
     const OrganizationalUnitName: string                                 - 组织单位名
     const CommonName: string                                             - 域名
     const EmailAddress: string                                           - 电子邮件地址
     const IntSerialNum: string                                           - 序列号，须为大于 0 的十进制整数，非法时函数返回 False
     NotBefore: TDateTime                                                 - 证书有效期开始的 UTC 日期时间
     NotAfter: TDateTime                                                  - 证书有效期结束的 UTC 日期时间
     StandardExt: TCnCertificateStandardExtensions                        - 待写入证书的标准扩展内容
     PrivateInternetExt: TCnCertificatePrivateInternetExtensions          - 待写入证书的私有互联网扩展内容
     CASignType: TCnCASignType                                            - 签名杂凑算法类型
     const UserID: AnsiString                                             - SM2 用户标识，空串表示使用默认值 1234567812345678

   返回值：Boolean                                                        - 返回生成是否成功
}

function CnCANewSelfSignedCertificate2Stream(PrivateKey: TCnEccPrivateKey; PublicKey:
  TCnEccPublicKey; CurveType: TCnEccCurveType; OutCRTStream: TStream; const
  CountryName: string; const StateOrProvinceName: string; const LocalityName:
  string; const OrganizationName: string; const OrganizationalUnitName: string;
  const CommonName: string; const EmailAddress: string; const IntSerialNum:
  string; NotBefore: TDateTime; NotAfter: TDateTime; StandardExt:
  TCnCertificateStandardExtensions; PrivateInternetExt:
  TCnCertificatePrivateInternetExtensions; CASignType: TCnCASignType =
  ctSha256Ecc; const UserID: AnsiString = ''): Boolean; overload;
{* 根据公私钥与一些 DN 信息以及指定杂凑算法生成 ECC CRT 格式的自签名证书流，使用 v2 格式。

   参数：
     PrivateKey: TCnEccPrivateKey                                         - 用于生成自签名证书流的 ECC 私钥
     PublicKey: TCnEccPublicKey                                           - 用于生成自签名证书流的 ECC 公钥
     CurveType: TCnEccCurveType                                           - 用于生成自签名证书流的椭圆曲线类型
     OutCRTStream: TStream                                                - 输出的证书文件流
     const CountryName: string                                            - 国家名
     const StateOrProvinceName: string                                    - 州名或省名
     const LocalityName: string                                           - 地区名或城市名
     const OrganizationName: string                                       - 组织名
     const OrganizationalUnitName: string                                 - 组织单位名
     const CommonName: string                                             - 域名
     const EmailAddress: string                                           - 电子邮件地址
     const IntSerialNum: string                                           - 序列号，须为大于 0 的十进制整数，非法时函数返回 False
     NotBefore: TDateTime                                                 - 证书有效期开始的 UTC 日期时间
     NotAfter: TDateTime                                                  - 证书有效期结束的 UTC 日期时间
     StandardExt: TCnCertificateStandardExtensions                        - 待写入证书的标准扩展内容
     PrivateInternetExt: TCnCertificatePrivateInternetExtensions          - 待写入证书的私有互联网扩展内容
     CASignType: TCnCASignType                                            - 签名杂凑算法类型
     const UserID: AnsiString                                             - SM2 用户标识，空串表示使用默认值 1234567812345678

   返回值：Boolean                                                        - 返回生成是否成功
}

function CnCALoadCertificateSignRequestFromFile(const FileName: string;
  CertificateRequest: TCnCertificateRequest): Boolean;
{* 解析 PEM 格式的 CSR 文件并将内容加载入 TCnCertificateRequest 对象中。

   参数：
     const FileName: string                               - 待解析的 PEM 文件名
     CertificateRequest: TCnCertificateRequest            - 加载的证书请求对象

   返回值：Boolean                                        - 返回加载是否成功
}

function CnCALoadCertificateSignRequestFromBytes(Data: TBytes;
  CertificateRequest: TCnCertificateRequest): Boolean;
{* 解析 PEM 格式的 CSR 字节数组并将内容加载入 TCnCertificateRequest 对象中。

   参数：
     Data: TBytes                                         - 待解析的 PEM 字节数组
     CertificateRequest: TCnCertificateRequest            - 加载的证书请求对象

   返回值：Boolean                                        - 返回加载是否成功
}

function CnCALoadCertificateSignRequestFromStream(Stream: TStream;
  CertificateRequest: TCnCertificateRequest): Boolean;
{* 解析 PEM 格式的 CSR 流并将内容加载入 TCnCertificateRequest 对象中。

   参数：
     Stream: TStream                                      - 待解析的 PEM 流
     CertificateRequest: TCnCertificateRequest            - 加载的证书请求对象

   返回值：Boolean                                        - 返回加载是否成功
}

function CnCAVerifyCertificateSignRequestFile(const FileName: string;
  const UserID: AnsiString = ''): Boolean;
{* 验证一 CSR 文件的内容是否合乎签名。

   参数：
     const FileName: string               - 待验证的证书请求文件
     const UserID: AnsiString             - SM2 用户标识，空串表示使用默认值 1234567812345678

   返回值：Boolean                        - 返回是否合乎签名
}

function CnCAVerifyCertificateSignRequestStream(Stream: TStream;
  const UserID: AnsiString = ''): Boolean;
{* 验证一 CSR 流的内容是否合乎签名。

   参数：
     Stream: TStream                      - 待验证的证书请求流
     const UserID: AnsiString             - SM2 用户标识，空串表示使用默认值 1234567812345678

   返回值：Boolean                        - 返回是否合乎签名
}

function CnCAVerifySelfSignedCertificateFile(const FileName: string;
  ACheckTime: Boolean = True): Boolean; overload;
{* 验证一自签名的 CRT 文件的内容是否合乎签名。

   参数：
     const FileName: string               - 待验证的自签名证书文件
     ACheckTime: Boolean                  - 是否按系统当前 UTC 时刻检查证书有效期，默认检查

   返回值：Boolean                        - 返回是否合乎签名
}

function CnCAVerifySelfSignedCertificateFile(const FileName: string;
  AValidationTimeUTC: TDateTime): Boolean; overload;
{* 使用调用方给出的 UTC 时刻验证一自签名 CRT 文件。

   参数：
     const FileName: string               - 待验证的自签名证书文件
     AValidationTimeUTC: TDateTime        - 用于有效期判断的 UTC 日期时间，不得传本地时间
   返回值：Boolean                        - 返回签名和所选有效期检查是否通过
}

function CnCAVerifySelfSignedCertificateStream(Stream: TStream;
  ACheckTime: Boolean = True): Boolean; overload;
{* 验证一自签名的 CRT 流的内容是否合乎签名。

   参数：
     Stream: TStream                      - 待验证的自签名证书流
     ACheckTime: Boolean                  - 是否按系统当前 UTC 时刻检查证书有效期，默认检查

   返回值：Boolean                        - 返回是否合乎签名
}

function CnCAVerifySelfSignedCertificateStream(Stream: TStream;
  AValidationTimeUTC: TDateTime): Boolean; overload;
{* 使用调用方给出的 UTC 时刻验证一自签名 CRT 流。

   参数：
     Stream: TStream                      - 待验证的自签名证书流
     AValidationTimeUTC: TDateTime        - 用于有效期判断的 UTC 日期时间，不得传本地时间

   返回值：Boolean                        - 返回签名和所选有效期检查是否通过
}

function CnCAVerifyCertificateFile(const FileName: string; ParentPublicKey:
  TCnRSAPublicKey; ACheckTime: Boolean = True): Boolean; overload;
{* 用 RSA 签发者公钥验证一 CRT 文件的内容是否合乎签名。

   参数：
     const FileName: string               - 待验证的证书文件
     ParentPublicKey: TCnRSAPublicKey     - 用于验证的 RSA 签发者公钥
     ACheckTime: Boolean                  - 是否按系统当前 UTC 时刻检查证书有效期，默认检查

   返回值：Boolean                        - 返回是否合乎签名
}

function CnCAVerifyCertificateFile(const FileName: string; ParentPublicKey:
  TCnRSAPublicKey; AValidationTimeUTC: TDateTime): Boolean; overload;
{* 使用 RSA 签发者公钥和调用方给出的 UTC 时刻验证一 CRT 文件。

   参数：
     const FileName: string               - 待验证的证书文件
     ParentPublicKey: TCnRSAPublicKey     - 用于验证的 RSA 签发者公钥
     AValidationTimeUTC: TDateTime        - 用于有效期判断的 UTC 日期时间，不得传本地时间

   返回值：Boolean                        - 返回签名和所选有效期检查是否通过
}

function CnCAVerifyCertificateFile(const FileName: string; ParentPublicKey:
  TCnEccPublicKey; ParentCurveType: TCnEccCurveType;
  ACheckTime: Boolean = True; const UserID: AnsiString = ''): Boolean; overload;
{* 用 ECC 签发者公钥验证一 CRT 文件的内容是否合乎签名。

   参数：
     const FileName: string               - 待验证的证书文件
     ParentPublicKey: TCnEccPublicKey     - 用于验证的 ECC 签发者公钥
     ParentCurveType: TCnEccCurveType     - 用于验证的签发者的椭圆曲线类型
     ACheckTime: Boolean                  - 是否检查证书有效期，默认检查
     const UserID: AnsiString             - SM2 用户标识，空串表示使用默认值 1234567812345678

   返回值：Boolean                        - 返回是否合乎签名
}

function CnCAVerifyCertificateFile(const FileName: string; ParentPublicKey:
  TCnEccPublicKey; ParentCurveType: TCnEccCurveType;
  AValidationTimeUTC: TDateTime; const UserID: AnsiString = ''): Boolean; overload;
{* 使用 ECC 签发者公钥和调用方给出的 UTC 时刻验证一 CRT 文件。

   参数：
     const FileName: string               - 待验证的证书文件
     ParentPublicKey: TCnEccPublicKey     - 用于验证的 ECC 签发者公钥
     ParentCurveType: TCnEccCurveType     - 签发者使用的椭圆曲线类型
     AValidationTimeUTC: TDateTime        - 用于有效期判断的 UTC 日期时间，不得传本地时间

     const UserID: AnsiString             - SM2 用户标识，空串表示使用默认值 1234567812345678

   返回值：Boolean                        - 返回签名和所选有效期检查是否通过
}

function CnCAVerifyCertificateStream(Stream: TStream; ParentPublicKey:
  TCnRSAPublicKey; ACheckTime: Boolean = True): Boolean; overload;
{* 用 RSA 签发者公钥验证一 CRT 流的内容是否合乎签名。

   参数：
     Stream: TStream                      - 待验证的证书流
     ParentPublicKey: TCnRSAPublicKey     - 用于验证的 RSA 签发者公钥
     ACheckTime: Boolean                  - 是否检查证书有效期，默认检查

   返回值：Boolean                        - 返回是否合乎签名
}

function CnCAVerifyCertificateStream(Stream: TStream; ParentPublicKey:
  TCnRSAPublicKey; AValidationTimeUTC: TDateTime): Boolean; overload;
{* 使用 RSA 签发者公钥和调用方给出的 UTC 时刻验证一 CRT 流。

   参数：
     Stream: TStream                      - 待验证的证书流
     ParentPublicKey: TCnRSAPublicKey     - 用于验证的 RSA 签发者公钥
     AValidationTimeUTC: TDateTime        - 用于有效期判断的 UTC 日期时间，不得传本地时间

   返回值：Boolean                        - 返回签名和所选有效期检查是否通过
}

function CnCAVerifyCertificateStream(Stream: TStream; ParentPublicKey:
  TCnEccPublicKey; ParentCurveType: TCnEccCurveType;
  ACheckTime: Boolean = True; const UserID: AnsiString = ''): Boolean; overload;
{* 用 ECC 签发者公钥验证一 CRT 流的内容是否合乎签名。

   参数：
     Stream: TStream                      - 待验证的证书流
     ParentPublicKey: TCnEccPublicKey     - 用于验证的 ECC 签发者公钥
     ParentCurveType: TCnEccCurveType     - 用于验证的签发者的椭圆曲线类型
     ACheckTime: Boolean                  - 是否检查证书有效期，默认检查

     const UserID: AnsiString             - SM2 用户标识，空串表示使用默认值 1234567812345678

   返回值：Boolean                        - 返回是否合乎签名
}

function CnCAVerifyCertificateStream(Stream: TStream; ParentPublicKey:
  TCnEccPublicKey; ParentCurveType: TCnEccCurveType;
  AValidationTimeUTC: TDateTime; const UserID: AnsiString = ''): Boolean; overload;
{* 使用 ECC 签发者公钥和调用方给出的 UTC 时刻验证一 CRT 流。

   参数：
     Stream: TStream                      - 待验证的证书流
     ParentPublicKey: TCnEccPublicKey     - 用于验证的 ECC 签发者公钥
     ParentCurveType: TCnEccCurveType     - 签发者使用的椭圆曲线类型
     AValidationTimeUTC: TDateTime        - 用于有效期判断的 UTC 日期时间，不得传本地时间
     const UserID: AnsiString             - SM2 用户标识，空串表示使用默认值 1234567812345678

   返回值：Boolean                        - 返回签名和所选有效期检查是否通过
}

function CnCALoadCertificateFromFile(const FileName: string; Certificate:
  TCnCertificate; const Password: string = ''): Boolean;
{* 解析 PEM 格式的 CRT 证书文件或原始的二进制 CER 文件，并将内容放入 TCnCertificate 对象中。

   参数：
     const FileName: string               - 待解析的文件名
     Certificate: TCnCertificate          - 加载的证书对象
     const Password: string               - 证书如加密，此处提供对应密码

   返回值：Boolean                        - 返回加载是否成功
}

function CnCALoadCertificateFromBytes(Data: TBytes; Certificate: TCnCertificate;
  const Password: string = ''): Boolean;
{* 解析 PEM 格式的 CRT 证书流或原始的二进制 CER 字节数组，并将内容放入 TCnCertificate 对象中。

   参数：
     Data: TBytes                         - 待解析的流
     Certificate: TCnCertificate          - 加载的证书对象
     const Password: string               - 证书如加密，此处提供对应密码

   返回值：Boolean                        - 返回加载是否成功
}

function CnCALoadCertificateFromStream(Stream: TStream; Certificate:
  TCnCertificate; const Password: string = ''): Boolean;
{* 解析 PEM 格式的 CRT 证书流或原始的二进制 CER 流，并将内容放入 TCnCertificate 对象中。

   参数：
     Stream: TStream                      - 待解析的流
     Certificate: TCnCertificate          - 加载的证书对象
     const Password: string               - 证书如加密，此处提供对应密码

   返回值：Boolean                        - 返回加载是否成功
}

function CnCASignCertificate(PrivateKey: TCnRSAPrivateKey; const CRTFile: string;
  const CSRFile: string; const OutCRTFile: string; const IntSerialNum: string;
  NotBefore: TDateTime; NotAfter: TDateTime; CASignType: TCnCASignType =
  ctSha256RSA): Boolean; overload;
{* 用 RSA CRT 证书内容与对应私钥签署证书请求，生成被签发证书，使用 v1 格式，
   兼容客户端证书请求是 ECC/RSA 的情形。

   参数：
     PrivateKey: TCnRSAPrivateKey         - 用于签发证书的上级 RSA 私钥
     const CRTFile: string                - 用于签发的上级证书
     const CSRFile: string                - 待签发的证书请求文件
     const OutCRTFile: string             - 输出的签发证书
     const IntSerialNum: string           - 序列号，须为大于 0 的十进制整数，非法时函数返回 False
     NotBefore: TDateTime                 - 证书有效期开始的 UTC 日期时间
     NotAfter: TDateTime                  - 证书有效期结束的 UTC 日期时间
     CASignType: TCnCASignType            - 签名杂凑算法类型

   返回值：Boolean                        - 返回生成是否成功
}

function CnCASignCertificate(PrivateKey: TCnEccPrivateKey; CurveType:
  TCnEccCurveType; const CRTFile: string; const CSRFile: string; const
  OutCRTFile: string; const IntSerialNum: string; NotBefore: TDateTime; NotAfter:
  TDateTime; CASignType: TCnCASignType = ctSha256Ecc; const UserID: AnsiString = ''): Boolean; overload;
{* 用 ECC CRT 证书内容与对应私钥签署证书请求，生成被签发证书，使用 v1 格式，
   兼容客户端证书请求是 ECC/RSA 的情形。

   参数：
     PrivateKey: TCnEccPrivateKey         - 用于签发证书的上级 ECC 私钥
     CurveType: TCnEccCurveType           - 用于签发证书的上级椭圆曲线类型
     const CRTFile: string                - 用于签发的上级证书
     const CSRFile: string                - 待签发的证书请求文件
     const OutCRTFile: string             - 输出的签发证书
     const IntSerialNum: string           - 序列号，须为大于 0 的十进制整数，非法时函数返回 False
     NotBefore: TDateTime                 - 证书有效期开始的 UTC 日期时间
     NotAfter: TDateTime                  - 证书有效期结束的 UTC 日期时间
     CASignType: TCnCASignType            - 签名杂凑算法类型
     const UserID: AnsiString        - SM2 用户标识，空串表示使用默认值 1234567812345678

   返回值：Boolean                        - 返回生成是否成功
}

function CnCASignCertificate2(PrivateKey: TCnRSAPrivateKey; const CRTFile:
  string; const CSRFile: string; const OutCRTFile: string; const IntSerialNum:
  string; NotBefore: TDateTime; NotAfter: TDateTime; StandardExt:
  TCnCertificateStandardExtensions; PrivateInternetExt:
  TCnCertificatePrivateInternetExtensions; CASignType: TCnCASignType =
  ctSha256RSA): Boolean; overload;
{* 用 RSA CRT 证书内容与对应私钥签署证书请求，生成被签发证书，使用 v2 格式，
   兼容客户端证书请求是 ECC/RSA 的情形。

   参数：
     PrivateKey: TCnRSAPrivateKey                                         - 用于签发证书的上级 RSA 私钥
     const CRTFile: string                                                - 用于签发的上级证书
     const CSRFile: string                                                - 待签发的证书请求文件
     const OutCRTFile: string                                             - 输出的签发证书
     const IntSerialNum: string                                           - 序列号，须为大于 0 的十进制整数，非法时函数返回 False
     NotBefore: TDateTime                                                 - 证书有效期开始的 UTC 日期时间
     NotAfter: TDateTime                                                  - 证书有效期结束的 UTC 日期时间
     StandardExt: TCnCertificateStandardExtensions                        - 待写入证书的标准扩展内容
     PrivateInternetExt: TCnCertificatePrivateInternetExtensions          - 待写入证书的私有互联网扩展内容
     CASignType: TCnCASignType                                            - 签名杂凑算法类型

   返回值：Boolean                                                        - 返回生成是否成功
}

function CnCASignCertificate2(PrivateKey: TCnEccPrivateKey; CurveType:
  TCnEccCurveType; const CRTFile: string; const CSRFile: string; const
  OutCRTFile: string; const IntSerialNum: string; NotBefore: TDateTime; NotAfter:
  TDateTime; StandardExt: TCnCertificateStandardExtensions; PrivateInternetExt:
  TCnCertificatePrivateInternetExtensions; CASignType: TCnCASignType =
  ctSha256Ecc; const UserID: AnsiString = ''): Boolean; overload;
{* 用 ECC CRT 证书内容与对应私钥签署证书请求，生成被签发证书，使用 v2 格式，
   兼容客户端证书请求是 ECC/RSA 的情形。

   参数：
     PrivateKey: TCnEccPrivateKey                                         - 用于签发证书的上级 ECC 私钥
     CurveType: TCnEccCurveType                                           - 用于签发证书的上级椭圆曲线类型
     const CRTFile: string                                                - 用于签发的上级证书
     const CSRFile: string                                                - 待签发的证书请求文件
     const OutCRTFile: string                                             - 输出的签发证书
     const IntSerialNum: string                                           - 序列号，须为大于 0 的十进制整数，非法时函数返回 False
     NotBefore: TDateTime                                                 - 证书有效期开始的 UTC 日期时间
     NotAfter: TDateTime                                                  - 证书有效期结束的 UTC 日期时间
     StandardExt: TCnCertificateStandardExtensions                        - 待写入证书的标准扩展内容
     PrivateInternetExt: TCnCertificatePrivateInternetExtensions          - 待写入证书的私有互联网扩展内容
     CASignType: TCnCASignType                                            - 签名杂凑算法类型
     const UserID: AnsiString                                             - SM2 用户标识，空串表示使用默认值 1234567812345678

   返回值：Boolean                                                        - 返回生成是否成功
}

function CnCASignCertificateStream(PrivateKey: TCnRSAPrivateKey; CRTStream:
  TStream; CSRStream: TStream; OutCRTStream: TStream; const IntSerialNum: string;
  NotBefore: TDateTime; NotAfter: TDateTime; CASignType: TCnCASignType =
  ctSha256RSA): Boolean; overload;
{* 用 RSA CRT 证书流内容与对应私钥签署证书请求流，生成被签发证书流，使用 v1 格式，
   兼容客户端证书请求是 ECC/RSA 的情形。

   参数：
     PrivateKey: TCnRSAPrivateKey         - 用于签发证书的上级 RSA 私钥
     CRTStream: TStream                   - 用于签发的上级证书流
     CSRStream: TStream                   - 待签发的证书请求流
     OutCRTStream: TStream                - 输出的签发证书流
     const IntSerialNum: string           - 序列号，须为大于 0 的十进制整数，非法时函数返回 False
     NotBefore: TDateTime                 - 证书有效期开始的 UTC 日期时间
     NotAfter: TDateTime                  - 证书有效期结束的 UTC 日期时间
     CASignType: TCnCASignType            - 签名杂凑算法类型

   返回值：Boolean                        - 返回生成是否成功
}

function CnCASignCertificateStream(PrivateKey: TCnEccPrivateKey; CurveType:
  TCnEccCurveType; CRTStream: TStream; CSRStream: TStream; OutCRTStream: TStream;
  const IntSerialNum: string; NotBefore: TDateTime; NotAfter: TDateTime;
  CASignType: TCnCASignType = ctSha256Ecc; const UserID: AnsiString = ''): Boolean; overload;
{* 用 ECC CRT 证书流内容与对应私钥签署证书请求流，生成被签发证书流，使用 v1 格式，
   兼容客户端证书请求是 ECC/RSA 的情形。

   参数：
     PrivateKey: TCnEccPrivateKey         - 用于签发证书的上级 ECC 私钥
     CurveType: TCnEccCurveType           - 用于签发证书的上级椭圆曲线类型
     CRTStream: TStream                   - 用于签发的上级证书流
     CSRStream: TStream                   - 待签发的证书请求流
     OutCRTStream: TStream                - 输出的签发证书流
     const IntSerialNum: string           - 序列号，须为大于 0 的十进制整数，非法时函数返回 False
     NotBefore: TDateTime                 - 证书有效期开始的 UTC 日期时间
     NotAfter: TDateTime                  - 证书有效期结束的 UTC 日期时间
     CASignType: TCnCASignType            - 签名杂凑算法类型
     const UserID: AnsiString             - SM2 用户标识，空串表示使用默认值 1234567812345678

   返回值：Boolean                        - 返回生成是否成功
}

function CnCASignCertificate2Stream(PrivateKey: TCnRSAPrivateKey; CRTStream:
  TStream; CSRStream: TStream; OutCRTStream: TStream; const IntSerialNum: string;
  NotBefore: TDateTime; NotAfter: TDateTime; StandardExt:
  TCnCertificateStandardExtensions; PrivateInternetExt:
  TCnCertificatePrivateInternetExtensions; CASignType: TCnCASignType =
  ctSha256RSA): Boolean; overload;
{* 用 RSA CRT 证书流内容与对应私钥签署证书请求流，生成被签发证书流，使用 v2 格式，
   兼容客户端证书请求是 ECC/RSA 的情形。

   参数：
     PrivateKey: TCnRSAPrivateKey                                         - 用于签发证书的上级 RSA 私钥
     CRTStream: TStream                                                   - 用于签发的上级证书流
     CSRStream: TStream                                                   - 待签发的证书请求流
     OutCRTStream: TStream                                                - 输出的签发证书流
     const IntSerialNum: string                                           - 序列号，须为大于 0 的十进制整数，非法时函数返回 False
     NotBefore: TDateTime                                                 - 证书有效期开始的 UTC 日期时间
     NotAfter: TDateTime                                                  - 证书有效期结束的 UTC 日期时间
     StandardExt: TCnCertificateStandardExtensions                        - 待写入证书的标准扩展内容
     PrivateInternetExt: TCnCertificatePrivateInternetExtensions          - 待写入证书的私有互联网扩展内容
     CASignType: TCnCASignType                                            - 签名杂凑算法类型

   返回值：Boolean                                                        - 返回生成是否成功
}

function CnCASignCertificate2Stream(PrivateKey: TCnEccPrivateKey; CurveType:
  TCnEccCurveType; CRTStream: TStream; CSRStream: TStream; OutCRTStream: TStream;
  const IntSerialNum: string; NotBefore: TDateTime; NotAfter: TDateTime;
  StandardExt: TCnCertificateStandardExtensions; PrivateInternetExt:
  TCnCertificatePrivateInternetExtensions; CASignType: TCnCASignType =
  ctSha256Ecc; const UserID: AnsiString = ''): Boolean; overload;
{* 用 ECC CRT 证书流内容与对应私钥签署证书请求流，生成被签发证书流，使用 v2 格式，
   兼容客户端证书请求是 ECC/RSA 的情形。

   参数：
     PrivateKey: TCnEccPrivateKey                                         - 用于签发证书的上级 ECC 私钥
     CurveType: TCnEccCurveType                                           - 用于签发证书的上级椭圆曲线类型
     CRTStream: TStream                                                   - 用于签发的上级证书流
     CSRStream: TStream                                                   - 待签发的证书请求流
     OutCRTStream: TStream                                                - 输出的签发证书流
     const IntSerialNum: string                                           - 序列号，须为大于 0 的十进制整数，非法时函数返回 False
     NotBefore: TDateTime                                                 - 证书有效期开始的 UTC 日期时间
     NotAfter: TDateTime                                                  - 证书有效期结束的 UTC 日期时间
     StandardExt: TCnCertificateStandardExtensions                        - 待写入证书的标准扩展内容
     PrivateInternetExt: TCnCertificatePrivateInternetExtensions          - 待写入证书的私有互联网扩展内容
     CASignType: TCnCASignType                                            - 签名杂凑算法类型
     const UserID: AnsiString                                             - SM2 用户标识，空串表示使用默认值 1234567812345678

   返回值：Boolean                                                        - 返回生成是否成功
}

// ========================== 其他证书相关辅助函数 =============================

function AddCASignTypeOIDNodeToWriter(AWriter: TCnBerWriter; CASignType:
  TCnCASignType; AParent: TCnBerWriteNode): TCnBerWriteNode;
{* 将一个杂凑算法的 OID 写入一个 BER 节点的子节点。

   参数：
     AWriter: TCnBerWriter                - BER 写入对象的实例
     CASignType: TCnCASignType            - 证书的签名杂凑算法
     AParent: TCnBerWriteNode             - 待写入节点的父节点

   返回值：TCnBerWriteNode                - 返回新增的节点
}

function GetCASignNameFromSignType(Sign: TCnCASignType): string;
{* 从证书的签名杂凑算法枚举值获取其名称。

   参数：
     Sign: TCnCASignType                  - 证书的签名杂凑算法

   返回值：string                         - 返回证书的签名杂凑算法
}

function GetRSASignTypeFromCASignType(CASignType: TCnCASignType): TCnRSASignDigestType;
{* 从 RSA 证书的签名杂凑算法中获取其对应的杂凑类型。

   参数：
     CASignType: TCnCASignType            - 证书的签名杂凑算法

   返回值：TCnRSASignDigestType           - 返回对应的杂凑算法
}

function GetEccSignTypeFromCASignType(CASignType: TCnCASignType): TCnEccSignDigestType;
{* 从 ECC 证书的签名类型中获取其对应的杂凑类型。

   参数：
     CASignType: TCnCASignType            - 证书的签名杂凑算法

   返回值：TCnRSASignDigestType           - 返回对应的杂凑算法
}

implementation

resourcestring
  SCnErrorNotSelfSignCanNotVerify = 'NOT Self-Sign. Can NOT Verify.';
  SCnErrorNotRsaCanNotVerify = 'NOT RSA. Can NOT Verify using RSA Key.';
  SCnErrorNotEccCanNotVerify = 'NOT ECC. Can NOT Verify.';
  SCnErrorGetCurrentUTCFailed = 'Can NOT Get Current UTC Time.';

const
  // PKCS#10
  PEM_CERTIFICATE_REQUEST_HEAD = '-----BEGIN CERTIFICATE REQUEST-----';
  PEM_CERTIFICATE_REQUEST_TAIL = '-----END CERTIFICATE REQUEST-----';
  PEM_CERTIFICATE_HEAD = '-----BEGIN CERTIFICATE-----';
  PEM_CERTIFICATE_TAIL = '-----END CERTIFICATE-----';
  OID_DN_COUNTRYNAME: array[0..2] of Byte = ($55, $04, $06); // 2.5.4.6
  OID_DN_STATEORPROVINCENAME: array[0..2] of Byte = ($55, $04, $08); // 2.5.4.8
  OID_DN_LOCALITYNAME: array[0..2] of Byte = ($55, $04, $07); // 2.5.4.7
  OID_DN_ORGANIZATIONNAME: array[0..2] of Byte = ($55, $04, $0A); // 2.5.4.10
  OID_DN_ORGANIZATIONALUNITNAME: array[0..2] of Byte = ($55, $04, $0B); // 2.5.4.11
  OID_DN_COMMONNAME: array[0..2] of Byte = ($55, $04, $03); // 2.5.4.3
  OID_DN_EMAILADDRESS: array[0..8] of Byte = (
    $2A, $86, $48, $86, $F7, $0D, $01, $09, $01
  ); // 1.2.840.113549.1.9.1

  // 扩展字段们的 OID
  OID_EXT_SUBJECTKEYIDENTIFIER: array[0..2] of Byte = ($55, $1D, $0E); // 2.5.29.14
  OID_EXT_KEYUSAGE: array[0..2] of Byte = ($55, $1D, $0F); // 2.5.29.15
  OID_EXT_SUBJECTALTNAME: array[0..2] of Byte = ($55, $1D, $11); // 2.5.29.17
  OID_EXT_ISSUERTALTNAME: array[0..2] of Byte = ($55, $1D, $12); // 2.5.29.18
  OID_EXT_BASICCONSTRAINTS: array[0..2] of Byte = ($55, $1D, $13); // 2.5.29.19
  OID_EXT_CRLDISTRIBUTIONPOINTS: array[0..2] of Byte = ($55, $1D, $1F); // 2.5.29.31
  OID_EXT_CERTIFICATEPOLICIES: array[0..2] of Byte = ($55, $1D, $20); // 2.5.29.32
  OID_EXT_AUTHORITYKEYIDENTIFIER: array[0..2] of Byte = ($55, $1D, $23); // 2.5.29.35
  OID_EXT_EXTKEYUSAGE: array[0..2] of Byte = ($55, $1D, $25); // 2.5.29.37
  OID_EXT_AUTHORITYINFOACCESS: array[0..7] of Byte = (
    $2B, $06, $01, $05, $05, $07, $01, $01
  ); // 1.3.6.1.5.5.7.1.1
  OID_EXT_AUTHORITYINFOACCESS_OCSP: array[0..7] of Byte = (
    $2B, $06, $01, $05, $05, $07, $30, $01
  ); // 1.3.6.1.5.5.7.48.1
  OID_EXT_AUTHORITYINFOACCESS_CAISSUERS: array[0..7] of Byte = (
    $2B, $06, $01, $05, $05, $07, $30, $02
  ); // 1.3.6.1.5.5.7.48.2

  // authorityInfoAccess Subs
  OID_EXT_EXT_AUTHORITYINFOACCESS_OCSP: array[0..7] of Byte = (
    $2B, $06, $01, $05, $05, $07, $30, $01
  ); // 1.3.6.1.5.5.7.48.1
  OID_EXT_EXT_AUTHORITYINFOACCESS_CAISSUERS: array[0..7] of Byte = (
    $2B, $06, $01, $05, $05, $07, $30, $02
  ); // 1.3.6.1.5.5.7.48.2

  // Extended Key Usages
  OID_EXT_EXT_KEYUSAGE_SERVERAUTH: array[0..7] of Byte = (
    $2B, $06, $01, $05, $05, $07, $03, $01
  ); // 1.3.6.1.5.5.7.3.1
  OID_EXT_EXT_KEYUSAGE_CLIENTAUTH: array[0..7] of Byte = (
    $2B, $06, $01, $05, $05, $07, $03, $02
  ); // 1.3.6.1.5.5.7.3.2
  OID_EXT_EXT_KEYUSAGE_CODESIGNING: array[0..7] of Byte = (
    $2B, $06, $01, $05, $05, $07, $03, $03
  ); // 1.3.6.1.5.5.7.3.3
  OID_EXT_EXT_KEYUSAGE_EMAILPROTECTION: array[0..7] of Byte = (
    $2B, $06, $01, $05, $05, $07, $03, $04
  ); // 1.3.6.1.5.5.7.3.4
  OID_EXT_EXT_KEYUSAGE_TIMESTAMPING: array[0..7] of Byte = (
    $2B, $06, $01, $05, $05, $07, $03, $08
  ); // 1.3.6.1.5.5.7.3.8
  OID_EXT_EXT_KEYUSAGE_OCSPSIGNING: array[0..7] of Byte = (
    $2B, $06, $01, $05, $05, $07, $03, $09
  ); // 1.3.6.1.5.5.7.3.9

  // Hash Signature OIDs
  OID_MD5_RSAENCRYPTION: array[0..8] of Byte = (
    $2A, $86, $48, $86, $F7, $0D, $01, $01, $04
  ); // 1.2.840.113549.1.1.4

  OID_SHA1_RSAENCRYPTION: array[0..8] of Byte = (
    $2A, $86, $48, $86, $F7, $0D, $01, $01, $05
  ); // 1.2.840.113549.1.1.5

  OID_SHA256_RSAENCRYPTION: array[0..8] of Byte = (
    $2A, $86, $48, $86, $F7, $0D, $01, $01, $0B
  ); // 1.2.840.113549.1.1.11

  OID_SHA1_ECDSA: array[0..6] of Byte = (
    $2A, $86, $48, $CE, $3D, $04, $01
  ); // 1.2.840.10045.4.1

  OID_SHA256_ECDSA: array[0..7] of Byte = (
    $2A, $86, $48, $CE, $3D, $04, $03, $02
  ); // 1.2.840.10045.4.3.2

  OID_SM2_SM3ENCRYPTION: array[0..7] of Byte = (
    $2A, $81, $1C, $CF, $55, $01, $83, $75
  ); // 1.2.156.10197.1.501

  OID_SHA384_ECDSA: array[0..7] of Byte = (
    $2A, $86, $48, $CE, $3D, $04, $03, $03
  ); // 1.2.840.10045.4.3.3

  OID_SHA512_ECDSA: array[0..7] of Byte = (
    $2A, $86, $48, $CE, $3D, $04, $03, $04
  ); // 1.2.840.10045.4.3.4

  SCRLF = #13#10;

  // 用于交换字符串数据的常量
  SDN_COUNTRYNAME = 'CountryName';
  SDN_STATEORPROVINCENAME = 'StateOrProvinceName';
  SDN_LOCALITYNAME = 'LocalityName';
  SDN_ORGANIZATIONNAME = 'OrganizationName';
  SDN_ORGANIZATIONALUNITNAME = 'OrganizationalUnitName';
  SDN_COMMONNAME = 'CommonName';
  SDN_EMAILADDRESS = 'EmailAddress';
  RSA_CA_TYPES: TCnCASignTypes = [ctMd5RSA, ctSha1RSA, ctSha256RSA];
  ECC_CA_TYPES: TCnCASignTypes = [ctMd5Ecc, ctSha1Ecc, ctSha256Ecc, ctSM2withSM3,
    ctSha384Ecc, ctSha512Ecc];

{$IFDEF LINUX}
{$IFNDEF FPC}
type
  TCnCAUnixTimeVal = record
{$IFDEF CPU64BITS}
    TVSec: Int64;
    TVUSec: Int64;
{$ELSE}
    TVSec: Longint;
    TVUSec: Longint;
{$ENDIF}
  end;

const
  CN_CA_LIBC = 'libc.so.6';

function CnCAGetTimeOfDay(ATV: Pointer; ATZ: Pointer): Integer; cdecl;
  external CN_CA_LIBC name 'gettimeofday';
{$ENDIF}
{$ENDIF}

function InternalCurrentUTCDateTime: TDateTime;
{$IFDEF MSWINDOWS}
var
  SystemTime: TSystemTime;
{$ELSE}
{$IFDEF FPC}
var
  TV: timeval;
  TZ: timezone;
{$ELSE}
{$IFDEF LINUX}
var
  TV: TCnCAUnixTimeVal;
{$ENDIF}
{$ENDIF}
{$ENDIF}
begin
{$IFDEF MSWINDOWS}
  GetSystemTime(SystemTime);
  Result := EncodeDate(SystemTime.wYear, SystemTime.wMonth, SystemTime.wDay) +
    EncodeTime(SystemTime.wHour, SystemTime.wMinute, SystemTime.wSecond,
      SystemTime.wMilliseconds);
{$ELSE}
{$IFDEF FPC}
  if fpGetTimeOfDay(@TV, @TZ) <> 0 then
    raise ECnCAException.Create(SCnErrorGetCurrentUTCFailed);
  Result := EncodeDate(1970, 1, 1) + TV.tv_sec / 86400.0 +
    TV.tv_usec / 86400000000.0;
{$ELSE}
{$IFDEF LINUX}
  if CnCAGetTimeOfDay(@TV, nil) <> 0 then
    raise ECnCAException.Create(SCnErrorGetCurrentUTCFailed);
  Result := EncodeDate(1970, 1, 1) + TV.TVSec / 86400.0 +
    TV.TVUSec / 86400000000.0;
{$ELSE}
  Result := TTimeZone.Local.ToUniversalTime(Now);
{$ENDIF}
{$ENDIF}
{$ENDIF}
end;

function InternalCertificateTimeIsValid(BasicCertificate: TCnBasicCertificate;
  AValidationTimeUTC: TDateTime): Boolean;
begin
  Result := False;
  if BasicCertificate = nil then
    Exit;
  if (BasicCertificate.NotBefore = nil) or
    (BasicCertificate.NotAfter = nil) then
    Exit;
  if BasicCertificate.NotAfter.DateTime < BasicCertificate.NotBefore.DateTime then
    Exit;
  Result := (AValidationTimeUTC >= BasicCertificate.NotBefore.DateTime) and
    (AValidationTimeUTC <= BasicCertificate.NotAfter.DateTime);
end;

function InternalDefaultValidationTimeUTC(ACheckTime: Boolean): TDateTime;
begin
  if ACheckTime then
    Result := InternalCurrentUTCDateTime
  else
    Result := 0;
end;

// 校验上级证书是否允许签发下级证书。RFC 5280 规定 CA 证书的 Basic Constraints
// 必须置位 cA，且 Key Usage 中若声明了用途则必须包含 keyCertSign。
// 未携带 Basic Constraints 扩展的旧版 v1/v2 证书为兼容历史用法不作此限制。
function InternalCertificateCanSign(ParentCertificate: TCnCertificate): Boolean;
var
  Ext: TCnCertificateStandardExtensions;
begin
  Result := False;
  if ParentCertificate = nil then
    Exit;
  Ext := ParentCertificate.BasicCertificate.StandardExtension;
  if Ext = nil then
    Exit;
  // 上级证书明确声明不是 CA，不能签发下级证书
  // v3 签发者必须携带 BasicConstraints，否则不能签发下级证书
  if (ParentCertificate.BasicCertificate.Version = CN_CRT_BASIC_VERSION_3) and
    (not Ext.BasicConstraintsPresent) then
    Exit;
  if Ext.BasicConstraintsPresent and not Ext.BasicConstraintsCA then
    Exit;
  // 上级证书包含 Key Usage 扩展时，必须包含 keyCertSign 才能签发下级证书
  if Ext.KeyUsagePresent and not (kuKeyCertSign in Ext.KeyUsage) then
    Exit;
  Result := True;
end;

function GetCASignUserID(const UserID: AnsiString): AnsiString;
begin
  if UserID <> '' then
    Result := UserID
  else
  begin
    SetLength(Result, SizeOf(CN_SM2_DEF_UID));
    Move(CN_SM2_DEF_UID[0], Result[1], SizeOf(CN_SM2_DEF_UID));
  end;
end;

function InternalVerifySM2Signature(const UserID: AnsiString;
  InfoStream, SignStream: TMemoryStream; PublicKey: TCnEccPublicKey): Boolean;
var
  SM2: TCnSM2;
  Pub: TCnSM2PublicKey;
  Sig: TCnSM2Signature;
  Reader: TCnBerReader;
  Buf: TBytes;
begin
  Result := False;
  SM2 := TCnSM2.Create;
  Pub := TCnSM2PublicKey.Create;
  Sig := TCnSM2Signature.Create;
  Reader := nil;
  try
    Pub.Assign(PublicKey);
    try
      Reader := TCnBerReader.Create(PByte(SignStream.Memory), SignStream.Size, True);
      Reader.ParseToTree;
    except
      on E: ECnBerException do Exit;
    end;
    if Reader.TotalCount < 3 then Exit;
    SetLength(Buf, Reader.Items[1].BerDataLength);
    Reader.Items[1].CopyDataTo(@Buf[0]);
    if not BigNumberSetBinary(PAnsiChar(@Buf[0]), Length(Buf), Sig.R) then Exit;
    SetLength(Buf, Reader.Items[2].BerDataLength);
    Reader.Items[2].CopyDataTo(@Buf[0]);
    if not BigNumberSetBinary(PAnsiChar(@Buf[0]), Length(Buf), Sig.S) then Exit;
    Result := CnSM2VerifyData(GetCASignUserID(UserID), InfoStream.Memory,
      InfoStream.Size, Sig, Pub, SM2);
  finally
    Reader.Free;
    Sig.Free;
    Pub.Free;
    SM2.Free;
  end;
end;

function AddCASignTypeOIDNodeToWriter(AWriter: TCnBerWriter; CASignType:
  TCnCASignType; AParent: TCnBerWriteNode): TCnBerWriteNode;
begin
  Result := nil;
  case CASignType of
    ctMd5RSA:
      Result := AWriter.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @OID_MD5_RSAENCRYPTION[0],
        SizeOf(OID_MD5_RSAENCRYPTION), AParent);
    ctSha1RSA:
      Result := AWriter.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @OID_SHA1_RSAENCRYPTION[0],
        SizeOf(OID_SHA1_RSAENCRYPTION), AParent);
    ctSha256RSA:
      Result := AWriter.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @OID_SHA256_RSAENCRYPTION[0],
        SizeOf(OID_SHA256_RSAENCRYPTION), AParent);
    ctSha1Ecc:
      Result := AWriter.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @OID_SHA1_ECDSA[0],
        SizeOf(OID_SHA1_ECDSA), AParent);
    ctSha256Ecc:
      Result := AWriter.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @OID_SHA256_ECDSA[0],
        SizeOf(OID_SHA256_ECDSA), AParent);
    ctSM2withSM3:
      Result := AWriter.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @OID_SM2_SM3ENCRYPTION[0],
        SizeOf(OID_SM2_SM3ENCRYPTION), AParent);
    ctSha384Ecc:
      Result := AWriter.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @OID_SHA384_ECDSA[0],
        SizeOf(OID_SHA384_ECDSA), AParent);
    ctSha512Ecc:
      Result := AWriter.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @OID_SHA512_ECDSA[0],
        SizeOf(OID_SHA512_ECDSA), AParent);
    // TODO: 其他算法类型支持
  end;
end;

// 根据指定数字摘要算法计算数据的二进制杂凑值并写入 Stream，Buffer 是数据块
function CalcDigestData(const Buffer; Count: Integer; CASignType: TCnCASignType;
  outStream: TStream): Boolean;
var
  Md5: TCnMD5Digest;
  Sha1: TCnSHA1Digest;
  Sha256: TCnSHA256Digest;
  Sha384: TCnSHA384Digest;
  Sha512: TCnSHA512Digest;
  Sm3: TCnSM3Digest;
begin
  Result := False;
  case CASignType of
    ctMd5RSA, ctMd5Ecc:
      begin
        Md5 := MD5Buffer(Buffer, Count);
        outStream.Write(Md5, SizeOf(TCnMD5Digest));
        Result := True;
      end;
    ctSha1RSA, ctSha1Ecc:
      begin
        Sha1 := SHA1Buffer(Buffer, Count);
        outStream.Write(Sha1, SizeOf(TCnSHA1Digest));
        Result := True;
      end;
    ctSha256RSA, ctSha256Ecc:
      begin
        Sha256 := SHA256Buffer(Buffer, Count);
        outStream.Write(Sha256, SizeOf(TCnSHA256Digest));
        Result := True;
      end;
    ctSha384Ecc:
      begin
        Sha384 := SHA384Buffer(Buffer, Count);
        outStream.Write(Sha384, SizeOf(TCnSHA384Digest));
        Result := True;
      end;
    ctSha512Ecc:
      begin
        Sha512 := SHA512Buffer(Buffer, Count);
        outStream.Write(Sha512, SizeOf(TCnSHA512Digest));
        Result := True;
      end;
    ctSM2withSM3:
      begin
        Sm3 := SM3Buffer(Buffer, Count);
        outStream.Write(Sm3, SizeOf(TCnSM3Digest));
        Result := True;
      end;
  end;
end;

{
  SET(1 elem)
    SEQUENCE(2 elem)
      OBJECT IDENTIFIER (X.520 DN component)
      PrintableString
}
function AddDNOidValueToWriter(AWriter: TCnBerWriter; DNRoot: TCnBerWriteNode;
  AOID: PByte; AOIDLen: Integer; const DN: string; BerTag: Integer =
  CN_BER_TAG_PRINTABLESTRING): TCnBerWriteNode;
begin
  // 空属性不得写入 0 长度值：既违反 ASN.1 的 SIZE(1..MAX) 约束，也会导致
  // 签发时 Issuer 与 CA 证书 Subject 的编码不一致而破坏证书链验证
  if DN = '' then
  begin
    Result := nil;
    Exit;
  end;

  Result := AWriter.AddContainerNode(CN_BER_TAG_SET, DNRoot);
  Result := AWriter.AddContainerNode(CN_BER_TAG_SEQUENCE, Result);
  AWriter.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, AOID, AOIDLen, Result);
  AWriter.AddAnsiStringNode(BerTag, AnsiString(DN), Result);
end;

{ 根据 RFC 5280，将日期时间写入 Validity 节点：
  年份 < 2050 使用 UTCTime 格式（Tag $17），
  年份 >= 2050 使用 GeneralizedTime 格式（Tag $18） }
procedure AddTimeNodeToWriter(AWriter: TCnBerWriter; ValidNode: TCnBerWriteNode;
  ATime: TCnUTCTime);
var
  BerTag: Integer;
begin
  if ATime.UseGeneralizedTime then
    BerTag := CN_BER_TAG_GENERALIZEDTIME
  else
    BerTag := CN_BER_TAG_UTCTIME;
  AWriter.AddAnsiStringNode(BerTag, AnsiString(ATime.UTCTimeString), ValidNode);
end;

{ 写如下格式的 RSA 公钥节点
  SEQUENCE(2 elem)    - PubNode
    SEQUENCE(2 elem)
      OBJECT IDENTIFIER 1.2.840.113549.1.1.1 rsaEncryption(PKCS #1)
      NULL
    BIT STRING(1 elem)
      SEQUENCE(2 elem)
        INTEGER
        INTEGER
}
procedure WriteRSAPublicKeyToNode(AWriter: TCnBerWriter; PubNode:
  TCnBerWriteNode; PublicKey: TCnRSAPublicKey);
var
  Node: TCnBerWriteNode;
begin
  Node := AWriter.AddContainerNode(CN_BER_TAG_SEQUENCE, PubNode);
  AWriter.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @CN_OID_RSAENCRYPTION_PKCS1[0],
    SizeOf(CN_OID_RSAENCRYPTION_PKCS1), Node);
  AWriter.AddNullNode(Node);
  Node := AWriter.AddContainerNode(CN_BER_TAG_BIT_STRING, PubNode);
  Node := AWriter.AddContainerNode(CN_BER_TAG_SEQUENCE, Node);
  AddBigNumberToWriter(AWriter, PublicKey.PubKeyProduct, Node);
  AddBigNumberToWriter(AWriter, PublicKey.PubKeyExponent, Node);
end;

{ 写如下格式的 ECC 公钥节点
  SEQUENCE (2 elem)
    SEQUENCE (2 elem)
      OBJECT IDENTIFIER 1.2.840.10045.2.1 ecPublicKey (ANSI X9.62 public key type)
      OBJECT IDENTIFIER 1.3.132.0.10 secp256k1 (SECG (Certicom) named elliptic curve)
    BIT STRING （里头是非压缩公钥存储格式）
}
function WriteEccPublicKeyToNode(AWriter: TCnBerWriter; PubNode: TCnBerWriteNode;
  PublicKey: TCnEccPublicKey; CurveType: TCnEccCurveType): Boolean;
var
  Node: TCnBerWriteNode;
  CurvePtr: Pointer;
  CurveLen: Integer;
begin
  Result := False;
  Node := AWriter.AddContainerNode(CN_BER_TAG_SEQUENCE, PubNode);
  AWriter.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @CN_OID_EC_PUBLIC_KEY[0],
    SizeOf(CN_OID_EC_PUBLIC_KEY), Node);
  CurveLen := GetOIDFromCurveType(CurveType, CurvePtr);
  if CurveLen <= 0 then
    Exit;

  AWriter.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, CurvePtr, CurveLen, Node);
  WriteEccPublicKeyToBitStringNode(AWriter, PubNode, PublicKey, GetCurveFieldBytes(CurveType));
  Result := True;
end;

{
  RSA 生成并写签名节点
  SEQUENCE (2 elem)
    OBJECT IDENTIFIER 1.2.840.113549.1.1.5 sha1WithRSAEncryption (PKCS #1)
    NULL
  BIT STRING (2048 bit)
}
function GenerateRSASignatureNode(AWriter: TCnBerWriter; Root, NodeToSign:
  TCnBerWriteNode; PrivateKey: TCnRSAPrivateKey; CASignType: TCnCASignType): Boolean;
var
  ValueStream, DigestStream: TMemoryStream;
  HashWriter: TCnBerWriter;
  HashRoot, HashNode, Node: TCnBerWriteNode;
  OutBuf: TBytes;
  OutLen: Integer;
begin
  Result := False;
  ValueStream := nil;
  DigestStream := nil;
  HashWriter := nil;

  try
    // 拿出 InfoRoot 的数据
    ValueStream := TMemoryStream.Create;
    NodeToSign.SaveToStream(ValueStream);

    // 计算其杂凑
    DigestStream := TMemoryStream.Create;
    CalcDigestData(ValueStream.Memory^, ValueStream.Size, CASignType, DigestStream);

    // 将 Hash 及其签名算法拼成 BER 编码
    HashWriter := TCnBerWriter.Create;
    HashRoot := HashWriter.AddContainerNode(CN_BER_TAG_SEQUENCE);
    Node := HashWriter.AddContainerNode(CN_BER_TAG_SEQUENCE, HashRoot);
    AddDigestTypeOIDNodeToWriter(HashWriter, GetRSASignTypeFromCASignType(CASignType),
      Node);
    HashWriter.AddNullNode(Node);
    HashWriter.AddBasicNode(CN_BER_TAG_OCTET_STRING, DigestStream, HashRoot);

    // 复用此 Stream，保存生成的 BER 格式内容
    DigestStream.Clear;
    HashWriter.SaveToStream(DigestStream);

    // RSA 私钥加密此 BER 块得到签名值，加密前需要 PKCS1 补齐
    SetLength(OutBuf, PrivateKey.BitsCount div 8);
    OutLen := PrivateKey.BitsCount div 8;
    if not CnRSAEncryptData(DigestStream.Memory, DigestStream.Size,
      @OutBuf[0], PrivateKey) then
      Exit;

    // 增加杂凑算法说明
    HashNode := AWriter.AddContainerNode(CN_BER_TAG_SEQUENCE, Root);
    AddCASignTypeOIDNodeToWriter(AWriter, CASignType, HashNode);
    AWriter.AddNullNode(HashNode);

    // 写入最终签名值
    AWriter.AddBasicNode(CN_BER_TAG_BIT_STRING, @OutBuf[0], OutLen, Root);
    Result := True;
  finally
    HashWriter.Free;
    DigestStream.Free;
    ValueStream.Free;
  end;
end;

{
  ECC 生成并写签名节点
  SEQUENCE (1 elem)
    OBJECT IDENTIFIER 1.2.840.10045.4.3.2 ecdsaWithSHA256 (ANSI X9.62 ECDSA algorithm with SHA256)
  BIT STRING (1 elem)
    SEQUENCE (2 elem)
      INTEGER (256 bit)
      INTEGER (256 bit)
}
function GenerateEccSignatureNode(AWriter: TCnBerWriter; Root, NodeToSign:
  TCnBerWriteNode; PrivateKey: TCnEccPrivateKey; CurveType: TCnEccCurveType;
  CASignType: TCnCASignType; const UserID: AnsiString): Boolean;
var
  ValueStream, SignStream: TMemoryStream;
  HashNode, SignRoot: TCnBerWriteNode;
  Ecc: TCnEcc;
  SM2: TCnSM2;
  Sig: TCnSM2Signature;
  SignWriter: TCnBerWriter;
begin
  Result := False;
  ValueStream := nil;
  SignStream := nil;
  Ecc := nil;
  SM2 := nil;
  Sig := nil;
  SignWriter := nil;

  try
    // 拿出 InfoRoot 的数据
    ValueStream := TMemoryStream.Create;
    NodeToSign.SaveToStream(ValueStream);

    SignStream := TMemoryStream.Create;
    if CASignType = ctSM2withSM3 then
    begin
      // SM2 须按 GM/T 0003 用 ZA 预处理，不能走普通 ECDSA+SM3
      Sig := TCnSM2Signature.Create;
      SM2 := TCnSM2.Create;
      if not CnSM2SignData(GetCASignUserID(UserID), ValueStream.Memory,
        ValueStream.Size, Sig, PrivateKey, nil, SM2) then
        Exit;
      SignWriter := TCnBerWriter.Create;
      SignRoot := SignWriter.AddContainerNode(CN_BER_TAG_SEQUENCE);
      AddBigNumberToWriter(SignWriter, Sig.R, SignRoot);
      AddBigNumberToWriter(SignWriter, Sig.S, SignRoot);
      SignWriter.SaveToStream(SignStream);
    end
    else
    begin
      Ecc := TCnEcc.Create(CurveType);
      if not CnEccSignStream(ValueStream, SignStream, Ecc, PrivateKey,
        GetEccSignTypeFromCASignType(CASignType)) then
        Exit;
    end;

    // 增加杂凑算法说明
    HashNode := AWriter.AddContainerNode(CN_BER_TAG_SEQUENCE, Root);
    AddCASignTypeOIDNodeToWriter(AWriter, CASignType, HashNode);
    AWriter.AddNullNode(HashNode);

    // 写入最终签名值
    AWriter.AddBasicNode(CN_BER_TAG_BIT_STRING, SignStream.Memory, SignStream.Size, Root);
    Result := True;
  finally
    SignWriter.Free;
    Sig.Free;
    SM2.Free;
    Ecc.Free;
    SignStream.Free;
    ValueStream.Free;
  end;
end;

procedure WriteDNNameToNode(AWriter: TCnBerWriter; DNOID: Pointer; DNOIDLen:
  Integer; const DN: string; SuperParent: TCnBerWriteNode; ATag: Integer =
  CN_BER_TAG_PRINTABLESTRING);
var
  ANode: TCnBerWriteNode;
  AnsiDN: AnsiString;
begin
  // Superparent 是 DNRoot，下面是 Set，再 Sequence，Sequence 里加 OID 与 PrintableString
  ANode := AWriter.AddContainerNode(CN_BER_TAG_SET, SuperParent);
  ANode := AWriter.AddContainerNode(CN_BER_TAG_SEQUENCE, ANode);
  AWriter.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, PByte(DNOID), DNOIDLen, ANode);
  AnsiDN := AnsiString(DN);
  AWriter.AddBasicNode(ATag, @AnsiDN[1], Length(AnsiDN), ANode);
end;

function GetRSASignTypeFromCASignType(CASignType: TCnCASignType): TCnRSASignDigestType;
begin
  Result := rsdtSHA1;
  case CASignType of
    ctMd5RSA:
      Result := rsdtMD5;
    ctSha1RSA:
      Result := rsdtSHA1;
    ctSha256RSA:
      Result := rsdtSHA256;
  end;
end;

function GetEccSignTypeFromCASignType(CASignType: TCnCASignType): TCnEccSignDigestType;
begin
  Result := esdtSHA1;
  case CASignType of
    ctMd5Ecc:
      Result := esdtMD5;
    ctSha1Ecc:
      Result := esdtSHA1;
    ctSha256Ecc:
      Result := esdtSHA256;
    ctSM2withSM3:
      Result := esdtSM3;
    ctSha384Ecc:
      Result := esdtSHA384;
    ctSha512Ecc:
      Result := esdtSHA512;
  end;
end;

function BuildBytesFromWriter(W: TCnBerWriter): TBytes;
var
  S: TMemoryStream;
begin
  S := TMemoryStream.Create;
  try
    W.SaveToStream(S);
    SetLength(Result, S.Size);
    if S.Size > 0 then
    begin
      S.Position := 0;
      S.ReadBuffer(Result[0], S.Size);
    end;
  finally
    S.Free;
  end;
end;

procedure AddExtensionWithInner(Writer: TCnBerWriter; ParentSeq: TCnBerWriteNode;
  OIDPtr: PByte; OIDLen: Integer; Critical: Boolean; InnerWriter: TCnBerWriter);
var
  ExtItem: TCnBerWriteNode;
  CriticalByte: Byte;
  Buf: TBytes;
begin
  ExtItem := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, ParentSeq);
  Writer.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, OIDPtr, OIDLen, ExtItem);
  if Critical then
  begin
    CriticalByte := $FF;
    Writer.AddBasicNode(CN_BER_TAG_BOOLEAN, @CriticalByte, 1, ExtItem);
  end;
  Buf := BuildBytesFromWriter(InnerWriter);
  if Length(Buf) > 0 then
    Writer.AddBasicNode(CN_BER_TAG_OCTET_STRING, @Buf[0], Length(Buf), ExtItem);
end;

procedure AddExtensionsToTBSCertificate(Writer: TCnBerWriter; BasicNode:
  TCnBerWriteNode; StandardExt: TCnCertificateStandardExtensions;
  PrivateInternetExt: TCnCertificatePrivateInternetExtensions; const Criticals:
  TCnCertificateExtensionCriticals);
var
  ExtCtx, ExtSeq: TCnBerWriteNode;
  Inner: TCnBerWriter;
  Mem: TMemoryStream;
  I: Integer;
  S: string;
  A: AnsiString;
  B: TBytes;
  KUByte, UnusedBits: Byte;
  EKU: TCnExtendedKeyUsage;
  UriA: AnsiString;
  OcspA: AnsiString;
  N: Integer;
  BN: TCnBigNumber;
  SanSeq, BcSeq, EkuSeq, AkiSeq, AiaSeq, DpSeq, Dp, FullNameCtx, GnSeq: TCnBerWriteNode;
  ExtItem: TCnBerWriteNode;
  Ad, Ad2: TCnBerWriteNode;

{$IFDEF COMPILER5}
  function TryStrToInt(const S: string; out Value: Integer): Boolean;
  var
    E: Integer;
  begin
    Val(S, Value, E);
    Result := E = 0;
  end;
{$ENDIF}

  function TryParseIPv4(const V: string; out OutBytes: TBytes): Boolean;
  var
    Parts: TStringList;
    J: Integer;
    P: Integer;
  begin
    Result := False;
    OutBytes := nil;
    Parts := TStringList.Create;
    try
      ExtractStrings(['.'], [' '], PChar(V), Parts);
      if Parts.Count <> 4 then
        Exit;
      SetLength(OutBytes, 4);
      for J := 0 to 3 do
      begin
        if not TryStrToInt(Trim(Parts[J]), P) then
          Exit;

        if (P < 0) or (P > 255) then
          Exit;
        OutBytes[J] := Byte(P);
      end;
      Result := True;
    finally
      Parts.Free;
    end;
  end;

  function CalcUnusedBitsInLastByte(LastByte: Byte): Byte;
  begin
    Result := 0;
    while ((LastByte and (1 shl Result)) = 0) and (Result < 7) do
      Inc(Result);
  end;

begin
  ExtCtx := Writer.AddContainerNode(3, BasicNode);
  ExtCtx.BerTypeMask := $80;
  ExtSeq := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, ExtCtx);

  if (StandardExt <> nil) and (StandardExt.SubjectAltName <> nil) and
    (StandardExt.SubjectAltName.Count > 0) then
  begin
    Inner := TCnBerWriter.Create;
    try
      SanSeq := Inner.AddContainerNode(CN_BER_TAG_SEQUENCE, nil);
      for I := 0 to StandardExt.SubjectAltName.Count - 1 do
      begin
        S := StandardExt.SubjectAltName[I];
        if (Length(S) > 4) and (LowerCase(Copy(S, 1, 4)) = 'dns:') then
        begin
          A := AnsiString(Copy(S, 5, MaxInt));
          Inner.AddBasicNode($82, @A[1], Length(A), SanSeq);
        end
        else if (Length(S) > 6) and (LowerCase(Copy(S, 1, 6)) = 'email:') then
        begin
          A := AnsiString(Copy(S, 7, MaxInt));
          Inner.AddBasicNode($81, @A[1], Length(A), SanSeq);
        end
        else if (Length(S) > 4) and (LowerCase(Copy(S, 1, 4)) = 'uri:') then
        begin
          A := AnsiString(Copy(S, 5, MaxInt));
          Inner.AddBasicNode($86, @A[1], Length(A), SanSeq);
        end
        else if (Length(S) > 3) and (LowerCase(Copy(S, 1, 3)) = 'ip:') then
        begin
          S := Copy(S, 4, MaxInt);
          if TryParseIPv4(S, B) then
            Inner.AddBasicNode($87, @B[0], Length(B), SanSeq);
        end
        else
        begin
          if TryParseIPv4(S, B) then
            Inner.AddBasicNode($87, @B[0], Length(B), SanSeq)
          else
          begin
            A := AnsiString(S);
            Inner.AddBasicNode($82, @A[1], Length(A), SanSeq);
          end;
        end;
      end;
      AddExtensionWithInner(Writer, ExtSeq, @OID_EXT_SUBJECTALTNAME[0], SizeOf(OID_EXT_SUBJECTALTNAME),
        Criticals.SubjectAltName, Inner);
    finally
      Inner.Free;
    end;
  end;

  if StandardExt <> nil then
  begin
    // 构造 KeyUsage 的 DER BIT STRING TLV 并直接写入 OCTET STRING
    // 位定义采用 RFC 5280：最高位为 bit 0（digitalSignature），按位逐个下降
    Mem := TMemoryStream.Create;
    try
      KUByte := 0;
      if kuDigitalSignature in StandardExt.KeyUsage then
        KUByte := KUByte or $80; // bit0
      if kuContentCommitment in StandardExt.KeyUsage then
        KUByte := KUByte or $40; // bit1
      if kuKeyEncipherment in StandardExt.KeyUsage then
        KUByte := KUByte or $20; // bit2
      if kuDataEncipherment in StandardExt.KeyUsage then
        KUByte := KUByte or $10; // bit3
      if kuKeyAgreement in StandardExt.KeyUsage then
        KUByte := KUByte or $08; // bit4
      if StandardExt.BasicConstraintsCA and (kuKeyCertSign in StandardExt.KeyUsage) then
        KUByte := KUByte or $04; // bit5
      if StandardExt.BasicConstraintsCA and (kuCRLSign in StandardExt.KeyUsage) then
        KUByte := KUByte or $02; // bit6
      if kuEncipherOnly in StandardExt.KeyUsage then
        KUByte := KUByte or $01; // bit7

      // 有效位为 0 时不写 KeyUsage 扩展，但不能中断后续扩展（尤其
      // BasicConstraints）的写入
      if KUByte <> 0 then
      begin
        UnusedBits := CalcUnusedBitsInLastByte(KUByte);

        // 写 BIT STRING TLV: Tag(0x03), Len(2), Content: [UnusedBits][KUByte]
        B := nil;
        SetLength(B, 4);
        B[0] := $03;
        B[1] := 2;
        B[2] := UnusedBits;
        B[3] := KUByte;
        Mem.Write(B[0], 4);

        // 扩展项写入
        ExtItem := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, ExtSeq);
        Writer.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @OID_EXT_KEYUSAGE[0],
          SizeOf(OID_EXT_KEYUSAGE), ExtItem);
        if Criticals.KeyUsage then
        begin
          KUByte := $FF;
          Writer.AddBasicNode(CN_BER_TAG_BOOLEAN, @KUByte, 1, ExtItem);
        end;
        Writer.AddBasicNode(CN_BER_TAG_OCTET_STRING, Mem, ExtItem);
      end;
    finally
      Mem.Free;
    end;
  end;

  if StandardExt <> nil then
  begin
    Inner := TCnBerWriter.Create;
    try
      BcSeq := Inner.AddContainerNode(CN_BER_TAG_SEQUENCE, nil);
      if StandardExt.BasicConstraintsCA then
      begin
        SetLength(B, 1);
        B[0] := $FF;
        Inner.AddBasicNode(CN_BER_TAG_BOOLEAN, @B[0], 1, BcSeq);
      end;
      if StandardExt.BasicConstraintsPathLen > 0 then
      begin
        N := StandardExt.BasicConstraintsPathLen;
        // 使用大整数编码，确保 DER 整数的最小大端表示
        BN := TCnBigNumber.Create;
        try
          BN.SetDec(AnsiString(IntToStr(N)));
          AddBigNumberToWriter(Inner, BN, BcSeq, CN_BER_TAG_INTEGER, 0);
        finally
          BN.Free;
        end;
      end;
      AddExtensionWithInner(Writer, ExtSeq, @OID_EXT_BASICCONSTRAINTS[0], SizeOf
        (OID_EXT_BASICCONSTRAINTS),
        Criticals.BasicConstraints, Inner);
    finally
      Inner.Free;
    end;
  end;

  if (StandardExt <> nil) and (StandardExt.ExtendedKeyUsage <> []) then
  begin
    Inner := TCnBerWriter.Create;
    try
      EkuSeq := Inner.AddContainerNode(CN_BER_TAG_SEQUENCE, nil);
      for EKU := Low(TCnExtendedKeyUsage) to High(TCnExtendedKeyUsage) do
      begin
        if EKU in StandardExt.ExtendedKeyUsage then
        begin
          case EKU of
            ekuServerAuth:
              Inner.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @OID_EXT_EXT_KEYUSAGE_SERVERAUTH
                [0],
                SizeOf(OID_EXT_EXT_KEYUSAGE_SERVERAUTH), EkuSeq);
            ekuClientAuth:
              Inner.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @OID_EXT_EXT_KEYUSAGE_CLIENTAUTH
                [0],
                SizeOf(OID_EXT_EXT_KEYUSAGE_CLIENTAUTH), EkuSeq);
            ekuCodeSigning:
              Inner.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @OID_EXT_EXT_KEYUSAGE_CODESIGNING
                [0],
                SizeOf(OID_EXT_EXT_KEYUSAGE_CODESIGNING), EkuSeq);
            ekuEmailProtection:
              Inner.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @OID_EXT_EXT_KEYUSAGE_EMAILPROTECTION
                [0],
                SizeOf(OID_EXT_EXT_KEYUSAGE_EMAILPROTECTION), EkuSeq);
            ekuTimeStamping:
              Inner.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @OID_EXT_EXT_KEYUSAGE_TIMESTAMPING
                [0],
                SizeOf(OID_EXT_EXT_KEYUSAGE_TIMESTAMPING), EkuSeq);
            ekuOCSPSigning:
              Inner.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @OID_EXT_EXT_KEYUSAGE_OCSPSIGNING
                [0],
                SizeOf(OID_EXT_EXT_KEYUSAGE_OCSPSIGNING), EkuSeq);
          end;
        end;
      end;
      AddExtensionWithInner(Writer, ExtSeq, @OID_EXT_EXTKEYUSAGE[0], SizeOf(OID_EXT_EXTKEYUSAGE),
        Criticals.ExtendedKeyUsage, Inner);
    finally
      Inner.Free;
    end;
  end;

  if (StandardExt <> nil) and (Length(StandardExt.AuthorityKeyIdentifier) > 0) then
  begin
    Inner := TCnBerWriter.Create;
    try
      AkiSeq := Inner.AddContainerNode(CN_BER_TAG_SEQUENCE, nil);
      A := StandardExt.AuthorityKeyIdentifier;
      // RFC 5280 §4.2.1.1 要求 `SEQ{[0] KeyIdentifier}
      Inner.AddBasicNode($80, @A[1], Length(A), AkiSeq);
      AddExtensionWithInner(Writer, ExtSeq, @OID_EXT_AUTHORITYKEYIDENTIFIER[0],
        SizeOf(OID_EXT_AUTHORITYKEYIDENTIFIER),
        Criticals.AuthorityKeyIdentifier, Inner);
    finally
      Inner.Free;
    end;
  end;

  if PrivateInternetExt <> nil then
  begin
    Inner := TCnBerWriter.Create;
    try
      AiaSeq := Inner.AddContainerNode(CN_BER_TAG_SEQUENCE, nil);
      if PrivateInternetExt.AuthorityInformationAccessOcsp <> '' then
      begin
        OcspA := AnsiString(PrivateInternetExt.AuthorityInformationAccessOcsp);
        Ad := Inner.AddContainerNode(CN_BER_TAG_SEQUENCE, AiaSeq);
        Inner.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @OID_EXT_EXT_AUTHORITYINFOACCESS_OCSP
          [0],
          SizeOf(OID_EXT_EXT_AUTHORITYINFOACCESS_OCSP), Ad);
        Inner.AddBasicNode($86, @OcspA[1], Length(OcspA), Ad);
      end;
      if PrivateInternetExt.AuthorityInformationAccessCaIssuers <> '' then
      begin
        UriA := AnsiString(PrivateInternetExt.AuthorityInformationAccessCaIssuers);
        Ad2 := Inner.AddContainerNode(CN_BER_TAG_SEQUENCE, AiaSeq);
        Inner.AddBasicNode(CN_BER_TAG_OBJECT_IDENTIFIER, @OID_EXT_EXT_AUTHORITYINFOACCESS_CAISSUERS
          [0],
          SizeOf(OID_EXT_EXT_AUTHORITYINFOACCESS_CAISSUERS), Ad2);
        Inner.AddBasicNode($86, @UriA[1], Length(UriA), Ad2);
      end;
      AddExtensionWithInner(Writer, ExtSeq, @OID_EXT_AUTHORITYINFOACCESS[0],
        SizeOf(OID_EXT_AUTHORITYINFOACCESS),
        Criticals.AuthorityInformationAccess, Inner);
    finally
      Inner.Free;
    end;
  end;

  if (StandardExt <> nil) and (StandardExt.CRLDistributionPoints <> nil) and
    (StandardExt.CRLDistributionPoints.Count > 0) then
  begin
    Inner := TCnBerWriter.Create;
    try
      DpSeq := Inner.AddContainerNode(CN_BER_TAG_SEQUENCE, nil);
      for I := 0 to StandardExt.CRLDistributionPoints.Count - 1 do
      begin
        S := StandardExt.CRLDistributionPoints[I];
        Dp := Inner.AddContainerNode(CN_BER_TAG_SEQUENCE, DpSeq);
        FullNameCtx := Inner.AddContainerNode(0, Dp);
        FullNameCtx.BerTypeMask := $80;
        GnSeq := Inner.AddContainerNode(CN_BER_TAG_SEQUENCE, FullNameCtx);
        A := AnsiString(S);
        Inner.AddBasicNode($86, @A[1], Length(A), GnSeq);
      end;
      AddExtensionWithInner(Writer, ExtSeq, @OID_EXT_CRLDISTRIBUTIONPOINTS[0],
        SizeOf(OID_EXT_CRLDISTRIBUTIONPOINTS),
        Criticals.CRLDistributionPoints, Inner);
    finally
      Inner.Free;
    end;
  end;
end;

function CnCANewSelfSignedCertificate2(PrivateKey: TCnRSAPrivateKey; PublicKey:
  TCnRSAPublicKey; const OutCRTFile: string; const CountryName: string; const
  StateOrProvinceName: string; const LocalityName: string; const
  OrganizationName: string; const OrganizationalUnitName: string; const
  CommonName: string; const EmailAddress: string; const IntSerialNum: string;
  NotBefore, NotAfter: TDateTime; StandardExt: TCnCertificateStandardExtensions;
  PrivateInternetExt: TCnCertificatePrivateInternetExtensions; CASignType:
  TCnCASignType): Boolean;
var
  Stream: TMemoryStream;
begin
  Result := False;
  if NotAfter <= NotBefore then
    Exit;

  if (PrivateKey = nil) or (PublicKey = nil) or (OutCRTFile = '') then
    Exit;

  if (Length(CountryName) <> 2) or (StateOrProvinceName = '') or (LocalityName = '')
    or (OrganizationName = '') or (OrganizationalUnitName = '') or (CommonName = '')
    or (EmailAddress = '') or (IntSerialNum = '') then
    Exit;

  Stream := TMemoryStream.Create;
  try
    Result := CnCANewSelfSignedCertificate2Stream(PrivateKey, PublicKey, Stream,
      CountryName, StateOrProvinceName, LocalityName, OrganizationName,
      OrganizationalUnitName, CommonName, EmailAddress, IntSerialNum, NotBefore,
      NotAfter, StandardExt, PrivateInternetExt, CASignType);

    if Result then
      Result := SaveMemoryToPemFile(OutCRTFile, PEM_CERTIFICATE_HEAD,
        PEM_CERTIFICATE_TAIL, Stream);
  finally
    Stream.Free;
  end;
end;

function AddSerialNumberToWriter(Writer: TCnBerWriter; const IntSerialNum: string;
  Parent: TCnBerWriteNode): Boolean;
{* 将一个十进制字符串序列号写入 Ber 整型节点。序列号必须为大于 0 的十进制整数，
   最高字节不小于 $80 时按 DER 规则补前导 0 字节，避免被解析为负数
   （RFC 5280 的 4.1.2.2 要求证书序列号为正整数）。
   参数：
     Writer: TCnBerWriter                 - BER 写入的工具类实例
     IntSerialNum: string                 - 序列号十进制字符串，必须大于 0
     Parent: TCnBerWriteNode              - 待新增的节点的父节点

   返回值：Boolean                       - 序列号合法且写入成功返回 True
}
var
  SerialNum: TCnBigNumber;
begin
  Result := False;
  if (Writer = nil) or (Parent = nil) then
    Exit;

  SerialNum := nil;
  try
    SerialNum := TCnBigNumber.Create;
    if not SerialNum.SetDec(AnsiString(IntSerialNum)) then
      Exit;
    if SerialNum.IsNegative or SerialNum.IsZero then
      Exit;

    Result := AddBigNumberToWriter(Writer, SerialNum, Parent,
      CN_BER_TAG_INTEGER, 0) <> nil;
  finally
    SerialNum.Free;
  end;
end;

function CnCANewSelfSignedCertificate2Stream(PrivateKey: TCnRSAPrivateKey; PublicKey:
  TCnRSAPublicKey; OutCRTStream: TStream; const CountryName: string; const
  StateOrProvinceName: string; const LocalityName: string; const
  OrganizationName: string; const OrganizationalUnitName: string; const
  CommonName: string; const EmailAddress: string; const IntSerialNum: string;
  NotBefore: TDateTime; NotAfter: TDateTime; StandardExt:
  TCnCertificateStandardExtensions; PrivateInternetExt:
  TCnCertificatePrivateInternetExtensions; CASignType: TCnCASignType): Boolean;
var
  Writer: TCnBerWriter;
  Root, BasicNode, SubjectNode: TCnBerWriteNode;
  ValidNode, PubNode, IssuerNode, Node: TCnBerWriteNode;
  UTCTime: TCnUTCTime;
  VerNode: TCnBerWriteNode;
  B: Byte;
  Crit: TCnCertificateExtensionCriticals;
begin
  Result := False;
  if NotAfter <= NotBefore then
    Exit;

  if (PrivateKey = nil) or (PublicKey = nil) or (OutCRTStream = nil) then
    Exit;

  if (Length(CountryName) <> 2) or (StateOrProvinceName = '') or (LocalityName = '')
    or (OrganizationName = '') or (OrganizationalUnitName = '') or (CommonName = '')
    or (EmailAddress = '') or (IntSerialNum = '') then
    Exit;

  Writer := nil;
  UTCTime := nil;

  try
    Writer := TCnBerWriter.Create;
    Root := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE);
    BasicNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, Root);

    VerNode := Writer.AddContainerNode(0, BasicNode);
    VerNode.BerTypeMask := $80;
    B := 2;
    Writer.AddBasicNode(CN_BER_TAG_INTEGER, @B, 1, VerNode);
    if not AddSerialNumberToWriter(Writer, IntSerialNum, BasicNode) then
      Exit;

    Node := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    AddCASignTypeOIDNodeToWriter(Writer, CASignType, Node);
    Writer.AddNullNode(Node);

    IssuerNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    ValidNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    SubjectNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    PubNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);

    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_COUNTRYNAME[0], SizeOf(OID_DN_COUNTRYNAME),
      CountryName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_STATEORPROVINCENAME[0],
      SizeOf(OID_DN_STATEORPROVINCENAME), StateOrProvinceName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_LOCALITYNAME[0], SizeOf(OID_DN_LOCALITYNAME),
      LocalityName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_ORGANIZATIONNAME[0],
      SizeOf(OID_DN_ORGANIZATIONNAME), OrganizationName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_ORGANIZATIONALUNITNAME[0],
      SizeOf(OID_DN_ORGANIZATIONALUNITNAME), OrganizationalUnitName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_COMMONNAME[0], SizeOf(OID_DN_COMMONNAME),
      CommonName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_EMAILADDRESS[0], SizeOf(OID_DN_EMAILADDRESS),
      EmailAddress, CN_BER_TAG_IA5STRING);

    UTCTime := TCnUTCTime.Create;
    UTCTime.SetDateTime(NotBefore);
    AddTimeNodeToWriter(Writer, ValidNode, UTCTime);
    UTCTime.SetDateTime(NotAfter);
    AddTimeNodeToWriter(Writer, ValidNode, UTCTime);

    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_COUNTRYNAME[0], SizeOf(OID_DN_COUNTRYNAME),
      CountryName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_STATEORPROVINCENAME[0],
      SizeOf(OID_DN_STATEORPROVINCENAME), StateOrProvinceName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_LOCALITYNAME[0], SizeOf(OID_DN_LOCALITYNAME),
      LocalityName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_ORGANIZATIONNAME[0],
      SizeOf(OID_DN_ORGANIZATIONNAME), OrganizationName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_ORGANIZATIONALUNITNAME[0],
      SizeOf(OID_DN_ORGANIZATIONALUNITNAME), OrganizationalUnitName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_COMMONNAME[0], SizeOf(OID_DN_COMMONNAME),
      CommonName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_EMAILADDRESS[0], SizeOf(OID_DN_EMAILADDRESS),
      EmailAddress, CN_BER_TAG_IA5STRING);

    WriteRSAPublicKeyToNode(Writer, PubNode, PublicKey);

    Crit.KeyUsage := True;
    if (StandardExt <> nil) and StandardExt.BasicConstraintsCA then
      Crit.BasicConstraints := True
    else
      Crit.BasicConstraints := False;
    Crit.SubjectAltName := False;
    Crit.ExtendedKeyUsage := False;
    Crit.CRLDistributionPoints := False;
    Crit.AuthorityKeyIdentifier := False;
    Crit.AuthorityInformationAccess := False;
    AddExtensionsToTBSCertificate(Writer, BasicNode, StandardExt,
      PrivateInternetExt, Crit);

    if not GenerateRSASignatureNode(Writer, Root, BasicNode, PrivateKey, CASignType) then
      Exit;

    Writer.SaveToStream(OutCRTStream);
    Result := True;
  finally
    Writer.Free;
    UTCTime.Free;
  end;
end;

function CnCANewSelfSignedCertificate2(PrivateKey: TCnEccPrivateKey; PublicKey:
  TCnEccPublicKey; CurveType: TCnEccCurveType; const OutCRTFile: string; const
  CountryName: string; const StateOrProvinceName: string; const LocalityName:
  string; const OrganizationName: string; const OrganizationalUnitName: string;
  const CommonName: string; const EmailAddress: string; const IntSerialNum:
  string; NotBefore, NotAfter: TDateTime; StandardExt:
  TCnCertificateStandardExtensions; PrivateInternetExt:
  TCnCertificatePrivateInternetExtensions; CASignType: TCnCASignType; const UserID: AnsiString): Boolean;
var
  Stream: TMemoryStream;
begin
  Result := False;
  if NotAfter <= NotBefore then
    Exit;
  if CurveType = ctCustomized then
    Exit;

  if (PrivateKey = nil) or (PublicKey = nil) or (OutCRTFile = '') then
    Exit;

  if (Length(CountryName) <> 2) or (StateOrProvinceName = '') or (LocalityName = '')
    or (OrganizationName = '') or (OrganizationalUnitName = '') or (CommonName = '')
    or (EmailAddress = '') or (IntSerialNum = '') then
    Exit;

  Stream := TMemoryStream.Create;
  try
    Result := CnCANewSelfSignedCertificate2Stream(PrivateKey, PublicKey, CurveType, Stream,
      CountryName, StateOrProvinceName, LocalityName, OrganizationName,
      OrganizationalUnitName, CommonName, EmailAddress, IntSerialNum,
      NotBefore, NotAfter, StandardExt, PrivateInternetExt, CASignType, UserID);

    if Result then
      Result := SaveMemoryToPemFile(OutCRTFile, PEM_CERTIFICATE_HEAD,
        PEM_CERTIFICATE_TAIL, Stream);
  finally
    Stream.Free;
  end;
end;

function CnCANewSelfSignedCertificate2Stream(PrivateKey: TCnEccPrivateKey; PublicKey:
  TCnEccPublicKey; CurveType: TCnEccCurveType; OutCRTStream: TStream; const
  CountryName: string; const StateOrProvinceName: string; const LocalityName:
  string; const OrganizationName: string; const OrganizationalUnitName: string;
  const CommonName: string; const EmailAddress: string; const IntSerialNum:
  string; NotBefore: TDateTime; NotAfter: TDateTime; StandardExt:
  TCnCertificateStandardExtensions; PrivateInternetExt:
  TCnCertificatePrivateInternetExtensions; CASignType: TCnCASignType; const UserID: AnsiString): Boolean;
var
  Writer: TCnBerWriter;
  Root, BasicNode, SubjectNode: TCnBerWriteNode;
  ValidNode, PubNode, IssuerNode, Node: TCnBerWriteNode;
  UTCTime: TCnUTCTime;
  VerNode: TCnBerWriteNode;
  B: Byte;
  Crit: TCnCertificateExtensionCriticals;
begin
  Result := False;
  if NotAfter <= NotBefore then
    Exit;
  if CurveType = ctCustomized then
    Exit;

  if (PrivateKey = nil) or (PublicKey = nil) or (OutCRTStream = nil) then
    Exit;

  if (Length(CountryName) <> 2) or (StateOrProvinceName = '') or (LocalityName = '')
    or (OrganizationName = '') or (OrganizationalUnitName = '') or (CommonName = '')
    or (EmailAddress = '') or (IntSerialNum = '') then
    Exit;

  Writer := nil;
  UTCTime := nil;

  try
    Writer := TCnBerWriter.Create;
    Root := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE);
    BasicNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, Root);

    VerNode := Writer.AddContainerNode(0, BasicNode);
    VerNode.BerTypeMask := $80;
    B := 2;
    Writer.AddBasicNode(CN_BER_TAG_INTEGER, @B, 1, VerNode);
    if not AddSerialNumberToWriter(Writer, IntSerialNum, BasicNode) then
      Exit;

    Node := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    AddCASignTypeOIDNodeToWriter(Writer, CASignType, Node);
    Writer.AddNullNode(Node);

    IssuerNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    ValidNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    SubjectNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    PubNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);

    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_COUNTRYNAME[0], SizeOf(OID_DN_COUNTRYNAME),
      CountryName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_STATEORPROVINCENAME[0],
      SizeOf(OID_DN_STATEORPROVINCENAME), StateOrProvinceName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_LOCALITYNAME[0], SizeOf(OID_DN_LOCALITYNAME),
      LocalityName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_ORGANIZATIONNAME[0],
      SizeOf(OID_DN_ORGANIZATIONNAME), OrganizationName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_ORGANIZATIONALUNITNAME[0],
      SizeOf(OID_DN_ORGANIZATIONALUNITNAME), OrganizationalUnitName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_COMMONNAME[0], SizeOf(OID_DN_COMMONNAME),
      CommonName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_EMAILADDRESS[0], SizeOf(OID_DN_EMAILADDRESS),
      EmailAddress, CN_BER_TAG_IA5STRING);

    UTCTime := TCnUTCTime.Create;
    UTCTime.SetDateTime(NotBefore);
    AddTimeNodeToWriter(Writer, ValidNode, UTCTime);
    UTCTime.SetDateTime(NotAfter);
    AddTimeNodeToWriter(Writer, ValidNode, UTCTime);

    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_COUNTRYNAME[0], SizeOf(OID_DN_COUNTRYNAME),
      CountryName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_STATEORPROVINCENAME[0],
      SizeOf(OID_DN_STATEORPROVINCENAME), StateOrProvinceName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_LOCALITYNAME[0], SizeOf(OID_DN_LOCALITYNAME),
      LocalityName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_ORGANIZATIONNAME[0],
      SizeOf(OID_DN_ORGANIZATIONNAME), OrganizationName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_ORGANIZATIONALUNITNAME[0],
      SizeOf(OID_DN_ORGANIZATIONALUNITNAME), OrganizationalUnitName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_COMMONNAME[0], SizeOf(OID_DN_COMMONNAME),
      CommonName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_EMAILADDRESS[0], SizeOf(OID_DN_EMAILADDRESS),
      EmailAddress, CN_BER_TAG_IA5STRING);

    if not WriteEccPublicKeyToNode(Writer, PubNode, PublicKey, CurveType) then
      Exit;

    Crit.KeyUsage := True;
    if (StandardExt <> nil) and StandardExt.BasicConstraintsCA then
      Crit.BasicConstraints := True
    else
      Crit.BasicConstraints := False;
    Crit.SubjectAltName := False;
    Crit.ExtendedKeyUsage := False;
    Crit.CRLDistributionPoints := False;
    Crit.AuthorityKeyIdentifier := False;
    Crit.AuthorityInformationAccess := False;
    AddExtensionsToTBSCertificate(Writer, BasicNode, StandardExt,
      PrivateInternetExt, Crit);

    if not GenerateEccSignatureNode(Writer, Root, BasicNode, PrivateKey,
      CurveType, CASignType, UserID) then
      Exit;

    Writer.SaveToStream(OutCRTStream);
    Result := True;
  finally
    Writer.Free;
    UTCTime.Free;
  end;
end;

// 用上级证书 Subject 的原始 DER 直接生成 Issuer，保证逐字节一致。
// 若上级证书对象没有保存原始 DER（例如手工构造），则回退到按字段重建。
function AddIssuerFromSubjectDer(Writer: TCnBerWriter; BasicNode: TCnBerWriteNode;
  const SubjectDer: TBytes; var IssuerNode: TCnBerWriteNode): Boolean;
begin
  if (Length(SubjectDer) > 4) and (SubjectDer[0] = $30) then // DER SEQUENCE 原始标签
  begin
    Writer.AddRawNode($30, PByte(@SubjectDer[1]),
      Length(SubjectDer) - 1, BasicNode);
    IssuerNode := nil;
    Result := True;
  end
  else
  begin
    IssuerNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    Result := False;
  end;
end;


function CnCASignCertificate2(PrivateKey: TCnRSAPrivateKey; const CRTFile:
  string; const CSRFile: string; const OutCRTFile: string; const IntSerialNum:
  string; NotBefore, NotAfter: TDateTime; StandardExt:
  TCnCertificateStandardExtensions; PrivateInternetExt:
  TCnCertificatePrivateInternetExtensions; CASignType: TCnCASignType): Boolean;
var
  CRTStream, CSRStream, OutCRTStream: TMemoryStream;
begin
  Result := False;
  if (OutCRTFile = '') or not FileExists(CRTFile) or not FileExists(CSRFile) then
    Exit;

  CRTStream := TMemoryStream.Create;
  CSRStream := TMemoryStream.Create;
  OutCRTStream := TMemoryStream.Create;
  try
    try
      CRTStream.LoadFromFile(CRTFile);
      CSRStream.LoadFromFile(CSRFile);
    except
      Exit;
    end;

    if not CnCASignCertificate2Stream(PrivateKey, CRTStream, CSRStream,
      OutCRTStream, IntSerialNum, NotBefore, NotAfter, StandardExt,
      PrivateInternetExt, CASignType) then
      Exit;

    OutCRTStream.Position := 0;
    try
      OutCRTStream.SaveToFile(OutCRTFile);
    except
      Exit;
    end;

    Result := True;
  finally
    OutCRTStream.Free;
    CSRStream.Free;
    CRTStream.Free;
  end;
end;

function CnCASignCertificate2Stream(PrivateKey: TCnRSAPrivateKey; CRTStream:
  TStream; CSRStream: TStream; OutCRTStream: TStream; const IntSerialNum: string;
  NotBefore, NotAfter: TDateTime; StandardExt:
  TCnCertificateStandardExtensions; PrivateInternetExt:
  TCnCertificatePrivateInternetExtensions; CASignType: TCnCASignType): Boolean;
var
  Writer: TCnBerWriter;
  Root, BasicNode, SubjectNode: TCnBerWriteNode;
  ValidNode, PubNode, IssuerNode, Node: TCnBerWriteNode;
  UTCTime: TCnUTCTime;
  Stream: TMemoryStream;
  VerNode: TCnBerWriteNode;
  B: Byte;
  CSR: TCnCertificateRequest;
  CRT: TCnCertificate;
  Crit: TCnCertificateExtensionCriticals;
begin
  Result := False;
  if (PrivateKey = nil) or (CRTStream = nil) or (CSRStream = nil) or
    (OutCRTStream = nil) then
    Exit;

  if not (CASignType in RSA_CA_TYPES) then
    Exit;

  if NotAfter <= NotBefore then
    Exit;

  CSR := nil;
  CRT := nil;
  Writer := nil;
  UTCTime := nil;
  Stream := nil;

  try
    CSR := TCnCertificateRequest.Create;
    CSRStream.Position := 0;
    if not CnCAVerifyCertificateSignRequestStream(CSRStream) then
      Exit;
    CSRStream.Position := 0;
    if not CnCALoadCertificateSignRequestFromStream(CSRStream, CSR) then
      Exit;

    CRT := TCnCertificate.Create;
    CRTStream.Position := 0;
    if not CnCALoadCertificateFromStream(CRTStream, CRT) then
      Exit;

    if not InternalCertificateCanSign(CRT) then
      Exit;

    Writer := TCnBerWriter.Create;
    Root := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE);
    BasicNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, Root);

    // 显式写版本号
    VerNode := Writer.AddContainerNode(0, BasicNode);
    VerNode.BerTypeMask := $80;
    B := 2;
    Writer.AddBasicNode(CN_BER_TAG_INTEGER, @B, 1, VerNode);

    if not AddSerialNumberToWriter(Writer, IntSerialNum, BasicNode) then
      Exit;

    Node := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    AddCASignTypeOIDNodeToWriter(Writer, CASignType, Node);
    Writer.AddNullNode(Node);

    AddIssuerFromSubjectDer(Writer, BasicNode, CRT.BasicCertificate.SubjectDer, IssuerNode);
    ValidNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    SubjectNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    PubNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);

    if IssuerNode <> nil then
    begin
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_COUNTRYNAME[0],
        SizeOf(OID_DN_COUNTRYNAME), CRT.BasicCertificate.Subject.CountryName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_STATEORPROVINCENAME[0],
        SizeOf(OID_DN_STATEORPROVINCENAME), CRT.BasicCertificate.Subject.StateOrProvinceName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_LOCALITYNAME[0],
        SizeOf(OID_DN_LOCALITYNAME), CRT.BasicCertificate.Subject.LocalityName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_ORGANIZATIONNAME[0],
        SizeOf(OID_DN_ORGANIZATIONNAME), CRT.BasicCertificate.Subject.OrganizationName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_ORGANIZATIONALUNITNAME[0],
        SizeOf(OID_DN_ORGANIZATIONALUNITNAME), CRT.BasicCertificate.Subject.OrganizationalUnitName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_COMMONNAME[0],
        SizeOf(OID_DN_COMMONNAME), CRT.BasicCertificate.Subject.CommonName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_EMAILADDRESS[0],
        SizeOf(OID_DN_EMAILADDRESS), CRT.BasicCertificate.Subject.EmailAddress, CN_BER_TAG_IA5STRING);
    end;

    UTCTime := TCnUTCTime.Create;
    UTCTime.SetDateTime(NotBefore);
    AddTimeNodeToWriter(Writer, ValidNode, UTCTime);
    UTCTime.SetDateTime(NotAfter);
    AddTimeNodeToWriter(Writer, ValidNode, UTCTime);

    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_COUNTRYNAME[0],
      SizeOf(OID_DN_COUNTRYNAME), CSR.CertificateRequestInfo.CountryName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_STATEORPROVINCENAME[0],
      SizeOf(OID_DN_STATEORPROVINCENAME), CSR.CertificateRequestInfo.StateOrProvinceName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_LOCALITYNAME[0],
      SizeOf(OID_DN_LOCALITYNAME), CSR.CertificateRequestInfo.LocalityName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_ORGANIZATIONNAME[0],
      SizeOf(OID_DN_ORGANIZATIONNAME), CSR.CertificateRequestInfo.OrganizationName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_ORGANIZATIONALUNITNAME[0],
      SizeOf(OID_DN_ORGANIZATIONALUNITNAME), CSR.CertificateRequestInfo.OrganizationalUnitName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_COMMONNAME[0],
      SizeOf(OID_DN_COMMONNAME), CSR.CertificateRequestInfo.CommonName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_EMAILADDRESS[0],
      SizeOf(OID_DN_EMAILADDRESS), CSR.CertificateRequestInfo.EmailAddress, CN_BER_TAG_IA5STRING);

    if CSR.IsRSA then
      WriteRSAPublicKeyToNode(Writer, PubNode, CSR.RSAPublicKey)
    else
      WriteEccPublicKeyToNode(Writer, PubNode, CSR.EccPublicKey, CSR.EccCurveType);

    Crit.KeyUsage := True;
    if (StandardExt <> nil) and StandardExt.BasicConstraintsCA then
      Crit.BasicConstraints := True
    else
      Crit.BasicConstraints := False;
    Crit.SubjectAltName := False;
    Crit.ExtendedKeyUsage := False;
    Crit.CRLDistributionPoints := False;
    Crit.AuthorityKeyIdentifier := False;
    Crit.AuthorityInformationAccess := False;
    AddExtensionsToTBSCertificate(Writer, BasicNode, StandardExt,
      PrivateInternetExt, Crit);

    if not GenerateRSASignatureNode(Writer, Root, BasicNode, PrivateKey, CASignType) then
      Exit;

    Stream := TMemoryStream.Create;
    Writer.SaveToStream(Stream);
    Result := SaveMemoryToPemStream(OutCRTStream, PEM_CERTIFICATE_HEAD,
      PEM_CERTIFICATE_TAIL, Stream);
  finally
    Writer.Free;
    Stream.Free;
    UTCTime.Free;
    CSR.Free;
    CRT.Free;
  end;
end;

function CnCASignCertificate2(PrivateKey: TCnEccPrivateKey; CurveType:
  TCnEccCurveType; const CRTFile: string; const CSRFile: string; const
  OutCRTFile: string; const IntSerialNum: string; NotBefore, NotAfter: TDateTime;
  StandardExt: TCnCertificateStandardExtensions; PrivateInternetExt:
  TCnCertificatePrivateInternetExtensions; CASignType: TCnCASignType; const UserID: AnsiString): Boolean;
var
  CRTStream, CSRStream, OutCRTStream: TMemoryStream;
begin
  Result := False;
  if (OutCRTFile = '') or not FileExists(CRTFile) or not FileExists(CSRFile) then
    Exit;

  CRTStream := TMemoryStream.Create;
  CSRStream := TMemoryStream.Create;
  OutCRTStream := TMemoryStream.Create;
  try
    try
      CRTStream.LoadFromFile(CRTFile);
      CSRStream.LoadFromFile(CSRFile);
    except
      Exit;
    end;

    if not CnCASignCertificate2Stream(PrivateKey, CurveType, CRTStream,
      CSRStream, OutCRTStream, IntSerialNum, NotBefore, NotAfter, StandardExt,
      PrivateInternetExt, CASignType, UserID) then
      Exit;

    OutCRTStream.Position := 0;
    try
      OutCRTStream.SaveToFile(OutCRTFile);
    except
      Exit;
    end;

    Result := True;
  finally
    OutCRTStream.Free;
    CSRStream.Free;
    CRTStream.Free;
  end;
end;

function CnCASignCertificate2Stream(PrivateKey: TCnEccPrivateKey; CurveType:
  TCnEccCurveType; CRTStream: TStream; CSRStream: TStream; OutCRTStream: TStream;
  const IntSerialNum: string; NotBefore, NotAfter: TDateTime; StandardExt:
  TCnCertificateStandardExtensions; PrivateInternetExt:
  TCnCertificatePrivateInternetExtensions; CASignType: TCnCASignType; const UserID: AnsiString): Boolean;
var
  Writer: TCnBerWriter;
  Root, BasicNode, SubjectNode: TCnBerWriteNode;
  ValidNode, PubNode, IssuerNode, Node: TCnBerWriteNode;
  UTCTime: TCnUTCTime;
  Stream: TMemoryStream;
  CSR: TCnCertificateRequest;
  CRT: TCnCertificate;
  VerNode: TCnBerWriteNode;
  B: Byte;
  Crit: TCnCertificateExtensionCriticals;
begin
  Result := False;
  if (PrivateKey = nil) or (CRTStream = nil) or (CSRStream = nil) or
    (OutCRTStream = nil) then
    Exit;

  if not (CASignType in ECC_CA_TYPES) then
    Exit;

  if NotAfter <= NotBefore then
    Exit;

  CSR := nil;
  CRT := nil;
  Writer := nil;
  UTCTime := nil;
  Stream := nil;

  try
    CSR := TCnCertificateRequest.Create;
    CSRStream.Position := 0;
    if not CnCAVerifyCertificateSignRequestStream(CSRStream) then
      Exit;
    CSRStream.Position := 0;
    if not CnCALoadCertificateSignRequestFromStream(CSRStream, CSR) then
      Exit;

    CRT := TCnCertificate.Create;
    CRTStream.Position := 0;
    if not CnCALoadCertificateFromStream(CRTStream, CRT) then
      Exit;

    if not InternalCertificateCanSign(CRT) then
      Exit;

    Writer := TCnBerWriter.Create;
    Root := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE);
    BasicNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, Root);

    // 显式写版本号
    VerNode := Writer.AddContainerNode(0, BasicNode);
    VerNode.BerTypeMask := $80;
    B := 2;
    Writer.AddBasicNode(CN_BER_TAG_INTEGER, @B, 1, VerNode);

    if not AddSerialNumberToWriter(Writer, IntSerialNum, BasicNode) then
      Exit;

    Node := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    AddCASignTypeOIDNodeToWriter(Writer, CASignType, Node);
    Writer.AddNullNode(Node);

    AddIssuerFromSubjectDer(Writer, BasicNode, CRT.BasicCertificate.SubjectDer, IssuerNode);
    ValidNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    SubjectNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    PubNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);

    if IssuerNode <> nil then
    begin
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_COUNTRYNAME[0],
        SizeOf(OID_DN_COUNTRYNAME), CRT.BasicCertificate.Subject.CountryName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_STATEORPROVINCENAME[0],
        SizeOf(OID_DN_STATEORPROVINCENAME), CRT.BasicCertificate.Subject.StateOrProvinceName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_LOCALITYNAME[0],
        SizeOf(OID_DN_LOCALITYNAME), CRT.BasicCertificate.Subject.LocalityName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_ORGANIZATIONNAME[0],
        SizeOf(OID_DN_ORGANIZATIONNAME), CRT.BasicCertificate.Subject.OrganizationName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_ORGANIZATIONALUNITNAME[0],
        SizeOf(OID_DN_ORGANIZATIONALUNITNAME), CRT.BasicCertificate.Subject.OrganizationalUnitName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_COMMONNAME[0],
        SizeOf(OID_DN_COMMONNAME), CRT.BasicCertificate.Subject.CommonName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_EMAILADDRESS[0],
        SizeOf(OID_DN_EMAILADDRESS), CRT.BasicCertificate.Subject.EmailAddress, CN_BER_TAG_IA5STRING);
    end;

    UTCTime := TCnUTCTime.Create;
    UTCTime.SetDateTime(NotBefore);
    AddTimeNodeToWriter(Writer, ValidNode, UTCTime);
    UTCTime.SetDateTime(NotAfter);
    AddTimeNodeToWriter(Writer, ValidNode, UTCTime);

    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_COUNTRYNAME[0],
      SizeOf(OID_DN_COUNTRYNAME), CSR.CertificateRequestInfo.CountryName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_STATEORPROVINCENAME[0],
      SizeOf(OID_DN_STATEORPROVINCENAME), CSR.CertificateRequestInfo.StateOrProvinceName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_LOCALITYNAME[0],
      SizeOf(OID_DN_LOCALITYNAME), CSR.CertificateRequestInfo.LocalityName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_ORGANIZATIONNAME[0],
      SizeOf(OID_DN_ORGANIZATIONNAME), CSR.CertificateRequestInfo.OrganizationName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_ORGANIZATIONALUNITNAME[0],
      SizeOf(OID_DN_ORGANIZATIONALUNITNAME), CSR.CertificateRequestInfo.OrganizationalUnitName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_COMMONNAME[0],
      SizeOf(OID_DN_COMMONNAME), CSR.CertificateRequestInfo.CommonName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_EMAILADDRESS[0],
      SizeOf(OID_DN_EMAILADDRESS), CSR.CertificateRequestInfo.EmailAddress, CN_BER_TAG_IA5STRING);

    if CSR.IsRSA then
      WriteRSAPublicKeyToNode(Writer, PubNode, CSR.RSAPublicKey)
    else
      WriteEccPublicKeyToNode(Writer, PubNode, CSR.EccPublicKey, CSR.EccCurveType);

    Crit.KeyUsage := True;
    if (StandardExt <> nil) and StandardExt.BasicConstraintsCA then
      Crit.BasicConstraints := True
    else
      Crit.BasicConstraints := False;
    Crit.SubjectAltName := False;
    Crit.ExtendedKeyUsage := False;
    Crit.CRLDistributionPoints := False;
    Crit.AuthorityKeyIdentifier := False;
    Crit.AuthorityInformationAccess := False;
    AddExtensionsToTBSCertificate(Writer, BasicNode, StandardExt,
      PrivateInternetExt, Crit);

    if not GenerateEccSignatureNode(Writer, Root, BasicNode, PrivateKey,
      CurveType, CASignType, UserID) then
      Exit;

    Stream := TMemoryStream.Create;
    Writer.SaveToStream(Stream);
    Result := SaveMemoryToPemStream(OutCRTStream, PEM_CERTIFICATE_HEAD,
      PEM_CERTIFICATE_TAIL, Stream);
  finally
    Writer.Free;
    Stream.Free;
    UTCTime.Free;
    CSR.Free;
    CRT.Free;
  end;
end;

function CnCANewCertificateSignRequest(PrivateKey: TCnRSAPrivateKey; PublicKey:
  TCnRSAPublicKey; const OutCSRFile: string; const CountryName: string; const
  StateOrProvinceName: string; const LocalityName: string; const
  OrganizationName: string; const OrganizationalUnitName: string; const
  CommonName: string; const EmailAddress: string; CASignType: TCnCASignType): Boolean;
var
  Stream: TMemoryStream;
begin
  Result := False;
  if (PrivateKey = nil) or (PublicKey = nil) or (OutCSRFile = '') then
    Exit;

  if (Length(CountryName) <> 2) or (StateOrProvinceName = '') or (LocalityName = '')
    or (OrganizationName = '') or (OrganizationalUnitName = '') or (CommonName = '')
    or (EmailAddress = '') then
    Exit;

  Stream := TMemoryStream.Create;
  try
    Result := CnCANewCertificateSignRequestStream(PrivateKey, PublicKey, Stream,
      CountryName, StateOrProvinceName, LocalityName, OrganizationName, OrganizationalUnitName,
      CommonName, EmailAddress, CASignType);

    if Result then
      Result := SaveMemoryToPemFile(OutCSRFile, PEM_CERTIFICATE_REQUEST_HEAD,
        PEM_CERTIFICATE_REQUEST_TAIL, Stream);
  finally
    Stream.Free;
  end;
end;

function CnCANewCertificateSignRequestStream(PrivateKey: TCnRSAPrivateKey; PublicKey:
  TCnRSAPublicKey; OutCSRStream: TStream; const CountryName: string; const
  StateOrProvinceName: string; const LocalityName: string; const
  OrganizationName: string; const OrganizationalUnitName: string; const
  CommonName: string; const EmailAddress: string; CASignType: TCnCASignType): Boolean;
var
  B: Byte;
  Writer: TCnBerWriter;
  Root, DNRoot, InfoRoot, PubNode: TCnBerWriteNode;
begin
  Result := False;
  if (PrivateKey = nil) or (PublicKey = nil) or (OutCSRStream = nil) then
    Exit;

  if (Length(CountryName) <> 2) or (StateOrProvinceName = '') or (LocalityName = '')
    or (OrganizationName = '') or (OrganizationalUnitName = '') or (CommonName = '')
    or (EmailAddress = '') then
    Exit;

  B := 0;
  Writer := nil;

  try
    Writer := TCnBerWriter.Create;
    Root := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE);
    InfoRoot := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, Root);

    // 给 Info 写一排直属子节点
    Writer.AddBasicNode(CN_BER_TAG_INTEGER, @B, 1, InfoRoot);          // 版本
    DNRoot := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, InfoRoot);  // DN
    PubNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, InfoRoot); // 公钥
    Writer.AddRawNode($A0, @B, 1, InfoRoot);                           // 结束符

    // 写 DN 节点的内容
    WriteDNNameToNode(Writer, @OID_DN_COUNTRYNAME[0], SizeOf(OID_DN_COUNTRYNAME),
      CountryName, DNRoot);
    WriteDNNameToNode(Writer, @OID_DN_STATEORPROVINCENAME[0], SizeOf(OID_DN_STATEORPROVINCENAME),
      StateOrProvinceName, DNRoot);
    WriteDNNameToNode(Writer, @OID_DN_LOCALITYNAME[0], SizeOf(OID_DN_LOCALITYNAME),
      LocalityName, DNRoot);
    WriteDNNameToNode(Writer, @OID_DN_ORGANIZATIONNAME[0], SizeOf(OID_DN_ORGANIZATIONNAME),
      OrganizationName, DNRoot);
    WriteDNNameToNode(Writer, @OID_DN_ORGANIZATIONALUNITNAME[0], SizeOf(OID_DN_ORGANIZATIONALUNITNAME),
      OrganizationalUnitName, DNRoot);
    WriteDNNameToNode(Writer, @OID_DN_COMMONNAME[0], SizeOf(OID_DN_COMMONNAME),
      CommonName, DNRoot);
    WriteDNNameToNode(Writer, @OID_DN_EMAILADDRESS[0], SizeOf(OID_DN_EMAILADDRESS),
      EmailAddress, DNRoot, CN_BER_TAG_IA5STRING);

    // 写公钥节点的内容
    WriteRSAPublicKeyToNode(Writer, PubNode, PublicKey);

    // 计算 InfoRoot 块的数字摘要并签名
    if not GenerateRSASignatureNode(Writer, Root, InfoRoot, PrivateKey, CASignType) then
      Exit;

    // 保存
    Writer.SaveToStream(OutCSRStream);
    Result := True;
  finally
    Writer.Free;
  end;
end;

function CnCANewCertificateSignRequest(PrivateKey: TCnEccPrivateKey; PublicKey:
  TCnEccPublicKey; CurveType: TCnEccCurveType; const OutCSRFile: string; const
  CountryName: string; const StateOrProvinceName: string; const LocalityName:
  string; const OrganizationName: string; const OrganizationalUnitName: string;
  const CommonName: string; const EmailAddress: string; CASignType:
  TCnCASignType; const UserID: AnsiString): Boolean;
var
  Stream: TMemoryStream;
begin
  Result := False;
  if (PrivateKey = nil) or (PublicKey = nil) or (OutCSRFile = '') then
    Exit;

  if (Length(CountryName) <> 2) or (StateOrProvinceName = '') or (LocalityName = '')
    or (OrganizationName = '') or (OrganizationalUnitName = '') or (CommonName = '')
    or (EmailAddress = '') then
    Exit;

  Stream := TMemoryStream.Create;
  try
    Result := CnCANewCertificateSignRequestStream(PrivateKey, PublicKey, CurveType,
      Stream, CountryName, StateOrProvinceName, LocalityName, OrganizationName,
      OrganizationalUnitName, CommonName, EmailAddress, CASignType, UserID);

    if Result then
      Result := SaveMemoryToPemFile(OutCSRFile, PEM_CERTIFICATE_REQUEST_HEAD,
        PEM_CERTIFICATE_REQUEST_TAIL, Stream);
  finally
    Stream.Free;
  end;
end;

function CnCANewCertificateSignRequestStream(PrivateKey: TCnEccPrivateKey; PublicKey:
  TCnEccPublicKey; CurveType: TCnEccCurveType; OutCSRStream: TStream; const
  CountryName: string; const StateOrProvinceName: string; const LocalityName:
  string; const OrganizationName: string; const OrganizationalUnitName: string;
  const CommonName: string; const EmailAddress: string; CASignType: TCnCASignType; const UserID: AnsiString): Boolean;
var
  B: Byte;
  Writer: TCnBerWriter;
  Root, DNRoot, InfoRoot, PubNode: TCnBerWriteNode;
begin
  Result := False;
  if (PrivateKey = nil) or (PublicKey = nil) or (OutCSRStream = nil) then
    Exit;

  if (Length(CountryName) <> 2) or (StateOrProvinceName = '') or (LocalityName = '')
    or (OrganizationName = '') or (OrganizationalUnitName = '') or (CommonName = '')
    or (EmailAddress = '') then
    Exit;

  B := 0;
  Writer := nil;

  try
    Writer := TCnBerWriter.Create;
    Root := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE);
    InfoRoot := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, Root);

    // 给 Info 写一排直属子节点
    Writer.AddBasicNode(CN_BER_TAG_INTEGER, @B, 1, InfoRoot);          // 版本
    DNRoot := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, InfoRoot);  // DN
    PubNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, InfoRoot); // 公钥
    Writer.AddRawNode($A0, @B, 1, InfoRoot);                           // 结束符

    // 写 DN 节点的内容
    WriteDNNameToNode(Writer, @OID_DN_COUNTRYNAME[0], SizeOf(OID_DN_COUNTRYNAME),
      CountryName, DNRoot);
    WriteDNNameToNode(Writer, @OID_DN_STATEORPROVINCENAME[0], SizeOf(OID_DN_STATEORPROVINCENAME),
      StateOrProvinceName, DNRoot);
    WriteDNNameToNode(Writer, @OID_DN_LOCALITYNAME[0], SizeOf(OID_DN_LOCALITYNAME),
      LocalityName, DNRoot);
    WriteDNNameToNode(Writer, @OID_DN_ORGANIZATIONNAME[0], SizeOf(OID_DN_ORGANIZATIONNAME),
      OrganizationName, DNRoot);
    WriteDNNameToNode(Writer, @OID_DN_ORGANIZATIONALUNITNAME[0], SizeOf(OID_DN_ORGANIZATIONALUNITNAME),
      OrganizationalUnitName, DNRoot);
    WriteDNNameToNode(Writer, @OID_DN_COMMONNAME[0], SizeOf(OID_DN_COMMONNAME),
      CommonName, DNRoot);
    WriteDNNameToNode(Writer, @OID_DN_EMAILADDRESS[0], SizeOf(OID_DN_EMAILADDRESS),
      EmailAddress, DNRoot, CN_BER_TAG_IA5STRING);

    // 写公钥节点的内容
    if not WriteEccPublicKeyToNode(Writer, PubNode, PublicKey, CurveType) then
      Exit;

    // 计算 InfoRoot 块的数字摘要并签名
    if not GenerateEccSignatureNode(Writer, Root, InfoRoot, PrivateKey, CurveType, CASignType, UserID) then
      Exit;

    // 保存
    Writer.SaveToStream(OutCSRStream);
    Result := True;
  finally
    Writer.Free;
  end;
end;

procedure ExtractDNValuesToList(DNRoot: TCnBerReadNode; List: TStringList);
var
  I: Integer;
  Node, StrNode: TCnBerReadNode;
begin
  if (DNRoot = nil) or (List = nil) then
    Exit;

  List.Clear;

  // 循环解析 DN 们
  for I := 0 to DNRoot.Count - 1 do
  begin
    Node := DNRoot.Items[I]; // Set
    if (Node.BerTag = CN_BER_TAG_SET) and (Node.Count = 1) then
    begin
      Node := Node.Items[0]; // Sequence
      if (Node.BerTag = CN_BER_TAG_SEQUENCE) and (Node.Count = 2) then
      begin
        StrNode := Node.Items[1];
        Node := Node.Items[0];
        if Node.BerTag = CN_BER_TAG_OBJECT_IDENTIFIER then
        begin
          if CompareObjectIdentifier(Node, @OID_DN_COUNTRYNAME[0], SizeOf(OID_DN_COUNTRYNAME))
            then
            List.Values[SDN_COUNTRYNAME] := StrNode.AsString
          else if CompareObjectIdentifier(Node, @OID_DN_STATEORPROVINCENAME[0], SizeOf(OID_DN_STATEORPROVINCENAME)) then
            List.Values[SDN_STATEORPROVINCENAME] := StrNode.AsString
          else if CompareObjectIdentifier(Node, @OID_DN_LOCALITYNAME[0], SizeOf(OID_DN_LOCALITYNAME)) then
            List.Values[SDN_LOCALITYNAME] := StrNode.AsString
          else if CompareObjectIdentifier(Node, @OID_DN_ORGANIZATIONNAME[0], SizeOf(OID_DN_ORGANIZATIONNAME)) then
            List.Values[SDN_ORGANIZATIONNAME] := StrNode.AsString
          else if CompareObjectIdentifier(Node, @OID_DN_ORGANIZATIONALUNITNAME[0], SizeOf(OID_DN_ORGANIZATIONALUNITNAME)) then
            List.Values[SDN_ORGANIZATIONALUNITNAME] := StrNode.AsString
          else if CompareObjectIdentifier(Node, @OID_DN_COMMONNAME[0], SizeOf(OID_DN_COMMONNAME)) then
            List.Values[SDN_COMMONNAME] := StrNode.AsString
          else if CompareObjectIdentifier(Node, @OID_DN_EMAILADDRESS[0], SizeOf(OID_DN_EMAILADDRESS)) then
            List.Values[SDN_EMAILADDRESS] := StrNode.AsString  // Email is not PrintableString
        end;
      end;
    end;
  end;
end;

function ExtractCASignType(ObjectIdentifierNode: TCnBerReadNode;
  out CASignType: TCnCASignType): Boolean;
begin
  Result := True;
  if CompareObjectIdentifier(ObjectIdentifierNode, @OID_MD5_RSAENCRYPTION[0],
    SizeOf(OID_MD5_RSAENCRYPTION)) then
    CASignType := ctMd5RSA
  else if CompareObjectIdentifier(ObjectIdentifierNode, @OID_SHA1_RSAENCRYPTION[0],
    SizeOf(OID_SHA1_RSAENCRYPTION)) then
    CASignType := ctSha1RSA
  else if CompareObjectIdentifier(ObjectIdentifierNode, @OID_SHA256_RSAENCRYPTION[0],
    SizeOf(OID_SHA256_RSAENCRYPTION)) then
    CASignType := ctSha256RSA
  else if CompareObjectIdentifier(ObjectIdentifierNode, @OID_SHA1_ECDSA[0],
    SizeOf(OID_SHA1_ECDSA)) then
    CASignType := ctSha1Ecc
  else if CompareObjectIdentifier(ObjectIdentifierNode, @OID_SHA256_ECDSA[0],
    SizeOf(OID_SHA256_ECDSA)) then
    CASignType := ctSha256Ecc
  else if CompareObjectIdentifier(ObjectIdentifierNode, @OID_SM2_SM3ENCRYPTION[0],
    SizeOf(OID_SM2_SM3ENCRYPTION)) then
    CASignType := ctSM2withSM3
  else if CompareObjectIdentifier(ObjectIdentifierNode, @OID_SHA384_ECDSA[0],
    SizeOf(OID_SHA384_ECDSA)) then
    CASignType := ctSha384Ecc
  else if CompareObjectIdentifier(ObjectIdentifierNode, @OID_SHA512_ECDSA[0],
    SizeOf(OID_SHA512_ECDSA)) then
    CASignType := ctSha512Ecc
  else
    Result := False;
end;

// 从以下结构中解出 RSA 公钥
{
BIT STRING -- PubNode
  SEQUENCE
    INTEGER
    INTEGER 65537
}
function ExtractRSAPublicKey(PubNode: TCnBerReadNode; PublicKey: TCnRSAPublicKey):
  Boolean;
begin
  Result := False;
  if (PubNode.Count = 1) and (PubNode.Items[0].Count = 2) then
  begin
    PubNode := PubNode.Items[0]; // Sequence
    PublicKey.PubKeyProduct.SetBinary(PAnsiChar(
        PubNode.Items[0].BerDataAddress), PubNode.Items[0].BerDataLength);
    PublicKey.PubKeyExponent.SetBinary(PAnsiChar(
        PubNode.Items[1].BerDataAddress), PubNode.Items[1].BerDataLength);
    Result := True;
  end;
end;

// 证书层 RSA 验签公钥强度下限：只接受 e >= 65537 的奇数指数。
// e=3 等小指数配合宽松的 DigestInfo 解析，可被 Bleichenbacher 2006 / BERserk
// 类攻击在整数环上构造立方根伪造签名，因此加载与验签阶段一律拒绝。
function IsAcceptableRSAVerifyKey(PublicKey: TCnRSAPublicKey): Boolean;
begin
  Result := False;
  if (PublicKey = nil) or (PublicKey.PubKeyExponent = nil) then
    Exit;
  if PublicKey.PubKeyExponent.IsEven or PublicKey.PubKeyExponent.IsNegative then
    Exit;
  if BigNumberCompareInteger(PublicKey.PubKeyExponent, 65537) < 0 then
    Exit;
  Result := True;
end;

// RSA: 用已知公钥从类似于以下结构中拿出签名值解密并去除 PKCS1 对齐拿到摘要值
// ECC: 直接拿到签名值的原始树结构
// RSA 如果无公钥，则只取签名值，不解开。ECC 不管有没有都解不开
{
  SEQUENCE
    OBJECT IDENTIFIER 1.2.840.113549.1.1.5  sha1WithRSAEncryption(PKCS #1) 或 sha256WithECDSA
    NULL
  BIT STRING  如果是 RSA 则此节点是对齐加密后的杂凑值；如果是 ECC 则是一个 SEQ 子节点下面再两个 INTEGER
}
function ExtractSignaturesByPublicKey(IsRSA: Boolean; RSAPublicKey:
  TCnRSAPublicKey; EccPublicKey: TCnEccPublicKey; HashNode, SignNode:
  TCnBerReadNode; out CASignType: TCnCASignType; out RSADigestType:
  TCnRSASignDigestType; out SignValue, DigestValue: Pointer; out SignLength,
  DigestLength: Integer): Boolean;
var
  P: PByte;
  Reader: TCnBerReader;
  Node: TCnBerReadNode;
  OutBuf: TBytes;
  OutLen: Integer;
begin
  Result := False;

  // 签名值节点必须是 BIT STRING，且除对齐字节外至少要有一个签名字节，否则
  // 拒绝畸形证书。避免 BerDataLength - 1 得到负长度导致 GetMemory(负数) 抛异常
  // 逸出到调用方，也避免空签名导致的空指针写入。
  if (SignNode = nil) or (SignNode.BerTag <> CN_BER_TAG_BIT_STRING)
    or (SignNode.BerDataLength <= 1) then
    Exit;

  // 找到签名算法：外层 OID 必须可识别，否则整体拒绝。
  if (HashNode.Count < 1) or not ExtractCASignType(HashNode.Items[0], CASignType) then
      Exit;

  // 无公钥时不解密
  if IsRSA and (RSAPublicKey = nil) then
  begin
    Result := True;
    Exit;
  end;

  if not IsRSA then // ECC 签名是树
  begin
    if SignNode.Count <> 1 then
      Exit;
    if SignNode.Items[0].Count <> 2 then
      Exit;
  end;

  // 解析出原始签名内容，跳过 BIT String 的前导对齐 0
  SignLength := SignNode.BerDataLength - 1;

{$IFDEF COMPILER5}
  CnFreeMemory(SignValue);
  SignValue := CnGetMemory(SignLength);
{$ELSE}
  FreeMemory(SignValue);
  SignValue := GetMemory(SignLength);
{$ENDIF}

  P := PByte(SignNode.BerDataAddress);
  Inc(P);
  Move(P^, SignValue^, SignLength);

  if IsRSA then // RSA 签名能解开得到原始杂凑值，但 ECC 不行
  begin
    // 证书验签一律走 CnRSAVerifyStream 严格重建 EM；这里解出的
    // DigestValue 只保留给兼容字段，不得用于验签判定。
    // 拒绝 e < 65537：小指数配合宽松 DigestInfo 解析可伪造签名。
    if not IsAcceptableRSAVerifyKey(RSAPublicKey) then
      Exit;

    // 解开 RSA 签名并去除 PKCS1 补齐的内容得到 DER 编码的杂凑值与算法
    SetLength(OutBuf, RSAPublicKey.BitsCount div 8);
    Reader := nil;

    try
      if CnRSADecryptData(SignValue, SignLength, @OutBuf[0], OutLen, RSAPublicKey) then
      begin
        Reader := TCnBerReader.Create(@OutBuf[0], OutLen);
        try
          Reader.ParseToTree;
        except
          on E: ECnBerException do
            Exit;
        end;

        if Reader.TotalCount < 5 then
          Exit;

        Node := Reader.Items[2];
        RSADigestType := GetDigestSignTypeFromBerOID(Node.BerDataAddress,
          Node.BerDataLength);
        if RSADigestType = rsdtNone then
          Exit;

        // 获取 Ber 解出的杂凑值
        Node := Reader.Items[4];
        DigestLength := Node.BerDataLength;

{$IFDEF COMPILER5}
        CnFreeMemory(DigestValue);
        DigestValue := CnGetMemory(DigestLength);
{$ELSE}
        FreeMemory(DigestValue);
        DigestValue := GetMemory(DigestLength);
{$ENDIF}
        Move(Node.BerDataAddress^, DigestValue^, DigestLength);

        Result := True;
      end;
    finally
      SetLength(OutBuf, 0);
      Reader.Free;
    end;
  end
  else
    Result := True;
end;

function ExtractExtensions(Root: TCnBerReadNode; StandardExt:
  TCnCertificateStandardExtensions; PrivateInternetExt:
  TCnCertificatePrivateInternetExtensions): Boolean;
var
  I, J, K: Integer;
  ExtNode, OidNode, ValueNode: TCnBerReadNode;
  Buf: TBytes;
  KU: TCnCerKeyUsages;
  IsCritical: Boolean;
begin
  Result := False;
  if (Root = nil) or (Root.Count < 1) then
    Exit;

  for I := 0 to Root.Count - 1 do
  begin
    ExtNode := Root.Items[I];
    if ExtNode.Count > 0 then
    begin
      OidNode := ExtNode.Items[0];
      ValueNode := nil;
      IsCritical := False;
      if ExtNode.Count > 1 then
      begin
        if (ExtNode.Items[1].BerTag = CN_BER_TAG_BOOLEAN) and (ExtNode.Count > 2) then
        begin
          IsCritical := ExtNode.Items[1].AsBoolean;
          ValueNode := ExtNode.Items[2];
        end
        else
          ValueNode := ExtNode.Items[1];
      end;

      if ValueNode = nil then
        Continue;
      if (ValueNode.BerTag <> CN_BER_TAG_OCTET_STRING) or (ValueNode.Count <> 1) then
        Continue;

      ValueNode := ValueNode.Items[0]; // 指向 OctetString 的子节点，Value 所在
      if CompareObjectIdentifier(OidNode, @OID_EXT_SUBJECTKEYIDENTIFIER,
        SizeOf(OID_EXT_SUBJECTKEYIDENTIFIER)) then
      begin
        StandardExt.SubjectKeyIdentifier := ValueNode.AsAnsiString;
      end
      else if CompareObjectIdentifier(OidNode, @OID_EXT_KEYUSAGE, SizeOf(OID_EXT_KEYUSAGE)) then
      begin
        StandardExt.FKeyUsagePresent := True;
        if ValueNode.BerTag = CN_BER_TAG_BIT_STRING then
        begin
          SetLength(Buf, ValueNode.BerDataLength);
          if Length(Buf) >= 2 then
          begin
            ValueNode.CopyDataTo(@Buf[0]);
            // Buf[0] 为末字节未使用位数，Buf[1] 才是 Key Usage 的位数据；
            // BIT STRING 按 RFC 5280 从高位到低位表示 bit 0..7，需映射到集合位序
            KU := [];
            for K := 0 to 7 do
              if (Buf[1] and ($80 shr K)) <> 0 then
                KU := KU + [TCnCerKeyUsage(K)];
            StandardExt.KeyUsage := KU;
          end;
        end;
      end
      else if CompareObjectIdentifier(OidNode, @OID_EXT_SUBJECTALTNAME, SizeOf(OID_EXT_SUBJECTALTNAME)) then
      begin
        StandardExt.SubjectAltName.Clear;
        for J := 0 to ValueNode.Count - 1 do
          StandardExt.SubjectAltName.Add(ValueNode[J].AsRawString);
      end
      else if CompareObjectIdentifier(OidNode, @OID_EXT_ISSUERTALTNAME, SizeOf(OID_EXT_ISSUERTALTNAME)) then
      begin
        StandardExt.IssuerAltName.Clear;
        for J := 0 to ValueNode.Count - 1 do
          StandardExt.IssuerAltName.Add(ValueNode[J].AsRawString);
      end
      else if CompareObjectIdentifier(OidNode, @OID_EXT_BASICCONSTRAINTS, SizeOf
        (OID_EXT_BASICCONSTRAINTS)) then
      begin
        StandardExt.FBasicConstraintsPresent := True;
        for J := 0 to ValueNode.Count - 1 do
        begin
          if ValueNode[J].BerTag = CN_BER_TAG_BOOLEAN then
            StandardExt.BasicConstraintsCA := ValueNode[J].AsBoolean
          else if ValueNode[J].BerTag = CN_BER_TAG_INTEGER then
            StandardExt.BasicConstraintsPathLen := ValueNode[J].AsInteger;
        end;
      end
      else if CompareObjectIdentifier(OidNode, @OID_EXT_CRLDISTRIBUTIONPOINTS,
        SizeOf(OID_EXT_CRLDISTRIBUTIONPOINTS)) then
      begin
        StandardExt.CRLDistributionPoints.Clear;
        for J := 0 to ValueNode.Count - 1 do
        begin
          if ValueNode[J].Count = 1 then
            if ValueNode[J][0].Count = 1 then
              if ValueNode[J][0][0].Count = 1 then
                StandardExt.CRLDistributionPoints.Add(ValueNode[J][0][0][0].AsRawString);
        end;
      end
      else if CompareObjectIdentifier(OidNode, @OID_EXT_CERTIFICATEPOLICIES,
        SizeOf(OID_EXT_CERTIFICATEPOLICIES)) then
      begin
        // TODO: 解析复杂的 CERTIFICATEPOLICIES
      end
      else if CompareObjectIdentifier(OidNode, @OID_EXT_AUTHORITYKEYIDENTIFIER,
        SizeOf(OID_EXT_AUTHORITYKEYIDENTIFIER)) then
      begin
        if ValueNode.Count = 1 then
          StandardExt.AuthorityKeyIdentifier := ValueNode[0].AsAnsiString;
      end
      else if CompareObjectIdentifier(OidNode, @OID_EXT_EXTKEYUSAGE, SizeOf(OID_EXT_EXTKEYUSAGE)) then
      begin
        StandardExt.ExtendedKeyUsage := [];
        for J := 0 to ValueNode.Count - 1 do
        begin
          if CompareObjectIdentifier(ValueNode[J], @OID_EXT_EXT_KEYUSAGE_SERVERAUTH
            [0], SizeOf(OID_EXT_EXT_KEYUSAGE_SERVERAUTH)) then
            StandardExt.ExtendedKeyUsage := StandardExt.ExtendedKeyUsage + [ekuServerAuth]
          else if CompareObjectIdentifier(ValueNode[J], @OID_EXT_EXT_KEYUSAGE_CLIENTAUTH[0], SizeOf(OID_EXT_EXT_KEYUSAGE_CLIENTAUTH)) then
            StandardExt.ExtendedKeyUsage := StandardExt.ExtendedKeyUsage + [ekuClientAuth]
          else if CompareObjectIdentifier(ValueNode[J], @OID_EXT_EXT_KEYUSAGE_CODESIGNING[0], SizeOf(OID_EXT_EXT_KEYUSAGE_CODESIGNING)) then
            StandardExt.ExtendedKeyUsage := StandardExt.ExtendedKeyUsage + [ekuCodeSigning]
          else if CompareObjectIdentifier(ValueNode[J], @OID_EXT_EXT_KEYUSAGE_EMAILPROTECTION[0], SizeOf(OID_EXT_EXT_KEYUSAGE_EMAILPROTECTION)) then
            StandardExt.ExtendedKeyUsage := StandardExt.ExtendedKeyUsage + [ekuEmailProtection]
          else if CompareObjectIdentifier(ValueNode[J], @OID_EXT_EXT_KEYUSAGE_TIMESTAMPING[0], SizeOf(OID_EXT_EXT_KEYUSAGE_TIMESTAMPING)) then
            StandardExt.ExtendedKeyUsage := StandardExt.ExtendedKeyUsage + [ekuTimeStamping]
          else if CompareObjectIdentifier(ValueNode[J], @OID_EXT_EXT_KEYUSAGE_OCSPSIGNING[0], SizeOf(OID_EXT_EXT_KEYUSAGE_OCSPSIGNING)) then
            StandardExt.ExtendedKeyUsage := StandardExt.ExtendedKeyUsage + [ekuOCSPSigning];
        end;
      end
      else if CompareObjectIdentifier(OidNode, @OID_EXT_AUTHORITYINFOACCESS,
        SizeOf(OID_EXT_AUTHORITYINFOACCESS)) then
      begin
        for J := 0 to ValueNode.Count - 1 do
        begin
          if ValueNode[J].Count = 2 then
          begin
            if CompareObjectIdentifier(ValueNode[J].Items[0], @OID_EXT_EXT_AUTHORITYINFOACCESS_OCSP
              [0], SizeOf(OID_EXT_EXT_AUTHORITYINFOACCESS_OCSP)) then
              PrivateInternetExt.AuthorityInformationAccessOcsp := ValueNode[J].Items[1].AsRawString
            else if CompareObjectIdentifier(ValueNode[J].Items[0], @OID_EXT_EXT_AUTHORITYINFOACCESS_CAISSUERS[0], SizeOf(OID_EXT_EXT_AUTHORITYINFOACCESS_CAISSUERS)) then
              PrivateInternetExt.AuthorityInformationAccessCaIssuers :=
                ValueNode[J].Items[1].AsRawString
          end;
        end;
      end
      else if IsCritical then
      begin
        // 无法识别的关键扩展必须导致证书被拒绝
        Result := False;
        Exit;
      end;
    end;
  end;
  SetLength(Buf, 0);
  Result := True;
end;

function CnCALoadCertificateSignRequestFromFile(const FileName: string;
  CertificateRequest: TCnCertificateRequest): Boolean;
var
  Stream: TStream;
begin
  Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    Result := CnCALoadCertificateSignRequestFromStream(Stream, CertificateRequest);
  finally
    Stream.Free;
  end;
end;

function CnCALoadCertificateSignRequestFromBytes(Data: TBytes;
  CertificateRequest: TCnCertificateRequest): Boolean;
var
  Stream: TMemoryStream;
begin
  Stream := TMemoryStream.Create;
  try
    WriteBytesToStream(Data, Stream);
    Stream.Position := 0;
    Result := CnCALoadCertificateSignRequestFromStream(Stream, CertificateRequest);
  finally
    Stream.Free;
  end;
end;

{
  CSR 文件的大体格式如下：

  SEQUENCE
    SEQUENCE
      INTEGER0
      SEQUENCE
        SET
          SEQUENCE
            OBJECT IDENTIFIER 2.5.4.6 countryName(X.520 DN component)
            PrintableString  CN
        SET
          SEQUENCE
            OBJECT IDENTIFIER 2.5.4.8 stateOrProvinceName(X.520 DN component)
            PrintableString  ShangHai
        SET
          SEQUENCE
            OBJECT IDENTIFIER 2.5.4.7 localityName(X.520 DN component)
            PrintableString  ShangHai
        SET
          SEQUENCE
            OBJECT IDENTIFIER 2.5.4.10 organizationName(X.520 DN component)
            PrintableString  CnPack
        SET
          SEQUENCE
            OBJECT IDENTIFIER 2.5.4.11 organizationalUnitName(X.520 DN component)
            PrintableString  CnPack Team
        SET
          SEQUENCE
            OBJECT IDENTIFIER 2.5.4.3 commonName(X.520 DN component)
            PrintableString  cnpack.org
        SET
          SEQUENCE
           OBJECT IDENTIFIER  1.2.840.113549.1.9.1 emailAddress
           IA5String  master@cnpack.org
      SEQUENCE
        SEQUENCE
          OBJECT IDENTIFIER1.2.840.113549.1.1.1 rsaEncryption(PKCS #1) 或 1.2.840.10045.2.1 ecPublicKey
          NULL                                                         或 1.3.132.0.10 secp256k1
        BIT STRING
          SEQUENCE                        RSA 公钥（俩 INTEGER）或 ECC 公钥（一个 BITSTRING，没子节点）
            INTEGER
            INTEGER 65537
      [0]
    SEQUENCE
      OBJECT IDENTIFIER 1.2.840.113549.1.1.5sha1WithRSAEncryption(PKCS #1)
      NULL
    BIT STRING  Digest 值经过 RSA 加密后的结果，或经过 ECC 加密后的坐标点（ SEQUENCE 下再俩 INTEGER）
}
function CnCALoadCertificateSignRequestFromStream(Stream: TStream;
  CertificateRequest: TCnCertificateRequest): Boolean;
var
  IsRSA, IsECC: Boolean;
  Reader: TCnBerReader;
  MemStream, HashStream: TMemoryStream;
  DNRoot, PubNode, HashNode, SignNode: TCnBerReadNode;
  List: TStringList;
  CurveType: TCnEccCurveType;
  P: PByte;
begin
  Result := False;

  Reader := nil;
  MemStream := nil;
  HashStream := nil;

  try
    MemStream := TMemoryStream.Create;
    if not LoadPemStreamToMemory(Stream, PEM_CERTIFICATE_REQUEST_HEAD,
      PEM_CERTIFICATE_REQUEST_TAIL, MemStream) then
    begin
      // 非 PEM 输入按二进制 ASN.1(CER) 处理，由后面加载
      Stream.Position := 0;
      MemStream.LoadFromStream(Stream);
    end;

    Reader := TCnBerReader.Create(PByte(MemStream.Memory), MemStream.Size, True);
    try
      Reader.ParseToTree;
    except
      on E: ECnBerException do
        Exit;
    end;

    // 只需保证顶层结构节点（根、CRI、版本号、Subject、公钥、属性、签名算法、
    // 签名值）足够定位版本号即可，DN 属性个数可变，不能依赖固定的节点总数，
    // 否则只填 CN 的 CSR 会因节点总数偏小而被误拒
    if (Reader.TotalCount >= 8) and (Reader.Items[2].BerTag = CN_BER_TAG_INTEGER)
      and (Reader.Items[2].AsInteger = 0) then // 版本号必须为 0
    begin
      DNRoot := Reader.Items[3];
      PubNode := DNRoot.GetNextSibling;
      if PubNode = nil then
        Exit;

      HashNode := Reader.Items[1].GetNextSibling;
      if (HashNode = nil) or (HashNode.Count = 0) then // RSA 的 Hash Node 还多个 Null 子节点
        Exit;

      SignNode := HashNode.GetNextSibling;
      if (SignNode = nil) or (SignNode.BerTag <> CN_BER_TAG_BIT_STRING)
        or (SignNode.BerDataLength <= 2) then
        Exit;

      IsRSA := False;
      if (PubNode.Count = 2) and (PubNode.Items[0].Count = 2) then
        IsRSA := CompareObjectIdentifier(PubNode.Items[0].Items[0],
          @CN_OID_RSAENCRYPTION_PKCS1[0], SizeOf(CN_OID_RSAENCRYPTION_PKCS1));

      IsECC := False;
      if (PubNode.Count = 2) and (PubNode.Items[0].Count = 2) then
        IsECC := CompareObjectIdentifier(PubNode.Items[0].Items[0],
          @CN_OID_EC_PUBLIC_KEY[0], SizeOf(CN_OID_EC_PUBLIC_KEY));

      if not IsRSA and not IsECC then // 算法不是 RSA 也不是 ECC
        Exit;

      CertificateRequest.IsRSA := IsRSA;
      if not IsRSA then
      begin
        CurveType := GetCurveTypeFromOID(PubNode.Items[0].Items[1].BerAddress,
          PubNode.Items[0].Items[1].BerLength);
        if CurveType = ctCustomized then
          Exit;
        CertificateRequest.EccCurveType := CurveType;  // 获得 ECC 曲线类型
      end;

      List := TStringList.Create;
      try
        ExtractDNValuesToList(DNRoot, List);

        CertificateRequest.CertificateRequestInfo.CountryName := List.Values[SDN_COUNTRYNAME];
        CertificateRequest.CertificateRequestInfo.StateOrProvinceName := List.Values
          [SDN_STATEORPROVINCENAME];
        CertificateRequest.CertificateRequestInfo.LocalityName := List.Values[SDN_LOCALITYNAME];
        CertificateRequest.CertificateRequestInfo.OrganizationName := List.Values
          [SDN_ORGANIZATIONNAME];
        CertificateRequest.CertificateRequestInfo.OrganizationalUnitName := List.Values
          [SDN_ORGANIZATIONALUNITNAME];
        CertificateRequest.CertificateRequestInfo.CommonName := List.Values[SDN_COMMONNAME];
        CertificateRequest.CertificateRequestInfo.EmailAddress := List.Values[SDN_EMAILADDRESS];
      finally
        List.Free;
      end;

      // 解开 RSA 或 ECC 公钥
      PubNode := PubNode.Items[1]; // BitString
      if IsRSA then
      begin
        if not ExtractRSAPublicKey(PubNode, CertificateRequest.RSAPublicKey) then
          Exit;
      end
      else
      begin
        if not ReadEccPublicKeyFromBitStringNode(PubNode, CertificateRequest.EccPublicKey)
          then
          Exit;
      end;

      Result := ExtractSignaturesByPublicKey(IsRSA, CertificateRequest.RSAPublicKey,
        CertificateRequest.EccPublicKey, HashNode, SignNode, CertificateRequest.FCASignType,
        CertificateRequest.FRSADigestType, CertificateRequest.FSignValue, CertificateRequest.FDigestValue,
        CertificateRequest.FSignLength, CertificateRequest.FDigestLength);

      if Result and not IsRSA then
      begin
        // ECC 得自行计算其杂凑值
        HashStream := TMemoryStream.Create;
        P := Reader.Items[1].BerAddress;
        if not CalcDigestData(P^, Reader.Items[1].BerLength, CertificateRequest.CASignType,
          HashStream) then
          Exit;

{$IFDEF COMPILER5}
        CnFreeMemory(CertificateRequest.DigestValue);
        CertificateRequest.DigestValue := CnGetMemory(HashStream.Size);
{$ELSE}
        FreeMemory(CertificateRequest.DigestValue);
        CertificateRequest.DigestValue := GetMemory(HashStream.Size);
{$ENDIF}
        CertificateRequest.DigestLength := HashStream.Size;
        Move(HashStream.Memory^, CertificateRequest.DigestValue^, HashStream.Size);

        CertificateRequest.EccDigestType := GetEccSignTypeFromCASignType(CertificateRequest.CASignType);
        Result := True;
      end;
    end;
  finally
    Reader.Free;
    HashStream.Free;
    MemStream.Free;
  end;
end;

function CnCAVerifyCertificateSignRequestFile(const FileName: string;
  const UserID: AnsiString): Boolean;
var
  Stream: TStream;
begin
  Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    Result := CnCAVerifyCertificateSignRequestStream(Stream, UserID);
  finally
    Stream.Free;
  end;
end;

function CnCAVerifyCertificateSignRequestStream(Stream: TStream;
  const UserID: AnsiString): Boolean;
var
  CSR: TCnCertificateRequest;
  Reader: TCnBerReader;
  MemStream, SignStream, InfoStream: TMemoryStream;
  InfoRoot: TCnBerReadNode;
begin
  Result := False;
  CSR := nil;
  Reader := nil;
  MemStream := nil;
  SignStream := nil;
  InfoStream := nil;

  try
    Stream.Position := 0;
    CSR := TCnCertificateRequest.Create;
    if not CnCALoadCertificateSignRequestFromStream(Stream, CSR) then
      Exit;

    MemStream := TMemoryStream.Create;
    Stream.Position := 0;
    if not LoadPemStreamToMemory(Stream, PEM_CERTIFICATE_REQUEST_HEAD,
      PEM_CERTIFICATE_REQUEST_TAIL, MemStream) then
    begin
      // 非 PEM 输入按二进制 ASN.1(CER) 处理，由后面加载
      Stream.Position := 0;
      MemStream.LoadFromStream(Stream);
    end;

    Reader := TCnBerReader.Create(PByte(MemStream.Memory), MemStream.Size, True);
    try
      Reader.ParseToTree;
    except
      on E: ECnBerException do
        Exit;
    end;

    if Reader.TotalCount > 2 then
    begin
      InfoRoot := Reader.Items[1];
      SignStream := TMemoryStream.Create;

      if CSR.IsRSA then
      begin
        // 严格验签：按 RFC 8017 重建完整 EMSA-PKCS1-v1_5 块并整块比较，
        // 不再使用加载阶段宽松 BER 解出的摘要值。
        if not IsAcceptableRSAVerifyKey(CSR.RSAPublicKey) then
          Exit;

        SignStream.Write(CSR.SignValue^, CSR.SignLength);
        InfoStream := TMemoryStream.Create;
        InfoStream.Write(InfoRoot.BerAddress^, InfoRoot.BerLength);
        SignStream.Position := 0;
        InfoStream.Position := 0;

        Result := CnRSAVerifyStream(InfoStream, SignStream, CSR.RSAPublicKey,
          GetRSASignTypeFromCASignType(CSR.CASignType));
      end
      else // ECC 直接验证数据块的签名与杂凑值
      begin
        SignStream.Write(CSR.SignValue^, CSR.SignLength);
        InfoStream := TMemoryStream.Create;
        InfoStream.Write(InfoRoot.BerAddress^, InfoRoot.BerLength);
        InfoStream.Position := 0;
        SignStream.Position := 0;

        if CSR.CASignType = ctSM2withSM3 then
          Result := InternalVerifySM2Signature(UserID, InfoStream, SignStream,
            CSR.EccPublicKey)
        else
          Result := CnEccVerifyStream(InfoStream, SignStream, CSR.EccCurveType,
            CSR.EccPublicKey,
            GetEccSignTypeFromCASignType(CSR.CASignType));
      end;
    end;
  finally
    CSR.Free;
    Reader.Free;
    MemStream.Free;
    SignStream.Free;
    InfoStream.Free;
  end;
end;

function InternalCAVerifySelfSignedCertificateStream(Stream: TStream;
  AValidationTimeUTC: TDateTime; ACheckTime: Boolean): Boolean; forward;

function InternalCAVerifyRSACertificateStream(Stream: TStream;
  ParentPublicKey: TCnRSAPublicKey; AValidationTimeUTC: TDateTime;
  ACheckTime: Boolean): Boolean; forward;

function InternalCAVerifyEccCertificateStream(Stream: TStream;
  ParentPublicKey: TCnEccPublicKey; ParentCurveType: TCnEccCurveType;
  AValidationTimeUTC: TDateTime; ACheckTime: Boolean; const UserID: AnsiString): Boolean; forward;

function CnCAVerifySelfSignedCertificateFile(const FileName: string;
  ACheckTime: Boolean): Boolean; overload;
var
  Stream: TStream;
begin
  Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    Result := CnCAVerifySelfSignedCertificateStream(Stream, ACheckTime);
  finally
    Stream.Free;
  end;
end;

function CnCAVerifySelfSignedCertificateFile(const FileName: string;
  AValidationTimeUTC: TDateTime): Boolean; overload;
var
  Stream: TStream;
begin
  Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    Result := CnCAVerifySelfSignedCertificateStream(Stream,
      AValidationTimeUTC);
  finally
    Stream.Free;
  end;
end;

function CnCAVerifySelfSignedCertificateStream(Stream: TStream;
  ACheckTime: Boolean): Boolean; overload;
begin
  Result := InternalCAVerifySelfSignedCertificateStream(Stream,
    InternalDefaultValidationTimeUTC(ACheckTime), ACheckTime);
end;

function CnCAVerifySelfSignedCertificateStream(Stream: TStream;
  AValidationTimeUTC: TDateTime): Boolean; overload;
begin
  Result := InternalCAVerifySelfSignedCertificateStream(Stream,
    AValidationTimeUTC, True);
end;

function InternalVerifySelfSignedSignature(Certificate: TCnCertificate;
  TBSNode: TCnBerReadNode; const UserID: AnsiString): Boolean;
var
  HashStream, SignStream, InfoStream: TMemoryStream;
  P: Pointer;
begin
  Result := False;
  if (Certificate = nil) or (TBSNode = nil) then
    Exit;

  // 外层 signatureAlgorithm 不受签名保护，必须与 TBS 内层签名算法一致，防止算法替换
  if Certificate.OuterSignType <> Certificate.CASignType then
    Exit;

  // 签名算法族必须与被签发者公钥类型一致，防止用错公钥验证
  if Certificate.IsRSA <> Certificate.BasicCertificate.SubjectIsRSA then
    Exit;

  if (Certificate.SignValue = nil) or (Certificate.SignLength <= 0) then
    Exit;

  HashStream := nil;
  SignStream := nil;
  InfoStream := nil;
  try
    HashStream := TMemoryStream.Create;
    P := TBSNode.BerAddress;
    if not CalcDigestData(P^, TBSNode.BerLength, Certificate.CASignType,
      HashStream) then
      Exit;

    if Certificate.IsRSA then
    begin
      // 严格验签：重建完整 EM 并整块常量时间比较，杜绝宽松 DigestInfo
      // 解析下的尾随垃圾/非规范 DER 伪造（Bleichenbacher/BERserk）。
      if not IsAcceptableRSAVerifyKey(
        Certificate.BasicCertificate.SubjectRSAPublicKey) then
        Exit;

      SignStream := TMemoryStream.Create;
      SignStream.Write(Certificate.SignValue^, Certificate.SignLength);
      InfoStream := TMemoryStream.Create;
      InfoStream.Write(P^, TBSNode.BerLength);
      SignStream.Position := 0;
      InfoStream.Position := 0;

      Result := CnRSAVerifyStream(InfoStream, SignStream,
        Certificate.BasicCertificate.SubjectRSAPublicKey,
        GetRSASignTypeFromCASignType(Certificate.CASignType));
    end
    else
    begin
      // ECC 签名中没有杂凑值，需按 ECC 方式验证签名
      if Certificate.BasicCertificate.SubjectEccCurveType = ctCustomized then
        Exit;

      SignStream := TMemoryStream.Create;
      SignStream.Write(Certificate.SignValue^, Certificate.SignLength);
      InfoStream := TMemoryStream.Create;
      InfoStream.Write(P^, TBSNode.BerLength);
      SignStream.Position := 0;
      InfoStream.Position := 0;

      try
        if Certificate.CASignType = ctSM2withSM3 then
          Result := InternalVerifySM2Signature(UserID, InfoStream, SignStream,
            Certificate.BasicCertificate.SubjectEccPublicKey)
        else
          Result := CnEccVerifyStream(InfoStream, SignStream,
            Certificate.BasicCertificate.SubjectEccCurveType,
            Certificate.BasicCertificate.SubjectEccPublicKey,
            GetEccSignTypeFromCASignType(Certificate.CASignType));
      except
        on E: ECnEccException do
          Result := False;
      end;
    end;
  finally
    HashStream.Free;
    SignStream.Free;
    InfoStream.Free;
  end;
end;

function InternalCAVerifySelfSignedCertificateStream(Stream: TStream;
  AValidationTimeUTC: TDateTime; ACheckTime: Boolean): Boolean;
var
  CRT: TCnCertificate;
begin
  Result := False;
  CRT := TCnCertificate.Create;
  try
    if not CnCALoadCertificateFromStream(Stream, CRT) then
      Exit;

    // 验证证书时检查有效期，过期与未生效的证书一律拒绝
    if ACheckTime and not InternalCertificateTimeIsValid(CRT.BasicCertificate,
      AValidationTimeUTC) then
      Exit;

    if not CRT.IsSelfIssued then
      raise ECnCAException.Create(SCnErrorNotSelfSignCanNotVerify);

    // 加载证书时已用其自身公钥验签，直接返回记录的结果
    Result := CRT.IsSelfSigned;
  finally
    CRT.Free;
  end;
end;

function CnCAVerifyCertificateFile(const FileName: string; ParentPublicKey:
  TCnRSAPublicKey; ACheckTime: Boolean): Boolean; overload;
var
  Stream: TStream;
begin
  Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    Result := CnCAVerifyCertificateStream(Stream, ParentPublicKey,
      ACheckTime);
  finally
    Stream.Free;
  end;
end;

function CnCAVerifyCertificateFile(const FileName: string; ParentPublicKey:
  TCnRSAPublicKey; AValidationTimeUTC: TDateTime): Boolean; overload;
var
  Stream: TStream;
begin
  Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    Result := CnCAVerifyCertificateStream(Stream, ParentPublicKey,
      AValidationTimeUTC);
  finally
    Stream.Free;
  end;
end;

function CnCAVerifyCertificateFile(const FileName: string; ParentPublicKey:
  TCnEccPublicKey; ParentCurveType: TCnEccCurveType;
  ACheckTime: Boolean; const UserID: AnsiString): Boolean; overload;
var
  Stream: TStream;
begin
  Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    Result := CnCAVerifyCertificateStream(Stream, ParentPublicKey,
      ParentCurveType, ACheckTime, UserID);
  finally
    Stream.Free;
  end;
end;

function CnCAVerifyCertificateFile(const FileName: string; ParentPublicKey:
  TCnEccPublicKey; ParentCurveType: TCnEccCurveType;
  AValidationTimeUTC: TDateTime; const UserID: AnsiString): Boolean; overload;
var
  Stream: TStream;
begin
  Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    Result := CnCAVerifyCertificateStream(Stream, ParentPublicKey,
      ParentCurveType, AValidationTimeUTC, UserID);
  finally
    Stream.Free;
  end;
end;

function CnCAVerifyCertificateStream(Stream: TStream; ParentPublicKey:
  TCnRSAPublicKey; ACheckTime: Boolean): Boolean; overload;
begin
  Result := InternalCAVerifyRSACertificateStream(Stream, ParentPublicKey,
    InternalDefaultValidationTimeUTC(ACheckTime), ACheckTime);
end;

function CnCAVerifyCertificateStream(Stream: TStream; ParentPublicKey:
  TCnRSAPublicKey; AValidationTimeUTC: TDateTime): Boolean; overload;
begin
  Result := InternalCAVerifyRSACertificateStream(Stream, ParentPublicKey,
    AValidationTimeUTC, True);
end;

function InternalCAVerifyRSACertificateStream(Stream: TStream;
  ParentPublicKey: TCnRSAPublicKey; AValidationTimeUTC: TDateTime;
  ACheckTime: Boolean): Boolean;
var
  CRT: TCnCertificate;
  Reader: TCnBerReader;
  Root, InfoRoot, SignAlgNode, SignValueNode: TCnBerReadNode;
  MemStream, SignStream, InfoStream: TMemoryStream;
  OuterType: TCnCASignType;
begin
  Result := False;
  if ParentPublicKey = nil then
    Exit;

  CRT := nil;
  Reader := nil;
  MemStream := nil;
  SignStream := nil;
  InfoStream := nil;

  try
    CRT := TCnCertificate.Create;
    if not CnCALoadCertificateFromStream(Stream, CRT) then
      Exit;

    // 验证证书时检查有效期，过期与未生效的证书一律拒绝
    if ACheckTime and not InternalCertificateTimeIsValid(CRT.BasicCertificate,
      AValidationTimeUTC) then
      Exit;

    if not CRT.IsRSA then
      raise ECnCAException.Create(SCnErrorNotRsaCanNotVerify);

    MemStream := TMemoryStream.Create;
    Stream.Position := 0;
    if not LoadPemStreamToMemory(Stream, PEM_CERTIFICATE_HEAD,
      PEM_CERTIFICATE_TAIL, MemStream) then
    begin
      // 非 PEM 输入按二进制 ASN.1(CER) 处理，由后面加载
      Stream.Position := 0;
      MemStream.LoadFromStream(Stream);
    end;

    Reader := TCnBerReader.Create(PByte(MemStream.Memory), MemStream.Size, True);
    try
      Reader.ParseToTree;
    except
      on E: ECnBerException do
        Exit;
    end;

    if Reader.TotalCount > 2 then
    begin
      Root := Reader.Items[0];
      SignAlgNode := Root.Items[1];
      SignValueNode := Root.Items[2];

      // 外层 signatureAlgorithm 不受签名保护，必须校验其可识别，且与
      // TBS 内层 signature 字段（已由加载器从被签名的内层数据解析到 CRT.CASignType）
      // 完全一致，杜绝通过篡改外层 OID 进行算法替换/降级
      if (Root.Count <> 3) or (SignAlgNode.Count < 1) then
        Exit;
      if not ExtractCASignType(SignAlgNode.Items[0], OuterType) then
        Exit;

      // CRT.CASignType 来自 TBS 内层被签名保护的字段，外层不一致即拒绝
      if OuterType <> CRT.CASignType then
        Exit;

      // 用父公钥提取签名值；验签不再使用宽松 BER 解出的摘要值
      if not ExtractSignaturesByPublicKey(True, ParentPublicKey,
        nil, SignAlgNode, SignValueNode,
        OuterType, CRT.FRSADigestType, CRT.FSignValue,
        CRT.FDigestValue, CRT.FSignLength, CRT.FDigestLength) then
        Exit;

      if not IsAcceptableRSAVerifyKey(ParentPublicKey) then
        Exit;

      // 严格验签：绑定 TBS 内层算法重建完整 EM 并整块比较
      InfoRoot := Reader.Items[1];
      SignStream := TMemoryStream.Create;
      SignStream.Write(CRT.SignValue^, CRT.SignLength);
      InfoStream := TMemoryStream.Create;
      InfoStream.Write(InfoRoot.BerAddress^, InfoRoot.BerLength);
      SignStream.Position := 0;
      InfoStream.Position := 0;

      Result := CnRSAVerifyStream(InfoStream, SignStream, ParentPublicKey,
        GetRSASignTypeFromCASignType(CRT.CASignType));
    end;
  finally
    CRT.Free;
    Reader.Free;
    MemStream.Free;
    SignStream.Free;
    InfoStream.Free;
  end;
end;

function CnCAVerifyCertificateStream(Stream: TStream; ParentPublicKey:
  TCnEccPublicKey; ParentCurveType: TCnEccCurveType;
  ACheckTime: Boolean; const UserID: AnsiString): Boolean; overload;
begin
  Result := InternalCAVerifyEccCertificateStream(Stream, ParentPublicKey,
    ParentCurveType, InternalDefaultValidationTimeUTC(ACheckTime), ACheckTime, UserID);
end;

function CnCAVerifyCertificateStream(Stream: TStream; ParentPublicKey:
  TCnEccPublicKey; ParentCurveType: TCnEccCurveType;
  AValidationTimeUTC: TDateTime; const UserID: AnsiString): Boolean; overload;
begin
  Result := InternalCAVerifyEccCertificateStream(Stream, ParentPublicKey,
    ParentCurveType, AValidationTimeUTC, True, UserID);
end;

function InternalCAVerifyEccCertificateStream(Stream: TStream;
  ParentPublicKey: TCnEccPublicKey; ParentCurveType: TCnEccCurveType;
  AValidationTimeUTC: TDateTime; ACheckTime: Boolean; const UserID: AnsiString): Boolean;
var
  CRT: TCnCertificate;
  Reader: TCnBerReader;
  MemStream, SignStream, InfoStream: TMemoryStream;
  InfoRoot, Root: TCnBerReadNode;
  OuterType: TCnCASignType;
begin
  Result := False;
  if (ParentPublicKey = nil) or (ParentCurveType = ctCustomized) then
    Exit;

  CRT := nil;
  Reader := nil;
  MemStream := nil;
  SignStream := nil;
  InfoStream := nil;

  try
    CRT := TCnCertificate.Create;
    if not CnCALoadCertificateFromStream(Stream, CRT) then
      Exit;

    // 验证证书时检查有效期，过期与未生效的证书一律拒绝
    if ACheckTime and not InternalCertificateTimeIsValid(CRT.BasicCertificate,
      AValidationTimeUTC) then
      Exit;

    if CRT.IsRSA then
      raise ECnCAException.Create(SCnErrorNotEccCanNotVerify);

    MemStream := TMemoryStream.Create;
    Stream.Position := 0;
    if not LoadPemStreamToMemory(Stream, PEM_CERTIFICATE_HEAD,
      PEM_CERTIFICATE_TAIL, MemStream) then
    begin
      // 非 PEM 输入按二进制 ASN.1(CER) 处理，由下面加载
      Stream.Position := 0;
      MemStream.LoadFromStream(Stream);
    end;

    Reader := TCnBerReader.Create(PByte(MemStream.Memory), MemStream.Size, True);
    try
      Reader.ParseToTree;
    except
      on E: ECnBerException do
        Exit;
    end;

    if Reader.TotalCount > 2 then
    begin
      // 外层 signatureAlgorithm 必须可识别，且与 TBS 内层 signature
      // 字段一致（内层值已由加载器从被签名数据解析到 CRT.CASignType），
      // 防止通过篡改外层 OID 进行算法替换/降级
      Root := Reader.Items[0];
      if (Root.Count <> 3) or (Root.Items[1].Count < 1) then
        Exit;
      if not ExtractCASignType(Root.Items[1].Items[0], OuterType) then
        Exit;

      // CRT.CASignType 来自 TBS 内层被签名保护的字段，外层不一致即拒绝
      if OuterType <> CRT.CASignType then
        Exit;

      InfoRoot := Reader.Items[1];

      // ECC 证书里没有杂凑值，字段里的杂凑值是我们计算出来的没有对比意义，需要按 ECC 的方式把原始数据塞进去验证签名值
      SignStream := TMemoryStream.Create;
      SignStream.Write(CRT.SignValue^, CRT.SignLength);
      InfoStream := TMemoryStream.Create;
      InfoStream.Write(InfoRoot.BerAddress^, InfoRoot.BerLength);
      InfoStream.Position := 0;
      SignStream.Position := 0;

      if CRT.CASignType = ctSM2withSM3 then
        Result := InternalVerifySM2Signature(UserID, InfoStream, SignStream,
          ParentPublicKey)
      else
        Result := CnEccVerifyStream(InfoStream, SignStream, ParentCurveType,
          ParentPublicKey, GetEccSignTypeFromCASignType(CRT.CASignType));
    end;
  finally
    CRT.Free;
    Reader.Free;
    MemStream.Free;
    SignStream.Free;
    InfoStream.Free;
  end;
end;

{ TCnCertificateBasicInfo }

procedure TCnCertificateBaseInfo.Assign(Source: TPersistent);
begin
  if Source is TCnCertificateBaseInfo then
  begin
    FCountryName := (Source as TCnCertificateBaseInfo).CountryName;
    FOrganizationName := (Source as TCnCertificateBaseInfo).OrganizationName;
    FEmailAddress := (Source as TCnCertificateBaseInfo).EmailAddress;
    FLocalityName := (Source as TCnCertificateBaseInfo).LocalityName;
    FCommonName := (Source as TCnCertificateBaseInfo).CommonName;
    FOrganizationalUnitName := (Source as TCnCertificateBaseInfo).OrganizationalUnitName;
    FStateOrProvinceName := (Source as TCnCertificateBaseInfo).StateOrProvinceName;
  end
  else
    inherited;
end;

function TCnCertificateBaseInfo.ToString: string;
begin
  Result := 'CountryName: ' + FCountryName;
  Result := Result + SCRLF + 'StateOrProvinceName: ' + FStateOrProvinceName;
  Result := Result + SCRLF + 'LocalityName: ' + FLocalityName;
  Result := Result + SCRLF + 'OrganizationName: ' + FOrganizationName;
  Result := Result + SCRLF + 'OrganizationalUnitName: ' + FOrganizationalUnitName;
  Result := Result + SCRLF + 'CommonName: ' + FCommonName;
  Result := Result + SCRLF + 'EmailAddress: ' + FEmailAddress;
end;

{ TCnCertificateRequest }

constructor TCnCertificateRequest.Create;
begin
  inherited;
  FCertificateRequestInfo := TCnCertificateRequestInfo.Create;
  FRSAPublicKey := TCnRSAPublicKey.Create;
  FEccPublicKey := TCnEccPublicKey.Create;
end;

destructor TCnCertificateRequest.Destroy;
begin
  FCertificateRequestInfo.Free;
  FEccPublicKey.Free;
  FRSAPublicKey.Free;
{$IFDEF COMPILER5}
  CnFreeMemory(FSignValue);
  CnFreeMemory(FDigestValue);
{$ELSE}
  FreeMemory(FSignValue);
  FreeMemory(FDigestValue);
{$ENDIF}
  inherited;
end;

procedure TCnCertificateRequest.SetCertificateRequestInfo(const Value:
  TCnCertificateRequestInfo);
begin
  FCertificateRequestInfo.Assign(Value);
end;

procedure TCnCertificateRequest.SetEccPublicKey(const Value: TCnEccPublicKey);
begin
  FEccPublicKey.Assign(Value);
end;

procedure TCnCertificateRequest.SetRSAPublicKey(const Value: TCnRSAPublicKey);
begin
  FRSAPublicKey.Assign(Value);
end;

function TCnCertificateRequest.ToString: string;
begin
  Result := FCertificateRequestInfo.ToString;
  if IsRSA then
  begin
    Result := Result + SCRLF + 'RSA:';
    Result := Result + SCRLF + 'RSA Public Key Modulus: ' + FRSAPublicKey.PubKeyProduct.ToDec;
    Result := Result + SCRLF + 'RSA Public Key Exponent: ' + FRSAPublicKey.PubKeyExponent.ToDec;
  end
  else
  begin
    Result := Result + SCRLF + 'ECC: ' + GetEnumName(TypeInfo(TCnEccCurveType),
      Ord(FEccCurveType));
    Result := Result + SCRLF + 'Ecc Public Key: ' + CnEccPointToString(FEccPublicKey);
  end;

  Result := Result + SCRLF + 'CA Signature Type: ' + GetCASignNameFromSignType(FCASignType);
  Result := Result + SCRLF + 'Signature: ' + DataToHex(FSignValue, FSignLength);
  if FIsRSA then
    Result := Result + SCRLF + 'Signature Hash: ' +
      GetRSADigestNameFromSignDigestType(FRSADigestType)
  else
    Result := Result + SCRLF + 'Signature Hash: ' +
      GetEccDigestNameFromSignDigestType(FEccDigestType);
  Result := Result + SCRLF + 'Digest: ' + DataToHex(FDigestValue, FDigestLength);
end;

function GetCASignNameFromSignType(Sign: TCnCASignType): string;
begin
  case Sign of
    ctMd5RSA:
      Result := 'MD5 RSA';
    ctSha1RSA:
      Result := 'SHA1 RSA';
    ctSha256RSA:
      Result := 'SHA256 RSA';
    ctMd5Ecc:
      Result := 'MD5 ECDSA';
    ctSha1Ecc:
      Result := 'SHA1 ECDSA';
    ctSha256Ecc:
      Result := 'SHA256 ECDSA';
    ctSM2withSM3:
      Result := 'SM2 with SM3';
    ctSha384Ecc:
      Result := 'SHA384 ECDSA';
    ctSha512Ecc:
      Result := 'SHA512 ECDSA';
  else
    Result := '<Unknown>';
  end;
end;

{ TCnUTCTime }

procedure TCnUTCTime.SetDateTime(const Value: TDateTime);
var
  Year, Month, Day, Hour, Minute, Sec, MSec: Word;
begin
  FDateTime := Value;

  // 根据 RFC 5280，1950 至 2049 使用 UTCTime，范围之外使用 GeneralizedTime。
  // 证书 DER 时间必须包含秒并以 Z 结尾。
  DecodeDate(FDateTime, Year, Month, Day);
  DecodeTime(FDateTime, Hour, Minute, Sec, MSec);

  if (Year < 1950) or (Year >= 2050) then
  begin
    FUseGeneralizedTime := True;
    // GeneralizedTime 使用四位年份
    FUTCTimeString := Format('%4.4d%2.2d%2.2d%2.2d%2.2d%2.2d', [Year, Month, Day, Hour, Minute, Sec]);
  end
  else
  begin
    FUseGeneralizedTime := False;
    // UTCTime 使用两位年份
    Year := Year mod 100; // 只取后两位
    FUTCTimeString := Format('%2.2d%2.2d%2.2d%2.2d%2.2d%2.2d',
      [Year, Month, Day, Hour, Minute, Sec]);
  end;
  FUTCTimeString := FUTCTimeString + 'Z';
end;

procedure TCnUTCTime.ParseTimeString(const Value: string; IsGeneralizedTime: Boolean);
var
  BerTag: Integer;
  ParsedDateTime: TDateTime;
begin
  if IsGeneralizedTime then
    BerTag := CN_BER_TAG_GENERALIZEDTIME
  else
    BerTag := CN_BER_TAG_UTCTIME;

  // 证书有效期按 RFC 5280/DER 严格解析：固定长度、必须有秒、必须以 Z 结尾。
  ParsedDateTime := CnBerParseDateTime(AnsiString(Value), BerTag, True);
  FDateTime := ParsedDateTime;
  FUTCTimeString := Value;
  FUseGeneralizedTime := IsGeneralizedTime;
end;

procedure TCnUTCTime.SetUTCTimeString(const Value: string);
begin
  // 不带 Tag 信息时，按 UTCTime 格式解析（兼容旧行为）
  ParseTimeString(Value, False);
end;

procedure TCnUTCTime.SetTimeStringWithTag(const Value: string; BerTag: Integer);
begin
  // 根据 BER Tag 判断是 GeneralizedTime 还是 UTCTime
  if BerTag = CN_BER_TAG_UTCTIME then
    ParseTimeString(Value, False)
  else if BerTag = CN_BER_TAG_GENERALIZEDTIME then
    ParseTimeString(Value, True)
  else
    // 复用统一解析器产生 ECnBerException，不能把未知 Tag 当成 UTCTime。
    CnBerParseDateTime(AnsiString(Value), BerTag, True);
end;

function CnCALoadCertificateFromFile(const FileName: string; Certificate:
  TCnCertificate; const Password: string): Boolean;
var
  Stream: TStream;
begin
  Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    Result := CnCALoadCertificateFromStream(Stream, Certificate, Password);
  finally
    Stream.Free;
  end;
end;

function CnCALoadCertificateFromBytes(Data: TBytes; Certificate: TCnCertificate;
  const Password: string): Boolean;
var
  Stream: TMemoryStream;
begin
  Stream := TMemoryStream.Create;
  try
    WriteBytesToStream(Data, Stream);
    Stream.Position := 0;
    Result := CnCALoadCertificateFromStream(Stream, Certificate, Password);
  finally
    Stream.Free;
  end;
end;

function CnCALoadCertificateFromStream(Stream: TStream; Certificate:
  TCnCertificate; const Password: string): Boolean;
var
  Mem, HashStream: TMemoryStream;
  Reader: TCnBerReader;
  SerialNum: TCnBigNumber;
  Root, Node, VerNode, SerialNode: TCnBerReadNode;
  BSCNode, SignAlgNode, SignValueNode: TCnBerReadNode;
  List: TStringList;
  IsRSA, IsEcc: Boolean;
  P: Pointer;
  CurveType: TCnEccCurveType;
  OldPos: Int64;
  IsPem: Boolean;
  Peek5: array[0..4] of AnsiChar;
  SignTypeTmp: TCnCASignType;
  ExtractOK: Boolean;
  DummyPointer: Pointer;
  DummyInteger: Integer;
  DummyDigestType: TCnRSASignDigestType;
  SubjectDer: TBytes;
begin
  Result := False;

  // 每次加载都先复位自签名结论，避免复用对象时残留上一次的结果
  Certificate.FIsSelfSigned := False;

  Mem := nil;
  HashStream := nil;
  Reader := nil;

  try
    Mem := TMemoryStream.Create;
    OldPos := 0;
    if Stream <> nil then
      OldPos := Stream.Position;
    IsPem := False;
    if Stream <> nil then
    begin
      Stream.Position := OldPos;
      if (Stream.Size - OldPos >= SizeOf(Peek5)) then
      begin
        Stream.ReadBuffer(Peek5[0], SizeOf(Peek5));
        IsPem :=
          (Peek5[0] = '-') and (Peek5[1] = '-') and (Peek5[2] = '-') and
          (Peek5[3] = '-') and (Peek5[4] = '-');
      end;
      Stream.Position := OldPos;
    end;

    if IsPem then
    begin
      try
        if not LoadPemStreamToMemory(Stream, PEM_CERTIFICATE_HEAD,
          PEM_CERTIFICATE_TAIL, Mem, Password) then
        begin
          if Stream <> nil then
            Stream.Position := OldPos;
          Mem.LoadFromStream(Stream);
        end;
      except
        if Stream <> nil then
          Stream.Position := OldPos;
        Mem.Clear;
        Mem.LoadFromStream(Stream);
      end;
    end
    else
    begin
      if Stream <> nil then
        Stream.Position := OldPos;
      Mem.LoadFromStream(Stream);
    end;

    Reader := TCnBerReader.Create(PByte(Mem.Memory), Mem.Size, True);
    try
      Reader.ParseToTree;
    except
      on E: ECnBerException do
        Exit;
    end;

    // 畸形数据解析后可能得到空树（越界节点被拒绝），必须先检查
    // 节点数再访问，防止 Items[0] 越界导致 AV
    if Reader.TotalCount <= 0 then
      Exit;

    Root := Reader.Items[0];
    if Root.Count <> 3 then
      Exit;

    // 得到仨主要根节点
    BSCNode := Root.Items[0];
    SignAlgNode := Root.Items[1];
    SignValueNode := Root.Items[2];

    // BSC 内容
    if BSCNode.Count < 6 then
      Exit;

    // 判断 Version，可能没有
    Certificate.BasicCertificate.Version := CN_CRT_BASIC_VERSION_1;
    if (BSCNode.Items[0].BerTag = 0) and (BSCNode.Items[0].Count = 1) then
    begin
      SerialNode := BSCNode.Items[1];

      // A0 字节开头的一个节点，包含了一个 Integer 节点，不是标准包含下属的节点
      VerNode := BSCNode.Items[0].Items[0];
      Certificate.BasicCertificate.Version := VerNode.AsByte;
    end
    else
      SerialNode := BSCNode.Items[0];

    // 序列号
    SerialNum := TCnBigNumber.Create;
    try
      SerialNode.AsBigNumber(SerialNum);
      Certificate.BasicCertificate.SerialNumber := SerialNum.ToDec;
    finally
      FreeAndNil(SerialNum);
    end;

    // 基本信息中的签名算法字段
    Node := SerialNode.GetNextSibling;
    if (Node = nil) or (Node.Count < 1)
      or not ExtractCASignType(Node.Items[0], SignTypeTmp) then
        Exit;

    // CASignType 取自 TBS 内层被签名保护的字段，此后不得再被外层值覆盖
    Certificate.CASignType := SignTypeTmp;
    Certificate.IsRSA := Certificate.CASignType in RSA_CA_TYPES;

    // 解析众多其他字段
    List := TStringList.Create;
    try
      Node := Node.GetNextSibling; // 签名算法节点后的同级节点是 Issuer
      if Node = nil then Exit;

      ExtractDNValuesToList(Node, List);
      Certificate.BasicCertificate.Issuer.CountryName := List.Values[SDN_COUNTRYNAME];
      Certificate.BasicCertificate.Issuer.StateOrProvinceName := List.Values[SDN_STATEORPROVINCENAME];
      Certificate.BasicCertificate.Issuer.LocalityName := List.Values[SDN_LOCALITYNAME];
      Certificate.BasicCertificate.Issuer.OrganizationName := List.Values[SDN_ORGANIZATIONNAME];
      Certificate.BasicCertificate.Issuer.OrganizationalUnitName := List.Values[SDN_ORGANIZATIONALUNITNAME];
      Certificate.BasicCertificate.Issuer.CommonName := List.Values[SDN_COMMONNAME];
      Certificate.BasicCertificate.Issuer.EmailAddress := List.Values[SDN_EMAILADDRESS];

      Node := Node.GetNextSibling; // Issuer 节点后的同级节点是有效期
      if Node = nil then Exit;
      if Node.Count <> 2 then
        Exit;

      if not (Node.Items[0].BerTag in [CN_BER_TAG_UTCTIME,
        CN_BER_TAG_GENERALIZEDTIME]) then
        Exit;
      if not (Node.Items[1].BerTag in [CN_BER_TAG_UTCTIME,
        CN_BER_TAG_GENERALIZEDTIME]) then
        Exit;
      try
        Certificate.BasicCertificate.NotBefore.SetTimeStringWithTag(
          Node.Items[0].AsString, Node.Items[0].BerTag);
        Certificate.BasicCertificate.NotAfter.SetTimeStringWithTag(
          Node.Items[1].AsString, Node.Items[1].BerTag);
      except
        on E: ECnBerException do
          Exit;
      end;
      if Certificate.BasicCertificate.NotAfter.DateTime <
        Certificate.BasicCertificate.NotBefore.DateTime then
        Exit;

      Node := Node.GetNextSibling; // UTC Time 节点后的同级节点是 Subject
      if Node = nil then Exit;

      // 保留 Subject 的完整 DER，签发时 Issuer 必须逐字节复制上级 Subject
      SetLength(SubjectDer, Node.BerLength);
      if Node.BerLength > 0 then
        Node.CopyTLVTo(@SubjectDer[0]);
      Certificate.BasicCertificate.SubjectDer := SubjectDer;

      ExtractDNValuesToList(Node, List);
      Certificate.BasicCertificate.Subject.CountryName := List.Values[SDN_COUNTRYNAME];
      Certificate.BasicCertificate.Subject.StateOrProvinceName := List.Values[SDN_STATEORPROVINCENAME];
      Certificate.BasicCertificate.Subject.LocalityName := List.Values[SDN_LOCALITYNAME];
      Certificate.BasicCertificate.Subject.OrganizationName := List.Values[SDN_ORGANIZATIONNAME];
      Certificate.BasicCertificate.Subject.OrganizationalUnitName := List.Values
        [SDN_ORGANIZATIONALUNITNAME];
      Certificate.BasicCertificate.Subject.CommonName := List.Values[SDN_COMMONNAME];
      Certificate.BasicCertificate.Subject.EmailAddress := List.Values[SDN_EMAILADDRESS];
    finally
      List.Free;
    end;

    Node := Node.GetNextSibling; // Subject 节点后的同级节点是被签发者的公钥
    if Node = nil then Exit;

    IsRSA := False;
    if (Node.Count = 2) and (Node.Items[0].Count = 2) then
      IsRSA := CompareObjectIdentifier(Node.Items[0].Items[0],
        @CN_OID_RSAENCRYPTION_PKCS1[0], SizeOf(CN_OID_RSAENCRYPTION_PKCS1));

    IsEcc := False;
    if (Node.Count = 2) and (Node.Items[0].Count = 2) then
      IsEcc := CompareObjectIdentifier(Node.Items[0].Items[0],
        @CN_OID_EC_PUBLIC_KEY[0], SizeOf(CN_OID_EC_PUBLIC_KEY));

    if not IsRSA and not IsEcc then // 被签发者的算法不是 RSA 也不是 ECC
      Exit;

    Certificate.BasicCertificate.SubjectIsRSA := IsRSA;
    if not IsRSA then
    begin
      if Node.Items[0].Count < 2 then Exit;

      CurveType := GetCurveTypeFromOID(Node.Items[0].Items[1].BerAddress,
        Node.Items[0].Items[1].BerLength);
      if CurveType = ctCustomized then
        Exit;
      Certificate.BasicCertificate.SubjectEccCurveType := CurveType;  // 获得 ECC 曲线类型
    end;

    // 解开被签发者的公钥
    Node := Node.Items[1]; // 指向 BitString
    if Node = nil then Exit;
    if IsRSA then
    begin
      if not ExtractRSAPublicKey(Node, Certificate.BasicCertificate.SubjectRSAPublicKey)
        then
        Exit;
    end
    else
    begin
      if not ReadEccPublicKeyFromBitStringNode(Node, Certificate.BasicCertificate.SubjectEccPublicKey)
        then
        Exit;
    end;

    // 先按名字判断是否自颁发，以决定能否用被签发者公钥解出签名；
    // 最终是否自签名由验签结果决定，签名解析或验签失败不影响证书结构解析
    if Certificate.IsSelfIssued then
    begin
      ExtractOK := ExtractSignaturesByPublicKey(IsRSA, Certificate.BasicCertificate.SubjectRSAPublicKey,
        Certificate.BasicCertificate.SubjectEccPublicKey, SignAlgNode, SignValueNode,
        SignTypeTmp, Certificate.FRSADigestType, Certificate.FSignValue,
        Certificate.FDigestValue, Certificate.FSignLength, Certificate.FDigestLength);
      if ExtractOK then
      begin
        Certificate.OuterSignType := SignTypeTmp; // 外层不受签名保护的算法单独记录，不回写 CASignType

        if not IsRSA then
        begin
          // ECC 得自行计算其杂凑值
          HashStream := TMemoryStream.Create;
          P := Reader.Items[1].BerAddress;
          if CalcDigestData(P^, Reader.Items[1].BerLength, Certificate.CASignType,
            HashStream) then
          begin
{$IFDEF COMPILER5}
            CnFreeMemory(Certificate.DigestValue);
            Certificate.DigestValue := CnGetMemory(HashStream.Size);
{$ELSE}
            FreeMemory(Certificate.DigestValue);
            Certificate.DigestValue := GetMemory(HashStream.Size);
{$ENDIF}

            Certificate.DigestLength := HashStream.Size;
            Move(HashStream.Memory^, Certificate.DigestValue^, HashStream.Size);

            Certificate.EccDigestType := GetEccSignTypeFromCASignType(Certificate.CASignType);
          end;
        end;

        // 用证书自身公钥验签，失败仅表示不是自签名证书
        Certificate.FIsSelfSigned := InternalVerifySelfSignedSignature(Certificate,
          Reader.Items[1], '');
      end;

      Result := True;
    end
    else
    begin
      // 解开签名。注意证书不带签发机构的公钥，因此这儿无法解密拿到真正杂凑值
      IsRSA := (Certificate.FCASignType = ctMd5RSA) or
        (Certificate.FCASignType = ctSha1RSA) or
        (Certificate.FCASignType = ctSha256RSA);

      DummyPointer := nil;
      Result := ExtractSignaturesByPublicKey(IsRSA, nil, nil, SignAlgNode,
        SignValueNode, SignTypeTmp,
        DummyDigestType, Certificate.FSignValue, DummyPointer, Certificate.FSignLength,
        DummyInteger);

      if DummyPointer <> nil then
      begin
{$IFDEF COMPILER5}
        CnFreeMemory(DummyPointer);
{$ELSE}
        FreeMemory(DummyPointer);
{$ENDIF}
      end;

      if Result then
        Certificate.OuterSignType := SignTypeTmp; // 外层不受签名保护的算法单独记录，不回写 CASignType
    end;

    // 解开标准扩展与私有互联网扩展节点
    if Result then
    begin
      Node := (Node.Parent as TCnBerReadNode).GetNextSibling;
      // 跳过可能的 issuerUniqueID [1] 与 subjectUniqueID [2]，按显式标签 [3] 定位扩展
      while (Node <> nil) and (Node.BerTag <> CN_BER_TAG_BIT_STRING) do
        Node := Node.GetNextSibling;
      if Node <> nil then  // BITString 又无需跳过了
      begin
        Reader.ManualParseNodeData(Node);
        if Node.Count = 1 then
          Node := Node.Items[0];

        // 空扩展序列合法（生成端可能未写任何扩展），直接跳过而非拒绝
        if Node.Count > 0 then
          Result := ExtractExtensions(Node, Certificate.BasicCertificate.StandardExtension,
            Certificate.BasicCertificate.PrivateInternetExtension);
      end;
    end;
  finally
    Mem.Free;
    HashStream.Free;
    Reader.Free;
  end;
end;

{ TCnCertificate }

constructor TCnCertificate.Create;
begin
  FBasicCertificate := TCnBasicCertificate.Create;
  FIsSelfSigned := False;
end;

destructor TCnCertificate.Destroy;
begin
{$IFDEF COMPILER5}
  if FSignValue <> nil then CnFreeMemory(FSignValue);
  if FDigestValue <> nil then CnFreeMemory(FDigestValue);
{$ELSE}
  if FSignValue <> nil then FreeMemory(FSignValue);
  if FDigestValue <> nil then FreeMemory(FDigestValue);
{$ENDIF}

  FBasicCertificate.Free;
  inherited;
end;

function InternalDNValueEqual(const AValue, BValue: string): Boolean;
begin
  // DN 比较去空白且忽略大小写，宁可放宽也不能漏判合法的自签名证书
  Result := SameText(Trim(AValue), Trim(BValue));
end;

function TCnCertificate.GetIsSelfIssued: Boolean;
begin
  Result := InternalDNValueEqual(FBasicCertificate.Subject.CountryName,
    FBasicCertificate.Issuer.CountryName)
    and InternalDNValueEqual(FBasicCertificate.Subject.StateOrProvinceName,
      FBasicCertificate.Issuer.StateOrProvinceName)
    and InternalDNValueEqual(FBasicCertificate.Subject.LocalityName,
      FBasicCertificate.Issuer.LocalityName)
    and InternalDNValueEqual(FBasicCertificate.Subject.OrganizationName,
      FBasicCertificate.Issuer.OrganizationName)
    and InternalDNValueEqual(FBasicCertificate.Subject.OrganizationalUnitName,
      FBasicCertificate.Issuer.OrganizationalUnitName)
    and InternalDNValueEqual(FBasicCertificate.Subject.CommonName,
      FBasicCertificate.Issuer.CommonName)
    and InternalDNValueEqual(FBasicCertificate.Subject.EmailAddress,
      FBasicCertificate.Issuer.EmailAddress);
end;

function TCnCertificate.ToString: string;
begin
  if FIsSelfSigned then
    Result := 'Self-Signature '
  else if IsSelfIssued then
    Result := 'Self-Issued (Not Verified) '
  else
    Result := '';
  Result := Result + FBasicCertificate.ToString;
  Result := Result + SCRLF + 'CA Signature Type: ' + GetCASignNameFromSignType(FCASignType);
  Result := Result + SCRLF + 'Signature: ' + DataToHex(FSignValue, FSignLength);
  if FDigestValue <> nil then
  begin
    if FIsRSA then
      Result := Result + SCRLF + 'Hash: ' + GetRSADigestNameFromSignDigestType(FRSADigestType)
    else
      Result := Result + SCRLF + 'Hash: ' + GetEccDigestNameFromSignDigestType(FEccDigestType);
    Result := Result + SCRLF + 'Digest: ' + DataToHex(FDigestValue, FDigestLength);
  end
  else
    Result := Result + SCRLF + '<No Digest>';
end;

{ TCnRSABasicCertificate }

constructor TCnBasicCertificate.Create;
begin
  FNotBefore := TCnUTCTime.Create;
  FNotAfter := TCnUTCTime.Create;
  FIssuer := TCnCertificateIssuerInfo.Create;
  FSubject := TCnCertificateSubjectInfo.Create;
  FSubjectRSAPublicKey := TCnRSAPublicKey.Create;
  FSubjectEccPublicKey := TCnEccPublicKey.Create;
  FStandardExtension := TCnCertificateStandardExtensions.Create;
  FPrivateInternetExtension := TCnCertificatePrivateInternetExtensions.Create;
end;

destructor TCnBasicCertificate.Destroy;
begin
  FPrivateInternetExtension.Free;
  FStandardExtension.Free;
  FIssuer.Free;
  FSubjectEccPublicKey.Free;
  FSubjectRSAPublicKey.Free;
  FSubject.Free;
  FNotBefore.Free;
  FNotAfter.Free;
  inherited;
end;

function TCnBasicCertificate.ToString: string;
begin
  Result := 'Version: ' + IntToStr(FVersion);
  Result := Result + SCRLF + 'SerialNumber: ' + FSerialNumber;
  Result := Result + SCRLF + 'Issuer: ';
  Result := Result + SCRLF + FIssuer.ToString;
  Result := Result + SCRLF + 'IssuerUniqueID: ' + FIssuerUniqueID;
  Result := Result + SCRLF + 'Validity From: ' + DateTimeToStr(FNotBefore.DateTime)
    + ' To: ' + DateTimeToStr(FNotAfter.DateTime);
  Result := Result + SCRLF + 'Subject: ';
  Result := Result + SCRLF + FSubject.ToString;
  Result := Result + SCRLF + 'SubjectUniqueID: ' + FSubjectUniqueID;
  if FSubjectIsRSA then
  begin
    Result := Result + SCRLF + 'Subject RSA Public Key Modulus: ' +
      SubjectRSAPublicKey.PubKeyProduct.ToDec;
    Result := Result + SCRLF + 'Subject RSA Public Key Exponent: ' +
      SubjectRSAPublicKey.PubKeyExponent.ToDec;
  end
  else
  begin
    Result := Result + SCRLF + 'Subject ECC Public Key: ' + SubjectEccPublicKey.ToString;
    Result := Result + SCRLF + 'Subject ECC CurveType: ' + GetEnumName(TypeInfo(TCnEccCurveType),
      Ord(SubjectEccCurveType));
  end;
  Result := Result + SCRLF + FStandardExtension.ToString;
  Result := Result + SCRLF + FPrivateInternetExtension.ToString;
end;

{ TCnCertificatePrivateInternetExtensions }

function TCnCertificatePrivateInternetExtensions.ToString: string;
begin
  Result := 'AuthorityInformationAccess Ocsp: ' + FAuthorityInformationAccessOcsp;
  Result := Result + SCRLF + 'AuthorityInformationAccess CaIssusers: ' +
    FAuthorityInformationAccessCaIssuers;
end;

{ TCnCertificateStandardExtensions }

constructor TCnCertificateStandardExtensions.Create;
begin
  inherited;
  FSubjectAltName := TStringList.Create;
  FIssuerAltName := TStringList.Create;
  FCRLDistributionPoints := TStringList.Create;
end;

destructor TCnCertificateStandardExtensions.Destroy;
begin
  FCRLDistributionPoints.Free;
  FIssuerAltName.Free;
  FSubjectAltName.Free;
  inherited;
end;

function TCnCertificateStandardExtensions.ToString: string;
var
  SetVal: Integer;
begin
  SetVal := 0;
  Move(FKeyUsage, SetVal, SizeOf(FKeyUsage));
  Result := 'Standard Extension Key Usage: ' + IntToHex(SetVal, 2);
  SetVal := 0;
  Move(FExtendedKeyUsage, SetVal, SizeOf(FExtendedKeyUsage));
  Result := Result + SCRLF + 'Extended Key Usage: ' + IntToHex(SetVal, 2);
  Result := Result + SCRLF + 'Basic Constraints is CA: ' + InttoStr(Integer(FBasicConstraintsCA));
  Result := Result + SCRLF + 'Basic Constraints Path Len: ' + InttoStr(FBasicConstraintsPathLen);
  Result := Result + SCRLF + 'Authority Key Identifier: ' + DataToHex(Pointer(FAuthorityKeyIdentifier),
    Length(FAuthorityKeyIdentifier));
  Result := Result + SCRLF + 'Subject Key Identifier: ' + DataToHex(Pointer(FSubjectKeyIdentifier),
    Length(FSubjectKeyIdentifier));
  Result := Result + SCRLF + 'Subject Alternative Names: ' + SCRLF + FSubjectAltName.Text;
  Result := Result + SCRLF + 'Issuer Alternative Names: ' + SCRLF + FIssuerAltName.Text;
  Result := Result + SCRLF + 'CRL Distribution Points: ' + SCRLF +
    FCRLDistributionPoints.Text;
end;

function CnCANewSelfSignedCertificate(PrivateKey: TCnRSAPrivateKey; PublicKey:
  TCnRSAPublicKey; const OutCRTFile: string; const CountryName: string; const
  StateOrProvinceName: string; const LocalityName: string; const
  OrganizationName: string; const OrganizationalUnitName: string; const
  CommonName: string; const EmailAddress: string; const IntSerialNum: string;
  NotBefore, NotAfter: TDateTime; CASignType: TCnCASignType): Boolean;
var
  Stream: TMemoryStream;
begin
  Result := False;
  if NotAfter <= NotBefore then
    Exit;
  if (PrivateKey = nil) or (PublicKey = nil) or (OutCRTFile = '') then
    Exit;

  if (Length(CountryName) <> 2) or (StateOrProvinceName = '') or (LocalityName = '')
    or (OrganizationName = '') or (OrganizationalUnitName = '') or (CommonName = '')
    or (EmailAddress = '') or (IntSerialNum = '') then
    Exit;

  Stream := TMemoryStream.Create;
  try
    Result := CnCANewSelfSignedCertificateStream(PrivateKey, PublicKey, Stream,
      CountryName, StateOrProvinceName, LocalityName, OrganizationName, OrganizationalUnitName,
      CommonName, EmailAddress, IntSerialNum, NotBefore, NotAfter, CASignType);

    if Result then
      Result := SaveMemoryToPemFile(OutCRTFile, PEM_CERTIFICATE_HEAD,
        PEM_CERTIFICATE_TAIL, Stream);
  finally
    Stream.Free;
  end;
end;

function CnCANewSelfSignedCertificateStream(PrivateKey: TCnRSAPrivateKey; PublicKey:
  TCnRSAPublicKey; OutCRTStream: TStream; const CountryName: string; const
  StateOrProvinceName: string; const LocalityName: string; const
  OrganizationName: string; const OrganizationalUnitName: string; const
  CommonName: string; const EmailAddress: string; const IntSerialNum: string;
  NotBefore: TDateTime; NotAfter: TDateTime; CASignType: TCnCASignType): Boolean;
var
  Writer: TCnBerWriter;
  Root, BasicNode, SubjectNode: TCnBerWriteNode;
  ValidNode, PubNode, IssuerNode, Node: TCnBerWriteNode;
  UTCTime: TCnUTCTime;
begin
  Result := False;
  if NotAfter <= NotBefore then
    Exit;

  if (PrivateKey = nil) or (PublicKey = nil) or (OutCRTStream = nil) then
    Exit;

  if (Length(CountryName) <> 2) or (StateOrProvinceName = '') or (LocalityName = '')
    or (OrganizationName = '') or (OrganizationalUnitName = '') or (CommonName = '')
    or (EmailAddress = '') or (IntSerialNum = '') then
    Exit;

  Writer := nil;
  UTCTime := nil;

  try
    Writer := TCnBerWriter.Create;
    Root := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE);
    BasicNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, Root);

    // 写序列号
    if not AddSerialNumberToWriter(Writer, IntSerialNum, BasicNode) then
      Exit;

    // 写算法
    Node := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    AddCASignTypeOIDNodeToWriter(Writer, CASignType, Node);
    Writer.AddNullNode(Node);

    IssuerNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    ValidNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    SubjectNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    PubNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);

    // 写签发者
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_COUNTRYNAME[0], SizeOf(OID_DN_COUNTRYNAME),
      CountryName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_STATEORPROVINCENAME[0],
      SizeOf(OID_DN_STATEORPROVINCENAME), StateOrProvinceName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_LOCALITYNAME[0], SizeOf(OID_DN_LOCALITYNAME),
      LocalityName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_ORGANIZATIONNAME[0],
      SizeOf(OID_DN_ORGANIZATIONNAME), OrganizationName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_ORGANIZATIONALUNITNAME[0],
      SizeOf(OID_DN_ORGANIZATIONALUNITNAME), OrganizationalUnitName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_COMMONNAME[0], SizeOf(OID_DN_COMMONNAME),
      CommonName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_EMAILADDRESS[0], SizeOf(OID_DN_EMAILADDRESS),
      EmailAddress, CN_BER_TAG_IA5STRING);

    // 写有效时间
    UTCTime := TCnUTCTime.Create;
    UTCTime.SetDateTime(NotBefore);
    AddTimeNodeToWriter(Writer, ValidNode, UTCTime);
    UTCTime.SetDateTime(NotAfter);
    AddTimeNodeToWriter(Writer, ValidNode, UTCTime);

    // 写被签发者
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_COUNTRYNAME[0], SizeOf(OID_DN_COUNTRYNAME),
      CountryName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_STATEORPROVINCENAME[0],
      SizeOf(OID_DN_STATEORPROVINCENAME), StateOrProvinceName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_LOCALITYNAME[0], SizeOf(OID_DN_LOCALITYNAME),
      LocalityName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_ORGANIZATIONNAME[0],
      SizeOf(OID_DN_ORGANIZATIONNAME), OrganizationName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_ORGANIZATIONALUNITNAME[0],
      SizeOf(OID_DN_ORGANIZATIONALUNITNAME), OrganizationalUnitName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_COMMONNAME[0], SizeOf(OID_DN_COMMONNAME),
      CommonName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_EMAILADDRESS[0], SizeOf(OID_DN_EMAILADDRESS),
      EmailAddress, CN_BER_TAG_IA5STRING);

    // 写公钥节点内容
    WriteRSAPublicKeyToNode(Writer, PubNode, PublicKey);

    // 计算并写签名值
    if not GenerateRSASignatureNode(Writer, Root, BasicNode, PrivateKey, CASignType) then
      Exit;

    // 保存
    Writer.SaveToStream(OutCRTStream);
    Result := True;
  finally
    Writer.Free;
    UTCTime.Free;
  end;
end;

function CnCANewSelfSignedCertificate(PrivateKey: TCnEccPrivateKey; PublicKey:
  TCnEccPublicKey; CurveType: TCnEccCurveType; const OutCRTFile: string; const
  CountryName: string; const StateOrProvinceName: string; const LocalityName:
  string; const OrganizationName: string; const OrganizationalUnitName: string;
  const CommonName: string; const EmailAddress: string; const IntSerialNum:
  string; NotBefore, NotAfter: TDateTime; CASignType: TCnCASignType; const UserID: AnsiString): Boolean;
var
  Stream: TMemoryStream;
begin
  Result := False;
  if NotAfter <= NotBefore then
    Exit;
  if CurveType = ctCustomized then
    Exit;

  if (PrivateKey = nil) or (PublicKey = nil) or (OutCRTFile = '') then
    Exit;

  if (Length(CountryName) <> 2) or (StateOrProvinceName = '') or (LocalityName = '')
    or (OrganizationName = '') or (OrganizationalUnitName = '') or (CommonName = '')
    or (EmailAddress = '') or (IntSerialNum = '') then
    Exit;

  Stream := TMemoryStream.Create;
  try
    Result := CnCANewSelfSignedCertificateStream(PrivateKey, PublicKey, CurveType, Stream,
      CountryName, StateOrProvinceName, LocalityName, OrganizationName, OrganizationalUnitName,
      CommonName, EmailAddress, IntSerialNum, NotBefore, NotAfter, CASignType, UserID);

    if Result then
      Result := SaveMemoryToPemFile(OutCRTFile, PEM_CERTIFICATE_HEAD,
        PEM_CERTIFICATE_TAIL, Stream);
  finally
    Stream.Free;
  end;
end;

function CnCANewSelfSignedCertificateStream(PrivateKey: TCnEccPrivateKey; PublicKey:
  TCnEccPublicKey; CurveType: TCnEccCurveType; OutCRTStream: TStream; const
  CountryName: string; const StateOrProvinceName: string; const LocalityName:
  string; const OrganizationName: string; const OrganizationalUnitName: string;
  const CommonName: string; const EmailAddress: string; const IntSerialNum:
  string; NotBefore: TDateTime; NotAfter: TDateTime; CASignType: TCnCASignType; const UserID: AnsiString): Boolean;
var
  Writer: TCnBerWriter;
  Root, BasicNode, SubjectNode: TCnBerWriteNode;
  ValidNode, PubNode, IssuerNode, Node: TCnBerWriteNode;
  UTCTime: TCnUTCTime;
begin
  Result := False;
  if NotAfter <= NotBefore then
    Exit;
  if CurveType = ctCustomized then
    Exit;

  if (PrivateKey = nil) or (PublicKey = nil) or (OutCRTStream = nil) then
    Exit;

  if (Length(CountryName) <> 2) or (StateOrProvinceName = '') or (LocalityName = '')
    or (OrganizationName = '') or (OrganizationalUnitName = '') or (CommonName = '')
    or (EmailAddress = '') or (IntSerialNum = '') then
    Exit;

  Writer := nil;
  UTCTime := nil;

  try
    Writer := TCnBerWriter.Create;
    Root := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE);
    BasicNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, Root);

    // 写序列号
    if not AddSerialNumberToWriter(Writer, IntSerialNum, BasicNode) then
      Exit;

    // 写算法
    Node := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    AddCASignTypeOIDNodeToWriter(Writer, CASignType, Node);
    Writer.AddNullNode(Node);

    IssuerNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    ValidNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    SubjectNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    PubNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);

    // 写签发者
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_COUNTRYNAME[0], SizeOf(OID_DN_COUNTRYNAME),
      CountryName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_STATEORPROVINCENAME[0],
      SizeOf(OID_DN_STATEORPROVINCENAME), StateOrProvinceName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_LOCALITYNAME[0], SizeOf(OID_DN_LOCALITYNAME),
      LocalityName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_ORGANIZATIONNAME[0],
      SizeOf(OID_DN_ORGANIZATIONNAME), OrganizationName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_ORGANIZATIONALUNITNAME[0],
      SizeOf(OID_DN_ORGANIZATIONALUNITNAME), OrganizationalUnitName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_COMMONNAME[0], SizeOf(OID_DN_COMMONNAME),
      CommonName);
    AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_EMAILADDRESS[0], SizeOf(OID_DN_EMAILADDRESS),
      EmailAddress, CN_BER_TAG_IA5STRING);

    // 写有效时间
    UTCTime := TCnUTCTime.Create;
    UTCTime.SetDateTime(NotBefore);
    AddTimeNodeToWriter(Writer, ValidNode, UTCTime);
    UTCTime.SetDateTime(NotAfter);
    AddTimeNodeToWriter(Writer, ValidNode, UTCTime);

    // 写被签发者
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_COUNTRYNAME[0], SizeOf(OID_DN_COUNTRYNAME),
      CountryName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_STATEORPROVINCENAME[0],
      SizeOf(OID_DN_STATEORPROVINCENAME), StateOrProvinceName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_LOCALITYNAME[0], SizeOf(OID_DN_LOCALITYNAME),
      LocalityName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_ORGANIZATIONNAME[0],
      SizeOf(OID_DN_ORGANIZATIONNAME), OrganizationName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_ORGANIZATIONALUNITNAME[0],
      SizeOf(OID_DN_ORGANIZATIONALUNITNAME), OrganizationalUnitName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_COMMONNAME[0], SizeOf(OID_DN_COMMONNAME),
      CommonName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_EMAILADDRESS[0], SizeOf(OID_DN_EMAILADDRESS),
      EmailAddress, CN_BER_TAG_IA5STRING);

    // 写公钥节点内容
    if not WriteEccPublicKeyToNode(Writer, PubNode, PublicKey, CurveType) then
      Exit;

    // 计算并写签名值
    if not GenerateEccSignatureNode(Writer, Root, BasicNode, PrivateKey,
      CurveType, CASignType, UserID) then
      Exit;

    // 保存
    Writer.SaveToStream(OutCRTStream);
    Result := True;
  finally
    Writer.Free;
    UTCTime.Free;
  end;
end;

{
   用 RSA CRT 证书签发 CSR 请求生成子证书 CRT。客户端证书文件中先写签发者再写被签发者
}
function CnCASignCertificate(PrivateKey: TCnRSAPrivateKey; const CRTFile: string;
  const CSRFile: string; const OutCRTFile: string; const IntSerialNum: string;
  NotBefore, NotAfter: TDateTime; CASignType: TCnCASignType): Boolean;
var
  CRTStream, CSRStream, OutCRTStream: TMemoryStream;
begin
  Result := False;
  if (OutCRTFile = '') or not FileExists(CRTFile) or not FileExists(CSRFile) then
    Exit;

  CRTStream := TMemoryStream.Create;
  CSRStream := TMemoryStream.Create;
  OutCRTStream := TMemoryStream.Create;
  try
    try
      CRTStream.LoadFromFile(CRTFile);
      CSRStream.LoadFromFile(CSRFile);
    except
      Exit;
    end;

    if not CnCASignCertificateStream(PrivateKey, CRTStream, CSRStream,
      OutCRTStream, IntSerialNum, NotBefore, NotAfter, CASignType) then
      Exit;

    OutCRTStream.Position := 0;
    try
      OutCRTStream.SaveToFile(OutCRTFile);
    except
      Exit;
    end;

    Result := True;
  finally
    OutCRTStream.Free;
    CSRStream.Free;
    CRTStream.Free;
  end;
end;

function CnCASignCertificateStream(PrivateKey: TCnRSAPrivateKey; CRTStream:
  TStream; CSRStream: TStream; OutCRTStream: TStream; const IntSerialNum: string;
  NotBefore, NotAfter: TDateTime; CASignType: TCnCASignType): Boolean;
var
  Writer: TCnBerWriter;
  Root, BasicNode, SubjectNode: TCnBerWriteNode;
  ValidNode, PubNode, IssuerNode, Node: TCnBerWriteNode;
  UTCTime: TCnUTCTime;
  Stream: TMemoryStream;
  CSR: TCnCertificateRequest;
  CRT: TCnCertificate;
begin
  Result := False;
  if (PrivateKey = nil) or (CRTStream = nil) or (CSRStream = nil) or
    (OutCRTStream = nil) then
    Exit;

  if not (CASignType in RSA_CA_TYPES) then
    Exit;

  if NotAfter <= NotBefore then
    Exit;

  CSR := nil;
  CRT := nil;
  Writer := nil;
  UTCTime := nil;
  Stream := nil;

  try
    CSR := TCnCertificateRequest.Create;
    CSRStream.Position := 0;
    if not CnCAVerifyCertificateSignRequestStream(CSRStream) then
      Exit;
    CSRStream.Position := 0;
    if not CnCALoadCertificateSignRequestFromStream(CSRStream, CSR) then
      Exit;

    CRT := TCnCertificate.Create;
    CRTStream.Position := 0;
    if not CnCALoadCertificateFromStream(CRTStream, CRT) then
      Exit;

    if not InternalCertificateCanSign(CRT) then
      Exit;

    Writer := TCnBerWriter.Create;
    Root := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE);
    BasicNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, Root);

    // 写序列号
    if not AddSerialNumberToWriter(Writer, IntSerialNum, BasicNode) then
      Exit;

    // 写算法。这个值或许取决于 CRT 对应的 Key 类型而无需单独参数传入？
    Node := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    AddCASignTypeOIDNodeToWriter(Writer, CASignType, Node);
    Writer.AddNullNode(Node);

    AddIssuerFromSubjectDer(Writer, BasicNode, CRT.BasicCertificate.SubjectDer, IssuerNode);
    ValidNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    SubjectNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    PubNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);

    // 写签发者
    if IssuerNode <> nil then
    begin
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_COUNTRYNAME[0],
        SizeOf(OID_DN_COUNTRYNAME), CRT.BasicCertificate.Subject.CountryName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_STATEORPROVINCENAME[0],
        SizeOf(OID_DN_STATEORPROVINCENAME), CRT.BasicCertificate.Subject.StateOrProvinceName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_LOCALITYNAME[0],
        SizeOf(OID_DN_LOCALITYNAME), CRT.BasicCertificate.Subject.LocalityName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_ORGANIZATIONNAME[0],
        SizeOf(OID_DN_ORGANIZATIONNAME), CRT.BasicCertificate.Subject.OrganizationName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_ORGANIZATIONALUNITNAME[0],
        SizeOf(OID_DN_ORGANIZATIONALUNITNAME), CRT.BasicCertificate.Subject.OrganizationalUnitName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_COMMONNAME[0],
        SizeOf(OID_DN_COMMONNAME), CRT.BasicCertificate.Subject.CommonName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_EMAILADDRESS[0],
        SizeOf(OID_DN_EMAILADDRESS), CRT.BasicCertificate.Subject.EmailAddress, CN_BER_TAG_IA5STRING);
    end;

    // 写有效时间
    UTCTime := TCnUTCTime.Create;
    UTCTime.SetDateTime(NotBefore);
    AddTimeNodeToWriter(Writer, ValidNode, UTCTime);
    UTCTime.SetDateTime(NotAfter);
    AddTimeNodeToWriter(Writer, ValidNode, UTCTime);

    // 写被签发者
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_COUNTRYNAME[0],
      SizeOf(OID_DN_COUNTRYNAME), CSR.CertificateRequestInfo.CountryName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_STATEORPROVINCENAME[0],
      SizeOf(OID_DN_STATEORPROVINCENAME), CSR.CertificateRequestInfo.StateOrProvinceName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_LOCALITYNAME[0],
      SizeOf(OID_DN_LOCALITYNAME), CSR.CertificateRequestInfo.LocalityName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_ORGANIZATIONNAME[0],
      SizeOf(OID_DN_ORGANIZATIONNAME), CSR.CertificateRequestInfo.OrganizationName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_ORGANIZATIONALUNITNAME[0],
      SizeOf(OID_DN_ORGANIZATIONALUNITNAME), CSR.CertificateRequestInfo.OrganizationalUnitName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_COMMONNAME[0],
      SizeOf(OID_DN_COMMONNAME), CSR.CertificateRequestInfo.CommonName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_EMAILADDRESS[0],
      SizeOf(OID_DN_EMAILADDRESS), CSR.CertificateRequestInfo.EmailAddress, CN_BER_TAG_IA5STRING);

    // 写被签发者的公钥节点内容，兼容被签发者 RSA/ECC 的情形
    if CSR.IsRSA then
      WriteRSAPublicKeyToNode(Writer, PubNode, CSR.RSAPublicKey)
    else
      WriteEccPublicKeyToNode(Writer, PubNode, CSR.EccPublicKey, CSR.EccCurveType);

    // 计算并写签名值
    if not GenerateRSASignatureNode(Writer, Root, BasicNode, PrivateKey, CASignType) then
      Exit;

    // 保存
    Stream := TMemoryStream.Create;
    Writer.SaveToStream(Stream);
    Result := SaveMemoryToPemStream(OutCRTStream, PEM_CERTIFICATE_HEAD,
      PEM_CERTIFICATE_TAIL, Stream);
  finally
    Writer.Free;
    Stream.Free;
    UTCTime.Free;
    CSR.Free;
    CRT.Free;
  end;
end;

{
   用 ECC CRT 证书签发 CSR 请求生成子证书 CRT。客户端证书文件中先写签发者再写被签发者
}
function CnCASignCertificate(PrivateKey: TCnEccPrivateKey; CurveType:
  TCnEccCurveType; const CRTFile: string; const CSRFile: string; const
  OutCRTFile: string; const IntSerialNum: string; NotBefore, NotAfter: TDateTime;
  CASignType: TCnCASignType; const UserID: AnsiString): Boolean;
var
  CRTStream, CSRStream, OutCRTStream: TMemoryStream;
begin
  Result := False;
  if (OutCRTFile = '') or not FileExists(CRTFile) or not FileExists(CSRFile) then
    Exit;

  CRTStream := TMemoryStream.Create;
  CSRStream := TMemoryStream.Create;
  OutCRTStream := TMemoryStream.Create;
  try
    try
      CRTStream.LoadFromFile(CRTFile);
      CSRStream.LoadFromFile(CSRFile);
    except
      Exit;
    end;

    if not CnCASignCertificateStream(PrivateKey, CurveType, CRTStream,
      CSRStream, OutCRTStream, IntSerialNum, NotBefore, NotAfter, CASignType, UserID) then
      Exit;

    OutCRTStream.Position := 0;
    try
      OutCRTStream.SaveToFile(OutCRTFile);
    except
      Exit;
    end;

    Result := True;
  finally
    OutCRTStream.Free;
    CSRStream.Free;
    CRTStream.Free;
  end;
end;

function CnCASignCertificateStream(PrivateKey: TCnEccPrivateKey; CurveType:
  TCnEccCurveType; CRTStream: TStream; CSRStream: TStream; OutCRTStream: TStream;
  const IntSerialNum: string; NotBefore, NotAfter: TDateTime; CASignType:
  TCnCASignType; const UserID: AnsiString): Boolean;
var
  Writer: TCnBerWriter;
  Root, BasicNode, SubjectNode: TCnBerWriteNode;
  ValidNode, PubNode, IssuerNode, Node: TCnBerWriteNode;
  UTCTime: TCnUTCTime;
  Stream: TMemoryStream;
  CSR: TCnCertificateRequest;
  CRT: TCnCertificate;
begin
  Result := False;
  if (PrivateKey = nil) or (CRTStream = nil) or (CSRStream = nil) or
    (OutCRTStream = nil) then
    Exit;

  if not (CASignType in ECC_CA_TYPES) then
    Exit;

  if NotAfter <= NotBefore then
    Exit;

  CSR := nil;
  CRT := nil;
  Writer := nil;
  UTCTime := nil;
  Stream := nil;

  try
    CSR := TCnCertificateRequest.Create;
    CSRStream.Position := 0;
    if not CnCAVerifyCertificateSignRequestStream(CSRStream) then
      Exit;
    CSRStream.Position := 0;
    if not CnCALoadCertificateSignRequestFromStream(CSRStream, CSR) then
      Exit;

    CRT := TCnCertificate.Create;
    CRTStream.Position := 0;
    if not CnCALoadCertificateFromStream(CRTStream, CRT) then
      Exit;

    if not InternalCertificateCanSign(CRT) then
      Exit;

    Writer := TCnBerWriter.Create;
    Root := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE);
    BasicNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, Root);

    // 写序列号
    if not AddSerialNumberToWriter(Writer, IntSerialNum, BasicNode) then
      Exit;

    // 写算法。这个值或许取决于 CRT 对应的 Key 类型而无需单独参数传入？
    Node := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    AddCASignTypeOIDNodeToWriter(Writer, CASignType, Node);
    Writer.AddNullNode(Node);

    AddIssuerFromSubjectDer(Writer, BasicNode, CRT.BasicCertificate.SubjectDer, IssuerNode);
    ValidNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    SubjectNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);
    PubNode := Writer.AddContainerNode(CN_BER_TAG_SEQUENCE, BasicNode);

    // 写签发者
    if IssuerNode <> nil then
    begin
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_COUNTRYNAME[0],
        SizeOf(OID_DN_COUNTRYNAME), CRT.BasicCertificate.Subject.CountryName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_STATEORPROVINCENAME[0],
        SizeOf(OID_DN_STATEORPROVINCENAME), CRT.BasicCertificate.Subject.StateOrProvinceName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_LOCALITYNAME[0],
        SizeOf(OID_DN_LOCALITYNAME), CRT.BasicCertificate.Subject.LocalityName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_ORGANIZATIONNAME[0],
        SizeOf(OID_DN_ORGANIZATIONNAME), CRT.BasicCertificate.Subject.OrganizationName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_ORGANIZATIONALUNITNAME[0],
        SizeOf(OID_DN_ORGANIZATIONALUNITNAME), CRT.BasicCertificate.Subject.OrganizationalUnitName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_COMMONNAME[0],
        SizeOf(OID_DN_COMMONNAME), CRT.BasicCertificate.Subject.CommonName);
      AddDNOidValueToWriter(Writer, IssuerNode, @OID_DN_EMAILADDRESS[0],
        SizeOf(OID_DN_EMAILADDRESS), CRT.BasicCertificate.Subject.EmailAddress, CN_BER_TAG_IA5STRING);
    end;

    // 写有效时间
    UTCTime := TCnUTCTime.Create;
    UTCTime.SetDateTime(NotBefore);
    AddTimeNodeToWriter(Writer, ValidNode, UTCTime);
    UTCTime.SetDateTime(NotAfter);
    AddTimeNodeToWriter(Writer, ValidNode, UTCTime);

    // 写被签发者
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_COUNTRYNAME[0],
      SizeOf(OID_DN_COUNTRYNAME), CSR.CertificateRequestInfo.CountryName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_STATEORPROVINCENAME[0],
      SizeOf(OID_DN_STATEORPROVINCENAME), CSR.CertificateRequestInfo.StateOrProvinceName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_LOCALITYNAME[0],
      SizeOf(OID_DN_LOCALITYNAME), CSR.CertificateRequestInfo.LocalityName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_ORGANIZATIONNAME[0],
      SizeOf(OID_DN_ORGANIZATIONNAME), CSR.CertificateRequestInfo.OrganizationName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_ORGANIZATIONALUNITNAME[0],
      SizeOf(OID_DN_ORGANIZATIONALUNITNAME), CSR.CertificateRequestInfo.OrganizationalUnitName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_COMMONNAME[0],
      SizeOf(OID_DN_COMMONNAME), CSR.CertificateRequestInfo.CommonName);
    AddDNOidValueToWriter(Writer, SubjectNode, @OID_DN_EMAILADDRESS[0],
      SizeOf(OID_DN_EMAILADDRESS), CSR.CertificateRequestInfo.EmailAddress, CN_BER_TAG_IA5STRING);

    // 写被签发者的公钥节点内容，兼容被签发者 RSA/ECC 的情形
    if CSR.IsRSA then
      WriteRSAPublicKeyToNode(Writer, PubNode, CSR.RSAPublicKey)
    else
      WriteEccPublicKeyToNode(Writer, PubNode, CSR.EccPublicKey, CSR.EccCurveType);

    // 计算并写签名值
    if not GenerateEccSignatureNode(Writer, Root, BasicNode, PrivateKey,
      CurveType, CASignType, UserID) then
      Exit;

    // 保存
    Stream := TMemoryStream.Create;
    Writer.SaveToStream(Stream);
    Result := SaveMemoryToPemStream(OutCRTStream, PEM_CERTIFICATE_HEAD,
      PEM_CERTIFICATE_TAIL, Stream);
  finally
    Writer.Free;
    Stream.Free;
    UTCTime.Free;
    CSR.Free;
    CRT.Free;
  end;
end;

end.

