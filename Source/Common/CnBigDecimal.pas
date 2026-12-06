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

unit CnBigDecimal;
{* |<PRE>
================================================================================
* 软件名称：开发包基础库
* 单元名称：无限精度浮点数实现单元
* 单元作者：CnPack 开发组
* 备    注：本单元实现了基于十进制的无限精度浮点数类 TCnBigDecimal 与基于二进制
*           的无限精度浮点数类 TCnBigBinary。两者 均用大整数 TCnBigNumber 表示有效数字，
*           用 Integer 表示正负指数，所不同的是底分别为 10 和 2。
*
*           部分实现参考了 Rudy Velthuis 的 BigDecimal 以及 Java 中的 BigDecimal。
* 开发平台：Win 7 + Delphi 5.0
* 兼容测试：暂未进行
* 本 地 化：该单元无需本地化处理
* 修改记录：2026.10.17 V1.5
*               BigDecimalCompare/BigBinaryCompare 的 Extended 重载支持 Inf 比较，+Inf/-Inf 直接返回 -1/+1，不再抛 EInvalidOp
*           2026.10.14 V1.4
*               BigDecimal 与 BigBinary 转浮点数时支持非规格化数与溢出，尾数按 IEEE754
*               规则做最近舍入（半到偶）；修正舍入进位归一化时把指数多加了 1 的问题
*           2024.12.05 V1.3
*               去掉一批无用的 const 声明并调整注释
*           2021.12.05 V1.3
*               增加与 TCnBigRational 互相转换的函数以及求平方根的函数
*           2021.09.05 V1.2
*               增加一批 TCnBigBinary 操作函数
*           2020.07.08 V1.1
*               实现基于二进制的浮点数 TCnBigBinary
*           2020.06.25 V1.0
*               创建单元
================================================================================
|</PRE>}

interface

{$I CnPack.inc}

uses
  SysUtils, Classes, SysConst, Contnrs,
  CnNative, CnFloat, CnContainers, CnBigRational, CnBigNumber;

const
  CN_BIG_DECIMAL_DEFAULT_PRECISION = 12;
  {* 大十进制浮点数小数点后的默认精度}

  CN_BIG_BINARY_DEFAULT_PRECISION  = 32;
  {* 大二进制浮点数小数点后的默认精度}

  CN_BIG_DECIMAL_DEFAULT_DIGITS    = 20;
  {* 大十进制浮点数转换为小数时默认保留的位数}

  CN_SQRT_DEFAULT_ROUND_COUNT      = 10;
  {* 大十进制浮点数求平方根时默认迭代的次数}

type
  ECnBigDecimalException = class(Exception);
  {* 大十进制浮点数相关异常}

  TCnBigRoundMode = (drAwayFromZero, drTowardsZero, drCeilingToInfinite,
    drFloorToNegInfinite, drRound, dr465RoundEven);
  {* 大十进制浮点数取整的模式，十进制包括六种，不处理四舍六入五成单的特殊需求，二进制包括前五种。
     注意：四舍五入的入只有入至绝对值大的情况，没有正负无穷的情况，因为舍动作必然是往绝对值小的数取。

     枚举值：
       drAwayFromZero                     - 往绝对值大的数取
       drTowardsZero                      - 往绝对值小的数取，等于只留整数部分的 Trunc
       drCeilingToInfinite                - 往正无穷大取
       drFloorToNegInfinite               - 往负无穷大取
       drRound                            - 四舍五入（二进制模式下是 0 舍 1 入）、入至绝对值大的数
       dr465RoundEven                     - 四舍六入五成双（不支持二进制模式）、入至绝对值大的数
  }


  TCnBigDecimal = class(TPersistent)
  {* 大十进制浮点数实现类，用 CnBigNumber 保存有效数字，用 Integer 保存指数也就是小数点位置
     FScale 代表小数点离有效数字最右边的位置，往左为正，往右为负，
     正时简而言之就是小数点后有 FScale 位，负时简而言之还要加 -FScale 个 0}
  private
    FValue: TCnBigNumber;
    FScale: Integer;                 // 精确值为 FValue / (10^FScale)
    function GetDecString: string;
    function GetDebugDump: string;
  protected
    procedure AssignTo(Dest: TPersistent); override;
    {* 内部赋值}
  public
    constructor Create; virtual;
    {* 构造函数}
    destructor Destroy; override;
    {* 析构函数}

    procedure Clear;
    {* 安全清除内容，值也会变为 0}

    procedure SetZero;
    {* 设置成 0}
    procedure SetOne;
    {* 设置成 1}
    procedure SetNegative(Neg: Boolean);
    {* 设置是否负数。

       参数：
         Neg: Boolean                     - 设置是否负数

       返回值：（无）
    }

    procedure Negate;
    {* 设置为相反数}

    function SetWord(W: Cardinal): Boolean;
    {* 设置为一个 32 位无符号整数。

       参数：
         W: Cardinal                      - 待设置的 32 位无符号整数

       返回值：Boolean                    - 返回设置是否成功
    }

    function SetInt64(W: Int64): Boolean;
    {* 设置为一个 64 位有符号整数。

       参数：
         W: Int64                         - 待设置的 64 位有符号整数

       返回值：Boolean                    - 返回设置是否成功
    }

    function SetDec(const Buf: string): Boolean;
    {* 设置为字符串值。

       参数：
         const Buf: string                - 待设置的字符串值

       返回值：Boolean                    - 返回设置是否成功
    }

    procedure SetSingle(Value: Single);
    {* 设置为单精度浮点值。

       参数：
         Value: Single                    - 待设置的单精度浮点值

       返回值：（无）
    }

    procedure SetDouble(Value: Double);
    {* 设置为双精度浮点值。

       参数：
         Value: Double                    - 待设置的双精度浮点值

       返回值：（无）
    }

    procedure SetExtended(Value: Extended);
    {* 设置为扩展精度浮点值。

       参数：
         Value: Extended                  - 待设置的扩展精度浮点值

       返回值：（无）
    }

    procedure AddWord(W: Cardinal);
    {* 加上一个整数。

       参数：
         W: Cardinal                      - 加数

       返回值：（无）
    }

    procedure SubWord(W: Cardinal);
    {* 减去一个整数。

       参数：
         W: Cardinal                      - 减数

       返回值：（无）
    }

    procedure MulWord(W: Cardinal);
    {* 乘以一个整数。

       参数：
         W: Cardinal                      - 乘数

       返回值：（无）
    }

    procedure DivWord(W: Cardinal; DivPrecision: Integer = 0);
    {* 除以一个整数。DivPrecision 表示除法精度最多保留小数点后几位，0 表示按默认设置来。

       参数：
         W: Cardinal                      - 除数
         DivPrecision: Integer            - 保留小数点后多少位，0 表示按默认精度处理

       返回值：（无）
    }

    function IsNegative: Boolean;
    {* 是否负数。

       参数：
         （无）

       返回值：Boolean                    - 返回是否负数
    }

    function IsZero: Boolean;
    {* 是否为 0。

       参数：
         （无）

       返回值：Boolean                    - 返回是否为 0
    }

    function IsOne: Boolean;
    {* 是否为 1，只判断值是 1 且指数是 0。

       参数：
         （无）

       返回值：Boolean                    - 返回是否为 1
    }

    function IsNegOne: Boolean;
    {* 是否为 -1，只判断值是 -1 且指数是 0。

       参数：
         （无）

       返回值：Boolean                    - 返回是否为 -1
    }

    procedure RoundTo(Precision: Integer; RoundMode: TCnBigRoundMode = dr465RoundEven);
    {* 舍入至指定小数位数，如原来小数位数少于 Precision 则不动。

       参数：
         Precision: Integer               - 指定小数位数
         RoundMode: TCnBigRoundMode       - 舍入的规则

       返回值：（无）
    }

    function ToString: string; {$IFDEF OBJECT_HAS_TOSTRING} override; {$ENDIF}
    {* 将大十进制浮点数转成字符串。

       参数：
         （无）

       返回值：string                     - 返回转换的字符串
    }

    function LoadFromMem(Mem: Pointer; Size: Integer = 0): Integer;
    {* 从指定内存地址中读取自身状态，返回读取的字节长度。
       Size > 0 时内部检测是否超过 Size，超过则抛异常。
       如 Size 为 0 则按对象内部规则往前读取，不检查是否超界。

       参数：
         Mem: Pointer                     - 待加载的内存地址
         Size: Integer                    - 可限制读取的内存最大长度

       返回值：Integer                    - 读取的字节长度
    }

    function SaveToMem(Mem: Pointer): Integer;
    {* 将自身状态全部存储于指定内存中，返回占用的字节长度。
       如 Mem 为 nil 则直接返回所需占用字节长度。
       格式为：4 字节总字节长度 + 4 字节 FScale + 有效数字 TCnBigNumber 块

       参数：
         Mem: Pointer                     - 待存储的内存地址

       返回值：Integer                    - 存储的字节长度
    }

    property Value: TCnBigNumber read FValue;
    {* 有效数字，放出来供特殊需要}
    property Scale: Integer read FScale write FScale;
    {* 指数，放出来供特殊需要}
    property DecString: string read GetDecString;
    {* 十进制字符串}

    property DebugDump: string read GetDebugDump;
  end;

  TCnBigDecimalPool = class(TCnMathObjectPool)
  {* 大十进制浮点数池实现类，允许使用到大十进制浮点数的地方自行创建大十进制浮点数池}
  protected
    function CreateObject: TObject; override;
  public
    function Obtain: TCnBigDecimal; reintroduce;
    {* 从对象池获取一个对象，不用时需调用 Recycle 归还。

       参数：
         （无）

       返回值：TCnBigDecimal              - 返回池中的大十进制浮点数对象
    }

    procedure Recycle(Num: TCnBigDecimal); reintroduce;
    {* 将一个对象归还至对象池。

       参数：
         Num: TCnBigDecimal               - 待归还至池中的对象

       返回值：（无）
    }
  end;

  TCnBigDecimalList = class(TObjectList)
  {* 容纳大十进制浮点数的对象列表，同时拥有大十进制浮点数对象们}
  private

  protected
    function GetItem(Index: Integer): TCnBigDecimal;
    procedure SetItem(Index: Integer; ABigDecimal: TCnBigDecimal);
  public
    constructor Create; reintroduce;
    {* 构造函数}
    destructor Destroy; override;
    {* 析构函数}

    function Add: TCnBigDecimal; overload;
    {* 新增一个大十进制浮点数对象，返回该对象。注意添加后返回的对象已由列表纳入管理，无需也不应手动释放。

       参数：
         （无）

       返回值：TCnBigDecimal              - 内部新增的大十进制浮点数对象
    }

    function Add(ABigDecimal: TCnBigDecimal): Integer; overload;
    {* 添加外部的大十进制浮点数对象，注意添加后该对象由列表纳入管理，无需也不应手动释放。

       参数：
         ABigDecimal: TCnBigDecimal       - 待添加的大十进制浮点数对象

       返回值：Integer                    - 新增的该大十进制浮点数对象的索引值
    }

    function Add(Num: Integer): TCnBigDecimal; overload;
    {* 添加一整数，内部生成大十进制浮点数对象，注意返回的结果已由列表纳入管理，无需也不应手动释放。

       参数：
         Num: Integer                     - 待添加的整数

       返回值：TCnBigDecimal              - 新增的该大十进制浮点数对象
    }

    procedure AddList(List: TCnBigDecimalList);
    {* 添加一大十进制浮点数列表，也即复制列表内的所有大十进制浮点数对象并添加。

       参数：
         List: TCnBigDecimalList          - 待添加的大十进制浮点数列表

       返回值：（无）
    }

    function Remove(ABigDecimal: TCnBigDecimal): Integer;
    {* 从列表中删除指定引用的大十进制浮点数对象并释放。

       参数：
         ABigDecimal: TCnBigDecimal       - 待删除的大十进制浮点数对象

       返回值：Integer                    - 删除的位置索引，无则返回 -1
    }

    function IndexOfValue(ABigDecimal: TCnBigDecimal): Integer;
    {* 根据大十进制浮点数的值在列表中查找该值对应的位置索引。

       参数：
         ABigDecimal: TCnBigDecimal       - 待查找的大十进制浮点数值

       返回值：Integer                    - 返回位置索引，无则返回 -1
    }

    procedure Insert(Index: Integer; ABigDecimal: TCnBigDecimal);
    {* 在第 Index 个位置前插入大十进制浮点数对象，注意插入后无需也不应手动释放。

       参数：
         Index: Integer                   - 待插入的位置索引
         ABigDecimal: TCnBigDecimal       - 待插入的大十进制浮点数对象

       返回值：（无）
    }

    procedure RemoveDuplicated;
    {* 去重，也就是删除并释放值重复的大十进制浮点数对象，只留一个}

    procedure SumTo(Sum: TCnBigDecimal);
    {* 列表内所有数求和。

       参数：
         Sum: TCnBigDecimal               - 输出的和

       返回值：（无）
    }

    procedure BigDecimalSort;
    {* 列表内大十进制浮点数从小到大排序}

    function ToString: string; {$IFDEF OBJECT_HAS_TOSTRING} override; {$ENDIF}
    {* 将大十进制浮点数列表转成字符串。

       参数：
         （无）

       返回值：string                     - 返回字符串
    }

    function LoadFromMem(Mem: Pointer; Size: Integer = 0): Integer;
    {* 从指定内存地址中读取整个列表的自身状态，返回读取的字节长度。Mem 为 nil 时返回 0。
       与单个对象的 LoadFromMem 不同，这里 Size 必须大于 0：Size 为 0、放不下 4 字节的
       个数头、或者内容超出 Size 时抛出 ECnBigDecimalException。

       参数：
         Mem: Pointer                     - 待加载的内存地址
         Size: Integer                    - 提供的内存地址字节长度

       返回值：Integer                    - 返回读取的字节长度
    }

    function SaveToMem(Mem: Pointer): Integer;
    {* 将自身列表的状态全部存储于指定内存中，返回占用的字节长度。
       如 Mem 为 nil 则直接返回所需占用字节长度。

       参数：
         Mem: Pointer                     - 待存储的内存地址

       返回值：Integer                    - 返回存储的字节长度
    }

    property Items[Index: Integer]: TCnBigDecimal read GetItem write SetItem; default;
    {* 大十进制浮点数列表项}
  end;

  ECnBigBinaryException = class(Exception);
  {* 大二进制浮点数相关异常}

  TCnBigBinary = class(TPersistent)
  {* 大二进制浮点数实现类，用 CnBigNumber 保存有效数字，用 Integer 保存基于 2 的指数
     FScale 代表二进制模式下小数点离有效数字最右边的位置，往左为正，往右为负，
     正时简而言之就是二进制模式下小数点后有 FScale 位，负时简而言之还要加 -FScale 个 0}
  private
    FValue: TCnBigNumber;
    FScale: Integer;                      // 精确值为 FValue / (2^FScale)，默认 FScale 为 0，也就是除以 1，等于不除
    function GetDebugDump: string;
    function GetDecString: string;
  protected
    procedure AssignTo(Dest: TPersistent); override;
    {* 内部赋值}
  public
    constructor Create; virtual;
    {* 构造函数}
    destructor Destroy; override;
    {* 析构函数}

    procedure Clear;
    {* 安全清除内容，值也会变为 0}

    procedure SetZero;
    {* 设置成 0}
    procedure SetOne;
    {* 设置成 1}
    procedure SetNegative(Neg: Boolean);
    {* 设置是否负数。

       参数：
         Neg: Boolean                     - 设置是否负数

       返回值：（无）
    }

    procedure Negate;
    {* 设置为相反数}

    function SetWord(W: Cardinal): Boolean;
    {* 设置为一个 32 位无符号整数。

       参数：
         W: Cardinal                      - 待设置的 32 位无符号整数

       返回值：Boolean                    - 返回设置是否成功
    }

    function SetInt64(W: Int64): Boolean;
    {* 设置为一个 64 位有符号整数。

       参数：
         W: Int64                         - 待设置的 64 位有符号整数

       返回值：Boolean                    - 返回设置是否成功
    }

    function SetDec(const Buf: string): Boolean;
    {* 设置字符串值。

       参数：
         const Buf: string                - 待设置的字符串值

       返回值：Boolean                    - 返回设置是否成功
    }

    procedure SetSingle(Value: Single);
    {* 设置为单精度浮点值。

       参数：
         Value: Single                    - 待设置的单精度浮点值

       返回值：（无）
    }

    procedure SetDouble(Value: Double);
    {* 设置为双精度浮点值。

       参数：
         Value: Double                    - 待设置的双精度浮点值

       返回值：（无）
    }

    procedure SetExtended(Value: Extended);
    {* 设置为扩展精度浮点值。

       参数：
         Value: Extended                  - 待设置的扩展精度浮点值

       返回值：（无）
    }

    procedure SetBigNumber(Value: TCnBigNumber);
    {* 设置为大整数值。

       参数：
         Value: TCnBigNumber              - 待设置的大整数值

       返回值：（无）
    }

    procedure AddWord(W: Cardinal);
    {* 加上一个整数。

       参数：
         W: Cardinal                      - 加数

       返回值：（无）
    }

    procedure SubWord(W: Cardinal);
    {* 减去一个整数。

       参数：
         W: Cardinal                      - 减数

       返回值：（无）
    }

    procedure MulWord(W: Cardinal);
    {* 乘以一个整数。

       参数：
         W: Cardinal                      - 乘数

       返回值：（无）
    }

    procedure DivWord(W: Cardinal; DivPrecision: Integer = 0);
    {* 除以一个整数。DivPrecision 表示除法精度最多保留小数点后几位，0 表示按默认设置来。

       参数：
         W: Cardinal                      - 除数
         DivPrecision: Integer            - 保留小数点后多少位，0 表示按默认精度处理

       返回值：（无）
    }

    procedure ShiftLeft(N: Integer);
    {* 左移 N 位。

       参数：
         N: Integer                       - 待左移的位数

       返回值：（无）
    }

    procedure ShiftRight(N: Integer);
    {* 右移 N 位。

       参数：
         N: Integer                       - 待右移的位数

       返回值：（无）
    }

    procedure Power(N: Integer);
    {* 求幂。

       参数：
         N: Integer                       - 幂指数

       返回值：（无）
    }

    function IsNegative: Boolean;
    {* 是否负数。

       参数：
         （无）

       返回值：Boolean                    - 返回是否负数
    }

    function IsZero: Boolean;
    {* 是否为 0。

       参数：
         （无）

       返回值：Boolean                    - 是否为 0
    }

    function ToString: string; {$IFDEF OBJECT_HAS_TOSTRING} override; {$ENDIF}
    {* 将大二进制浮点数转换为字符串。

       参数：
         （无）

       返回值：string                     - 返回转换的字符串
    }

    function LoadFromMem(Mem: Pointer; Size: Integer = 0): Integer;
    {* 从指定内存地址中读取自身状态，返回读取的字节长度。
       Size > 0 时内部检测是否超过 Size，超过则抛异常。
       如 Size 为 0 则按对象内部规则往前读取，不检查是否超界。

       参数：
         Mem: Pointer                     - 待加载的内存地址
         Size: Integer                    - 可限制读取的内存最大长度

       返回值：Integer                    - 读取的字节长度
    }

    function SaveToMem(Mem: Pointer): Integer;
    {* 将自身状态全部存储于指定内存中，返回占用的字节长度。
       如 Mem 为 nil 则直接返回所需占用字节长度。
       格式为：4 字节总字节长度 + 4 字节 FScale + 有效数字 TCnBigNumber 块

       参数：
         Mem: Pointer                     - 待存储的内存地址

       返回值：Integer                    - 存储的字节长度
    }

    property Value: TCnBigNumber read FValue;
    {* 有效数字，放出来供特殊需要}
    property Scale: Integer read FScale write FScale;
    {* 指数，放出来供特殊需要}
    property DecString: string read GetDecString;
    {* 十进制字符串}

    property DebugDump: string read GetDebugDump;
  end;

  TCnBigBinaryPool = class(TCnMathObjectPool)
  {* 大二进制浮点数池实现类，允许使用到大二进制浮点数的地方自行创建大二进制浮点数池}
  protected
    function CreateObject: TObject; override;
  public
    function Obtain: TCnBigBinary; reintroduce;
    {* 从对象池获取一个对象，不用时需调用 Recycle 归还。

       参数：
         （无）

       返回值：TCnBigBinary               - 返回池中的大二进制浮点数对象
    }

    procedure Recycle(Num: TCnBigBinary); reintroduce;
    {* 将一个对象归还至对象池。

       参数：
         Num: TCnBigBinary                - 待归还至池中的对象

       返回值：（无）
    }
  end;

  TCnBigBinaryList = class(TObjectList)
  {* 容纳大二进制浮点数的对象列表，同时拥有大二进制浮点数对象们}
  private

  protected
    function GetItem(Index: Integer): TCnBigBinary;
    procedure SetItem(Index: Integer; ABigBinary: TCnBigBinary);
  public
    constructor Create; reintroduce;
    {* 构造函数}
    destructor Destroy; override;
    {* 析构函数}

    function Add: TCnBigBinary; overload;
    {* 新增一个大二进制浮点数对象，返回该对象。注意添加后返回的对象已由列表纳入管理，无需也不应手动释放。

       参数：
         （无）

       返回值：TCnBigBinary               - 内部新增的大二进制浮点数对象
    }

    function Add(ABigBinary: TCnBigBinary): Integer; overload;
    {* 添加外部的大二进制浮点数对象，注意添加后该对象由列表纳入管理，无需也不应手动释放。

       参数：
         ABigBinary: TCnBigBinary         - 待添加的大二进制浮点数对象

       返回值：Integer                    - 新增的该大二进制浮点数对象的索引值
    }

    function Add(Num: Integer): TCnBigBinary; overload;
    {* 添加一整数，内部生成大二进制浮点数对象，注意返回的结果已由列表纳入管理，无需也不应手动释放。

       参数：
         Num: Integer                     - 待添加的整数

       返回值：TCnBigBinary               - 新增的该大二进制浮点数对象
    }

    procedure AddList(List: TCnBigBinaryList);
    {* 添加一大二进制浮点数列表，也即复制列表内的所有大二进制浮点数对象并添加。

       参数：
         List: TCnBigBinaryList           - 待添加的大二进制浮点数列表

       返回值：（无）
    }

    function Remove(ABigBinary: TCnBigBinary): Integer;
    {* 从列表中删除指定引用的大二进制浮点数对象并释放。

       参数：
         ABigBinary: TCnBigBinary         - 待删除的大二进制浮点数对象

       返回值：Integer                    - 删除的位置索引，无则返回 -1
    }

    function IndexOfValue(ABigBinary: TCnBigBinary): Integer;
    {* 根据大二进制浮点数的值在列表中查找该值对应的位置索引。

       参数：
         ABigBinary: TCnBigBinary         - 待查找的大二进制浮点数值

       返回值：Integer                    - 返回位置索引，无则返回 -1
    }

    procedure Insert(Index: Integer; ABigBinary: TCnBigBinary);
    {* 在第 Index 个位置前插入大二进制浮点数对象，注意插入后无需也不应手动释放。

       参数：
         Index: Integer                   - 待插入的位置索引
         ABigBinary: TCnBigBinary         - 待插入的大二进制浮点数对象

       返回值：（无）
    }

    procedure RemoveDuplicated;
    {* 去重，也就是删除并释放值重复的大二进制浮点数对象，只留一个}

    procedure SumTo(Sum: TCnBigBinary);
    {* 列表内所有数求和。

       参数：
         Sum: TCnBigBinary                - 输出的和

       返回值：（无）
    }

    procedure BigBinarySort;
    {* 列表内大二进制浮点数从小到大排序}

    function ToString: string; {$IFDEF OBJECT_HAS_TOSTRING} override; {$ENDIF}
    {* 将大二进制浮点数列表转成字符串。

       参数：
         （无）

       返回值：string                     - 返回字符串
    }

    function LoadFromMem(Mem: Pointer; Size: Integer = 0): Integer;
    {* 从指定内存地址中读取整个列表的自身状态，返回读取的字节长度。Mem 为 nil 时返回 0。
       与单个对象的 LoadFromMem 不同，这里 Size 必须大于 0：Size 为 0、放不下 4 字节的
       个数头、或者内容超出 Size 时抛出 ECnBigBinaryException。

       参数：
         Mem: Pointer                     - 待加载的内存地址
         Size: Integer                    - 提供的内存地址字节长度

       返回值：Integer                    - 返回读取的字节长度
    }

    function SaveToMem(Mem: Pointer): Integer;
    {* 将自身列表的状态全部存储于指定内存中，返回占用的字节长度。
       如 Mem 为 nil 则直接返回所需占用字节长度。

       参数：
         Mem: Pointer                     - 待存储的内存地址

       返回值：Integer                    - 返回存储的字节长度
    }

    property Items[Index: Integer]: TCnBigBinary read GetItem write SetItem; default;
    {* 大二进制浮点数列表项}
  end;

// ====================== 大十进制浮点数操作函数 ===============================

procedure BigDecimalClear(Num: TCnBigDecimal);
{* 清空一个大十进制浮点数对象，实质上是 Value 与 Scale 都设置为 0。

   参数：
     Num: TCnBigDecimal                   - 待清空的大十进制浮点数

   返回值：（无）
}

function BigDecimalSetDec(const Buf: string; Res: TCnBigDecimal): Boolean;
{* 为大十进制浮点数对象设置字符串值。

   参数：
     const Buf: string                    - 待设置的字符串
     Res: TCnBigDecimal                   - 待设置的大十进制浮点数

   返回值：Boolean                        - 返回设置是否成功
}

function BigDecimalSetWord(W: Cardinal; Res: TCnBigDecimal): Boolean;
{* 为大十进制浮点数对象设置 32 位无符号整数值。

   参数：
     W: Cardinal                          - 待设置的 32 位无符号整数值
     Res: TCnBigDecimal                   - 待设置的大十进制浮点数

   返回值：Boolean                        - 返回设置是否成功
}

function BigDecimalSetInt64(W: Int64; Res: TCnBigDecimal): Boolean;
{* 为大十进制浮点数对象设置 64 位有符号整数值。

   参数：
     W: Int64                             - 待设置的 64 位有符号整数值
     Res: TCnBigDecimal                   - 待设置的大十进制浮点数

   返回值：Boolean                        -
}

function BigDecimalSetSingle(Value: Single; Res: TCnBigDecimal): Boolean;
{* 为大十进制浮点数对象设置单精度浮点值。

   参数：
     Value: Single                        - 待设置的单精度浮点值
     Res: TCnBigDecimal                   - 待设置的大十进制浮点数

   返回值：Boolean                        - 返回设置是否成功
}

function BigDecimalSetDouble(Value: Double; Res: TCnBigDecimal): Boolean;
{* 为大十进制浮点数对象设置双精度浮点值。

   参数：
     Value: Double                        - 待设置的双精度浮点值
     Res: TCnBigDecimal                   - 待设置的大十进制浮点数

   返回值：Boolean                        - 返回设置是否成功
}

function BigDecimalSetExtended(Value: Extended; Res: TCnBigDecimal): Boolean;
{* 为大十进制浮点数对象设置扩展精度浮点值。

   参数：
     Value: Extended                      - 待设置的扩展精度浮点值
     Res: TCnBigDecimal                   - 待设置的大十进制浮点数

   返回值：Boolean                        - 返回设置是否成功
}

function BigDecimalToString(Num: TCnBigDecimal): string;
{* 大十进制浮点数对象转换为字符串。

   参数：
     Num: TCnBigDecimal                   - 待转换的大十进制浮点数

   返回值：string                         - 返回转换的字符串
}

function BigDecimalToSingle(Num: TCnBigDecimal): Single;
{* 大十进制浮点数对象转换为单精度浮点数。

   参数：
     Num: TCnBigDecimal                   - 待转换的大十进制浮点数

   返回值：Single                         - 返回单精度浮点值
}

function BigDecimalToDouble(Num: TCnBigDecimal): Double;
{* 大十进制浮点数对象转换为双精度浮点数。

   参数：
     Num: TCnBigDecimal                   - 待转换的大十进制浮点数

   返回值：Double                         - 返回双精度浮点值
}

function BigDecimalToExtended(Num: TCnBigDecimal): Extended;
{* 大十进制浮点数对象转换为扩展精度浮点数。

   参数：
     Num: TCnBigDecimal                   - 待转换的大十进制浮点数

   返回值：Extended                       - 返回扩展精度浮点值
}

function BigDecimalEqual(Num1: TCnBigDecimal; Num2: TCnBigDecimal): Boolean;
{* 比较两个大十进制浮点数对象是否相等。

   参数：
     Num1: TCnBigDecimal                  - 待比较的大十进制浮点数一
     Num2: TCnBigDecimal                  - 待比较的大十进制浮点数二

   返回值：Boolean                        - 返回是否相等
}

function BigDecimalCompare(Num1: TCnBigDecimal; Num2: TCnBigDecimal): Integer; overload;
{* 比较两个大十进制浮点数对象，分别根据比较的结果是大于、等于还是小于来返回 1、0、-1。

   参数：
     Num1: TCnBigDecimal                  - 待比较的大十进制浮点数一
     Num2: TCnBigDecimal                  - 待比较的大十进制浮点数二

   返回值：Integer                        - 返回比较结果
}

function BigDecimalCompare(Num1: TCnBigDecimal; Num2: Int64): Integer; overload;
{* 比较大十进制浮点数对象与整数，分别根据比较的结果是大于、等于还是小于来返回 1、0、-1。

   参数：
     Num1: TCnBigDecimal                  - 待比较的大十进制浮点数
     Num2: Int64                          - 待比较的整数

   返回值：Integer                        - 返回比较结果
}

function BigDecimalCompare(Num1: TCnBigDecimal; Num2: Extended): Integer; overload;
{* 比较大十进制浮点数对象与浮点数，分别根据比较的结果是大于、等于还是小于来返回 1、0、-1。

   参数：
     Num1: TCnBigDecimal                  - 待比较的大十进制浮点数
     Num2: Extended                       - 待比较的浮点数

   返回值：Integer                        - 返回比较结果
}

procedure BigDecimalCopy(Dest: TCnBigDecimal; Source: TCnBigDecimal);
{* 大十进制浮点数赋值。

   参数：
     Dest: TCnBigDecimal                  - 目标大十进制浮点数
     Source: TCnBigDecimal                - 源大十进制浮点数

   返回值：（无）
}

function BigDecimalGetPrecision(Num: TCnBigDecimal): Integer;
{* 计算大十进制浮点数的十进制位数，也即有效数字长度。

   参数：
     Num: TCnBigDecimal                   - 待计算的大十进制浮点数

   返回值：Integer                        - 返回有效数字长度
}

function BigDecimalGetIntDecimalCount(Num: TCnBigDecimal;
  out IntCount: Integer; out DecimalCount: Integer): Boolean;
{* 计算大十进制浮点数的整数部分长度与小数部分长度。

   参数：
     Num: TCnBigDecimal                   - 待计算的大十进制浮点数
     out IntCount: Integer                - 返回整数部分长度
     out DecimalCount: Integer            - 返回小数部分长度

   返回值：Boolean                        - 返回计算是否成功
}

function BigDecimalGetHighScale(Num: TCnBigDecimal): Integer;
{* 计算大十进制浮点数的最高有效数字位是小数点后第几位，如果返回小于 0，则求负后表示是小数点前第几位。

   参数：
     Num: TCnBigDecimal                   - 待计算的大十进制浮点数

   返回值：Integer                        - 返回最高有效数字位离小数点的位数距离
}

function BigDecimalAdd(Res: TCnBigDecimal; Num1: TCnBigDecimal;
  Num2: TCnBigDecimal): Boolean;
{* 大十进制浮点数加，Res 可以是 Num1 或 Num2，Num1 可以是 Num2。
   结果是精确的。但当两边的 Scale 相差超过 100 万时，对齐小数点
   要构造 10 的一百万次幂以上的大数，难以实施，因而这种情况下抛出
   ECnBigDecimalException，Res 保持不变。

   参数：
     Res: TCnBigDecimal                   - 大十进制浮点数和
     Num1: TCnBigDecimal                  - 大十进制浮点数加数一
     Num2: TCnBigDecimal                  - 大十进制浮点数加数二

   返回值：Boolean                        - 返回相加是否成功
}

function BigDecimalSub(Res: TCnBigDecimal; Num1: TCnBigDecimal;
  Num2: TCnBigDecimal): Boolean;
{* 大十进制浮点数减，Res 可以是 Num1 或 Num2，Num1 可以是 Num2。
   结果是精确的。但当两边的 Scale 相差超过 100 万时，对齐小数点
   要构造 10 的一百万次幂以上的大数，难以实施，因而这种情况下抛出
   ECnBigDecimalException，Res 保持不变。

   参数：
     Res: TCnBigDecimal                   - 大十进制浮点数差
     Num1: TCnBigDecimal                  - 大十进制浮点数被减数
     Num2: TCnBigDecimal                  - 大十进制浮点数减数

   返回值：Boolean                        - 返回相减是否成功
}

function BigDecimalMul(Res: TCnBigDecimal; Num1: TCnBigDecimal;
  Num2: TCnBigDecimal; MulPrecision: Integer = 0): Boolean;
{* 大十进制浮点数乘，Res 可以是 Num1 或 Num2，Num1 可以是 Num2，
   MulPrecision 表示乘法最多保留小数点后几位，0 表示全部保留。

   参数：
     Res: TCnBigDecimal                   - 大十进制浮点数积
     Num1: TCnBigDecimal                  - 大十进制浮点数乘数一
     Num2: TCnBigDecimal                  - 大十进制浮点数乘数二
     MulPrecision: Integer                - 保留小数点后几位，0 表示全部保留

   返回值：Boolean                        - 返回相乘是否成功
}

function BigDecimalDiv(Res: TCnBigDecimal; Num1: TCnBigDecimal;
  Num2: TCnBigDecimal; DivPrecision: Integer = 0): Boolean;
{* 大十进制浮点数除，Res 可以是 Num1 或 Num2，Num1 可以是 Num2，
   DivPrecision 表示除法精度最多保留小数点后几位，0 表示按默认设置来。
   商的量级太大、保证不了 DivPrecision 位小数时抛出 ECnBigDecimalException，Res 保持不变。
   商能精确算出的照常返回：不放大就除得尽的，以及除数不超过 18 位、
   乘 10 的若干次幂后能除尽的。

   参数：
     Res: TCnBigDecimal                   - 大十进制浮点数商
     Num1: TCnBigDecimal                  - 大十进制浮点数被除数
     Num2: TCnBigDecimal                  - 大十进制浮点数除数
     DivPrecision: Integer                - 保留小数点后几位，0 表示按默认设置来

   返回值：Boolean                        - 返回相除是否成功
}

function BigDecimalSqrt(Res: TCnBigDecimal; Num: TCnBigDecimal;
  SqrtPrecision: Integer = 0): Boolean;
{* 大十进制浮点数开平方根，Res 可以是 Num。
   SqrtPrecision 表示开平方根精度最多保留小数点后几位，0 表示按默认设置来。
   被开方数的整数部分接近 100 万位（10^999930 以上）时，迭代里的除法保证不了精度，
   会抛出 ECnBigDecimalException（商恰好都除得尽的除外）。

   参数：
     Res: TCnBigDecimal                   - 大十进制浮点数平方根
     Num: TCnBigDecimal                   - 待计算的大十进制浮点数
     SqrtPrecision: Integer               - 保留小数点后几位，0 表示按默认设置来

   返回值：Boolean                        - 返回开方是否成功
}

procedure BigDecimalSqrt2(Res: TCnBigDecimal; Num: TCnBigDecimal;
  RoundCount: Integer = CN_SQRT_DEFAULT_ROUND_COUNT);
{* 大十进制浮点数开平方根，Res 可以是 Num，小数点后准确几位不易控制因而此处未实现。
   内部使用大有理数保持精度，RoundCount 表示内部迭代次数，0 表示按默认设置来。
   注意迭代次数如太多会导致大有理数运算较慢。

   参数：
     Res: TCnBigDecimal                   - 大十进制浮点数平方根
     Num: TCnBigDecimal                   - 待计算的大十进制浮点数
     RoundCount: Integer                  - 内部迭代次数，默认 10 次

   返回值：（无）
}

function BigDecimalChangeToScale(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Scale: Integer; RoundMode: TCnBigRoundMode = drTowardsZero): Boolean;
{* 将大十进制浮点数在值不咋变的前提下转换到指定 Scale，也就是小数点后 Scale 位，可能产生舍入，按指定模式来。
   如果 Scale 为负，代表舍入到整 10 次方。Res 可以是 Num。

   参数：
     Res: TCnBigDecimal                   - 返回转换后的大十进制浮点数
     Num: TCnBigDecimal                   - 待转换的大十进制浮点数
     Scale: Integer                       - 小数点后 Scale 位
     RoundMode: TCnBigRoundMode           - 舍入的规则

   返回值：Boolean                        - 返回舍入是否成功
}

function BigDecimalRoundToDigits(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Digits: Integer; RoundMode: TCnBigRoundMode = drTowardsZero): Boolean;
{* 将大十进制浮点数在值不咋变的前提下按指定模式舍入到指定小数点后 Digits 位，
   如果本身精度不够 Digits 位则不变。Res 可以是 Num。

   参数：
     Res: TCnBigDecimal                   - 返回舍入后的大十进制浮点数
     Num: TCnBigDecimal                   - 待舍入的大十进制浮点数
     Digits: Integer                      - 保留小数点后几位
     RoundMode: TCnBigRoundMode           - 舍入的规则

   返回值：Boolean                        - 返回舍入是否成功
}

function BigDecimalTrunc(Res: TCnBigDecimal; Num: TCnBigDecimal): Boolean;
{* 将大十进制浮点数 Trunc 到只剩整数。Res 可以是 Num。

   参数：
     Res: TCnBigDecimal                   - 返回的大十进制浮点数
     Num: TCnBigDecimal                   - 待处理的大十进制浮点数

   返回值：Boolean                        - 返回处理是否成功
}

procedure BigDecimalToBigRational(Res: TCnBigRational; Num: TCnBigDecimal);
{* 大十进制浮点数转换为大有理数。

   参数：
     Res: TCnBigRational                  - 返回转换的大有理数
     Num: TCnBigDecimal                   - 待转换的大十进制浮点数

   返回值：（无）
}

procedure BigRationalToBigDecimal(Res: TCnBigDecimal; Num: TCnBigRational;
  Digits: Integer = 20);
{* 大有理数转换为大十进制浮点数，可能有精度损失，默认保留小数点后 20 位。

   参数：
     Res: TCnBigDecimal                   - 返回转换的大十进制浮点数
     Num: TCnBigRational                  - 待转换的大有理数
     Digits: Integer                      - 保留小数点后几位，默认 20

   返回值：（无）
}

function BigDecimalDebugDump(Num: TCnBigDecimal): string;
{* 打印大十进制浮点数内部信息。

   参数：
     Num: TCnBigDecimal                   - 待打印的大十进制浮点数

   返回值：string                         - 返回内部信息字符串
}

// ========================== 大二进制浮点数操作函数 ===========================

procedure BigBinaryClear(Num: TCnBigBinary);
{* 清空一个大二进制浮点数对象，实质上是 Value 与 Scale 都设置为 0。

   参数：
     Num: TCnBigBinary                    - 待清空的大二进制浮点数

   返回值：（无）
}

function BigBinarySetDec(const Buf: string; Res: TCnBigBinary): Boolean;
{* 为大二进制浮点数对象设置字符串值。

   参数：
     const Buf: string                    - 待设置的字符串
     Res: TCnBigBinary                    - 待设置的大二进制浮点数

   返回值：Boolean                        - 返回设置是否成功
}

function BigBinarySetWord(W: Cardinal; Res: TCnBigBinary): Boolean;
{* 为大二进制浮点数对象设置整数值。

   参数：
     W: Cardinal                          - 待设置的 32 位无符号整数值
     Res: TCnBigBinary                    - 待设置的大二进制浮点数

   返回值：Boolean                        - 返回设置是否成功
}

function BigBinarySetInt64(W: Int64; Res: TCnBigBinary): Boolean;
{* 为大二进制浮点数对象设置 Int64 整数值。

   参数：
     W: Int64                             - 待设置的 64 位有符号整数值
     Res: TCnBigBinary                    - 待设置的大二进制浮点数

   返回值：Boolean                        - 返回设置是否成功
}

function BigBinarySetSingle(Value: Single; Res: TCnBigBinary): Boolean;
{* 为大二进制浮点数对象设置单精度浮点值。

   参数：
     Value: Single                        - 待设置的单精度浮点值
     Res: TCnBigBinary                    - 待设置的大二进制浮点数

   返回值：Boolean                        - 返回设置是否成功
}

function BigBinarySetDouble(Value: Double; Res: TCnBigBinary): Boolean;
{* 为大二进制浮点数对象设置双精度浮点值。

   参数：
     Value: Double                        - 待设置的双精度浮点值
     Res: TCnBigBinary                    - 待设置的大二进制浮点数

   返回值：Boolean                        - 返回设置是否成功
}

function BigBinarySetExtended(Value: Extended; Res: TCnBigBinary): Boolean;
{* 为大二进制浮点数对象设置扩展精度浮点值。

   参数：
     Value: Extended                      - 待设置的扩展精度浮点值
     Res: TCnBigBinary                    - 待设置的大二进制浮点数

   返回值：Boolean                        - 返回设置是否成功
}

function BigBinarySetBigNumber(Num: TCnBigNumber; Res: TCnBigBinary): Boolean;
{* 为大二进制浮点数对象设置大数值。

   参数：
     Num: TCnBigNumber                    -
     Res: TCnBigBinary                    - 待设置的大二进制浮点数

   返回值：Boolean                        - 返回设置是否成功
}

function BigBinaryToString(Num: TCnBigBinary): string;
{* 大二进制浮点数对象转换为字符串。

   参数：
     Num: TCnBigBinary                    - 待转换的大二进制浮点数

   返回值：string                         - 返回转换的字符串
}

function BigBinaryToSingle(Num: TCnBigBinary): Single;
{* 大二进制浮点数对象转换为单精度浮点数。

   参数：
     Num: TCnBigBinary                    - 待转换的大二进制浮点数

   返回值：Single                         - 返回单精度浮点值
}

function BigBinaryToDouble(Num: TCnBigBinary): Double;
{* 大二进制浮点数对象转换为双精度浮点数。

   参数：
     Num: TCnBigBinary                    - 待转换的大二进制浮点数

   返回值：Double                         - 返回双精度浮点值
}

function BigBinaryToExtended(Num: TCnBigBinary): Extended;
{* 大二进制浮点数对象转换为扩展精度浮点数。

   参数：
     Num: TCnBigBinary                    - 待转换的大二进制浮点数

   返回值：Extended                       - 返回扩展精度浮点值
}

function BigBinaryEqual(Num1: TCnBigBinary; Num2: TCnBigBinary): Boolean;
{* 比较两个大二进制浮点数对象是否相等。

   参数：
     Num1: TCnBigBinary                   - 待比较的大二进制浮点数一
     Num2: TCnBigBinary                   - 待比较的大二进制浮点数二

   返回值：Boolean                        - 返回是否相等
}

function BigBinaryCompare(Num1: TCnBigBinary; Num2: TCnBigBinary): Integer; overload;
{* 比较两个大二进制浮点数对象，分别根据比较的结果是大于、等于还是小于来返回 1、0、-1。

   参数：
     Num1: TCnBigBinary                   - 待比较的大二进制浮点数一
     Num2: TCnBigBinary                   - 待比较的大二进制浮点数二

   返回值：Integer                        - 返回比较结果
}

function BigBinaryCompare(Num1: TCnBigBinary; Num2: Int64): Integer; overload;
{* 比较大二进制浮点数对象与整数，分别根据比较的结果是大于、等于还是小于来返回 1、0、-1。

   参数：
     Num1: TCnBigBinary                   - 待比较的大二进制浮点数
     Num2: Int64                          - 待比较的整数

   返回值：Integer                        - 返回比较结果
}

function BigBinaryCompare(Num1: TCnBigBinary; Num2: Extended): Integer; overload;
{* 比较大二进制浮点数对象与浮点数，分别根据比较的结果是大于、等于还是小于来返回 1、0、-1。

   参数：
     Num1: TCnBigBinary                   - 待比较的大二进制浮点数
     Num2: Extended                       - 待比较的浮点数

   返回值：Integer                        - 返回比较结果
}

procedure BigBinaryCopy(Dest: TCnBigBinary; Source: TCnBigBinary);
{* 大二进制浮点数赋值

   参数：
     Dest: TCnBigBinary                   - 目标大二进制浮点数
     Source: TCnBigBinary                 - 源大二进制浮点数

   返回值：（无）
}

function BigBinaryGetHighScale(Num: TCnBigBinary): Integer;
{* 计算大二进制浮点数的最高有效数字位是小数点后第几位，如果返回小于 0，则求负后表示是小数点前第几位

   参数：
     Num: TCnBigBinary                    - 待计算的大二进制浮点数

   返回值：Integer                        - 返回最高有效数字位离小数点的位数距离
}

function BigBinaryAdd(Res: TCnBigBinary; Num1: TCnBigBinary;
  Num2: TCnBigBinary): Boolean;
{* 大二进制浮点数加，Res 可以是 Num1 或 Num2，Num1 可以是 Num2。

   参数：
     Res: TCnBigBinary                    - 大二进制浮点数和
     Num1: TCnBigBinary                   - 大二进制浮点数加数一
     Num2: TCnBigBinary                   - 大二进制浮点数加数二

   返回值：Boolean                        - 返回相加是否成功
}

function BigBinarySub(Res: TCnBigBinary; Num1: TCnBigBinary;
  Num2: TCnBigBinary): Boolean;
{* 大二进制浮点数减，Res 可以是 Num1 或 Num2，Num1 可以是 Num2。

   参数：
     Res: TCnBigBinary                    - 大二进制浮点数差
     Num1: TCnBigBinary                   - 大二进制浮点数被减数
     Num2: TCnBigBinary                   - 大二进制浮点数减数

   返回值：Boolean                        - 返回相减是否成功
}

function BigBinaryMul(Res: TCnBigBinary; Num1: TCnBigBinary;
  Num2: TCnBigBinary; MulPrecision: Integer = 0): Boolean;
{* 大二进制浮点数乘，Res 可以是 Num1 或 Num2，Num1 可以是 Num2，
   MulPrecision 表示乘法最多保留小数点后几位，0 表示全部保留。

   参数：
     Res: TCnBigBinary                    - 大二进制浮点数积
     Num1: TCnBigBinary                   - 大二进制浮点数乘数一
     Num2: TCnBigBinary                   - 大二进制浮点数乘数二
     MulPrecision: Integer                - 保留小数点后几位，0 表示全部保留

   返回值：Boolean                        - 返回相乘是否成功
}

function BigBinaryDiv(Res: TCnBigBinary; Num1: TCnBigBinary;
  Num2: TCnBigBinary; DivPrecision: Integer = 0): Boolean;
{* 大二进制浮点数除，Res 可以是 Num1 或 Num2，Num1 可以是 Num2，
   DivPrecision 表示除法精度最多保留小数点后几位，0 表示按默认设置来。
   商的量级太大、保证不了 DivPrecision 位小数时抛出 ECnBigBinaryException，Res 保持不变；
   商能精确算出（除得尽）的照常返回。

   参数：
     Res: TCnBigBinary                    - 大二进制浮点数商
     Num1: TCnBigBinary                   - 大二进制浮点数被除数
     Num2: TCnBigBinary                   - 大二进制浮点数除数
     DivPrecision: Integer                - 保留小数点后几位，0 表示按默认设置来

   返回值：Boolean                        - 返回相除是否成功
}

procedure BigBinaryShiftLeft(Res: TCnBigBinary; N: Integer);
{* 大二进制浮点数左移，内部直接调整 FScale。N 为负时相当于右移；
   Scale 因此超出 Integer 范围时抛 ECnBigDecimalException。

   参数：
     Res: TCnBigBinary                    - 待左移的大二进制浮点数
     N: Integer                           - 左移位数

   返回值：（无）
}

procedure BigBinaryShiftRight(Res: TCnBigBinary; N: Integer);
{* 大二进制浮点数右移，内部直接调整 FScale。N 为负时相当于左移；
   Scale 因此超出 Integer 范围时抛 ECnBigDecimalException。

   参数：
     Res: TCnBigBinary                    - 待右移的大二进制浮点数
     N: Integer                           - 右移位数

   返回值：（无）
}

function BigBinaryPower(Res: TCnBigBinary; N: Integer): Boolean;
{* 大二进制浮点数求幂，只支持非负整数幂。

   参数：
     Res: TCnBigBinary                    - 待求幂的大二进制浮点数
     N: Integer                           - 幂指数，只支持非负整数

   返回值：Boolean                        - 返回求幂是否成功
}

function BigBinaryChangeToScale(Res: TCnBigBinary; Num: TCnBigBinary;
  Scale: Integer; RoundMode: TCnBigRoundMode = drTowardsZero): Boolean;
{* 将大二进制浮点数在值不咋变的前提下转换到指定 Scale，也就是小数点后 Scale 位，可能产生舍入，按指定模式进行。
   如果 Scale 为负，代表舍入到整 2 次方。Res 可以是 Num。

   参数：
     Res: TCnBigBinary                    - 返回转换后的大二进制浮点数
     Num: TCnBigBinary                    - 待转换的大二进制浮点数
     Scale: Integer                       - 小数点后 Scale 位
     RoundMode: TCnBigRoundMode           - 舍入的规则

   返回值：Boolean                        - 返回舍入是否成功
}

function BigBinaryRoundToDigits(Res: TCnBigBinary; Num: TCnBigBinary;
  Digits: Integer; RoundMode: TCnBigRoundMode = drTowardsZero): Boolean;
{* 将大二进制浮点数在值不咋变的前提下按指定模式舍入到指定小数点后 Digits 二进制位，
   如果本身精度不够 Digits 位则不变。Res 可以是 Num。

   参数：
     Res: TCnBigBinary                    - 返回舍入后的大二进制浮点数
     Num: TCnBigBinary                    - 待舍入的大二进制浮点数
     Digits: Integer                      - 保留小数点后几个二进制位
     RoundMode: TCnBigRoundMode           - 舍入的规则

   返回值：Boolean                        - 返回舍入是否成功
}

function BigBinaryTrunc(Res: TCnBigBinary; Num: TCnBigBinary): Boolean;
{* 将大二进制浮点数 Trunc 到只剩整数。Res 可以是 Num。

   参数：
     Res: TCnBigBinary                    - 返回的大二进制浮点数
     Num: TCnBigBinary                    - 待处理的大二进制浮点数

   返回值：Boolean                        - 返回处理是否成功
}

function BigBinaryTruncTo(Res: TCnBigNumber; Num: TCnBigBinary): Boolean;
{* 将大二进制浮点数 Trunc 到只剩整数并放置于大数中。

   参数：
     Res: TCnBigNumber                    - 返回的大整数
     Num: TCnBigBinary                    - 待处理的大二进制浮点数

   返回值：Boolean                        - 返回处理是否成功
}

function BigBinaryDebugDump(Num: TCnBigBinary): string;
{* 打印大二进制浮点数内部信息。

   参数：
     Num: TCnBigBinary                    - 待打印的大二进制浮点数

   返回值：string                         - 返回内部信息字符串
}

var
  CnBigDecimalOne: TCnBigDecimal = nil;     // 表示 1 的常量
  CnBigDecimalZero: TCnBigDecimal = nil;    // 表示 0 的常量
  CnBigDecimalNegOne: TCnBigDecimal = nil;  // 表示 -1 的常量

implementation

resourcestring
  SCnNotImplemented = 'NOT Implemented.';
  SCnScaleOutOfRange = 'Scale Out of Range.';
  SCnDivPrecisionOutOfRange = 'Division Precision Out of Range.';
  SCnNumberTooLarge = 'Number Too Large.';
  SCnRoundModeNotSupport = 'Round Mode Not Support.';
  SCnSqrtRangeError = 'Sqrt Range Error.';
  SCnErrorBigDecimalMemSize = 'Memory Size Error.';

const
  // 防护常量
  CN_SQRT_MAX_ITERATIONS = 256;                 // 开方牛顿迭代的防御性上限
  CN_BIGDECIMAL_MAX_DIV_EXPAND = 1000000;       // 除法放大倍数、舍入时构造 10 的幂的位数上限，
                                                // 也是加减时两边 Scale 差的上限。
                                                // 10 的幂改用快速幂后，10^1000000 约 0.4 秒
  CN_BIGDECIMAL_MAX_RATIONAL_SCALE = 100000;    // 转大有理数时允许的最大 Scale
  CN_BIG_BINARY_MAX_SETDEC_DIGITS = 100000;     // BigBinarySetDec 整数分支十进制位数上限
  CN_BIG_BINARY_MAX_SETDEC_FRAC_DIGITS = 10000; // BigBinarySetDec 小数分支十进制位数上限
  CN_MIN_BIGNUMBER_MEM_SIZE = SizeOf(Byte) + SizeOf(Byte) +
    SizeOf(Integer) + SizeOf(Integer);          // 序列化 BigNumber 块最小长度（10 字节）
  CN_BIGDECIMAL_LOG2_10 = 3.3219280948873623;   // 量级预判估算用

  // 5 或 10 的幂的指数不到这个数时，逐次乘常量更快（每次只有几十纳秒）；
  // 达到之后快速幂才占优，而且差距随指数增大：10^100000 逐次乘 14 毫秒、快速幂 5 毫秒，
  // 10^1000000 则是 7.7 秒对 0.4 秒
  CN_BIGDECIMAL_FAST_POWER_EXPONENT = 2048;

  SCN_FIVE_POWER_UINT32 = 13;
  SCN_POWER_FIVES32: array[0..13] of Cardinal = (
    1,                               // 5 ^ 0
    5,                               // 5 ^ 1
    25,                              // 5 ^ 2
    125,                             // 5 ^ 3
    625,                             // 5 ^ 4
    3125,                            // 5 ^ 5
    15625,                           // 5 ^ 6
    78125,                           // 5 ^ 7
    390625,                          // 5 ^ 8
    1953125,                         // 5 ^ 9
    9765625,                         // 5 ^ 10
    48828125,                        // 5 ^ 11
    244140625,                       // 5 ^ 12
    1220703125                       // 5 ^ 13
  );

  SCN_TEN_POWER_UINT32 = 9;
  SCN_POWER_TENS32: array[0..9] of Cardinal = (
    1,                               // 10 ^ 0
    10,                              // 10 ^ 1
    100,                             // 10 ^ 2
    1000,                            // 10 ^ 3
    10000,                           // 10 ^ 4
    100000,                          // 10 ^ 5
    1000000,                         // 10 ^ 6
    10000000,                        // 10 ^ 7
    100000000,                       // 10 ^ 8
    1000000000                       // 10 ^ 9
  );

//  SCN_POWER_TENS64: array[0..19] of TUInt64 = (
//    1,                               // 10 ^ 0
//    10,                              // 10 ^ 1
//    100,                             // 10 ^ 2
//    1000,                            // 10 ^ 3
//    10000,                           // 10 ^ 4
//    100000,                          // 10 ^ 5
//    1000000,                         // 10 ^ 6
//    10000000,                        // 10 ^ 7
//    100000000,                       // 10 ^ 8
//    1000000000,                      // 10 ^ 9
//    10000000000,                     // 10 ^ 10
//    100000000000,                    // 10 ^ 11
//    1000000000000,                   // 10 ^ 12
//    10000000000000,                  // 10 ^ 13
//    100000000000000,                 // 10 ^ 14
//    1000000000000000,                // 10 ^ 15
//    10000000000000000,               // 10 ^ 16
//    100000000000000000,              // 10 ^ 17
//    1000000000000000000,             // 10 ^ 18
//    $8AC7230489E80000                // 10 ^ 19
//
//    // 10 ^ 19 10000000000000000000 已经超了 Int64 9223372036854775807
//    // 所以得用 16 进制写但没超 UInt64 18446744073709551615，10 ^ 20 才超
//  );

var
  FLocalBigDecimalPool: TCnBigDecimalPool = nil;
  FLocalBigNumberPool: TCnBigNumberPool = nil;
  FLocalBigBinaryPool: TCnBigBinaryPool = nil;

  FDefaultDecimalPrecisionDigits: Integer = CN_BIG_DECIMAL_DEFAULT_PRECISION;
  FDefaultBinaryPrecisionDigits: Integer = CN_BIG_BINARY_DEFAULT_PRECISION;

function TrimRightZeroDot(const Str: string): string;
var
  I, Len: Integer;
begin
  Len := Length(Str);
  for I := Len downto 1 do
  begin
    if Str[I] <> '0' then
    begin
      Result := Copy(Str, 1, I);
      // 如果 0 前面还有小数点也得去掉
      if (Length(Result) > 0) and (Result[Length(Result)] = '.') then
        Result := Copy(Result, 1, Length(Result) - 1);
      Exit;
    end;
  end;
  Result := '0'; // 全是 '0' 时返回一个 0
end;

// 根据精度数字整出一个差值供迭代求解过程中停止
procedure GetGapFromPrecisionDigits(Precision: Integer; Gap: TCnBigDecimal);
begin
  if Precision <= 0 then
    Precision := FDefaultDecimalPrecisionDigits;

  Gap.FValue.SetOne;
  Gap.FScale := Precision + 1;
end;

function CheckScaleAddRange(Scale1, Scale2: Integer): Integer;
begin
  if IsInt32AddOverflow(Scale1, Scale2) then
    raise ECnBigDecimalException.Create(SCnScaleOutOfRange);
  Result := Scale1 + Scale2;
end;

function CheckScaleMulRange(Scale, Num: Integer): Integer;
begin
  if IsInt32MulOverflow(Scale, Num) then
    raise ECnBigDecimalException.Create(SCnScaleOutOfRange);
  Result := Scale * Num;
end;

// 两数相减得到的 Scale 的范围检查。不能写成 CheckScaleAddRange(Scale1, -Scale2)：
// Scale2 为 Low(Integer) 时取负会回绕，溢出就查不出来了
function CheckScaleSubRange(Scale1, Scale2: Integer): Integer;
begin
  if IsInt32SubOverflow(Scale1, Scale2) then
    raise ECnBigDecimalException.Create(SCnScaleOutOfRange);
  Result := Scale1 - Scale2;
end;

// 加减要对齐小数点，得把一边乘以 10 的 Scale 差次幂，结果至少有 Scale 差那么多位。
// 差太大时算得太久（100 万位要 0.6 秒，21 亿位要几个小时），超过上限直接拒绝
function CheckScaleGapRange(Scale1, Scale2: Integer): Integer;
begin
  Result := CheckScaleSubRange(Scale1, Scale2);
  if (Result > CN_BIGDECIMAL_MAX_DIV_EXPAND) or (-Result > CN_BIGDECIMAL_MAX_DIV_EXPAND) then
    raise ECnBigDecimalException.Create(SCnScaleOutOfRange);
end;

// 向下取整的整数除法。Delphi 的 div 是向零截断，负数除不尽时要再减 1
function FloorDiv64(A, B: Int64): Int64;
begin
  Result := A div B;
  if (A < 0) and (A mod B <> 0) then
    Dec(Result);
end;

// 2^Exponent <= |值| < 2^(Exponent + 1) 时，|值| 的十进制最高位指数（位数 - 1）的下界。
// log10(2) 介于 0.30102999 和 0.30103 之间，拿它们当上下界来算，不用构造 10 的幂。
// Exponent 为负时乘以较小的常数反而变大，所以下界用大的那个常数
function DecExpLowerBound(Exponent: Int64): Int64;
begin
  if Exponent >= 0 then
    Result := FloorDiv64(Exponent * 30102999, 100000000)      // Exponent * 0.30102999
  else
    Result := FloorDiv64(Exponent * 30103, 100000);           // Exponent * 0.30103
end;

// 同上，是上界
function DecExpUpperBound(Exponent: Int64): Int64;
begin
  if Exponent >= -1 then
    Result := FloorDiv64((Exponent + 1) * 30103 + 99999, 100000) - 1   // ceil((Exponent + 1) * 0.30103) - 1
  else
    Result := FloorDiv64((Exponent + 1) * 30102999 + 99999999, 100000000) - 1;
end;

// 估算 Value / 10^Scale（IsDecimal）或 Value / 2^Scale 形态值的
// 二进制最高位指数。十进制时对真实指数有 ±2 以内的估计误差，供各浮点转换在
// 正式规约前做量级预判，避免对极端 Scale 的输入计算 5^|Scale| 级别的巨量中间结果。
function EstimateBinaryExp(Num: TCnBigNumber; Scale: Integer; IsDecimal: Boolean): Integer;
var
  D: Double;
begin
  if IsDecimal then
  begin
    // Trunc 到 Integer 对超过 MaxInt 的值属于未定义行为（|Scale| 极大时
    // Scale * Log2(10) 可达 7×10^9），先钳制到安全范围；阈值比较所需的
    // 精度远小于该量级，钳制不影响判定正确性
    D := Scale * CN_BIGDECIMAL_LOG2_10;
    if D > 1000000000 then
      D := 1000000000
    else if D < -1000000000 then
      D := -1000000000;
    Result := Num.GetBitsCount - 1 - Trunc(D);
  end
  else
    Result := Num.GetBitsCount - 1 - Scale;
end;

procedure RoundDecimalByMode(Quotient, Divisor, Remainder: TCnBigNumber; QWillBeNeg: Boolean;
  Mode: TCnBigRoundMode);
var
  R2: TCnBigNumber;
  R2CD: Integer;
begin
  if Remainder.IsZero then
    Exit;

  case Mode of
    drAwayFromZero:            // 往绝对值大的数取
      begin
        BigNumberAddWord(Quotient, 1);
      end;
    drTowardsZero:             // 往绝对值小的数取，等于只留整数部分的 Trunc
      begin
        // 啥都不用做
      end;
    drCeilingToInfinite:       // 往正无穷大取
      begin
        if not QWillBeNeg then
          BigNumberAddWord(Quotient, 1);
      end;
    drFloorToNegInfinite:      // 往负无穷大取
      begin
        if QWillBeNeg then
          BigNumberAddWord(Quotient, 1);
      end;
  else
    R2 := FLocalBigNumberPool.Obtain;
    try
      BigNumberCopy(R2, Remainder);
      BigNumberShiftLeftOne(R2, R2);
      R2CD := BigNumberCompare(R2, Divisor);

      // 四舍五入模式下，R2CD 如果大于等于 0，说明余数大于等于 5，要入
      // 四舍六入模式下，如果等于 0，要判断商的末位是否奇，奇才入，其余情况不入
      // 确定入与否后，无需再根据正负处理，舍都是朝绝对值小的方向，入是绝对值大的方向
      case Mode of
        drRound:         // 四舍五入、入至绝对值大的数
          begin
            if R2CD >= 0 then
              BigNumberAddWord(Quotient, 1);
          end;
        dr465RoundEven:     // 四舍六入五成双、入至绝对值大的数
          begin
            if (R2CD > 0) or ((R2CD = 0) and Quotient.IsOdd) then
              BigNumberAddWord(Quotient, 1);
          end;
      end;
    finally
      FLocalBigNumberPool.Recycle(R2);
    end;
  end;
end;

// 大数乘以 Base 的 Power 次方的快速幂实现，Base 是 5 或 10，由 BigNumberMulPower5 / 10
// 在指数较大时调用。逐次乘常量的耗时随位数平方增长，指数大了得用快速幂。
// 结果超出大数容量时会失败，返回值不能忽略
procedure InternalBigNumberMulPowerFast(Num: TCnBigNumber; Base, Power: Integer);
var
  T: TCnBigNumber;
begin
  T := nil;
  try
    T := FLocalBigNumberPool.Obtain;
    T.SetWord(Base);
    if not T.PowerWord(Power) or not BigNumberMul(Num, Num, T) then
      raise ECnBigDecimalException.Create(SCnScaleOutOfRange);
  finally
    FLocalBigNumberPool.Recycle(T);
  end;
end;

// 大数乘以 10 的 Power5 次方，不支持负
procedure BigNumberMulPower5(Num: TCnBigNumber; Power5: Integer);
var
  I, L, D, R: Integer;
begin
  if Power5 < 0 then
    raise ECnBigDecimalException.Create(SCnNotImplemented);

  if Power5 >= CN_BIGDECIMAL_FAST_POWER_EXPONENT then
  begin
    InternalBigNumberMulPowerFast(Num, 5, Power5);
    Exit;
  end;

  L := High(SCN_POWER_FIVES32);       // 一次能整 13 个
  D := Power5 div L;
  R := Power5 mod L;

  for I := 1 to D do                  // 一次整 13 个乘
    Num.MulWord(SCN_POWER_FIVES32[L]);
  Num.MulWord(SCN_POWER_FIVES32[R]);  // 补上乘剩下的
end;

// 大数乘以 10 的 Power10 次方，不支持负
procedure BigNumberMulPower10(Num: TCnBigNumber; Power10: Integer);
var
  I, L, D, R: Integer;
begin
  if Power10 < 0 then
    raise ECnBigDecimalException.Create(SCnNotImplemented);

  if Power10 >= CN_BIGDECIMAL_FAST_POWER_EXPONENT then
  begin
    InternalBigNumberMulPowerFast(Num, 10, Power10);
    Exit;
  end;

  L := High(SCN_POWER_TENS32);       // 一次能整 9 个
  D := Power10 div L;
  R := Power10 mod L;

  for I := 1 to D do                 // 一次整 9 个乘
    Num.MulWord(SCN_POWER_TENS32[L]);
  Num.MulWord(SCN_POWER_TENS32[R]);  // 补上乘剩下的
end;

function DefBigDecimalCompare(Item1, Item2: Pointer): Integer;
var
  A, B: TCnBigDecimal;
begin
  A := TCnBigDecimal(Item1);
  B := TCnBigDecimal(Item2);

  if (A = nil) and (B = nil) then
    Result := 0
  else if A = nil then
    Result := -1
  else if B = nil then
    Result := 1
  else
    Result := BigDecimalCompare(A, B);
end;

function DefBigBinaryCompare(Item1, Item2: Pointer): Integer;
var
  A, B: TCnBigBinary;
begin
  A := TCnBigBinary(Item1);
  B := TCnBigBinary(Item2);

  if (A = nil) and (B = nil) then
    Result := 0
  else if A = nil then
    Result := -1
  else if B = nil then
    Result := 1
  else
    Result := BigBinaryCompare(A, B);
end;

procedure BigDecimalClear(Num: TCnBigDecimal);
begin
  if Num <> nil then
  begin
    Num.FValue.Clear;
    Num.FScale := 0;
  end;
end;

function BigDecimalSetDec(const Buf: string; Res: TCnBigDecimal): Boolean;
var
  Neg: Boolean;
  Scale: Integer;
  V: string;
begin
  Result := False;
  if (Res = nil) or not BigNumberParseDecText(Buf, Neg, V, Scale) then
    Exit;

  if not Res.FValue.SetDec(AnsiString(V)) then
    Exit;
  Res.FScale := Scale;

  if (not Res.FValue.IsNegative) and Neg then
    Res.FValue.SetNegative(True);

  Result := True;
end;

function BigDecimalSetWord(W: Cardinal; Res: TCnBigDecimal): Boolean;
begin
  Res.FValue.SetWord(W);
  Res.FScale := 0;
  Result := True;
end;

function BigDecimalSetInt64(W: Int64; Res: TCnBigDecimal): Boolean;
begin
  Res.FValue.SetInt64(W);
  Res.FScale := 0;
  Result := True;
end;

function InternalBigDecimalSetFloat(Neg: Boolean; IntExponent: Integer; IntMantissa: TUInt64;
  Res: TCnBigDecimal): Boolean;
var
  C: Integer;
begin
  C := GetUInt64LowBits(IntMantissa); // 清掉 IntMantissa 右边的零并调整 Exponent 以化简
  if C > 0 then
  begin
    IntMantissa := IntMantissa shr C;
    Inc(IntExponent, C);
  end;

  // 值是 IntMantissa * 2^IntExponent
  BigNumberSetUInt64UsingInt64(Res.FValue, IntMantissa);
  if IntExponent > 0 then
  begin
    Res.FValue.ShiftLeft(IntExponent);   // 直接算出大整数结果，指数变成 0
    Res.FScale := 0;
  end
  else // 指数是负数说明有小数部分，那么每个除以 2 的要变成除以 10，IntMantissa 就得针对每个指数乘以 5
  begin
    IntExponent := -IntExponent;
    Res.FScale := IntExponent;
    BigNumberMulPower5(Res.FValue, IntExponent);
  end;

  Res.FValue.SetNegative(Neg);
  Result := True;
end;

function BigDecimalSetSingle(Value: Single; Res: TCnBigDecimal): Boolean;
var
  N: Boolean;
  E: Integer;
  S: Cardinal;
begin
  if SingleIsInfinite(Value) or SingleIsNan(Value) then
    raise ECnBigDecimalException.Create(SInvalidOp);

  if Value = 0.0 then
  begin
    Res.FValue.SetZero;
    Res.FScale := 0;
    Result := True;
    Exit;
  end;

  ExtractFloatSingle(Value, N, E, S);
  // 把 1. 开头的有效数字当成整数，E 需要减 23
  Result := InternalBigDecimalSetFloat(N, E - CN_SINGLE_SIGNIFICAND_BITLENGTH, TUInt64(S), Res);
end;

function BigDecimalSetDouble(Value: Double; Res: TCnBigDecimal): Boolean;
var
  N: Boolean;
  E: Integer;
  S: TUInt64;
begin
  if DoubleIsInfinite(Value) or DoubleIsNan(Value) then
    raise ECnBigDecimalException.Create(SInvalidOp);

  if Value = 0.0 then
  begin
    Res.FValue.SetZero;
    Res.FScale := 0;
    Result := True;
    Exit;
  end;

  ExtractFloatDouble(Value, N, E, S);
  // 把 1. 开头的有效数字当成整数，E 需要减 52
  Result := InternalBigDecimalSetFloat(N, E - CN_DOUBLE_SIGNIFICAND_BITLENGTH, S, Res);
end;

function BigDecimalSetExtended(Value: Extended; Res: TCnBigDecimal): Boolean;
var
  N: Boolean;
  E, L: Integer;
  S: TUInt64;
begin
  if ExtendedIsInfinite(Value) or ExtendedIsNan(Value) then
    raise ECnBigDecimalException.Create(SInvalidOp);

  if Value = 0.0 then
  begin
    Res.FValue.SetZero;
    Res.FScale := 0;
    Result := True;
    Exit;
  end;

  if SizeOf(Extended) = CN_EXTENDED_SIZE_8 then
    L := CN_DOUBLE_SIGNIFICAND_BITLENGTH
  else
    L := CN_EXTENDED_SIGNIFICAND_BITLENGTH;

  ExtractFloatExtended(Value, N, E, S);
  // 把 1. 开头的有效数字当成整数，E 需要减去 Extended 类型的有效数字长度
  Result := InternalBigDecimalSetFloat(N, E - L, S, Res);
end;

function BigDecimalToString(Num: TCnBigDecimal): string;
var
  C: Char;
  S: string;
  L: Integer;
begin
  Result := '';
  S := Num.FValue.ToDec;
  L := Length(S);

  if L = 0 then
    Exit;

  if Num.FValue.IsZero then
  begin
    Result := '0';
    Exit;
  end;

  // 抛弃正负号先
  C := #0;
  if (S[1] = '-') or (S[1] = '+') then
  begin
    C := S[1];
    Delete(S, 1, 1);
    Dec(L);
  end;

  // 确定小数点位置
  if Num.FScale < 0 then
    Result := S + StringOfChar('0', -Num.FScale)
  else if Num.FScale = 0 then
    Result := S
  else if Num.FScale >= L then
  begin
    Result := '0.' + StringOfChar('0', Num.FScale - L) + S;
    Result := TrimRightZeroDot(Result);
  end
  else
  begin
    Result := Copy(S, 1, L - Num.FScale) + '.' + Copy(S, L - Num.FScale + 1, MaxInt);
    Result := TrimRightZeroDot(Result);
  end;

  // 小数点后去掉 0 之后，再把正负号加回来
  if C <> #0 then
    Result := C + Result;
end;

// 通过巨大的变换让大十进制浮点数的原始值等于 Value / 2^Scale，并且有效数字满足特定位数 
type
  TCnFloatConvertStatus = (fcsNormal, fcsZero, fcsOverflow);
  {* 大数尾数按 IEEE754 规则整理的结果：规格化、应返回零、应返回无穷 }

// 把已归一到 Bits 位的尾数按 IEEE754 规则整理成 CombineFloat* 可接受的参数。
//   M            - 完整尾数，共 Bits 位（含隐含前导 1 或显式整数位），Bits <= 64
//   Exp          - M 最高位对应的无偏二进制指数，即原值 = M * 2^(Exp - Bits + 1)
//   MinNormalExp - 规格化数的最小无偏指数：Single -126 / Double -1022 / Extended -16382
//   ImplicitLeadingOne - True 表示有效数字含隐含前导 1（Single/Double，最高位
//                  写入时会被 Combine 去除）；False 表示含显式整数位（80 位 Extended）
//   TailAbove    - True 表示真值比 M 略大（第一次舍入丢了非零的低位而没有进位）
//   TailBelow    - True 表示真值比 M 略小（第一次舍入进过位）
//                  M 是先舍到 Bits 位再送到这里的，次正规范围内还要再舍一次；
//                  再舍时看起来恰好是一半的，要靠这两个标记判断真值其实在哪一边
// 调整后：
//   fcsNormal  - M 为完整尾数，Exp 为可传给 CombineFloat* 的无偏指数
//   fcsZero    - 原值小于最小次正规数的一半，调用方应返回带符号零
//   fcsOverflow- 原值超出规格化上界，调用方应返回带符号无穷
function InternalAdjustFloatMantissa(var M: TUInt64; Bits: Integer;
  var Exp: Integer; MinNormalExp: Integer; ImplicitLeadingOne: Boolean;
  TailAbove, TailBelow: Boolean): TCnFloatConvertStatus;
var
  Shift: Integer;
  RoundBit, Sticky: Boolean;
begin
  // 超出规格化上界（最大无偏指数为 -MinNormalExp + 1），应返回无穷
  if Exp > -MinNormalExp + 1 then
  begin
    Result := fcsOverflow;
    Exit;
  end;

  if Exp >= MinNormalExp then
  begin
    // 规格化范围。注意不能剥离最高位的前导 1：CombineFloatSingle/Double
    // 以该位区分规格化与非规格化形态，剥离后会误判成非规格化数
    Result := fcsNormal;
    Exit;
  end;

  // 次正态范围：右移并把结果舍入到最近（半到偶）
  Shift := MinNormalExp - Exp;   // >= 1
  if Shift > Bits then          // 尾数整体被移出，连最小次正态的一半都不到
  begin
    Result := fcsZero;
    Exit;
  end;

  RoundBit := (M and (TUInt64(1) shl (Shift - 1))) <> 0;
  if RoundBit and (Shift > 1) then
    Sticky := (M and ((TUInt64(1) shl (Shift - 1)) - 1)) <> 0
  else
    Sticky := False;

  // Shift 恰等于 Bits（Extended 的 64）时，x86 的变量移位计数
  // 对 64 取模，shr 64 是空移位而非整体移出，导致该区间次正规数经进位分支
  // 被放大 2^63 倍输出为最小规格化数。数学上此时商恒为 0，须显式清零。
  if Shift >= Bits then
    M := 0
  else
    M := M shr Shift;

  // 看起来恰好是一半时，可能只是第一次舍入把信息丢了（M 是先舍到 Bits 位的）。M 的低位
  // 全是零而 RoundBit 为真时，按第一次舍入留下的标记判断真值在上方还是下方，否则会差 1 ulp
  if RoundBit and not Sticky then
  begin
    if TailAbove then
      Sticky := True
    else if TailBelow then
      RoundBit := False;
  end;

  if RoundBit and (Sticky or ((M and 1) <> 0)) then
    Inc(M);

  if M = 0 then
  begin
    Result := fcsZero;
    Exit;
  end;

  if (M and (TUInt64(1) shl (Bits - 1))) <> 0 then
  begin
    // 进位后成为最小规格化数
    M := TUInt64(1) shl (Bits - 1);
    Exp := MinNormalExp;
    Result := fcsNormal;
    Exit;
  end;

  // 次正态：指数字段为 0。注意两种格式的契约差异：
  //   隐前导 1 格式（Single/Double，ImplicitLeadingOne 为 True）：尾数是裸小数，
  //     指数取最小规格化指数，使 值 = 尾数 * 2^(指数 - (Bits - 1)) 成立；
  //   显整数位格式（Extended，ImplicitLeadingOne 为 False）：尾数含整数位，
  //     指数取最小规格化指数 - 1（即指数域为 0），公式同样成立。
  if ImplicitLeadingOne then
    Exp := MinNormalExp
  else
    Exp := MinNormalExp - 1;
  Result := fcsNormal;
end;

function InternalBigDecimalConvertToBitsCount(Num: TCnBigDecimal; BitsCount: Integer;
  MinNormalExp: Integer; var TailAbove, TailBelow: Boolean): Boolean;
var
  C, D: Integer;
  Di, R, Tmp: TCnBigNumber;
  RoundBit, Sticky, Neg: Boolean;
begin
  TailAbove := False;   // 真值比舍入后的尾数略大
  TailBelow := False;   // 真值比舍入后的尾数略小（进过位）
//  FValue * 10^-FScale 要变成 M * 2^E 次方的形式，FValue 就得乘以 5^-FScale，如果 FScale < 0，就是直接乘 5^-FScale
//  如果 FScale > 0，意味着 FValue 要除以 5 的 FScale 次方，
//  (FValue * 5^-FScale) * 2^-FScale，然后还得再次规约，让前者成为特定位数，后者再调整

  Result := False;
  if Num <> nil then
  begin
    if Num.FScale < 0 then
    begin
      BigNumberMulPower5(Num.FValue, -Num.FScale);  // 乘 5 的正整数次方
    end
    else // FScale 大于 0
    begin
      // 除以 5 的 FScale 次方。注意不能取巧地除以 10 的 FScale 次方（减 FScale）
      // 再乘以 2 的 FScale 次方（左移），因为两个操作里 FScale 含义不一样了
      // 得以二进制的方式把 FValue 直接除以 5 的 FScale 次方，得到的结果要二进制调整 FScale 值

      Di := FLocalBigNumberPool.Obtain;
      R := FLocalBigNumberPool.Obtain;
      try
        Di.SetWord(5);
        Di.PowerWord(Num.FScale); // 得到除数

        // FValue / Di 要得到小数结果，所以不能直接 BigNumberDiv，得将 FValue 扩大 2 的整数次方
        // 扩大多少次方取决于精度，需要让除得的商至少保留 BitsCount 个有效位：
        // 5 的 FScale 次方约占用 2.33 * FScale 个二进制位，商的有效位数约为
        // bits(FValue) + C - 2.33 * FScale，因此 C 取 2.5 * FScale + BitsCount + 8 并留足余量。
        // 原先只放大 2 * FScale 位，位数不足时商会直接变成 0，小数值会整体算错
        C := (Num.FScale * 5) div 2 + BitsCount + 8;
        if C < CN_BIG_BINARY_DEFAULT_PRECISION then
          C := CN_BIG_BINARY_DEFAULT_PRECISION;

        BigNumberShiftLeft(Num.FValue, Num.FValue, C);
        BigNumberDiv(Num.FValue, R, Num.FValue, Di);
        TailAbove := not R.IsZero;                   // 丢了余数，真值比商略大
        Num.FScale := Num.FScale + C;
      finally
        FLocalBigNumberPool.Recycle(R);
        FLocalBigNumberPool.Recycle(Di);
      end;
    end;

    // 再规约，注意此时 FValue 和 FScale 已经是 2^ 关系了（Num 相当于一个 TCnBigBinary 了）
    C := Num.FValue.GetBitsCount;
    if C < BitsCount then
    begin
      D := BitsCount - C;
      Num.FValue.ShiftLeft(D);
      Num.FScale := Num.FScale + D;
    end
    else if C > BitsCount then
    begin
      D := C - BitsCount;  // 要截掉 D 个位，也就是要把 FScale 减少 D

      // 先取舍入位与粘滞位，再做最近舍入（半到偶），避免直接截断差 1 ulp
      RoundBit := Num.FValue.IsBitSet(D - 1);
      // 舍入位为 0 时用不到粘滞位，除非值落在次规格化范围：那里还有第二次舍入，
      // 要靠粘滞位知道真值比舍完的尾数略大。规格化范围内不多做这一次拷贝。
      // 这里 FScale 已经是二进制指数：值 = FValue * 2^(-FScale)，最高位的指数是 C - 1 - FScale
      if (D > 1) and (RoundBit or (Int64(C) - 1 - Num.FScale < MinNormalExp)) then
      begin
        Tmp := FLocalBigNumberPool.Obtain;
        try
          BigNumberCopy(Tmp, Num.FValue);
          BigNumberKeepLowBits(Tmp, D - 1);  // 只留被丢弃的低 D - 1 位
          Sticky := not Tmp.IsZero;
        finally
          FLocalBigNumberPool.Recycle(Tmp);
        end;
      end
      else
        Sticky := False;

      Num.FValue.ShiftRight(D);
      Num.FScale := Num.FScale - D;

      if RoundBit and (Sticky or Num.FValue.IsOdd) then
      begin
        TailBelow := True;             // 进过位，真值比尾数略小；此时前面丢的余数无关紧要
        TailAbove := False;
        // AddWord 对负数执行的是减法，此处要加的是尾数量值，需先清符号再恢复
        Neg := Num.FValue.IsNegative;
        Num.FValue.SetNegative(False);
        BigNumberAddWord(Num.FValue, 1);
        Num.FValue.SetNegative(Neg);
        // 进位可能多出一位（如 0b1111 变 0b10000），需右移回指定位数并调整 FScale
        if Num.FValue.GetBitsCount > BitsCount then
        begin
          Num.FValue.ShiftRight(1);
          Dec(Num.FScale); // 尾数减半则除数也要减半，否则值被多除了一个 2
        end;
      end
      else if RoundBit or Sticky then
        TailAbove := True;             // 丢了非零的位却没有进位，真值比尾数略大
    end;
    Result := True;
  end;
end;

function BigDecimalToSingle(Num: TCnBigDecimal): Single;
var
  T: TCnBigDecimal;
  E: Integer;
  M: TUInt64;
  St: TCnFloatConvertStatus;
  EstExp: Integer;
  TailAbove, TailBelow: Boolean;
begin
  if Num.Value.IsZero then
  begin
    Result := 0.0;
    Exit;
  end;

  // 量级预判，明显超出规格化范围时直接返回带符号无穷或零
  EstExp := EstimateBinaryExp(Num.FValue, Num.FScale, True);
  if EstExp >= CN_SINGLE_MAX_EXPONENT + 2 then
  begin
    Result := SingleInfinity(Num.IsNegative);
    Exit;
  end;
  if EstExp <= CN_SINGLE_MIN_NORMAL_EXPONENT - CN_SINGLE_SIGNIFICAND_BITLENGTH - 4 then
  begin
    Result := 0.0;
    if Num.IsNegative then
      Result := -Result;
    Exit;
  end;

  T := FLocalBigDecimalPool.Obtain;
  try
    BigDecimalCopy(T, Num);
    InternalBigDecimalConvertToBitsCount(T, CN_SINGLE_SIGNIFICAND_BITLENGTH + 1,
      CN_SINGLE_MIN_NORMAL_EXPONENT, TailAbove, TailBelow);

    M := BigNumberGetUInt64UsingInt64(T.FValue);          // 完整尾数，共 24 位
    E := CN_SINGLE_SIGNIFICAND_BITLENGTH - T.FScale;      // 无偏二进制指数

    St := InternalAdjustFloatMantissa(M, CN_SINGLE_SIGNIFICAND_BITLENGTH + 1, E,
      CN_SINGLE_MIN_NORMAL_EXPONENT, True, TailAbove, TailBelow);
    case St of
      fcsZero:
        begin
          Result := 0.0;
          if Num.IsNegative then
            Result := -Result;
        end;
      fcsOverflow:
        Result := SingleInfinity(Num.IsNegative);
      fcsNormal:
        CombineFloatSingle(Num.IsNegative, E, Cardinal(M), Result);
    end;
  finally
    FLocalBigDecimalPool.Recycle(T);
  end;
end;

function BigDecimalToDouble(Num: TCnBigDecimal): Double;
var
  T: TCnBigDecimal;
  E: Integer;
  M: TUInt64;
  St: TCnFloatConvertStatus;
  EstExp: Integer;
  TailAbove, TailBelow: Boolean;
begin
  if Num.Value.IsZero then
  begin
    Result := 0.0;
    Exit;
  end;

  // 量级预判，明显超出规格化范围时直接返回带符号无穷或零
  EstExp := EstimateBinaryExp(Num.FValue, Num.FScale, True);
  if EstExp >= CN_DOUBLE_MAX_EXPONENT + 2 then
  begin
    Result := DoubleInfinity(Num.IsNegative);
    Exit;
  end;
  if EstExp <= CN_DOUBLE_MIN_NORMAL_EXPONENT - CN_DOUBLE_SIGNIFICAND_BITLENGTH - 4 then
  begin
    Result := 0.0;
    if Num.IsNegative then
      Result := -Result;
    Exit;
  end;

  T := FLocalBigDecimalPool.Obtain;
  try
    BigDecimalCopy(T, Num);
    InternalBigDecimalConvertToBitsCount(T, CN_DOUBLE_SIGNIFICAND_BITLENGTH + 1,
      CN_DOUBLE_MIN_NORMAL_EXPONENT, TailAbove, TailBelow);

    M := BigNumberGetUInt64UsingInt64(T.FValue);          // 完整尾数，共 53 位
    E := CN_DOUBLE_SIGNIFICAND_BITLENGTH - T.FScale;      // 无偏二进制指数

    St := InternalAdjustFloatMantissa(M, CN_DOUBLE_SIGNIFICAND_BITLENGTH + 1, E,
      CN_DOUBLE_MIN_NORMAL_EXPONENT, True, TailAbove, TailBelow);
    case St of
      fcsZero:
        begin
          Result := 0.0;
          if Num.IsNegative then
            Result := -Result;
        end;
      fcsOverflow:
        Result := DoubleInfinity(Num.IsNegative);
      fcsNormal:
        CombineFloatDouble(Num.IsNegative, E, M, Result);
    end;
  finally
    FLocalBigDecimalPool.Recycle(T);
  end;
end;

function BigDecimalToExtended(Num: TCnBigDecimal): Extended;
var
  T: TCnBigDecimal;
  E, L: Integer;
  M: TUInt64;
  St: TCnFloatConvertStatus;
  ImplicitLeadingOne: Boolean;
  MinNormal, MaxExp, EstExp: Integer;
  TailAbove, TailBelow: Boolean;
begin
  if Num.Value.IsZero then
  begin
    Result := 0.0;
    Exit;
  end;

  if SizeOf(Extended) = CN_EXTENDED_SIZE_8 then
  begin
    L := CN_DOUBLE_SIGNIFICAND_BITLENGTH;       // 8 字节 Extended 按 Double 处理
    ImplicitLeadingOne := True;
    MinNormal := CN_DOUBLE_MIN_NORMAL_EXPONENT;
    MaxExp := CN_DOUBLE_MAX_EXPONENT;
  end
  else
  begin
    L := CN_EXTENDED_SIGNIFICAND_BITLENGTH;     // 80/128 位 Extended 尾数含整数位
    ImplicitLeadingOne := False;
    MinNormal := CN_EXTENDED_MIN_NORMAL_EXPONENT;
    MaxExp := CN_EXTENDED_MAX_EXPONENT;
  end;

  // 量级预判（同 ToSingle/ToDouble）
  EstExp := EstimateBinaryExp(Num.FValue, Num.FScale, True);
  if EstExp >= MaxExp + 2 then
  begin
    Result := ExtendedInfinity(Num.IsNegative);
    Exit;
  end;
  if EstExp <= MinNormal - L - 4 then
  begin
    Result := 0.0;
    if Num.IsNegative then
      Result := -Result;
    Exit;
  end;

  T := FLocalBigDecimalPool.Obtain;
  try
    BigDecimalCopy(T, Num);
    InternalBigDecimalConvertToBitsCount(T, L + 1, MinNormal, TailAbove, TailBelow);

    M := BigNumberGetUInt64UsingInt64(T.FValue);
    E := L - T.FScale;                          // 无偏二进制指数

    St := InternalAdjustFloatMantissa(M, L + 1, E, MinNormal, ImplicitLeadingOne, TailAbove, TailBelow);
    case St of
      fcsZero:
        begin
          Result := 0.0;
          if Num.IsNegative then
            Result := -Result;
        end;
      fcsOverflow:
        Result := ExtendedInfinity(Num.IsNegative);
      fcsNormal:
        CombineFloatExtended(Num.IsNegative, E, M, Result);
    end;
  finally
    FLocalBigDecimalPool.Recycle(T);
  end;
end;

function BigDecimalEqual(Num1: TCnBigDecimal; Num2: TCnBigDecimal): Boolean;
begin
  Result := BigDecimalCompare(Num1, Num2) = 0;
end;

function BigDecimalCompare(Num1, Num2: TCnBigDecimal): Integer;
var
  T: TCnBigNumber;
  E1, E2: Int64;
  L: Integer;
begin
  if Num1.FValue.IsZero then
  begin
    if Num2.FValue.IsZero then
      Result := 0   // 都是 0，相等
    else if Num2.FValue.IsNegative then
      Result := 1   // 0 大于负
    else
      Result := -1; // 0 小于正
  end
  else if Num2.FValue.IsZero then
  begin
    if not Num1.FValue.IsNegative then
      Result := 1     // 正大于 0
    else
      Result := -1;   // 负小于 0
  end
  else if Num1.FValue.IsNegative and not Num2.FValue.IsNegative then // 都不为 0，负小于正
    Result := -1
  else if not Num1.FValue.IsNegative and Num2.FValue.IsNegative then // 都不为 0，正大于负
    Result := 1
  else if Num1.FScale = Num2.FScale then // 符号相同，先看指数是否相同
    Result := BigNumberCompare(Num1.FValue, Num2.FValue)
  else // 符号相同，指数不同
  begin
    // 要把 Scale 大的也就是小数点靠左因而可能相对较小的 Value，
    // 乘以 10 的指数差次幂以对齐小数点，再和另一个比较（无需保持值不变，所以和加减有区别）。
    // Scale 的差超出 Integer 时照旧报错，所以先做这一步检查。之后对齐之前先比量级：
    // 两边十进制最高位指数的取值范围不重叠时，范围大的那个数绝对值一定大，不用对齐。
    // 否则 Scale 差到几百万时得乘 10^Δ，要花几秒
    L := CheckScaleSubRange(Num1.FScale, Num2.FScale);   // 先检查再取池对象，抛异常时不会有对象留在池外

    // 值 = 有效数字 * 10^(-Scale)，有效数字的十进制指数减去 Scale 就是值的十进制指数
    E1 := DecExpLowerBound(Int64(Num1.FValue.GetBitsCount) - 1) - Num1.FScale;   // 下界
    E2 := DecExpLowerBound(Int64(Num2.FValue.GetBitsCount) - 1) - Num2.FScale;
    if E1 > DecExpUpperBound(Int64(Num2.FValue.GetBitsCount) - 1) - Num2.FScale then
    begin
      Result := 1;
      if Num1.FValue.IsNegative then   // 两个都是负数时，绝对值大的反而小
        Result := -Result;
    end
    else if E2 > DecExpUpperBound(Int64(Num1.FValue.GetBitsCount) - 1) - Num1.FScale then
    begin
      Result := -1;
      if Num1.FValue.IsNegative then
        Result := -Result;
    end
    else
    begin
      T := FLocalBigNumberPool.Obtain;

      try
        if L > 0 then
        begin
          BigNumberCopy(T, Num2.FValue);
          BigNumberMulPower10(T, L);
          Result := BigNumberCompare(Num1.FValue, T);
        end
        else
        begin
          BigNumberCopy(T, Num1.FValue);
          L := -L;
          BigNumberMulPower10(T, L);
          Result := BigNumberCompare(T, Num2.FValue);
        end;
      finally
        FLocalBigNumberPool.Recycle(T);
      end;
    end;
  end;
end;

function BigDecimalCompare(Num1: TCnBigDecimal; Num2: Int64): Integer;
var
  T: TCnBigDecimal;
begin
  if not Num1.IsNegative and (Num2 < 0) then
    Result := 1
  else if Num1.IsNegative and (Num2 > 0) then
    Result := -1
  else if Num1.IsZero and (Num2 = 0) then
    Result := 0
  else
  begin
    T := FLocalBigDecimalPool.Obtain;
    try
      T.FScale := 0;
      T.FValue.SetInt64(Num2);
      Result := BigDecimalCompare(Num1, T);
    finally
      FLocalBigDecimalPool.Recycle(T);
    end;
  end;
end;

function BigDecimalCompare(Num1: TCnBigDecimal; Num2: Extended): Integer;
var
  T: TCnBigDecimal;
begin
  if ExtendedIsNan(Num2) then
    raise ECnBigDecimalException.Create(SInvalidOp);

  // Inf 可比：+Inf 大于任何有限值，-Inf 小于任何有限值，不经 SetExtended 转换
  if ExtendedIsInfinite(Num2) then
  begin
    if Num2 > 0 then
      Result := -1
    else
      Result := 1;
    Exit;
  end;

  T := FLocalBigDecimalPool.Obtain;
  try
    T.SetExtended(Num2);
    Result := BigDecimalCompare(Num1, T);
  finally
    FLocalBigDecimalPool.Recycle(T);
  end;
end;

procedure BigDecimalCopy(Dest: TCnBigDecimal; Source: TCnBigDecimal);
begin
  if (Source <> nil) and (Dest <> nil) and (Source <> Dest) then
  begin
    BigNumberCopy(Dest.FValue, Source.FValue);
    Dest.FScale := Source.FScale;
  end;
end;

function BigDecimalGetPrecision(Num: TCnBigDecimal): Integer;
begin
  Result := 0;
  if Num <> nil then
    Result := BigNumberGetTenPrecision(Num.FValue); // 得到十进制整数位数
end;

function BigDecimalGetIntDecimalCount(Num: TCnBigDecimal;
  out IntCount: Integer; out DecimalCount: Integer): Boolean;
var
  P: Integer;
begin
  Result := False;
  if Num <> nil then
  begin
    P := BigNumberGetTenPrecision(Num.FValue);
    if Num.FScale > 0 then  // 有小数部分
    begin
      DecimalCount := Num.FScale;
      IntCount := P - DecimalCount;
      if IntCount < 0 then
        IntCount := 0;
    end
    else
    begin
      // 没有小数部分
      DecimalCount := 0;
      IntCount := P - Num.FScale;
    end;
    Result := True;
  end;
end;

function BigDecimalGetHighScale(Num: TCnBigDecimal): Integer;
begin
  Result := 0;
  if Num <> nil then
  begin
    Result := BigNumberGetTenPrecision(Num.FValue);
    // 小数点后有 FScale 位，减去有效数字
    Result := Num.FScale - Result + 1;
    if Result <= 0 then // 小数点前第几位是从 1 开始的
      Dec(Result)
  end;
end;

function BigDecimalAdd(Res: TCnBigDecimal; Num1: TCnBigDecimal;
  Num2: TCnBigDecimal): Boolean;
var
  T: TCnBigNumber;
  L: Integer;
begin
  if Num1.FValue.IsZero then
  begin
    BigDecimalCopy(Res, Num2);
    Result := True;
    Exit;
  end
  else if Num2.FValue.IsZero then
  begin
    BigDecimalCopy(Res, Num1);
    Result := True;
    Exit;
  end
  else if Num1.FScale = Num2.FScale then
  begin
    // 指数相同直接加
    Res.FScale := Num1.FScale;
    Result := BigNumberAdd(Res.FValue, Num1.FValue, Num2.FValue);
    Exit;
  end
  else
  begin
    // 要把 Scale 小的也就是小数点靠右因而可能相对较大的 Value，
    // 乘以 10 的指数差次幂并减小到同等的 Scale 以对齐小数点并保持总值不变，
    // 再和另一个相加，结果的 Scale 取小的
    L := CheckScaleGapRange(Num1.FScale, Num2.FScale);   // 先检查再取池对象，抛异常时不会有对象留在池外
    T := FLocalBigNumberPool.Obtain;

    try
      if L > 0 then
      begin
        BigNumberCopy(T, Num2.FValue);
        BigNumberMulPower10(T, L);
        Res.FScale := Num1.FScale;
        Result := BigNumberAdd(Res.FValue, Num1.FValue, T);
      end
      else
      begin
        BigNumberCopy(T, Num1.FValue);
        L := -L;
        BigNumberMulPower10(T, L);
        Res.FScale := Num2.FScale;
        Result := BigNumberAdd(Res.FValue, T, Num2.FValue);
      end;
    finally
      FLocalBigNumberPool.Recycle(T);
    end;
  end;
end;

function BigDecimalSub(Res: TCnBigDecimal; Num1: TCnBigDecimal;
  Num2: TCnBigDecimal): Boolean;
var
  T: TCnBigNumber;
  L: Integer;
begin
  if Num1.FValue.IsZero then
  begin
    BigNumberCopy(Res.FValue, Num2.FValue);
    Res.FScale := Num2.FScale;
    Res.FValue.Negate;
    Result := True;
    Exit;
  end
  else if Num2.FValue.IsZero then
  begin
    BigNumberCopy(Res.FValue, Num1.FValue);
    Res.FScale := Num1.FScale;
    Result := True;
    Exit;
  end
  else if Num1.FScale = Num2.FScale then
  begin
    // 指数相同直接减
    Res.FScale := Num1.FScale;
    Result := BigNumberSub(Res.FValue, Num1.FValue, Num2.FValue);
    Exit;
  end
  else
  begin
    // 要把 Scale 小的也就是小数点靠右因而可能相对较大的 Value，
    // 乘以 10 的指数差次幂并减小到同等的 Scale 以对齐小数点并保持总值不变，
    // 再和另一个相减，结果的 Scale 取小的
    L := CheckScaleGapRange(Num1.FScale, Num2.FScale);   // 先检查再取池对象，抛异常时不会有对象留在池外
    T := FLocalBigNumberPool.Obtain;

    try
      if L > 0 then
      begin
        BigNumberCopy(T, Num2.FValue);
        BigNumberMulPower10(T, L);
        Res.FScale := Num1.FScale;
        Result := BigNumberSub(Res.FValue, Num1.FValue, T);
      end
      else
      begin
        BigNumberCopy(T, Num1.FValue);
        L := -L;
        BigNumberMulPower10(T, L);
        Res.FScale := Num2.FScale;
        Result := BigNumberSub(Res.FValue, T, Num2.FValue);
      end;
    finally
      FLocalBigNumberPool.Recycle(T);
    end;
  end;
end;

function BigDecimalMul(Res: TCnBigDecimal; Num1: TCnBigDecimal;
  Num2: TCnBigDecimal; MulPrecision: Integer): Boolean;
begin
  if Num1.FValue.IsZero or Num2.FValue.IsZero then
  begin
    Res.SetZero;
    Result := True;
    Exit;
  end
  else
  begin
    Res.FScale := CheckScaleAddRange(Num1.FScale, Num2.FScale);
    Result := BigNumberMul(Res.FValue, Num1.FValue, Num2.FValue);
    if Result and (MulPrecision > 0) then
      Result := BigDecimalRoundToDigits(Res, Res, MulPrecision, drTowardsZero);
  end;
end;

// BigDecimalDiv 需要的放大倍数超过 CN_BIGDECIMAL_MAX_DIV_EXPAND 时调用。这时保证不了
// DivPrecision 位小数，只有商是精确的（除得尽）才能返回，否则抛出异常，Res 保持不变。
// 不放大就除得尽的，商直接是精确的。除不尽的，放大 10 的 M 次幂后能除尽，当且仅当除数
// 去掉与被除数的公约数以后只剩因子 2 和 5，M 就是要补的 2 或 5 的个数；
// 这一步只在除数不超过 18 位时判断，更大的除数除不尽就按保证不了精度处理
function InternalBigDecimalDivExact(Res, Num1, Num2: TCnBigDecimal;
  TS: Integer; Neg: Boolean): Boolean;
var
  Q, Rm, T: TCnBigNumber;
  Dv, Rr, G, X: Int64;
  A, B, M: Integer;
begin
  Result := False;
  Q := nil;
  Rm := nil;
  T := nil;
  try
    Q := FLocalBigNumberPool.Obtain;
    Rm := FLocalBigNumberPool.Obtain;

    // 先不放大除一次
    BigNumberDiv(Q, Rm, Num1.FValue, Num2.FValue);
    M := 0;
    if not Rm.IsZero then
    begin
      if BigNumberGetTenPrecision(Num2.FValue) > 18 then
        raise ECnBigDecimalException.Create(SCnDivPrecisionOutOfRange);

      Dv := Num2.FValue.GetInt64;
      Rr := Rm.GetInt64;
      if Dv < 0 then
        Dv := -Dv;
      if Rr < 0 then
        Rr := -Rr;

      // 辗转相除，X 最后是 Dv 与余数的最大公约数
      X := Dv;
      while Rr <> 0 do
      begin
        G := X mod Rr;
        X := Rr;
        Rr := G;
      end;
      X := Dv div X;
      A := 0;
      while (X mod 2) = 0 do
      begin
        X := X div 2;
        Inc(A);
      end;
      B := 0;
      while (X mod 5) = 0 do
      begin
        X := X div 5;
        Inc(B);
      end;
      if X <> 1 then
        raise ECnBigDecimalException.Create(SCnDivPrecisionOutOfRange);  // 还有别的素因子

      if A > B then
        M := A
      else
        M := B;

      // 放大 M 位再除一次，这回应当除尽
      T := FLocalBigNumberPool.Obtain;
      BigNumberCopy(T, Num1.FValue);
      BigNumberMulPower10(T, M);
      BigNumberDiv(Q, Rm, T, Num2.FValue);
      if not Rm.IsZero then
        raise ECnBigDecimalException.Create(SCnDivPrecisionOutOfRange);
    end;

    // 值 = Q * 10^M * 10^(-TS)，所以 Scale 是 TS + M；M 最多 60，相加不会溢出
    TS := CheckScaleAddRange(TS, M);
    BigNumberCopy(Res.FValue, Q);
    Res.FScale := TS;
    Res.FValue.SetNegative(Neg);
    Result := True;
  finally
    FLocalBigNumberPool.Recycle(T);
    FLocalBigNumberPool.Recycle(Rm);
    FLocalBigNumberPool.Recycle(Q);
  end;
end;

function BigDecimalDiv(Res: TCnBigDecimal; Num1: TCnBigDecimal;
  Num2: TCnBigDecimal; DivPrecision: Integer): Boolean;
var
  S: Boolean;
  M, TS: Integer;
  T, R: TCnBigNumber;
begin
  if Num2.FValue.IsZero then
    raise ECnBigDecimalException.Create(SDivByZero);

  if Num1.FValue.IsZero then
  begin
    Res.SetZero;
    Result := True;
    Exit;
  end;

  // 继续除
  S := Num1.FValue.isNegative <> Num2.FValue.IsNegative; // 符号不等结果才负
  TS := CheckScaleSubRange(Num1.FScale, Num2.FScale); // 两边 Scale 一正一负时差值可能超出 Integer

  if DivPrecision <= 0 then
    DivPrecision := FDefaultDecimalPrecisionDigits;

  // 放大倍数只取决于双方的 Scale 差，须保证结果的 Scale 不小于
  // DivPrecision + 1，令截断误差小于 10^-(DivPrecision+1)。原先按 GetTenPrecision2
  // 的位数差估算，被除数整数部分长于除数时 M 被钳为 0，TS 停留在 s1-s2，
  // 商的小数位大量丢失甚至整个丢失（如 12345678901234/3 只能得到整数部分）。
  M := CheckScaleAddRange(DivPrecision + 1, -TS);
  if M > CN_BIGDECIMAL_MAX_DIV_EXPAND then
  begin
    // 商的量级过大，要保证 DivPrecision 位小数得放大超过上限。原先退化成只保证
    // DivPrecision + 2 位有效数字却照常返回 True；现在只有商是精确的（除得尽）才返回
    Result := InternalBigDecimalDivExact(Res, Num1, Num2, TS, S);
    Exit;
  end;

  if M < 0 then  // 无需扩大、精度已经足够
    M := 0
  else if M > 0 then
    TS := CheckScaleAddRange(TS, M); // 扩大的倍数在这里抵消

  T := nil;
  R := nil;
  try
    T := FLocalBigNumberPool.Obtain;
    BigNumberCopy(T, Num1.FValue);
    BigNumberMulPower10(T, M);

    R := FLocalBigNumberPool.Obtain;
    BigNumberDiv(Res.FValue, R, T, Num2.FValue);  // Num1.FValue * 10 ^ M div Num2.FValue 得到商和余数

    RoundDecimalByMode(Res.FValue, Num2.FValue, R, Res.FValue.IsNegative, drTowardsZero);
    Res.FScale := TS;
    // TODO: 十进制约分

    BigDecimalRoundToDigits(Res, Res, DivPrecision, drTowardsZero);
    Res.FValue.SetNegative(S);
    Result := True;
  finally
    FLocalBigNumberPool.Recycle(T);
    FLocalBigNumberPool.Recycle(R);
  end;
end;

procedure BigDecimalSqrt2(Res: TCnBigDecimal; Num: TCnBigDecimal;
  RoundCount: Integer);
var
  I: Integer;
  X0, R, D: TCnBigRational;
begin
  if Num.IsNegative then
    raise ERangeError.Create(SCnSqrtRangeError);

  if Num.IsZero or Num.IsOne then
  begin
    if Res <> Num then
      BigDecimalCopy(Res, Num);

    Exit;
  end;

  if RoundCount <= 0 then
    RoundCount := CN_SQRT_DEFAULT_ROUND_COUNT;

  X0 := nil;
  R := nil;
  D := nil;

  try
    X0 := TCnBigRational.Create;
    BigDecimalToBigRational(X0, Num);
    R := TCnBigRational.Create;
    D := TCnBigRational.Create;
    D.SetIntValue(2);

    I := 0;
    while I < RoundCount do
    begin
      Inc(I);

      // R := (X0 + Num/X0) / 2;
      BigDecimalToBigRational(R, Num);
      BigRationalDiv(R, R, X0);
      BigRationalAdd(R, R, X0);
      BigRationalDiv(R, R, D);

      X0.Assign(R);
    end;
    BigRationalToBigDecimal(Res, R);
  finally
    X0.Free;
    R.Free;
    D.Free;
  end;
end;

function BigDecimalSqrt(Res: TCnBigDecimal; Num: TCnBigDecimal;
  SqrtPrecision: Integer = 0): Boolean;
var
  X0, R, T, D, G: TCnBigDecimal;
  I, P, EstT, EstG: Integer;
begin
  if Num.IsNegative then
    raise ERangeError.Create(SCnSqrtRangeError);

  if Num.IsZero or Num.IsOne then
  begin
    if Res <> Num then
      BigDecimalCopy(Res, Num);

    Result := True;
    Exit;
  end;

  R := nil;
  X0 := nil;
  T := nil;
  D := nil;
  G := nil;

  if SqrtPrecision <= 0 then
    SqrtPrecision := CN_BIG_DECIMAL_DEFAULT_PRECISION; 

  try
    G := FLocalBigDecimalPool.Obtain;
    GetGapFromPrecisionDigits(SqrtPrecision, G);

    D := FLocalBigDecimalPool.Obtain;
    D.SetWord(2);

    T := FLocalBigDecimalPool.Obtain;

    X0 := FLocalBigDecimalPool.Obtain;
    // 以 10^(P div 2) 作初值（P 为值的十进制位数估计，恒为
    // 开方结果的过估计），使牛顿迭代直接进入二次收敛。原先以 Num 自身作初值，
    // 收敛前要先经历长达位数级的线性减半阶段，大数输入久到形同死循环。
    // Scale 以符号化方式携带，极端指数的输入也不会产生巨量中间数据。
    P := BigDecimalGetPrecision(Num) - Num.FScale;
    X0.SetWord(1);
    X0.FScale := -(P div 2);

    if Res <> Num then
      R := Res
    else
      R := FLocalBigDecimalPool.Obtain;

    I := 0;
    while True do
    begin
      Inc(I);

      // R := (X0 + Num/X0) / 2;
      // 除法是截断的，工作精度留少了会停在假的不动点上（精度 1 时按 2 倍只留 2 位小数，
      // sqrt(0.21) 会收敛到 0.45，舍入成 0.4 而不是 0.5），所以多留 10 位
      BigDecimalCopy(R, Num);
      BigDecimalDiv(R, R, X0, SqrtPrecision + 10);
      BigDecimalAdd(R, R, X0);
      BigDecimalDiv(R, R, D, SqrtPrecision + 10);

      BigDecimalSub(T, R, X0);
      if T.IsNegative then
        T.Negate;

      // 间隙为零（如完全平方数且初值恰为精确根）直接收敛。
      // 注意必须先于量级预判判断，EstimateBinaryExp 对零值会给出无意义的结果
      if T.IsZero then
        Break;

      // 先用指数估计做量级预判，间隙明显小于或明显大于收敛阈值时直接判定。
      // BigDecimalCompare 对跨巨 Scale 的比较会把小 Scale 一侧乘 10^Δ，极端
      // 输入下会物质化上百 MB 的中间数据，只有量级接近时才做全量比较
      EstT := EstimateBinaryExp(T.FValue, T.FScale, True);
      EstG := EstimateBinaryExp(G.FValue, G.FScale, True);
      if EstT + 3 < EstG then
        Break;
      if EstT - 3 <= EstG then
        if BigDecimalCompare(T, G) <= 0 then
          Break;

      // 迭代上限为防御性保护：牛顿法相对误差每步平方，正常收敛只需对数次迭代
      if I >= CN_SQRT_MAX_ITERATIONS then
        Break;

      // X0 := R;
      BigDecimalCopy(X0, R);
    end;

    if Num = Res then
      BigDecimalCopy(Res, R);

    Res.RoundTo(SqrtPrecision);
    Result := True;
  finally
    if Num = Res then
      FLocalBigDecimalPool.Recycle(R);
    FLocalBigDecimalPool.Recycle(X0);
    FLocalBigDecimalPool.Recycle(T);
    FLocalBigDecimalPool.Recycle(D);
    FLocalBigDecimalPool.Recycle(G);
  end;
end;

function BigDecimalChangeToScale(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Scale: Integer; RoundMode: TCnBigRoundMode): Boolean;
var
  DS: Integer;
  D, Q, R: TCnBigNumber;
  Neg: Boolean;
begin
  DS := CheckScaleAddRange(Num.FScale, -Scale);
  if DS > CN_BIGDECIMAL_MAX_DIV_EXPAND then
  begin
    // 舍入量过大不可行，交给带守卫的 RoundToDigits 处理
    // （其内部对 TowardsZero 语义判零，其余模式拒绝）
    Result := BigDecimalRoundToDigits(Res, Num, Scale, RoundMode);
    Exit;
  end;

  if DS > 0 then // 新的小数点后的位数比原来少，要除之后舍入
  begin
    D := FLocalBigNumberPool.Obtain;
    Q := FLocalBigNumberPool.Obtain;
    R := FLocalBigNumberPool.Obtain;
    try
      D.SetOne;
      BigNumberMulPower10(D, DS);  // 算出个 10 的 DS 次方，做除数

      Neg := Num.FValue.IsNegative;
      Num.FValue.SetNegative(False);

      // 除出商和余数来
      BigNumberDiv(Q, R, Num.FValue, D);

      // 根据商和余数以及规则决定舍入
      RoundDecimalByMode(Q, D, R, Neg, RoundMode);

      BigNumberCopy(Res.FValue, Q);
      Res.FScale := Scale;
      Res.FValue.SetNegative(Neg);

      if Res <> Num then           // 如果 Num 是独立的，这里要还原其 Neg
        Num.FValue.SetNegative(Neg);
      Result := True;
    finally
      FLocalBigNumberPool.Recycle(D);
      FLocalBigNumberPool.Recycle(Q);
      FLocalBigNumberPool.Recycle(R);
    end;
  end
  else // 新的小数点位数比原来还多
  begin
    // 目标小数位比当前多出巨量位时，乘 10^-DS 的变换不可行；
    // 值在当前 Scale 下已精确表示，多出的小数位全为零，舍入是恒等变换，
    // 保持原表示即可
    if -DS > CN_BIGDECIMAL_MAX_DIV_EXPAND then
    begin
      BigDecimalCopy(Res, Num);
      Result := True;
      Exit;
    end;
    BigNumberCopy(Res.FValue, Num.FValue);
    if DS < 0 then
      BigNumberMulPower10(Res.FValue, -DS);
    Res.FScale := Scale;
    Result := True;
  end;
end;

function BigDecimalRoundToDigits(Res: TCnBigDecimal; Num: TCnBigDecimal;
  Digits: Integer; RoundMode: TCnBigRoundMode): Boolean;
var
  DS: Integer;
  D, Q, R: TCnBigNumber;
  Neg: Boolean;
begin
  Result := False;
  DS := CheckScaleAddRange(Num.FScale, -Digits);

  // DS 巨大时构造 10^DS 做舍入不可行。此时若有效数字的二进制
  // 位数保证 FValue < 10^DS，则按 TowardsZero 截断到 Digits 位的结果必为零
  // （Div 的收尾舍入恒为 drTowardsZero）；其余模式在如此极端的 DS 下无法在
  // 有限开销内完成，直接拒绝而不是形同死循环
  if DS > CN_BIGDECIMAL_MAX_DIV_EXPAND then
  begin
    if (RoundMode = drTowardsZero) and
      (Num.FValue.GetBitsCount - 1 < DS * CN_BIGDECIMAL_LOG2_10) then
    begin
      Res.SetZero;
      Result := True;
      Exit;
    end;
    raise ECnBigDecimalException.Create(SCnScaleOutOfRange);
  end;

  if DS > 0 then // 新的小数点后的位数得比原来少，才能除之后舍入
  begin
    D := FLocalBigNumberPool.Obtain;
    Q := FLocalBigNumberPool.Obtain;
    R := FLocalBigNumberPool.Obtain;
    try
      D.SetOne;
      BigNumberMulPower10(D, DS);  // 算出个 10 的 DS 次方，做除数

      Neg := Num.FValue.IsNegative;
      Num.FValue.SetNegative(False);

      // 除出商和余数来
      BigNumberDiv(Q, R, Num.FValue, D);

      // 根据商和余数以及规则决定舍入
      RoundDecimalByMode(Q, D, R, Neg, RoundMode);

      BigNumberCopy(Res.FValue, Q);
      Res.FScale := Digits;
      Res.FValue.SetNegative(Neg);

      if Res <> Num then           // 如果 Num 是独立的，这里要还原其 Neg
        Num.FValue.SetNegative(Neg);
      Result := True;
    finally
      FLocalBigNumberPool.Recycle(D);
      FLocalBigNumberPool.Recycle(Q);
      FLocalBigNumberPool.Recycle(R);
    end;
  end
  else
  begin
    BigDecimalCopy(Res, Num);
    Result := True;
  end;
end;

function BigDecimalTrunc(Res: TCnBigDecimal; Num: TCnBigDecimal): Boolean;
begin
  if Num.FScale <= 0 then // 无小数部分
  begin
    BigDecimalCopy(Res, Num);
    Result := True;
    Exit;
  end
  else // 有小数部分 FScale 位，干掉
  begin
    Result := BigDecimalChangeToScale(Res, Num, 0, drTowardsZero);
  end;
end;

procedure BigDecimalToBigRational(Res: TCnBigRational; Num: TCnBigDecimal);
var
  T: TCnBigNumber;
begin
  if (Res <> nil) and (Num <> nil) then
  begin
    // 范围检查放在最前面：原先先改 Res 再检查，抛异常时 Res 已经被改了一半
    if (Num.FScale > CN_BIGDECIMAL_MAX_RATIONAL_SCALE) or
      (-Num.FScale > CN_BIGDECIMAL_MAX_RATIONAL_SCALE) then
      raise ECnBigDecimalException.Create(SCnScaleOutOfRange);

    BigNumberCopy(Res.Numerator, Num.FValue);

    // 精确值为 FValue / (10^FScale)，如果 FScale > 0 则乘方到分母上去，否则相反数乘方到分子上去
    Res.Denominator.SetOne;
    if Num.FScale > 0 then
    begin
      // 超大规模的 10^Scale 幂会消耗海量内存与时间，入口处已经拒绝
      Res.Denominator.SetWord(10);
      Res.Denominator.PowerWord(Num.FScale);
    end
    else
    begin
      // 同上
      T := FLocalBigNumberPool.Obtain;
      try
        T.SetWord(10);
        T.PowerWord(-Num.FScale);
        BigNumberMul(Res.Numerator, Res.Numerator, T);
      finally
        FLocalBigNumberPool.Recycle(T);
      end;
    end;
    Res.Reduce;
  end;
end;

procedure BigRationalToBigDecimal(Res: TCnBigDecimal; Num: TCnBigRational;
  Digits: Integer = 20);
var
  S: string;
begin
  if (Res <> nil) and (Num <> nil) then
  begin
    S := Num.ToDec(Digits);
    if S <> '' then
      Res.SetDec(S);
  end;
end;

function BigDecimalDebugDump(Num: TCnBigDecimal): string;
begin
  Result := '10 Scale: ' + IntToStr(Num.FScale) + '. ' + BigNumberDebugDump(Num.FValue);
end;

{ TCnBigDecimal }

procedure TCnBigDecimal.AssignTo(Dest: TPersistent);
begin
  if Dest is TCnBigDecimal then
    BigDecimalCopy(TCnBigDecimal(Dest), Self)    // 赋给自身时 BigDecimalCopy 自己会跳过
  else
    inherited;
end;

procedure TCnBigDecimal.AddWord(W: Cardinal);
var
  T: TCnBigDecimal;
begin
  T := FLocalBigDecimalPool.Obtain;
  try
    T.SetWord(W);
    BigDecimalAdd(Self, Self, T);
  finally
    FLocalBigDecimalPool.Recycle(T);
  end;
end;

constructor TCnBigDecimal.Create;
begin
  inherited;
  FValue := TCnBigNumber.Create;
end;

destructor TCnBigDecimal.Destroy;
begin
  FValue.Free;
  inherited;
end;

procedure TCnBigDecimal.Clear;
begin
  FValue.Clear;
  FScale := 0;
end;

procedure TCnBigDecimal.DivWord(W: Cardinal; DivPrecision: Integer);
var
  T: TCnBigDecimal;
begin
  T := FLocalBigDecimalPool.Obtain;
  try
    T.SetWord(W);
    BigDecimalDiv(Self, Self, T, DivPrecision);
  finally
    FLocalBigDecimalPool.Recycle(T);
  end;
end;

function TCnBigDecimal.GetDebugDump: string;
begin
  Result := BigDecimalDebugDump(Self);
end;

function TCnBigDecimal.GetDecString: string;
begin
  Result := BigDecimalToString(Self);
end;

function TCnBigDecimal.IsNegative: Boolean;
begin
  Result := FValue.IsNegative;
end;

function TCnBigDecimal.IsNegOne: Boolean;
begin
  Result := FValue.IsNegOne and (FScale = 0);
end;

function TCnBigDecimal.IsOne: Boolean;
begin
  Result := FValue.IsOne and (FScale = 0);
end;

function TCnBigDecimal.IsZero: Boolean;
begin
  Result := FValue.IsZero;
end;

procedure TCnBigDecimal.MulWord(W: Cardinal);
begin
  FValue.MulWord(W);
end;

procedure TCnBigDecimal.Negate;
begin
  FValue.Negate;
end;

procedure TCnBigDecimal.RoundTo(Precision: Integer;
  RoundMode: TCnBigRoundMode);
begin
  BigDecimalChangeToScale(Self, Self, Precision, RoundMode);
end;

function TCnBigDecimal.SetDec(const Buf: string): Boolean;
begin
  Result := BigDecimalSetDec(Buf, Self);
end;

procedure TCnBigDecimal.SetDouble(Value: Double);
begin
  BigDecimalSetDouble(Value, Self);
end;

procedure TCnBigDecimal.SetExtended(Value: Extended);
begin
  BigDecimalSetExtended(Value, Self);
end;

function TCnBigDecimal.SetInt64(W: Int64): Boolean;
begin
  Result := BigDecimalSetInt64(W, Self);
end;

procedure TCnBigDecimal.SetNegative(Neg: Boolean);
begin
  FValue.SetNegative(Neg);
end;

procedure TCnBigDecimal.SetOne;
begin
  FValue.SetOne;
  FScale := 0;
end;

procedure TCnBigDecimal.SetSingle(Value: Single);
begin
  BigDecimalSetSingle(Value, Self);
end;

function TCnBigDecimal.SetWord(W: Cardinal): Boolean;
begin
  Result := BigDecimalSetWord(W, Self);
end;

procedure TCnBigDecimal.SetZero;
begin
  FValue.SetZero;
  FScale := 0;
end;

procedure TCnBigDecimal.SubWord(W: Cardinal);
var
  T: TCnBigDecimal;
begin
  T := FLocalBigDecimalPool.Obtain;
  try
    T.SetWord(W);
    BigDecimalSub(Self, Self, T);
  finally
    FLocalBigDecimalPool.Recycle(T);
  end;
end;

function TCnBigDecimal.ToString: string;
begin
  Result := BigDecimalToString(Self);
end;

function TCnBigDecimal.SaveToMem(Mem: Pointer): Integer;
var
  Lv: Integer;
  P1: PByte;
  P4: PInteger;
begin
  if Mem = nil then
  begin
    Result := SizeOf(Integer) + FValue.SaveToMem(nil) + SizeOf(Integer);
    Exit;
  end;

  Lv := FValue.SaveToMem(nil);
  Result := SizeOf(Integer) + Lv + SizeOf(Integer);

  P4 := PInteger(Mem);
  P4^ := Result;             // 4 字节总字节长度

  Inc(P4);
  P4^ := FScale;             // 4 字节 FScale

  Inc(P4);
  P1 := PByte(P4);
  FValue.SaveToMem(P1);      // 有效数字
end;

function TCnBigDecimal.LoadFromMem(Mem: Pointer; Size: Integer): Integer;
var
  P1: PByte;
  P4: PInteger;
  NewScale: Integer;
begin
  Result := 0;
  if Mem = nil then
    Exit;

  if (Size > 0) and (Size < SizeOf(Integer)) then
    raise ECnBigDecimalException.Create(SCnErrorBigDecimalMemSize);

  P4 := PInteger(Mem);
  if (Size > 0) and (Cardinal(P4^) > Cardinal(Size)) then
    raise ECnBigDecimalException.Create(SCnErrorBigDecimalMemSize);
  if Cardinal(P4^) < Cardinal(SizeOf(Integer) + SizeOf(Integer)) then
    raise ECnBigDecimalException.Create(SCnErrorBigDecimalMemSize);

  Result := P4^;                                            // 总字节长度
  Inc(P4);

  NewScale := P4^;                                          // 4 字节 FScale，等有效数字读成功后再写回
  Inc(P4);
  P1 := PByte(P4);

  // 剩余长度必须容得下最小的 BigNumber 块，否则传给内层的
  // 边界会小于等于 0 而被当作"无界"，读到声明缓冲区之外
  if (Size > 0) and (Size - SizeOf(Integer) * 2 < CN_MIN_BIGNUMBER_MEM_SIZE) then
    raise ECnBigDecimalException.Create(SCnErrorBigDecimalMemSize);

  FValue.LoadFromMem(P1, Size - SizeOf(Integer) * 2);      // 有效数字
  FScale := NewScale;
end;

{ TCnBigDecimalPool }

function TCnBigDecimalPool.CreateObject: TObject;
begin
  Result := TCnBigDecimal.Create;
end;

function TCnBigDecimalPool.Obtain: TCnBigDecimal;
begin
  Result := TCnBigDecimal(inherited Obtain);
  Result.SetZero;
end;

procedure TCnBigDecimalPool.Recycle(Num: TCnBigDecimal);
begin
  inherited Recycle(Num);
end;

{ TCnBigDecimalList }

function TCnBigDecimalList.Add(ABigDecimal: TCnBigDecimal): Integer;
begin
  Result := inherited Add(ABigDecimal);
end;

function TCnBigDecimalList.Add: TCnBigDecimal;
begin
  Result := TCnBigDecimal.Create;
  Add(Result);
end;

function TCnBigDecimalList.Add(Num: Integer): TCnBigDecimal;
begin
  Result := TCnBigDecimal.Create;
  Result.SetInt64(Num);
  Add(Result);
end;

procedure TCnBigDecimalList.AddList(List: TCnBigDecimalList);
var
  I: Integer;
  T: TCnBigDecimal;
begin
  if (List <> nil) and (List.Count > 0) then
  begin
    for I := 0 to List.Count - 1 do
    begin
      T := TCnBigDecimal.Create;
      BigDecimalCopy(T, List[I]);
      Add(T);
    end;
  end;
end;

procedure TCnBigDecimalList.BigDecimalSort;
begin
  inherited Sort(DefBigDecimalCompare);
end;

constructor TCnBigDecimalList.Create;
begin
  inherited Create(True);
end;

destructor TCnBigDecimalList.Destroy;
begin

  inherited;
end;

function TCnBigDecimalList.GetItem(Index: Integer): TCnBigDecimal;
begin
  Result := TCnBigDecimal(inherited GetItem(Index));
end;

function TCnBigDecimalList.IndexOfValue(ABigDecimal: TCnBigDecimal): Integer;
begin
  Result := 0;
  while (Result < Count) and (BigDecimalCompare(Items[Result], ABigDecimal) <> 0) do
    Inc(Result);
  if Result = Count then
    Result := -1;
end;

procedure TCnBigDecimalList.Insert(Index: Integer;
  ABigDecimal: TCnBigDecimal);
begin
  inherited Insert(Index, ABigDecimal);
end;

function TCnBigDecimalList.Remove(ABigDecimal: TCnBigDecimal): Integer;
begin
  Result := inherited Remove(ABigDecimal);
end;

procedure TCnBigDecimalList.RemoveDuplicated;
var
  I, Idx: Integer;
begin
  for I := Count - 1 downto 0 do
  begin
    // 去除重复的项
    Idx := IndexOfValue(Items[I]);
    if (Idx >= 0) and (Idx <> I) then
      Delete(I);
  end;
end;

procedure TCnBigDecimalList.SetItem(Index: Integer;
  ABigDecimal: TCnBigDecimal);
begin
  inherited SetItem(Index, ABigDecimal);
end;

procedure TCnBigDecimalList.SumTo(Sum: TCnBigDecimal);
var
  I: Integer;
begin
  Sum.SetZero;
  for I := 0 to Count - 1 do
    BigDecimalAdd(Sum, Sum, Items[I]);
end;

function TCnBigDecimalList.ToString: string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to Count - 1 do
  begin
    if I = 0 then
      Result := Items[I].ToString
    else
      Result := Result + ',' + Items[I].ToString;
  end;
end;

function TCnBigDecimalList.LoadFromMem(Mem: Pointer; Size: Integer): Integer;
const
  // 单项最小长度：4 字节总长 + 4 字节 FScale + 内层 TCnBigNumber 的
  // 4 字节总长 + 2 字节标志 + 4 字节长度
  MinItemSize = SizeOf(Integer) + SizeOf(Integer) + SizeOf(Integer) +
    SizeOf(Byte) + SizeOf(Byte) + SizeOf(Integer);
var
  I, C, L: Integer;
  P1: PByte;
  P4: PInteger;
  BN: TCnBigDecimal;
begin
  Result := 0;
  if Mem = nil then
    Exit;

  // 至少得放得下表示 Count 的 4 字节头部
  if Size <= 0 then
    raise ECnBigDecimalException.Create(SCnErrorBigDecimalMemSize);
  if Size < SizeOf(Integer) then
    raise ECnBigDecimalException.Create(SCnErrorBigDecimalMemSize);

  P4 := PInteger(Mem);
  C := P4^;
  if C < 0 then
    raise ECnBigDecimalException.Create(SCnErrorBigDecimalMemSize);
  if C > (Size - SizeOf(Integer)) div MinItemSize then
    raise ECnBigDecimalException.Create(SCnErrorBigDecimalMemSize);

  // 整体重建：先清掉原有内容
  Clear;

  Result := SizeOf(Integer);  // 已经消耗了 Count 这 4 字节
  if C > 0 then
  begin
    Inc(P4);
    P1 := PByte(P4);
    for I := 0 to C - 1 do
    begin
      if Result > Size - MinItemSize then
        raise ECnBigDecimalException.Create(SCnErrorBigDecimalMemSize);
      BN := TCnBigDecimal.Create;
      try
        // 把剩余可用长度交给单项 LoadFromMem 做边界检查
        L := BN.LoadFromMem(P1, Size - Result);
        if (L <= 0) or (L > Size - Result) then  // 单项要么抛异常要么返回正数，<=0 视为异常
          raise ECnBigDecimalException.Create(SCnErrorBigDecimalMemSize);

        Add(BN);
      except
        BN.Free;
        raise;
      end;

      Inc(P1, L);
      Inc(Result, L);
    end;
  end;
end;

function TCnBigDecimalList.SaveToMem(Mem: Pointer): Integer;
var
  I, L: Integer;
  P1: PByte;
  P4: PInteger;
begin
  Result := SizeOf(Integer);  // 写个 Count
  if Mem = nil then
  begin
    if Count > 0 then
      for I := 0 to Count - 1 do
        Inc(Result, Items[I].SaveToMem(nil));
    Exit;
  end;

  P4 := PInteger(Mem);
  P4^ := Count;               // 写个 Count

  if Count > 0 then           // 再挨个写
  begin
    Inc(P4);
    P1 := PByte(P4);
    for I := 0 to Count - 1 do
    begin
      L := Items[I].SaveToMem(P1);
      Inc(P1, L);
      Inc(Result, L);
    end;
  end;
end;

procedure BigBinaryClear(Num: TCnBigBinary);
begin
  if Num <> nil then
  begin
    Num.FValue.Clear;
    Num.FScale := 0;
  end;
end;

function BigBinarySetDec(const Buf: string; Res: TCnBigBinary): Boolean;
var
  Neg: Boolean;
  DC, DMax, I: Integer;
  S, V: string;
  P10, T, DRes: TCnBigNumber;
  TmpRes: TCnBigBinary;
begin
  Result := False;
  if (Res = nil) or not BigNumberParseDecText(Buf, Neg, V, DC) then
    Exit;

  TmpRes := FLocalBigBinaryPool.Obtain;
  try
    // V 是不含符号、小数点和分节逗号的数字串，DC 是十进制小数位数。
    if DC = 0 then
    begin
      if not TmpRes.FValue.SetDec(AnsiString(V)) then
        Exit;
      TmpRes.FScale := 0;
    end
    else if DC < 0 then // 还要乘以 10^-DC，结果仍是整数
    begin
      // 预判结果规模（约 Length(V) - DC 个十进制位），超限拒绝，
      // 防止按位乘 10 的循环对巨指数输入近乎死循环
      if (Int64(Length(V)) - DC) > CN_BIG_BINARY_MAX_SETDEC_DIGITS then
        Exit;
      if not TmpRes.FValue.SetDec(AnsiString(V)) then
        Exit;
      BigNumberMulPower10(TmpRes.FValue, -DC);
      TmpRes.FScale := 0;
    end
    else // DC > 0，说明有小数
    begin
      // 小数位数过大时按位转换的二进制循环开销为平方级，
      // 直接拒绝而不是分配巨量字符串并近乎死循环
      if DC > CN_BIG_BINARY_MAX_SETDEC_FRAC_DIGITS then
        Exit;
      if Length(V) > DC then
      begin
        S := Copy(V, 1, Length(V) - DC);             // S 是整数部分的字符串
        Delete(V, 1, Length(V) - DC);                // V 是小数点后的部分的字符串
      end
      else if Length(V) = DC then
      begin
        S := '0';
        // V 保持原样
      end
      else // V 长度比 DC 要求的位数还要小，前面要加 0
      begin
        S := '0';
        V := StringOfChar('0', DC - Length(V)) + V;
      end;

      // 分别处理 S 和 V，将其转换为整数与小数部分
      if Length(V) > MaxInt div 5 then
        Exit;
      DMax := Length(V) * 5;  // 小数部分最多转换 DMax 位，避免遇到循环停不下来
      if DMax < CN_BIG_BINARY_DEFAULT_PRECISION then
        DMax := CN_BIG_BINARY_DEFAULT_PRECISION;

      P10 := FLocalBigNumberPool.Obtain;
      T := FLocalBigNumberPool.Obtain;
      DRes := FLocalBigNumberPool.Obtain;

      try
        P10.SetOne;
        BigNumberMulPower10(P10, Length(V)); // 每次乘后要和 P10 比较以决定这一位是不是 1

        if not T.SetDec(AnsiString(V)) then
          Exit;
        I := 0;
        DRes.SetZero;

        while (I <= DMax) and not T.IsZero do
        begin
          T.MulWord(2);
          if BigNumberCompare(T, P10) >= 0 then
          begin
            DRes.ShiftLeftOne;
            DRes.SetBit(0);
            BigNumberSub(T, T, P10);
          end
          else
          begin
            DRes.ShiftLeftOne;
            // DRes.ClearBit(0);
          end;

          Inc(I);
        end;

        // 得到 I 位二进制值，在 DRes 里，就是小数点后的小数部分了，和整数部分拼起来
        if not T.SetDec(AnsiString(S)) then
          Exit;
        T.ShiftLeft(I);
        if not BigNumberAdd(TmpRes.FValue, T, DRes) then
          Exit;
        TmpRes.FScale := I;
      finally
        FLocalBigNumberPool.Recycle(P10);
        FLocalBigNumberPool.Recycle(T);
        FLocalBigNumberPool.Recycle(DRes);
      end;
    end;

    if (not TmpRes.FValue.IsNegative) and Neg then
      TmpRes.FValue.SetNegative(True);

    BigBinaryCopy(Res, TmpRes);
    Result := True;
  finally
    FLocalBigBinaryPool.Recycle(TmpRes);
  end;
end;

function BigBinarySetWord(W: Cardinal; Res: TCnBigBinary): Boolean;
begin
  Res.FValue.SetWord(W);
  Res.FScale := 0;
  Result := True;
end;

function BigBinarySetInt64(W: Int64; Res: TCnBigBinary): Boolean;
begin
  Res.FValue.SetInt64(W);
  Res.FScale := 0;
  Result := True;
end;

function InternalBigBinarySetFloat(Neg: Boolean; IntExponent: Integer; IntMantissa: TUInt64;
  Res: TCnBigBinary): Boolean;
var
  C: Integer;
begin
  C := GetUInt64LowBits(IntMantissa);  // 清掉 IntMantissa 右边的零并调整 Exponent 以化简
  if C > 0 then
  begin
    IntMantissa := IntMantissa shr C;
    Inc(IntExponent, C);
  end;

  // 值是 IntMantissa * 2^IntExponent
  BigNumberSetUInt64UsingInt64(Res.FValue, IntMantissa);
  if IntExponent > 0 then
  begin
    Res.FValue.ShiftLeft(IntExponent);   // 直接算出大整数结果，指数变成 0
    Res.FScale := 0;
  end
  else // 指数是负数说明有小数部分
  begin
    IntExponent := -IntExponent;
    Res.FScale := IntExponent;
  end;

  Res.FValue.SetNegative(Neg);
  Result := True;
end;

function BigBinarySetSingle(Value: Single; Res: TCnBigBinary): Boolean;
var
  N: Boolean;
  E: Integer;
  S: Cardinal;
begin
  if SingleIsInfinite(Value) or SingleIsNan(Value) then
    raise ECnBigBinaryException.Create(SInvalidOp);

  if Value = 0.0 then
  begin
    Res.FValue.SetZero;
    Res.FScale := 0;
    Result := True;
    Exit;
  end;

  ExtractFloatSingle(Value, N, E, S);
  // 把 1. 开头的有效数字当成整数，E 需要减 23
  Result := InternalBigBinarySetFloat(N, E - CN_SINGLE_SIGNIFICAND_BITLENGTH, TUInt64(S), Res);
end;

function BigBinarySetDouble(Value: Double; Res: TCnBigBinary): Boolean;
var
  N: Boolean;
  E: Integer;
  S: TUInt64;
begin
  if DoubleIsInfinite(Value) or DoubleIsNan(Value) then
    raise ECnBigBinaryException.Create(SInvalidOp);

  if Value = 0.0 then
  begin
    Res.FValue.SetZero;
    Res.FScale := 0;
    Result := True;
    Exit;
  end;

  ExtractFloatDouble(Value, N, E, S);
  // 把 1. 开头的有效数字当成整数，E 需要减 52
  Result := InternalBigBinarySetFloat(N, E - CN_DOUBLE_SIGNIFICAND_BITLENGTH, S, Res);
end;

function BigBinarySetExtended(Value: Extended; Res: TCnBigBinary): Boolean;
var
  N: Boolean;
  E, L: Integer;
  S: TUInt64;
begin
  if ExtendedIsInfinite(Value) or ExtendedIsNan(Value) then
    raise ECnBigBinaryException.Create(SInvalidOp);

  if Value = 0.0 then
  begin
    Res.FValue.SetZero;
    Res.FScale := 0;
    Result := True;
    Exit;
  end;

  if SizeOf(Extended) = CN_EXTENDED_SIZE_8 then
    L := CN_DOUBLE_SIGNIFICAND_BITLENGTH
  else
    L := CN_EXTENDED_SIGNIFICAND_BITLENGTH;

  ExtractFloatExtended(Value, N, E, S);
  // 把 1. 开头的有效数字当成整数，E 需要减去 Extended 类型的有效数字长度
  Result := InternalBigBinarySetFloat(N, E - L, S, Res);
end;

function BigBinarySetBigNumber(Num: TCnBigNumber; Res: TCnBigBinary): Boolean;
begin
  Res.FScale := 0;
  Result := BigNumberCopy(Res.FValue, Num) <> nil;
end;

function BigBinaryToString(Num: TCnBigBinary): string;
var
  T, P10, S: TCnBigNumber;
  I: Integer;
  D: string;
  Neg: Boolean;
begin
  Result := '';
  if Num = nil then
    Exit;

  if Num.FValue.IsZero then
  begin
    Result := '0';
    Exit;
  end;

  if Num.FScale = 0 then
  begin
    Result := Num.FValue.ToDec;
    Exit;
  end
  else if Num.FScale < 0 then
  begin
    T := FLocalBigNumberPool.Obtain;
    try
      BigNumberCopy(T, Num.FValue);
      // 整数部分的位数超过大数容量时移位会失败，不能忽略（原先输出 "1"）
      if not BigNumberShiftLeft(T, T, -Num.FScale) then
        raise ECnBigBinaryException.Create(SCnNumberTooLarge);
      Result := T.ToDec;
    finally
      FLocalBigNumberPool.Recycle(T);
    end;
  end
  else // FScale > 0，有小数部分，单独拎出来处理
  begin
    T := FLocalBigNumberPool.Obtain;
    S := nil;
    P10 := nil;

    Neg := Num.FValue.IsNegative;
    try
      // 有效数字全程按无符号运算，负号在取到整数部分后单独补上。
      // 右移会把负号一起丢掉，若整数部分为 0（也就是 |值| < 1），
      // 负号就再没有可以搭车输出的地方，最后会输出一个与自身状态相反的正数。
      BigNumberCopy(T, Num.FValue);
      T.SetNegative(False);
      T.ShiftRight(Num.FScale);
      Result := T.ToDec;  // 先右移得到整数部分
      if Neg then
        Result := '-' + Result;

      // 再把剩下的转换成小数
      BigNumberCopy(T, Num.FValue);
      T.SetNegative(False);
      BigNumberKeepLowBits(T, Num.FScale); // 只保留小数部分
      if not T.IsZero then  // 没小数部分的话只输出整数部分
      begin
        S := FLocalBigNumberPool.Obtain;
        P10 := FLocalBigNumberPool.Obtain;
        S.SetZero;
        P10.SetOne;
        BigNumberMulPower10(P10, Num.FScale); // 不能用 T.GetBitsCount，后者可能有 0，更小

        for I := Num.FScale - 1 downto 0 do
        begin
          P10.ShiftRightOne;
          if T.IsBitSet(I) then
            BigNumberAdd(S, S, P10);
        end;

        if not S.IsZero then
        begin
          D := S.ToDec; // 注意 ToDec 后长度可能不够 FScale 个，前头要补零
          if Length(D) < Num.FScale then
            D := StringOfChar('0', Num.FScale - Length(D)) + D;
          Result := Result + '.' + D;
          Result := TrimRightZeroDot(Result);
        end;
      end;
    finally
      FLocalBigNumberPool.Recycle(T);
      FLocalBigNumberPool.Recycle(S);
      FLocalBigNumberPool.Recycle(P10);
    end;
  end;
end;

function BigBinaryEqual(Num1: TCnBigBinary; Num2: TCnBigBinary): Boolean;
begin
  Result := BigBinaryCompare(Num1, Num2) = 0;
end;

function BigBinaryCompare(Num1, Num2: TCnBigBinary): Integer; overload;
var
  T: TCnBigNumber;
  E1, E2: Int64;
  L: Integer;
begin
  if Num1.FValue.IsZero then
  begin
    if Num2.FValue.IsZero then
      Result := 0   // 都是 0，相等
    else if Num2.FValue.IsNegative then
      Result := 1   // 0 大于负
    else
      Result := -1; // 0 小于正
  end
  else if Num2.FValue.IsZero then
  begin
    if not Num1.FValue.IsNegative then
      Result := 1     // 正大于 0
    else
      Result := -1;   // 负小于 0
  end
  else if Num1.FValue.IsNegative and not Num2.FValue.IsNegative then // 都不为 0，负小于正
    Result := -1
  else if not Num1.FValue.IsNegative and Num2.FValue.IsNegative then // 都不为 0，正大于负
    Result := 1
  else if Num1.FScale = Num2.FScale then // 符号相同，先看指数是否相同
    Result := BigNumberCompare(Num1.FValue, Num2.FValue)
  else // 符号相同，指数不同
  begin
    // 要把 Scale 大的也就是小数点靠左因而可能相对较小的 Value，
    // 乘以 2 的指数差次幂以对齐小数点，再和另一个比较（无需保持值不变，所以和加减有区别）。
    // Scale 的差超出 Integer 时照旧报错，所以先做这一步检查。之后对齐之前先比量级：
    // 两边二进制最高位所在的指数不同时，指数大的一方绝对值一定大，不用对齐。
    // 这样对齐要移的位数也不会超过两个操作数里较多的位数，不会超出大数容量
    L := CheckScaleSubRange(Num1.FScale, Num2.FScale);   // 先检查再取池对象，抛异常时不会有对象留在池外

    E1 := Int64(Num1.FValue.GetBitsCount) - 1 - Num1.FScale;
    E2 := Int64(Num2.FValue.GetBitsCount) - 1 - Num2.FScale;
    if E1 <> E2 then
    begin
      if E1 > E2 then
        Result := 1
      else
        Result := -1;
      if Num1.FValue.IsNegative then   // 两个都是负数时，绝对值大的反而小
        Result := -Result;
    end
    else
    begin
      T := FLocalBigNumberPool.Obtain;

      try
        if L > 0 then
        begin
          BigNumberCopy(T, Num2.FValue);
          if not BigNumberShiftLeft(T, T, L) then    // 对齐所需的位数超过大数容量时移位会失败，不能忽略
            raise ECnBigBinaryException.Create(SCnNumberTooLarge);
          Result := BigNumberCompare(Num1.FValue, T);
        end
        else
        begin
          BigNumberCopy(T, Num1.FValue);
          L := -L;
          if not BigNumberShiftLeft(T, T, L) then
            raise ECnBigBinaryException.Create(SCnNumberTooLarge);
          Result := BigNumberCompare(T, Num2.FValue);
        end;
      finally
        FLocalBigNumberPool.Recycle(T);
      end;
    end;
  end;
end;

function BigBinaryCompare(Num1: TCnBigBinary; Num2: Int64): Integer; overload;
var
  T: TCnBigBinary;
begin
  if not Num1.IsNegative and (Num2 < 0) then
    Result := 1
  else if Num1.IsNegative and (Num2 > 0) then
    Result := -1
  else if Num1.IsZero and (Num2 = 0) then
    Result := 0
  else
  begin
    T := FLocalBigBinaryPool.Obtain;
    try
      T.FScale := 0;
      T.FValue.SetInt64(Num2);
      Result := BigBinaryCompare(Num1, T);
    finally
      FLocalBigBinaryPool.Recycle(T);
    end;
  end;
end;

// 通过值基本不变的变换让大二进制浮点数的有效数字满足特定位数，超长时截断，不够时乘 2 的整数次方补全，并同时都调整 FScale
function InternalBigBinaryChangeToBitsCount(Num: TCnBigBinary; BitsCount: Integer;
  MinNormalExp: Integer; var TailAbove, TailBelow: Boolean): Boolean;
var
  C, D: Integer;
  Tmp: TCnBigNumber;
  RoundBit, Sticky, Neg: Boolean;
begin
  TailAbove := False;   // 真值比舍入后的尾数略大
  TailBelow := False;   // 真值比舍入后的尾数略小（进过位）
  Result := False;
  if Num <> nil then
  begin
    C := Num.FValue.GetBitsCount;
    if C < BitsCount then
    begin
      D := BitsCount - C;
      Num.FValue.ShiftLeft(D);
      Num.FScale := Num.FScale + D;
    end
    else if C > BitsCount then
    begin
      D := C - BitsCount;  // 要截掉 D 个位，也就是要把 FScale 减少 D

      // 先取舍入位与粘滞位，再做最近舍入（半到偶），避免直接截断差 1 ulp
      RoundBit := Num.FValue.IsBitSet(D - 1);
      // 舍入位为 0 时用不到粘滞位，除非值落在次规格化范围：那里还有第二次舍入，
      // 要靠粘滞位知道真值比舍完的尾数略大。规格化范围内不多做这一次拷贝。
      // 这里 FScale 已经是二进制指数：值 = FValue * 2^(-FScale)，最高位的指数是 C - 1 - FScale
      if (D > 1) and (RoundBit or (Int64(C) - 1 - Num.FScale < MinNormalExp)) then
      begin
        Tmp := FLocalBigNumberPool.Obtain;
        try
          BigNumberCopy(Tmp, Num.FValue);
          BigNumberKeepLowBits(Tmp, D - 1);  // 只留被丢弃的低 D - 1 位
          Sticky := not Tmp.IsZero;
        finally
          FLocalBigNumberPool.Recycle(Tmp);
        end;
      end
      else
        Sticky := False;

      Num.FValue.ShiftRight(D);
      Num.FScale := Num.FScale - D;

      if RoundBit and (Sticky or Num.FValue.IsOdd) then
      begin
        TailBelow := True;             // 进过位，真值比尾数略小；此时前面丢的余数无关紧要
        TailAbove := False;
        // AddWord 对负数执行的是减法，此处要加的是尾数量值，需先清符号再恢复
        Neg := Num.FValue.IsNegative;
        Num.FValue.SetNegative(False);
        BigNumberAddWord(Num.FValue, 1);
        Num.FValue.SetNegative(Neg);
        // 进位可能多出一位，需右移回指定位数并调整 FScale
        if Num.FValue.GetBitsCount > BitsCount then
        begin
          Num.FValue.ShiftRight(1);
          Dec(Num.FScale); // 尾数减半则除数也要减半，否则值被多除了一个 2
        end;
      end
      else if RoundBit or Sticky then
        TailAbove := True;             // 丢了非零的位却没有进位，真值比尾数略大
    end;
    Result := True;
  end;
end;

function BigBinaryToSingle(Num: TCnBigBinary): Single;
var
  T: TCnBigBinary;
  E: Integer;
  M: TUInt64;
  St: TCnFloatConvertStatus;
  EstExp: Integer;
  TailAbove, TailBelow: Boolean;
begin
  if Num.Value.IsZero then
  begin
    Result := 0.0;
    Exit;
  end;

  // 量级预判（二进制 Scale 的指数估计是精确的）
  EstExp := EstimateBinaryExp(Num.FValue, Num.FScale, False);
  if EstExp >= CN_SINGLE_MAX_EXPONENT + 2 then
  begin
    Result := SingleInfinity(Num.IsNegative);
    Exit;
  end;
  if EstExp <= CN_SINGLE_MIN_NORMAL_EXPONENT - CN_SINGLE_SIGNIFICAND_BITLENGTH - 4 then
  begin
    Result := 0.0;
    if Num.IsNegative then
      Result := -Result;
    Exit;
  end;

  T := FLocalBigBinaryPool.Obtain;
  try
    BigBinaryCopy(T, Num);
    InternalBigBinaryChangeToBitsCount(T, CN_SINGLE_SIGNIFICAND_BITLENGTH + 1,
      CN_SINGLE_MIN_NORMAL_EXPONENT, TailAbove, TailBelow);

    M := BigNumberGetUInt64UsingInt64(T.FValue);          // 完整尾数，共 24 位
    E := CN_SINGLE_SIGNIFICAND_BITLENGTH - T.FScale;      // 无偏二进制指数

    St := InternalAdjustFloatMantissa(M, CN_SINGLE_SIGNIFICAND_BITLENGTH + 1, E,
      CN_SINGLE_MIN_NORMAL_EXPONENT, True, TailAbove, TailBelow);
    case St of
      fcsZero:
        begin
          Result := 0.0;
          if Num.IsNegative then
            Result := -Result;
        end;
      fcsOverflow:
        Result := SingleInfinity(Num.IsNegative);
      fcsNormal:
        CombineFloatSingle(Num.IsNegative, E, Cardinal(M), Result);
    end;
  finally
    FLocalBigBinaryPool.Recycle(T);
  end;
end;

function BigBinaryToDouble(Num: TCnBigBinary): Double;
var
  T: TCnBigBinary;
  E: Integer;
  M: TUInt64;
  St: TCnFloatConvertStatus;
  EstExp: Integer;
  TailAbove, TailBelow: Boolean;
begin
  if Num.Value.IsZero then
  begin
    Result := 0.0;
    Exit;
  end;

  // 量级预判（二进制 Scale 的指数估计是精确的）
  EstExp := EstimateBinaryExp(Num.FValue, Num.FScale, False);
  if EstExp >= CN_DOUBLE_MAX_EXPONENT + 2 then
  begin
    Result := DoubleInfinity(Num.IsNegative);
    Exit;
  end;
  if EstExp <= CN_DOUBLE_MIN_NORMAL_EXPONENT - CN_DOUBLE_SIGNIFICAND_BITLENGTH - 4 then
  begin
    Result := 0.0;
    if Num.IsNegative then
      Result := -Result;
    Exit;
  end;

  T := FLocalBigBinaryPool.Obtain;
  try
    BigBinaryCopy(T, Num);
    InternalBigBinaryChangeToBitsCount(T, CN_DOUBLE_SIGNIFICAND_BITLENGTH + 1,
      CN_DOUBLE_MIN_NORMAL_EXPONENT, TailAbove, TailBelow);

    M := BigNumberGetUInt64UsingInt64(T.FValue);          // 完整尾数，共 53 位
    E := CN_DOUBLE_SIGNIFICAND_BITLENGTH - T.FScale;      // 无偏二进制指数

    St := InternalAdjustFloatMantissa(M, CN_DOUBLE_SIGNIFICAND_BITLENGTH + 1, E,
      CN_DOUBLE_MIN_NORMAL_EXPONENT, True, TailAbove, TailBelow);
    case St of
      fcsZero:
        begin
          Result := 0.0;
          if Num.IsNegative then
            Result := -Result;
        end;
      fcsOverflow:
        Result := DoubleInfinity(Num.IsNegative);
      fcsNormal:
        CombineFloatDouble(Num.IsNegative, E, M, Result);
    end;
  finally
    FLocalBigBinaryPool.Recycle(T);
  end;
end;

function BigBinaryToExtended(Num: TCnBigBinary): Extended;
var
  T: TCnBigBinary;
  E, L: Integer;
  M: TUInt64;
  St: TCnFloatConvertStatus;
  ImplicitLeadingOne: Boolean;
  MinNormal, MaxExp, EstExp: Integer;
  TailAbove, TailBelow: Boolean;
begin
  if Num.Value.IsZero then
  begin
    Result := 0.0;
    Exit;
  end;

  if SizeOf(Extended) = CN_EXTENDED_SIZE_8 then
  begin
    L := CN_DOUBLE_SIGNIFICAND_BITLENGTH;       // 8 字节 Extended 按 Double 处理
    ImplicitLeadingOne := True;
    MinNormal := CN_DOUBLE_MIN_NORMAL_EXPONENT;
    MaxExp := CN_DOUBLE_MAX_EXPONENT;
  end
  else
  begin
    L := CN_EXTENDED_SIGNIFICAND_BITLENGTH;     // 80/128 位 Extended 尾数含整数位
    ImplicitLeadingOne := False;
    MinNormal := CN_EXTENDED_MIN_NORMAL_EXPONENT;
    MaxExp := CN_EXTENDED_MAX_EXPONENT;
  end;

  // 量级预判（二进制 Scale 的指数估计是精确的）
  EstExp := EstimateBinaryExp(Num.FValue, Num.FScale, False);
  if EstExp >= MaxExp + 2 then
  begin
    Result := ExtendedInfinity(Num.IsNegative);
    Exit;
  end;
  if EstExp <= MinNormal - L - 4 then
  begin
    Result := 0.0;
    if Num.IsNegative then
      Result := -Result;
    Exit;
  end;

  T := FLocalBigBinaryPool.Obtain;
  try
    BigBinaryCopy(T, Num);
    InternalBigBinaryChangeToBitsCount(T, L + 1, MinNormal, TailAbove, TailBelow);

    M := BigNumberGetUInt64UsingInt64(T.FValue);
    E := L - T.FScale;                          // 无偏二进制指数

    St := InternalAdjustFloatMantissa(M, L + 1, E, MinNormal, ImplicitLeadingOne, TailAbove, TailBelow);
    case St of
      fcsZero:
        begin
          Result := 0.0;
          if Num.IsNegative then
            Result := -Result;
        end;
      fcsOverflow:
        Result := ExtendedInfinity(Num.IsNegative);
      fcsNormal:
        CombineFloatExtended(Num.IsNegative, E, M, Result);
    end;
  finally
    FLocalBigBinaryPool.Recycle(T);
  end;
end;

function BigBinaryCompare(Num1: TCnBigBinary; Num2: Extended): Integer; overload;
var
  T: TCnBigBinary;
begin
  if ExtendedIsNan(Num2) then
    raise ECnBigDecimalException.Create(SInvalidOp);

  // Inf 可比：+Inf 大于任何有限值，-Inf 小于任何有限值，不经 SetExtended 转换
  if ExtendedIsInfinite(Num2) then
  begin
    if Num2 > 0 then
      Result := -1
    else
      Result := 1;
    Exit;
  end;

  T := FLocalBigBinaryPool.Obtain;
  try
    T.SetExtended(Num2);
    Result := BigBinaryCompare(Num1, T);
  finally
    FLocalBigBinaryPool.Recycle(T);
  end;
end;

procedure BigBinaryCopy(Dest: TCnBigBinary; Source: TCnBigBinary);
begin
  if (Source <> nil) and (Dest <> nil) and (Source <> Dest) then
  begin
    BigNumberCopy(Dest.FValue, Source.FValue);
    Dest.FScale := Source.FScale;
  end;
end;

function BigBinaryGetHighScale(Num: TCnBigBinary): Integer;
begin
  Result := 0;
  if Num <> nil then
  begin
    Result := Num.FValue.GetBitsCount;
    // 小数点后有 FScale 位，减去有效数字
    Result := Num.FScale - Result + 1;
    if Result <= 0 then // 小数点前第几位是从 1 开始的
      Dec(Result)
  end;
end;

function BigBinaryAdd(Res: TCnBigBinary; Num1: TCnBigBinary;
  Num2: TCnBigBinary): Boolean;
var
  T: TCnBigNumber;
  L: Integer;
begin
  if Num1.FValue.IsZero then
  begin
    BigBinaryCopy(Res, Num2);
    Result := True;
    Exit;
  end
  else if Num2.FValue.IsZero then
  begin
    BigBinaryCopy(Res, Num1);
    Result := True;
    Exit;
  end
  else if Num1.FScale = Num2.FScale then
  begin
    // 指数相同直接加
    Res.FScale := Num1.FScale;
    Result := BigNumberAdd(Res.FValue, Num1.FValue, Num2.FValue);
    Exit;
  end
  else
  begin
    // 要把 Scale 小的也就是小数点靠右因而可能相对较大的 Value，
    // 乘以 2 的指数差次幂并减小到同等的 Scale 以对齐小数点并保持总值不变，
    // 再和另一个相加，结果的 Scale 取小的
    L := CheckScaleSubRange(Num1.FScale, Num2.FScale);   // 先检查再取池对象，抛异常时不会有对象留在池外
    T := FLocalBigNumberPool.Obtain;

    try
      if L > 0 then
      begin
        BigNumberCopy(T, Num2.FValue);
        if not BigNumberShiftLeft(T, T, L) then    // 对齐所需的位数超过大数容量时移位会失败，不能忽略
          raise ECnBigBinaryException.Create(SCnNumberTooLarge);
        Res.FScale := Num1.FScale;
        Result := BigNumberAdd(Res.FValue, Num1.FValue, T);
      end
      else
      begin
        BigNumberCopy(T, Num1.FValue);
        L := -L;
        if not BigNumberShiftLeft(T, T, L) then
          raise ECnBigBinaryException.Create(SCnNumberTooLarge);
        Res.FScale := Num2.FScale;
        Result := BigNumberAdd(Res.FValue, T, Num2.FValue);
      end;
    finally
      FLocalBigNumberPool.Recycle(T);
    end;
  end;
end;

function BigBinarySub(Res: TCnBigBinary; Num1: TCnBigBinary;
  Num2: TCnBigBinary): Boolean;
var
  T: TCnBigNumber;
  L: Integer;
begin
  if Num1.FValue.IsZero then
  begin
    BigNumberCopy(Res.FValue, Num2.FValue);
    Res.FScale := Num2.FScale;
    Res.FValue.Negate;
    Result := True;
    Exit;
  end
  else if Num2.FValue.IsZero then
  begin
    BigNumberCopy(Res.FValue, Num1.FValue);
    Res.FScale := Num1.FScale;
    Result := True;
    Exit;
  end
  else if Num1.FScale = Num2.FScale then
  begin
    // 指数相同直接减
    Res.FScale := Num1.FScale;
    Result := BigNumberSub(Res.FValue, Num1.FValue, Num2.FValue);
    Exit;
  end
  else
  begin
    // 要把 Scale 小的也就是小数点靠右因而可能相对较大的 Value，
    // 乘以 2 的指数差次幂并减小到同等的 Scale 以对齐小数点并保持总值不变，
    // 再和另一个相减，结果的 Scale 取小的
    L := CheckScaleSubRange(Num1.FScale, Num2.FScale);   // 先检查再取池对象，抛异常时不会有对象留在池外
    T := FLocalBigNumberPool.Obtain;

    try
      if L > 0 then
      begin
        BigNumberCopy(T, Num2.FValue);
        if not BigNumberShiftLeft(T, T, L) then    // 对齐所需的位数超过大数容量时移位会失败，不能忽略
          raise ECnBigBinaryException.Create(SCnNumberTooLarge);
        Res.FScale := Num1.FScale;
        Result := BigNumberSub(Res.FValue, Num1.FValue, T);
      end
      else
      begin
        BigNumberCopy(T, Num1.FValue);
        L := -L;
        if not BigNumberShiftLeft(T, T, L) then
          raise ECnBigBinaryException.Create(SCnNumberTooLarge);
        Res.FScale := Num2.FScale;
        Result := BigNumberSub(Res.FValue, T, Num2.FValue);
      end;
    finally
      FLocalBigNumberPool.Recycle(T);
    end;
  end;
end;

function BigBinaryMul(Res: TCnBigBinary; Num1: TCnBigBinary;
  Num2: TCnBigBinary; MulPrecision: Integer = 0): Boolean;
begin
  if Num1.FValue.IsZero or Num2.FValue.IsZero then
  begin
    Res.SetZero;
    Result := True;
    Exit;
  end
  else
  begin
    Res.FScale := CheckScaleAddRange(Num1.FScale, Num2.FScale);
    Result := BigNumberMul(Res.FValue, Num1.FValue, Num2.FValue);
    if Result and (MulPrecision > 0) then
      Result := BigBinaryRoundToDigits(Res, Res, MulPrecision, drTowardsZero);
  end;
end;

// BigBinaryDiv 需要的放大倍数超过 CN_BIGDECIMAL_MAX_DIV_EXPAND 时调用，含义同
// InternalBigDecimalDivExact。二进制只有因子 2：除数去掉因子 2 以后能整除同样去掉了
// 因子 2 的被除数，商就是精确的
function InternalBigBinaryDivExact(Res, Num1, Num2: TCnBigBinary;
  TS: Integer; Neg: Boolean): Boolean;
var
  Q, Rm, F, D: TCnBigNumber;
  A, B: Integer;
begin
  Result := False;
  Q := nil;
  Rm := nil;
  F := nil;
  D := nil;

  // 除数里因子 2 的个数记在 A，被除数里的记在 B
  A := 0;
  while not Num2.FValue.IsBitSet(A) do
    Inc(A);
  B := 0;
  while not Num1.FValue.IsBitSet(B) do
    Inc(B);

  try
    Q := FLocalBigNumberPool.Obtain;
    Rm := FLocalBigNumberPool.Obtain;
    F := FLocalBigNumberPool.Obtain;
    D := FLocalBigNumberPool.Obtain;

    BigNumberCopy(F, Num1.FValue);
    BigNumberCopy(D, Num2.FValue);
    BigNumberShiftRight(F, F, B);
    BigNumberShiftRight(D, D, A);
    BigNumberDiv(Q, Rm, F, D);
    if not Rm.IsZero then
      raise ECnBigBinaryException.Create(SCnDivPrecisionOutOfRange);

    // 值 = 商 * 2^(B - A) * 2^(-TS)，指数并进 Scale 里
    BigNumberCopy(Res.FValue, Q);
    Res.FScale := CheckScaleAddRange(TS, A - B);
    Res.FValue.SetNegative(Neg);
    Result := True;
  finally
    FLocalBigNumberPool.Recycle(D);
    FLocalBigNumberPool.Recycle(F);
    FLocalBigNumberPool.Recycle(Rm);
    FLocalBigNumberPool.Recycle(Q);
  end;
end;

function BigBinaryDiv(Res: TCnBigBinary; Num1: TCnBigBinary; Num2: TCnBigBinary;
  DivPrecision: Integer = 0): Boolean;
var
  S: Boolean;
  M, TS: Integer;
  T, R: TCnBigNumber;
begin
  if Num2.FValue.IsZero then
    raise ECnBigBinaryException.Create(SDivByZero);

  if Num1.FValue.IsZero then
  begin
    Res.SetZero;
    Result := True;
    Exit;
  end;

  // 继续除
  S := Num1.FValue.isNegative <> Num2.FValue.IsNegative; // 符号不等结果才负
  TS := CheckScaleSubRange(Num1.FScale, Num2.FScale); // 两边 Scale 一正一负时差值可能超出 Integer

  if DivPrecision <= 0 then
    DivPrecision := FDefaultBinaryPrecisionDigits;

  // 与 BigDecimalDiv 相同，按 Scale 差保证结果有 DivPrecision + 1
  // 个二进制小数位；原先按位数差估算，被除数位长于除数时小数位整个丢失
  M := CheckScaleAddRange(DivPrecision + 1, -TS);
  if M > CN_BIGDECIMAL_MAX_DIV_EXPAND then
  begin
    // 与 BigDecimalDiv 相同：保证不了 DivPrecision 位小数时，只有商是精确的才返回
    Result := InternalBigBinaryDivExact(Res, Num1, Num2, TS, S);
    Exit;
  end;

  if M < 0 then // 无需扩大、精度已经足够
    M := 0
  else if M > 0 then
    TS := CheckScaleAddRange(TS, M); // 扩大的倍数在这里抵消

  T := nil;
  R := nil;

  try
    T := FLocalBigNumberPool.Obtain;
    BigNumberCopy(T, Num1.FValue);
    T.ShiftLeft(M);

    R := FLocalBigNumberPool.Obtain;
    BigNumberDiv(Res.FValue, R, T, Num2.FValue);  // Num1.FValue * 2 ^ M div Num2.FValue 得到商和余数

    // 直接 Trunc 掉，不舍入了
    Res.FScale := TS;
    // TODO: 二进制约分

    BigBinaryRoundToDigits(Res, Res, DivPrecision, drTowardsZero);
    Res.FValue.SetNegative(S);
    Result := True;
  finally
    FLocalBigNumberPool.Recycle(T);
    FLocalBigNumberPool.Recycle(R);
  end;
end;

procedure BigBinaryShiftLeft(Res: TCnBigBinary; N: Integer);
begin
  // 不能直接 Dec / Inc：Scale 超出 Integer 范围时会静默回绕，值变成天文数字或无穷小
  Res.FScale := CheckScaleSubRange(Res.FScale, N);
end;

procedure BigBinaryShiftRight(Res: TCnBigBinary; N: Integer);
begin
  Res.FScale := CheckScaleAddRange(Res.FScale, N);
end;

function BigBinaryPower(Res: TCnBigBinary; N: Integer): Boolean;
begin
  Result := False;
  if N = 0 then
  begin
    if Res.IsZero then
      raise EZeroDivide.Create(SDivByZero);
    Res.SetOne;
    Result := True;
  end
  else if N > 0 then
  begin
    Res.FScale := CheckScaleMulRange(Res.FScale, N);
    Result := Res.FValue.PowerWord(N);
  end;
end;

// 右移掉 DS 位之后，按 Mode 调整商 Quotient（此时是非负的）：
//   RemainderSet   - 被丢掉的最高位是 1
//   RemainderZero  - 被丢掉的位全为 0，商已经是精确值，哪种模式都不能再加 1
//   QWillBeNeg     - 商的符号是负
// dr465RoundEven 二进制不支持，直接抛异常
procedure RoundBinaryByMode(Quotient: TCnBigNumber; RemainderSet, RemainderZero: Boolean;
  QWillBeNeg: Boolean; Mode: TCnBigRoundMode);
begin
  case Mode of
    drAwayFromZero:            // 往绝对值大的数取
      begin
        if not RemainderZero then
          BigNumberAddWord(Quotient, 1);
      end;
    drTowardsZero:             // 往绝对值小的数取，等于只留整数部分的 Trunc
      begin
        // 啥都不用做
      end;
    drCeilingToInfinite:       // 往正无穷大取
      begin
        if (not QWillBeNeg) and (not RemainderZero) then
          BigNumberAddWord(Quotient, 1);
      end;
    drFloorToNegInfinite:      // 往负无穷大取
      begin
        if QWillBeNeg and (not RemainderZero) then
          BigNumberAddWord(Quotient, 1);
      end;
    drRound:
      begin
        if RemainderSet then // 余数最高位是 1
          BigNumberAddWord(Quotient, 1);
      end;
  else
    raise ECnBigBinaryException.Create(SCnRoundModeNotSupport);
  end;
end;

function BigBinaryChangeToScale(Res: TCnBigBinary; Num: TCnBigBinary;
  Scale: Integer; RoundMode: TCnBigRoundMode): Boolean;
var
  DS: Integer;
  B, Neg: Boolean;
  T, R: TCnBigNumber;
begin
  DS := CheckScaleAddRange(Num.FScale, -Scale);
  if DS > 0 then // 新的小数点后的位数比原来少，要除之后舍入
  begin
    Neg := Num.FValue.IsNegative;

    // 在池临时对象里算，算成了才写回 Res，全程不改 Num 的负号。
    // RoundBinaryByMode 对 dr465RoundEven 会抛异常，原先先清掉 Num 的负号、事后才还原，
    // Res 就是 Num 时一旦抛异常，输入就丢了负号
    T := nil;
    R := nil;
    try
      T := FLocalBigNumberPool.Obtain;
      R := FLocalBigNumberPool.Obtain;

      BigNumberCopy(T, Num.FValue);
      T.SetNegative(False);

      B := T.IsBitSet(DS - 1);          // 直接获取余数最高位
      BigNumberCopy(R, T);
      BigNumberKeepLowBits(R, DS);      // 只留将被丢掉的 DS 位，全为 0 说明商已是精确值
      T.ShiftRight(DS);

      // 直接根据右移后的商和余数以及规则决定舍入
      RoundBinaryByMode(T, B, R.IsZero, Neg, RoundMode);

      BigNumberCopy(Res.FValue, T);
      Res.FScale := Scale;
      Res.FValue.SetNegative(Neg);
      Result := True;
    finally
      FLocalBigNumberPool.Recycle(R);
      FLocalBigNumberPool.Recycle(T);
    end;
  end
  else // 新的小数点位数比原来还多，简单变换一下就行
  begin
    // 同 BigDecimalChangeToScale，巨量位移的恒等变换直接跳过
    if -DS > CN_BIGDECIMAL_MAX_DIV_EXPAND then
    begin
      BigBinaryCopy(Res, Num);
      Result := True;
      Exit;
    end;
    BigNumberCopy(Res.FValue, Num.FValue);
    if DS < 0 then
      Res.FValue.ShiftLeft(-DS);
    Res.FScale := Scale;
    Result := True;
  end;
end;

function BigBinaryRoundToDigits(Res: TCnBigBinary; Num: TCnBigBinary;
  Digits: Integer; RoundMode: TCnBigRoundMode): Boolean;
var
  DS: Integer;
  B, Neg: Boolean;
  T, R: TCnBigNumber;
begin
  Result := False;
  DS := CheckScaleAddRange(Num.FScale, -Digits);

  // 二进制的舍入只是移位，不必像十进制那样构造 10 的幂，所以不限制 DS 的大小
  // （原先 DS 超过 CN_BIGDECIMAL_MAX_DIV_EXPAND 就直接拒绝，位数多的值被截断时会误报）。
  // 值的位数不超过 DS，说明它不到 2^-Digits 的一个单位，朝零截断后必为零
  if (DS > 0) and (RoundMode = drTowardsZero) and (Num.FValue.GetBitsCount <= DS) then
  begin
    Res.SetZero;
    Result := True;
    Exit;
  end;

  if DS > 0 then // 新的小数点后的位数得比原来少，才能舍入
  begin
    Neg := Num.FValue.IsNegative;

    // 同 BigBinaryChangeToScale，在池临时对象里算，不改 Num 的负号
    T := nil;
    R := nil;
    try
      T := FLocalBigNumberPool.Obtain;
      R := FLocalBigNumberPool.Obtain;

      BigNumberCopy(T, Num.FValue);
      T.SetNegative(False);

      B := T.IsBitSet(DS - 1);          // 直接获取余数最高位
      BigNumberCopy(R, T);
      BigNumberKeepLowBits(R, DS);      // 只留将被丢掉的 DS 位，全为 0 说明商已是精确值
      T.ShiftRight(DS);

      // 直接根据右移后的商和余数以及规则决定舍入
      RoundBinaryByMode(T, B, R.IsZero, Neg, RoundMode);

      BigNumberCopy(Res.FValue, T);
      Res.FScale := Digits;
      Res.FValue.SetNegative(Neg);
      Result := True;
    finally
      FLocalBigNumberPool.Recycle(R);
      FLocalBigNumberPool.Recycle(T);
    end;
  end
  else
  begin
    BigBinaryCopy(Res, Num);
    Result := True;
  end;
end;

function BigBinaryTrunc(Res: TCnBigBinary; Num: TCnBigBinary): Boolean;
begin
  if Num.FScale <= 0 then // 无小数部分
  begin
    BigBinaryCopy(Res, Num);
    Result := True;
    Exit;
  end
  else // 有小数部分 FScale 位，干掉
  begin
    Result := BigBinaryChangeToScale(Res, Num, 0, drTowardsZero);
  end;
end;

function BigBinaryTruncTo(Res: TCnBigNumber; Num: TCnBigBinary): Boolean;
var
  T: TCnBigBinary;
  N: TCnBigNumber;
begin
  if Num.FScale <= 0 then // 无小数部分
  begin
    // 先在池临时对象里移位：位数超过大数容量时移位会失败，这时 Res 不能已经被改写
    N := nil;
    try
      N := FLocalBigNumberPool.Obtain;
      BigNumberCopy(N, Num.FValue);
      if not BigNumberShiftLeft(N, N, -Num.FScale) then
        raise ECnBigBinaryException.Create(SCnNumberTooLarge);
      BigNumberCopy(Res, N);
      Result := True;
    finally
      FLocalBigNumberPool.Recycle(N);
    end;
    Exit;
  end
  else // 有小数部分 FScale 位，干掉
  begin
    T := FLocalBigBinaryPool.Obtain;
    try
      Result := BigBinaryChangeToScale(T, Num, 0, drTowardsZero);
      BigNumberCopy(Res, T.FValue); // Scale 已经为 0 了可以直接忽略
    finally
      FLocalBigBinaryPool.Recycle(T);
    end;
  end;
end;

function BigBinaryDebugDump(Num: TCnBigBinary): string;
begin
  Result := '2 Scale: ' + IntToStr(Num.FScale) + '. ' + BigNumberDebugDump(Num.FValue);
end;

{ TCnBigBinary }

procedure TCnBigBinary.AssignTo(Dest: TPersistent);
begin
  if Dest is TCnBigBinary then
    BigBinaryCopy(TCnBigBinary(Dest), Self)      // 赋给自身时 BigBinaryCopy 自己会跳过
  else
    inherited;
end;

procedure TCnBigBinary.AddWord(W: Cardinal);
var
  T: TCnBigBinary;
begin
  T := FLocalBigBinaryPool.Obtain;
  try
    T.SetWord(W);
    BigBinaryAdd(Self, Self, T);
  finally
    FLocalBigBinaryPool.Recycle(T);
  end;
end;

constructor TCnBigBinary.Create;
begin
  inherited;
  FValue := TCnBigNumber.Create;
end;

destructor TCnBigBinary.Destroy;
begin
  FValue.Free;
  inherited;
end;

procedure TCnBigBinary.Clear;
begin
  FValue.Clear;
  FScale := 0;
end;

procedure TCnBigBinary.DivWord(W: Cardinal; DivPrecision: Integer);
var
  T: TCnBigBinary;
begin
  if W = 0 then
    raise ECnBigBinaryException.Create(SDivByZero);

  while (W and 1) = 0 do
  begin
    W := W shr 1;
    Inc(FScale);
  end;

  if W = 1 then // 除的是 2 的整数次方
    Exit;

  T := FLocalBigBinaryPool.Obtain;
  try
    T.SetWord(W);
    BigBinaryDiv(Self, Self, T, DivPrecision);
  finally
    FLocalBigBinaryPool.Recycle(T);
  end;
end;

function TCnBigBinary.GetDebugDump: string;
begin
  Result := BigBinaryDebugDump(Self);
end;

function TCnBigBinary.GetDecString: string;
begin
  Result := BigBinaryToString(Self);
end;

function TCnBigBinary.IsNegative: Boolean;
begin
  Result := FValue.IsNegative;
end;

function TCnBigBinary.IsZero: Boolean;
begin
  Result := FValue.IsZero;
end;

procedure TCnBigBinary.MulWord(W: Cardinal);
begin
  FValue.MulWord(W);
end;

procedure TCnBigBinary.Negate;
begin
  FValue.Negate;
end;

procedure TCnBigBinary.Power(N: Integer);
begin
  BigBinaryPower(Self, N);
end;

procedure TCnBigBinary.SetBigNumber(Value: TCnBigNumber);
begin
  BigBinarySetBigNumber(Value, Self);
end;

function TCnBigBinary.SetDec(const Buf: string): Boolean;
begin
  Result := BigBinarySetDec(Buf, Self);
end;

procedure TCnBigBinary.SetDouble(Value: Double);
begin
  BigBinarySetDouble(Value, Self);
end;

procedure TCnBigBinary.SetExtended(Value: Extended);
begin
  BigBinarySetExtended(Value, Self);
end;

function TCnBigBinary.SetInt64(W: Int64): Boolean;
begin
  Result := BigBinarySetInt64(W, Self);
end;

procedure TCnBigBinary.SetNegative(Neg: Boolean);
begin
  FValue.SetNegative(Neg);
end;

procedure TCnBigBinary.SetOne;
begin
  FValue.SetOne;
  FScale := 0;
end;

procedure TCnBigBinary.SetSingle(Value: Single);
begin
  BigBinarySetSingle(Value, Self);
end;

function TCnBigBinary.SetWord(W: Cardinal): Boolean;
begin
  Result := BigBinarySetWord(W, Self);
end;

procedure TCnBigBinary.SetZero;
begin
  FValue.SetZero;
  FScale := 0;
end;

procedure TCnBigBinary.ShiftLeft(N: Integer);
begin
  BigBinaryShiftLeft(Self, N);
end;

procedure TCnBigBinary.ShiftRight(N: Integer);
begin
  BigBinaryShiftRight(Self, N);
end;

procedure TCnBigBinary.SubWord(W: Cardinal);
var
  T: TCnBigBinary;
begin
  T := FLocalBigBinaryPool.Obtain;
  try
    T.SetWord(W);
    BigBinarySub(Self, Self, T);
  finally
    FLocalBigBinaryPool.Recycle(T);
  end;
end;

function TCnBigBinary.ToString: string;
begin
  Result := BigBinaryToString(Self);
end;

function TCnBigBinary.SaveToMem(Mem: Pointer): Integer;
var
  Lv: Integer;
  P1: PByte;
  P4: PInteger;
begin
  if Mem = nil then
  begin
    Result := SizeOf(Integer) + FValue.SaveToMem(nil) + SizeOf(Integer);
    Exit;
  end;

  Lv := FValue.SaveToMem(nil);
  Result := SizeOf(Integer) + Lv + SizeOf(Integer);

  P4 := PInteger(Mem);
  P4^ := Result;             // 4 字节总字节长度

  Inc(P4);
  P4^ := FScale;             // 4 字节 FScale

  Inc(P4);
  P1 := PByte(P4);
  FValue.SaveToMem(P1);      // 有效数字
end;

function TCnBigBinary.LoadFromMem(Mem: Pointer; Size: Integer): Integer;
var
  P1: PByte;
  P4: PInteger;
  NewScale: Integer;
begin
  Result := 0;
  if Mem = nil then
    Exit;

  if (Size > 0) and (Size < SizeOf(Integer)) then
    raise ECnBigBinaryException.Create(SCnErrorBigDecimalMemSize);

  P4 := PInteger(Mem);
  if (Size > 0) and (Cardinal(P4^) > Cardinal(Size)) then
    raise ECnBigBinaryException.Create(SCnErrorBigDecimalMemSize);
  if Cardinal(P4^) < Cardinal(SizeOf(Integer) + SizeOf(Integer)) then
    raise ECnBigBinaryException.Create(SCnErrorBigDecimalMemSize);

  Result := P4^;                                            // 总字节长度
  Inc(P4);

  NewScale := P4^;                                          // 4 字节 FScale，等有效数字读成功后再写回
  Inc(P4);
  P1 := PByte(P4);

  // 同 TCnBigDecimal.LoadFromMem
  if (Size > 0) and (Size - SizeOf(Integer) * 2 < CN_MIN_BIGNUMBER_MEM_SIZE) then
    raise ECnBigBinaryException.Create(SCnErrorBigDecimalMemSize);

  FValue.LoadFromMem(P1, Size - SizeOf(Integer) * 2);       // 有效数字
  FScale := NewScale;
end;

{ TCnBigBinaryPool }

function TCnBigBinaryPool.CreateObject: TObject;
begin
  Result := TCnBigBinary.Create;
end;

function TCnBigBinaryPool.Obtain: TCnBigBinary;
begin
  Result := TCnBigBinary(inherited Obtain);
  Result.SetZero;
end;

procedure TCnBigBinaryPool.Recycle(Num: TCnBigBinary);
begin
  inherited Recycle(Num);
end;

{ TCnBigBinaryList }

function TCnBigBinaryList.Add(ABigBinary: TCnBigBinary): Integer;
begin
  Result := inherited Add(ABigBinary);
end;

function TCnBigBinaryList.Add: TCnBigBinary;
begin
  Result := TCnBigBinary.Create;
  Add(Result);
end;

function TCnBigBinaryList.Add(Num: Integer): TCnBigBinary;
begin
  Result := TCnBigBinary.Create;
  Result.SetInt64(Num);
  Add(Result);
end;

procedure TCnBigBinaryList.AddList(List: TCnBigBinaryList);
var
  I: Integer;
  T: TCnBigBinary;
begin
  if (List <> nil) and (List.Count > 0) then
  begin
    for I := 0 to List.Count - 1 do
    begin
      T := TCnBigBinary.Create;
      BigBinaryCopy(T, List[I]);
      Add(T);
    end;
  end;
end;

procedure TCnBigBinaryList.BigBinarySort;
begin
  inherited Sort(DefBigBinaryCompare);
end;

constructor TCnBigBinaryList.Create;
begin
  inherited Create(True);
end;

destructor TCnBigBinaryList.Destroy;
begin

  inherited;
end;

function TCnBigBinaryList.GetItem(Index: Integer): TCnBigBinary;
begin
  Result := TCnBigBinary(inherited GetItem(Index));
end;

function TCnBigBinaryList.IndexOfValue(ABigBinary: TCnBigBinary): Integer;
begin
  Result := 0;
  while (Result < Count) and (BigBinaryCompare(Items[Result], ABigBinary) <> 0) do
    Inc(Result);
  if Result = Count then
    Result := -1;
end;

procedure TCnBigBinaryList.Insert(Index: Integer;
  ABigBinary: TCnBigBinary);
begin
  inherited Insert(Index, ABigBinary);
end;

function TCnBigBinaryList.Remove(ABigBinary: TCnBigBinary): Integer;
begin
  Result := inherited Remove(ABigBinary);
end;

procedure TCnBigBinaryList.RemoveDuplicated;
var
  I, Idx: Integer;
begin
  for I := Count - 1 downto 0 do
  begin
    // 去除重复的项
    Idx := IndexOfValue(Items[I]);
    if (Idx >= 0) and (Idx <> I) then
      Delete(I);
  end;
end;

procedure TCnBigBinaryList.SetItem(Index: Integer;
  ABigBinary: TCnBigBinary);
begin
  inherited SetItem(Index, ABigBinary);
end;

procedure TCnBigBinaryList.SumTo(Sum: TCnBigBinary);
var
  I: Integer;
begin
  Sum.SetZero;
  for I := 0 to Count - 1 do
    BigBinaryAdd(Sum, Sum, Items[I]);
end;

function TCnBigBinaryList.ToString: string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to Count - 1 do
  begin
    if I = 0 then
      Result := Items[I].ToString
    else
      Result := Result + ',' + Items[I].ToString;
  end;
end;

function TCnBigBinaryList.LoadFromMem(Mem: Pointer; Size: Integer): Integer;
const
  // 单项最小长度：4 字节总长 + 4 字节 FScale + 内层 TCnBigNumber 的
  // 4 字节总长 + 2 字节标志 + 4 字节长度
  MinItemSize = SizeOf(Integer) + SizeOf(Integer) + SizeOf(Integer) +
    SizeOf(Byte) + SizeOf(Byte) + SizeOf(Integer);
var
  I, C, L: Integer;
  P1: PByte;
  P4: PInteger;
  BN: TCnBigBinary;
begin
  Result := 0;
  if Mem = nil then
    Exit;

  // 至少得放得下表示 Count 的 4 字节头部
  if Size <= 0 then
    raise ECnBigBinaryException.Create(SCnErrorBigDecimalMemSize);
  if Size < SizeOf(Integer) then
    raise ECnBigBinaryException.Create(SCnErrorBigDecimalMemSize);

  P4 := PInteger(Mem);
  C := P4^;
  if C < 0 then
    raise ECnBigBinaryException.Create(SCnErrorBigDecimalMemSize);
  if C > (Size - SizeOf(Integer)) div MinItemSize then
    raise ECnBigBinaryException.Create(SCnErrorBigDecimalMemSize);

  // 整体重建：先清掉原有内容
  Clear;

  Result := SizeOf(Integer);  // 已经消耗了 Count 这 4 字节
  if C > 0 then
  begin
    Inc(P4);
    P1 := PByte(P4);
    for I := 0 to C - 1 do
    begin
      if Result > Size - MinItemSize then
        raise ECnBigBinaryException.Create(SCnErrorBigDecimalMemSize);
      BN := TCnBigBinary.Create;
      try
        // 把剩余可用长度交给单项 LoadFromMem 做边界检查
        L := BN.LoadFromMem(P1, Size - Result);
        if (L <= 0) or (L > Size - Result) then  // 单项要么抛异常要么返回正数，<=0 视为异常
          raise ECnBigBinaryException.Create(SCnErrorBigDecimalMemSize);

        Add(BN);
      except
        BN.Free;
        raise;
      end;

      Inc(P1, L);
      Inc(Result, L);
    end;
  end;
end;

function TCnBigBinaryList.SaveToMem(Mem: Pointer): Integer;
var
  I, L: Integer;
  P1: PByte;
  P4: PInteger;
begin
  Result := SizeOf(Integer);  // 写个 Count
  if Mem = nil then
  begin
    if Count > 0 then
      for I := 0 to Count - 1 do
        Inc(Result, Items[I].SaveToMem(nil));
    Exit;
  end;

  P4 := PInteger(Mem);
  P4^ := Count;               // 写个 Count

  if Count > 0 then           // 再挨个写
  begin
    Inc(P4);
    P1 := PByte(P4);
    for I := 0 to Count - 1 do
    begin
      L := Items[I].SaveToMem(P1);
      Inc(P1, L);
      Inc(Result, L);
    end;
  end;
end;

initialization
  FLocalBigDecimalPool := TCnBigDecimalPool.Create;
  FLocalBigBinaryPool := TCnBigBinaryPool.Create;
  FLocalBigNumberPool := TCnBigNumberPool.Create;

  CnBigDecimalOne := TCnBigDecimal.Create;
  CnBigDecimalOne.SetOne;
  CnBigDecimalZero := TCnBigDecimal.Create;
  CnBigDecimalZero.SetZero;
  CnBigDecimalNegOne := TCnBigDecimal.Create;
  CnBigDecimalNegOne.SetOne;
  CnBigDecimalNegOne.Negate;

finalization
//  CnBigDecimalZero.DecString; // 手工调用这两句防止被编译器忽略
//  CnBigDecimalZero.DebugDump;

  CnBigDecimalNegOne.Free;
  CnBigDecimalZero.Free;
  CnBigDecimalOne.Free;

  FLocalBigNumberPool.Free;
  FLocalBigBinaryPool.Free;
  FLocalBigDecimalPool.Free;

end.
