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

unit CnBigRational;
{* |<PRE>
================================================================================
* 软件名称：开发包基础库
* 单元名称：无限精度有理数实现单元
* 单元作者：CnPack 开发组 (master@cnpack.org)
* 备    注：本单元实现了无限精度的有理数类 TCnBigRational，
*           内部用大整数 TCnBigNumber 的比值表示有理数。
* 开发平台：PWin7 + Delphi 5.0
* 兼容测试：暂未进行
* 本 地 化：该单元无需本地化处理
* 修改记录：2026.10.17 V1.4
*               修复 SetString 对非法字符串静默保留旧值或产生半更新对象的问题：
*               统一抛出 ECnBigRationalException，分数分支改用池临时对象先解析后写回
*               修复 SetValue 字符串重载忽略 SetDec 返回值导致半更新对象的问题，同样统一抛异常并原子写回
*               修复 SetValue 两个重载未归一 0/-1 形态，及 EqualInt/IsNegative/ToString/ToDec 对零分子误判
*               修复 SetFloat 对尾随零最短表示静默丢失 10^(E-L) 倍率的问题
*               修复 BigRationalSub 临时改写输入参数 Num2 分子符号、与 Res 别名且中途异常时输入永久损坏的问题，改用池临时对象
*           2026.10.14 V1.3
*               修复 BigRationalAdd 与 BigRationalCompare 在分母为 -1 的未规约形式下符号处理错误的问题
*           2026.01.26 V1.2
*               增加大有理数列表类的实现，更改部分函数名以与其他类一致
*           2021.12.06 V1.1
*               加入池机制，调整函数名与参数顺序以与其他类一致
*           2019.12.19 V1.0
*               创建单元，实现功能
================================================================================
|</PRE>}

interface

{$I CnPack.inc}

uses
  SysUtils, Classes, SysConst, Contnrs, CnNative, CnContainers, CnBigNumber;

type
  ECnBigRationalException = class(Exception);
  {* 大有理数相关异常}

  TCnBigRational = class(TPersistent)
  {* 表示一个无限精度的大有理数}
  private
    FNumerator: TCnBigNumber;
    FDenominator: TCnBigNumber;
  protected
    procedure AssignTo(Dest: TPersistent); override;
    {* 内部赋值}
  public
    constructor Create; virtual;
    {* 构造函数}
    destructor Destroy; override;
    {* 析构函数}

    procedure Clear;
    {* 安全清除内容，分子值变为 0，分母变为 1，一般用于析构前的敏感数据清除}

    function IsInt: Boolean; {$IFDEF SUPPORT_INLINE} inline; {$ENDIF}
    {* 是否整数，也就是判断分母是否是正负 1。

       参数：
         （无）

       返回值：Boolean                    - 返回是否整数
    }

    function IsZero: Boolean; {$IFDEF SUPPORT_INLINE} inline; {$ENDIF}
    {* 是否为 0。

       参数：
         （无）

       返回值：Boolean                    - 返回是否为 0
    }

    function IsOne: Boolean; {$IFDEF SUPPORT_INLINE} inline; {$ENDIF}
    {* 是否为 1

       参数：
         （无）

       返回值：Boolean                    - 返回是否为 1
    }

    function IsNegative: Boolean;
    {* 是否为负值。

       参数：
         （无）

       返回值：Boolean                    - 返回是否为负值
    }

    procedure Neg;
    {* 变成相反数}

    procedure Reciprocal;
    {* 变成倒数}

    procedure SetZero;
    {* 设为 0}

    procedure SetOne;
    {* 设为 1}

    function EqualInt(Value: Cardinal): Boolean; overload;
    {* 是否与另一整数相等。

       参数：
         Value: Cardinal                  - 待判断的整数

       返回值：Boolean                    - 返回是否相等
    }

    function EqualInt(Value: TCnBigNumber): Boolean; overload;
    {* 是否与另一大整数相等。

       参数：
         Value: TCnBigNumber              - 待判断大整数

       返回值：Boolean                    - 返回是否相等
    }

    function Equal(Value: TCnBigRational): Boolean;
    {* 是否与另一大有理数相等。

       参数：
         Value: TCnBigRational            - 待判断的大有理数

       返回值：Boolean                    - 返回是否相等
    }

    procedure Add(Value: Int64); overload;
    {* 加上一个整数。

       参数：
         Value: Int64                     - 加数

       返回值：（无）
    }

    procedure Sub(Value: Int64); overload;
    {* 减去一个整数。

       参数：
         Value: Int64                     - 减数

       返回值：（无）
    }

    procedure Mul(Value: Int64); overload;
    {* 乘以一个整数。

       参数：
         Value: Int64                     - 乘数

       返回值：（无）
   }

    procedure Divide(Value: Int64); overload;
    {* 除以一个整数。

       参数：
         Value: Int64                     - 除数

       返回值：（无）
    }

    procedure Add(Value: TCnBigNumber); overload;
    {* 加上一个大整数。

       参数：
         Value: TCnBigNumber              - 加数

       返回值：（无）
    }

    procedure Sub(Value: TCnBigNumber); overload;
    {* 减去一个大整数。

       参数：
         Value: TCnBigNumber              - 减数

       返回值：（无）
    }

    procedure Mul(Value: TCnBigNumber); overload;
    {* 乘以一个大整数。

       参数：
         Value: TCnBigNumber              - 乘数

       返回值：（无）
    }

    procedure Divide(Value: TCnBigNumber); overload;
    {* 除以一个大整数。

       参数：
         Value: TCnBigNumber              - 除数

       返回值：（无）
    }

    procedure Add(Value: TCnBigRational); overload;
    {* 加上一个大有理数。

       参数：
         Value: TCnBigRational            - 加数

       返回值：（无）
    }

    procedure Sub(Value: TCnBigRational); overload;
    {* 减去一个大有理数。

       参数：
         Value: TCnBigRational            - 减数

       返回值：（无）
    }

    procedure Mul(Value: TCnBigRational); overload;
    {* 乘以一个大有理数。

       参数：
         Value: TCnBigRational            - 乘数

       返回值：（无）
    }

    procedure Divide(Value: TCnBigRational); overload;
    {* 除以一个大有理数。

       参数：
         Value: TCnBigRational            - 除数

       返回值：（无）
    }

    procedure SetIntValue(Value: Integer); overload;
    {* 值设为一个整数。

       参数：
         Value: Integer                   - 待设置的整数

       返回值：（无）
    }

    procedure SetIntValue(Value: TCnBigNumber); overload;
    {* 值设为一个大整数。

       参数：
         Value: TCnBigNumber              - 待设置的大整数

       返回值：（无）
    }

    procedure SetValue(ANumerator: TCnBigNumber; ADenominator: TCnBigNumber); overload;
    {* 值设为一个分数。结果会约分，负号归到分子上，与 SetString 保持一致。

       参数：
         ANumerator: TCnBigNumber         - 分子，形式为大数
         ADenominator: TCnBigNumber       - 分母，形式为大数

       返回值：（无）
    }

    procedure SetValue(const ANumerator: string; const ADenominator: string); overload;
    {* 值设为一个分数，数字用字符串的方式输入。结果会约分，负号归到分子上。
       字符串非法（含分母为零）时抛出 ECnBigRationalException，且对象的值保持不变。

       参数：
         const ANumerator: string         - 分子字符串
         const ADenominator: string       - 分母字符串

       返回值：（无）
    }

    procedure SetString(const Value: string);
    {* 值设为一个字符串，可以是纯数字，或带 / 的分数，或小数。
       字符串两端的空白被忽略，分数里分子与分母各自的空白也被忽略，
       因此 ToString 的输出（如 "-827 / 3"）可以原样读回。
       字符串非法（含分母为零）时抛出 ECnBigRationalException，且对象的值保持不变。

       参数：
         const Value: string              - 待设置的字符串

       返回值：（无）
    }

    procedure SetFloat(AFloat: Extended);
    {* 值设为一个浮点数，把浮点数的有效数字和指数拆开处理。

       参数：
         AFloat: Extended                 - 待设置的浮点数

       返回值：（无）
    }

    procedure Reduce;
    {* 尽量约分}

    function ToString: string; {$IFDEF OBJECT_HAS_TOSTRING} override; {$ENDIF}
    {* 输出成字符串。

       参数：
         （无）

       返回值：string                     - 返回的字符串
    }

    function ToDec(Digits: Integer = 20): string;
    {* 输出成小数，默认留小数点后 20 位精度。

       参数：
         Digits: Integer                  - 待保留的小数点后的精度位数

       返回值：string                     - 返回的字符串
    }

    function LoadFromMem(Mem: Pointer; Size: Integer = 0): Integer;
    {* 从内存中读取大有理数，返回读取的字节数。Mem 为 nil 时直接返回 0。
       Size > 0 时内部检测是否超过 Size，超过则抛异常。
       如 Size 为 0 则按对象内部规则往前读取，不检查是否超界。
       数据非法（含分母为零）时抛 ECnBigRationalException，且对象的值保持不变。

       参数：
         Mem: Pointer                     - 待加载的内存地址
         Size: Integer                    - 可限制读取的内存最大字节长度

       返回值：Integer                    - 读取的字节长度
    }

    function SaveToMem(Mem: Pointer): Integer;
    {* 将大有理数保存到内存，返回所需/写入的字节数。
       如 Mem 为 nil 则直接返回所需占用字节长度。
       格式为：4 字节总字节长度 + 分子 TCnBigNumber 块 + 分母 TCnBigNumber 块。

       参数：
         Mem: Pointer                     - 待存储的内存地址

       返回值：Integer                    - 存储的字节长度
    }

    property Numerator: TCnBigNumber read FNumerator;
    {* 分子}
    property Denominator: TCnBigNumber read FDenominator;
    {* 分母}
  end;

  TCnBigRationalPool = class(TCnMathObjectPool)
  {* 大有理数池实现类，允许使用到大有理数的地方自行创建大浮点数池}
  protected
    function CreateObject: TObject; override;
  public
    function Obtain: TCnBigRational; reintroduce;
    {* 从对象池获取一个对象，不用时需调用 Recycle 归还。

       参数：
         （无）

       返回值：TCnBigRational             - 返回的大有理数对象
    }

    procedure Recycle(Num: TCnBigRational); reintroduce;
    {* 将一个对象归还至对象池。

       参数：
         Num: TCnBigRational              - 待归还的大有理数对象

       返回值：（无）
    }
  end;

  TCnBigRationalList = class(TObjectList)
  {* 容纳大有理数的对象列表，同时拥有大有理数对象们}
  private

  protected
    function GetItem(Index: Integer): TCnBigRational;
    procedure SetItem(Index: Integer; ABigRational: TCnBigRational);
  public
    constructor Create; reintroduce;
    {* 构造函数}
    destructor Destroy; override;
    {* 析构函数}

    function Add: TCnBigRational; overload;
    {* 新增一个大有理数对象，返回该对象。注意添加后返回的对象已由列表纳入管理，无需也不应手动释放。

       参数：
         （无）

       返回值：TCnBigRational             - 内部新增的大有理数对象
    }

    function Add(ABigRational: TCnBigRational): Integer; overload;
    {* 添加外部的大有理数对象，注意添加后该对象由列表纳入管理，无需也不应手动释放。

       参数：
         ABigRational: TCnBigRational     - 待添加的大有理数对象

       返回值：Integer                    - 新增的该大有理数对象的索引值
    }

    function Add(Num: Integer): TCnBigRational; overload;
    {* 添加一整数，内部生成大有理数对象，注意返回的结果已由列表纳入管理，无需也不应手动释放。

       参数：
         Num: Integer                     - 待添加的整数

       返回值：TCnBigRational             - 新增的该大有理数对象
    }

    procedure AddList(List: TCnBigRationalList);
    {* 添加一大有理数列表，也即复制列表内的所有大有理数对象并添加。

       参数：
         List: TCnBigRationalList         - 待添加的大有理数列表

       返回值：（无）
    }

    function Remove(ABigRational: TCnBigRational): Integer;
    {* 从列表中删除指定引用的大有理数对象并释放。

       参数：
         ABigRational: TCnBigRational     - 待删除的大有理数对象

       返回值：Integer                    - 删除的位置索引，无则返回 -1
    }

    function IndexOfValue(ABigRational: TCnBigRational): Integer;
    {* 根据大有理数的值在列表中查找该值对应的位置索引。

       参数：
         ABigRational: TCnBigRational     - 待查找的大有理数值

       返回值：Integer                    - 返回位置索引，无则返回 -1
    }

    procedure Insert(Index: Integer; ABigRational: TCnBigRational);
    {* 在第 Index 个位置前插入大有理数对象，注意插入后无需也不应手动释放。

       参数：
         Index: Integer                   - 待插入的位置索引
         ABigRational: TCnBigRational     - 待插入的大有理数对象

       返回值：（无）
    }

    procedure RemoveDuplicated;
    {* 去重，也就是删除并释放值重复的大有理数对象，只留一个}

    procedure SumTo(Sum: TCnBigRational);
    {* 列表内所有数求和。

       参数：
         Sum: TCnBigRational              - 输出的和

       返回值：（无）
    }

    procedure BigRationalSort;
    {* 列表内大有理数从小到大排序}

    function ToString: string; {$IFDEF OBJECT_HAS_TOSTRING} override; {$ENDIF}
    {* 将大有理数列表转成字符串。

       参数：
         （无）

       返回值：string                     - 返回字符串
    }

    function LoadFromMem(Mem: Pointer; Size: Integer = 0): Integer;
    {* 从指定内存地址中读取整个列表的自身状态，返回读取的字节长度。
       Size 必须大于 0，内部检测是否超过 Size，超过则抛异常。
       Size 为 0 或负数时拒绝读取，避免按不可信 Count 无界分配对象。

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

    property Items[Index: Integer]: TCnBigRational read GetItem write SetItem; default;
    {* 大有理数列表项}
  end;

// ============================= 大有理数运算方法 ==============================

procedure BigRationalCopy(Dest: TCnBigRational; Source: TCnBigRational);
{* 大有理数赋值。

   参数：
     Dest: TCnBigRational                 - 目标大有理数数
     Source: TCnBigRational               - 源大有理数数

   返回值：（无）
}

procedure BigRationalAdd(Res: TCnBigRational; Num1: TCnBigRational; Num2: TCnBigRational);
{* 大有理数加法，三数可以相等。

   参数：
     Res: TCnBigRational                  - 大有理数和
     Num1: TCnBigRational                 - 大有理数加数一
     Num2: TCnBigRational                 - 大有理数加数二

   返回值：（无）
}

procedure BigRationalSub(Res: TCnBigRational; Num1: TCnBigRational; Num2: TCnBigRational);
{* 大有理数减法，三数可以相等。

   参数：
     Res: TCnBigRational                  - 大有理数差
     Num1: TCnBigRational                 - 大有理数被减数
     Num2: TCnBigRational                 - 大有理数减数

   返回值：（无）
}

procedure BigRationalMul(Res: TCnBigRational; Num1: TCnBigRational; Num2: TCnBigRational);
{* 大有理数乘法，三数可以相等。

   参数：
     Res: TCnBigRational                  - 大有理数积
     Num1: TCnBigRational                 - 大有理数乘数一
     Num2: TCnBigRational                 - 大有理数乘数二

   返回值：（无）
}

procedure BigRationalDiv(Res: TCnBigRational; Num1: TCnBigRational; Num2: TCnBigRational);
{* 大有理数除法，三数可以相等。由于是有理数，因而没有余数概念。

   参数：
     Res: TCnBigRational                  - 大有理数商
     Num1: TCnBigRational                 - 大有理数被除数
     Num2: TCnBigRational                 - 大有理数除数

   返回值：（无）
}

function BigRationalCompare(Num1: TCnBigRational; Num2: TCnBigRational): Integer; overload;
{* 大有理数比较，前者大于、等于、小于后者时分别返回 1、0、-1。

   参数：
     Num1: TCnBigRational                 - 待比较的大有理数一
     Num2: TCnBigRational                 - 待比较的大有理数二

   返回值：Integer                        - 返回比较结果
}

function BigRationalCompare(Num1: TCnBigRational; Num2: Int64): Integer; overload;
{^ 大有理数与整数比较，前者大于、等于、小于后者时分别返回 1、0、-1。

   参数：
     Num1: TCnBigRational                 - 待比较的大有理数
     Num2: TCnBigRational                 - 待比较的整数

   返回值：Integer                        - 返回比较结果
}

procedure ReduceBigNumber(X: TCnBigNumber; Y: TCnBigNumber);
{* 尽量比例缩小，也就是约分。

   参数：
     X: TCnBigNumber                      - 待约分的大数值一
     Y: TCnBigNumber                      - 待约分的大数值二

   返回值：（无）
}

var
  CnBigRationalOne: TCnBigRational = nil;
  CnBigRationalZero: TCnBigRational = nil;

implementation

uses
  CnFloat;

resourcestring
  SCnErrorBigRationalDenominatorZero = 'Denominator Cannot be Zero.';
  SCnErrorBigRationalDivideByZero = 'Divide by Zero.';
  SCnErrorBigRationalMemSize = 'Memory Size Error.';
  SCnErrorBigRationalStringIsInvalid = 'Invalid Rational String.';

const
  // 序列化 BigNumber 块的最小长度（4 长度 + 2 标志 + 4 数据长度）
  CN_MIN_BIGNUMBER_MEM_SIZE = SizeOf(Byte) + SizeOf(Byte) +
    SizeOf(Integer) + SizeOf(Integer);

var
  FLocalBigRationalPool: TCnBigRationalPool = nil;
  FLocalBigNumberPool: TCnBigNumberPool = nil;

function DefBigRationalCompare(Item1, Item2: Pointer): Integer;
var
  A, B: TCnBigRational;
begin
  A := TCnBigRational(Item1);
  B := TCnBigRational(Item2);

  if (A = nil) and (B = nil) then
    Result := 0
  else if A = nil then
    Result := -1
  else if B = nil then
    Result := 1
  else
    Result := BigRationalCompare(A, B);
end;

procedure BigRationalCopy(Dest: TCnBigRational; Source: TCnBigRational);
begin
  if (Source <> nil) and (Dest <> nil) and (Source <> Dest) then
  begin
    BigNumberCopy(Dest.FNumerator, Source.FNumerator);
    BigNumberCopy(Dest.FDenominator, Source.FDenominator);
  end;
end;

procedure BigRationalAdd(Res: TCnBigRational;
  Num1, Num2: TCnBigRational);
var
  M, R, F1, F2, D1, D2: TCnBigNumber;
  B1, B2: Boolean;
begin
  if Num1.IsInt and Num2.IsInt then
  begin
    // 注意分母可能为 -1（未规约形式），不能直接加分子，先按分母符号归一成带符号整数再运算
    B1 := Num1.Denominator.IsNegOne;
    B2 := Num2.Denominator.IsNegOne;
    if B1 = B2 then
      BigNumberAdd(Res.Numerator, Num1.Numerator, Num2.Numerator)
    else
      BigNumberSub(Res.Numerator, Num1.Numerator, Num2.Numerator);
    Res.Denominator.SetOne;
    if B1 then // 上面用的是未翻符号的 Num1.Numerator，结果要翻回来
      Res.Numerator.SetNegative(not Res.Numerator.IsNegative);
    Exit;
  end
  else if Num1.IsZero then
  begin
    if Num2 <> Res then
      Res.Assign(Num2);
  end
  else if Num2.IsZero then
  begin
    if Num1 <> Res then
      Res.Assign(Num1);
  end
  else
  begin
    M := nil;
    R := nil;
    F1 := nil;
    F2 := nil;
    D1 := nil;
    D2 := nil;

    try
      // 求分母的最小公倍数
      M := FLocalBigNumberPool.Obtain;
      R := FLocalBigNumberPool.Obtain;
      F1 := FLocalBigNumberPool.Obtain;
      F2 := FLocalBigNumberPool.Obtain;
      D1 := FLocalBigNumberPool.Obtain;
      D2 := FLocalBigNumberPool.Obtain;

      BigNumberCopy(D1, Num1.Denominator);
      BigNumberCopy(D2, Num2.Denominator);

      B1 := Num1.Denominator.IsNegative;
      B2 := Num2.Denominator.IsNegative;

      D1.SetNegative(False);
      D2.SetNegative(False);

      BigNumberLcm(M, D1, D2);
      BigNumberDiv(F1, R, M, D1);
      BigNumberDiv(F2, R, M, D2);

      BigNumberCopy(Res.Denominator, M);
      BigNumberMul(R, Num1.Numerator, F1);
      if B1 then
        R.SetNegative(not R.IsNegative);
      BigNumberMul(M, Num2.Numerator, F2);
      if B2 then
        M.SetNegative(not M.IsNegative);

      BigNumberAdd(Res.Numerator, R, M);
    finally
      FLocalBigNumberPool.Recycle(D2);
      FLocalBigNumberPool.Recycle(D1);
      FLocalBigNumberPool.Recycle(F2);
      FLocalBigNumberPool.Recycle(F1);
      FLocalBigNumberPool.Recycle(R);
      FLocalBigNumberPool.Recycle(M);
    end;
  end;
  Res.Reduce;
end;

procedure BigRationalSub(Res: TCnBigRational;
  Num1, Num2: TCnBigRational);
var
  T: TCnBigRational;
begin
  if Num1 = Num2 then
  begin
    Res.SetZero;
    Exit;
  end;

  // 通过池临时对象求 Res = Num1 + (-Num2)，不再临时翻转输入参数 Num2 的
  // 分子符号：原实现当 Res 与 Num2 别名且中途异常时输入被永久损坏，且翻转
  // 窗口对外部持有者可见。
  T := FLocalBigRationalPool.Obtain;
  try
    T.Assign(Num2);
    T.Neg;
    BigRationalAdd(Res, Num1, T);
  finally
    FLocalBigRationalPool.Recycle(T);
  end;
end;

procedure BigRationalMul(Res: TCnBigRational;
  Num1, Num2: TCnBigRational);
begin
  BigNumberMul(Res.Numerator, Num1.Numerator, Num2.Numerator);
  BigNumberMul(Res.Denominator, Num1.Denominator, Num2.Denominator);
  Res.Reduce;
end;

procedure BigRationalDiv(Res: TCnBigRational;
  Num1, Num2: TCnBigRational);
var
  N: TCnBigNumber;
begin
  if Num2.IsZero then
    raise ECnBigRationalException.Create(SCnErrorBigRationalDivideByZero);

  N := FLocalBigNumberPool.Obtain;  // 交叉相乘，必须用中间变量，防止 Res 是 Number1 或 Number 2
  try
    BigNumberMul(N, Num1.Numerator, Num2.Denominator);
    BigNumberMul(Res.Denominator, Num1.Denominator, Num2.Numerator);
    BigNumberCopy(Res.Numerator, N);
  finally
    FLocalBigNumberPool.Recycle(N);
  end;
  Res.Reduce;
end;

function BigRationalCompare(Num1, Num2: TCnBigRational): Integer;
var
  Res: TCnBigRational;
  T1, T2: TCnBigNumber;
begin
  if not Num1.IsNegative and Num2.IsNegative then
    Result := 1
  else if Num1.IsNegative and not Num2.IsNegative then
    Result := -1
  else if Num1.IsZero and Num2.IsZero then
    Result := 0
  else if Num1.IsInt and Num2.IsInt then
  begin
    // 注意分母可能为 -1（未规约形式），不能直接比分子，先归一成带符号整数再比较
    T1 := FLocalBigNumberPool.Obtain;
    T2 := FLocalBigNumberPool.Obtain;
    try
      BigNumberCopy(T1, Num1.Numerator);
      if Num1.Denominator.IsNegOne then
        T1.SetNegative(not T1.IsNegative);
      BigNumberCopy(T2, Num2.Numerator);
      if Num2.Denominator.IsNegOne then
        T2.SetNegative(not T2.IsNegative);
      Result := BigNumberCompare(T1, T2);
    finally
      FLocalBigNumberPool.Recycle(T2);
      FLocalBigNumberPool.Recycle(T1);
    end;
  end
  else
  begin
    //  同号，非整，比较
    Res := FLocalBigRationalPool.Obtain;
    try
      BigRationalSub(Res, Num1, Num2);
      if Res.IsZero then
        Result := 0
      else if Res.IsNegative then
        Result := -1
      else
        Result := 1;
    finally
      FLocalBigRationalPool.Recycle(Res);
    end;
  end;
end;

function BigRationalCompare(Num1: TCnBigRational; Num2: Int64): Integer;
var
  Res: TCnBigNumber;
begin
  if not Num1.IsNegative and (Num2 < 0) then
    Result := 1
  else if Num1.IsNegative and (Num2 > 0) then
    Result := -1
  else if Num1.IsZero and (Num2 = 0) then
    Result := 0
  else
  begin
    Res := FLocalBigNumberPool.Obtain;
    try
      Res.SetInt64(Num2);
      BigNumberMul(Res, Num1.Denominator, Res);
      Result := BigNumberCompare(Num1.Numerator, Res);
      if Num1.Denominator.IsNegative then
        Result := -Result;
    finally
      FLocalBigNumberPool.Recycle(Res);
    end;
  end;
end;

procedure ReduceBigNumber(X, Y: TCnBigNumber);
var
  N, R: TCnBigNumber;
begin
  N := FLocalBigNumberPool.Obtain;
  try
    if BigNumberGcd(N, X, Y) then
    begin
      if not N.IsOne then
      begin
        R := FLocalBigNumberPool.Obtain;
        try
          BigNumberDiv(X, R, X, N);
          BigNumberDiv(Y, R, Y, N);
        finally
          FLocalBigNumberPool.Recycle(R);
        end;
      end;
    end;
  finally
    FLocalBigNumberPool.Recycle(N);
  end;
end;

{ TCnBigRationalNumber }

procedure TCnBigRational.Add(Value: TCnBigNumber);
var
  N: TCnBigRational;
begin
  N := FLocalBigRationalPool.Obtain;
  try
    N.Denominator.SetOne;
    BigNumberCopy(N.Numerator, Value);
    BigRationalAdd(Self, Self, N);
  finally
    FLocalBigRationalPool.Recycle(N);
  end;
end;

procedure TCnBigRational.Add(Value: Int64);
var
  N: TCnBigRational;
begin
  N := FLocalBigRationalPool.Obtain;
  try
    N.Denominator.SetOne;
    N.Numerator.SetInt64(Value);
    BigRationalAdd(Self, Self, N);
  finally
    FLocalBigRationalPool.Recycle(N);
  end;
end;

procedure TCnBigRational.Add(Value: TCnBigRational);
begin
  BigRationalAdd(Self, Self, Value);
end;

procedure TCnBigRational.AssignTo(Dest: TPersistent);
begin
  if Dest is TCnBigRational then
  begin
    BigNumberCopy(TCnBigRational(Dest).Numerator, FNumerator);
    BigNumberCopy(TCnBigRational(Dest).Denominator, FDenominator);
  end
  else
    inherited;
end;

constructor TCnBigRational.Create;
begin
  FNumerator := TCnBigNumber.Create;
  FDenominator := TCnBigNumber.Create;
  FDenominator.SetOne;
  FNumerator.SetZero;
end;

destructor TCnBigRational.Destroy;
begin
  FDenominator.Free;
  FNumerator.Free;
  inherited;
end;

procedure TCnBigRational.Clear;
begin
  FDenominator.Clear;
  FDenominator.SetOne;
  FNumerator.Clear;
end;

procedure TCnBigRational.Divide(Value: Int64);
var
  N: TCnBigRational;
begin
  N := FLocalBigRationalPool.Obtain;
  try
    N.Denominator.SetOne;
    N.Numerator.SetInt64(Value);
    BigRationalDiv(Self, Self, N);
  finally
    FLocalBigRationalPool.Recycle(N);
  end;
end;

procedure TCnBigRational.Divide(Value: TCnBigNumber);
var
  N: TCnBigRational;
begin
  N := FLocalBigRationalPool.Obtain;
  try
    N.Denominator.SetOne;
    BigNumberCopy(N.Numerator, Value);
    BigRationalDiv(Self, Self, N);
  finally
    FLocalBigRationalPool.Recycle(N);
  end;
end;

procedure TCnBigRational.Divide(Value: TCnBigRational);
begin
  BigRationalDiv(Self, Self, Value);
end;

function TCnBigRational.Equal(Value: TCnBigRational): Boolean;
begin
  Result := BigRationalCompare(Self, Value) = 0;
end;

function TCnBigRational.EqualInt(Value: TCnBigNumber): Boolean;
begin
  if FDenominator.IsOne then
    Result := BigNumberCompare(Value, FNumerator) = 0
  else if FDenominator.IsNegOne then
  begin
    if FNumerator.IsZero then
      Result := Value.IsZero
    else
      Result := (BigNumberUnsignedCompare(Value, FNumerator) = 0)
        and (FNumerator.IsNegative <> Value.IsNegative)
  end
  else
    Result := False;
end;

function TCnBigRational.EqualInt(Value: Cardinal): Boolean;
begin
  if FDenominator.IsOne then
    Result := FNumerator.IsWord(Value)
  else if FDenominator.IsNegOne then
  begin
    if FNumerator.IsZero then
      Result := (Value = 0)
    else
      Result := BigNumberAbsIsWord(FNumerator, Value) and FNumerator.IsNegative
  end
  else
    Result := False;
end;

function TCnBigRational.IsInt: Boolean;
begin
  Result := FDenominator.IsOne or FDenominator.IsNegOne;
end;

function TCnBigRational.IsNegative: Boolean;
begin
  Result := not FNumerator.IsZero and (FNumerator.IsNegative <> FDenominator.IsNegative);
end;

function TCnBigRational.IsOne: Boolean;
begin
  Result := not FNumerator.IsZero and (BigNumberCompare(FNumerator, FDenominator) = 0);
end;

function TCnBigRational.IsZero: Boolean;
begin
  Result := FNumerator.IsZero;
end;

procedure TCnBigRational.Mul(Value: TCnBigRational);
begin
  BigRationalMul(Self, Self, Value);
end;

procedure TCnBigRational.Mul(Value: TCnBigNumber);
var
  N: TCnBigRational;
begin
  N := FLocalBigRationalPool.Obtain;
  try
    N.Denominator.SetOne;
    BigNumberCopy(N.Numerator, Value);
    BigRationalMul(Self, Self, N);
  finally
    FLocalBigRationalPool.Recycle(N);
  end;
end;

procedure TCnBigRational.Mul(Value: Int64);
var
  N: TCnBigRational;
begin
  N := FLocalBigRationalPool.Obtain;
  try
    N.Denominator.SetOne;
    N.Numerator.SetInt64(Value);
    BigRationalMul(Self, Self, N);
  finally
    FLocalBigRationalPool.Recycle(N);
  end;
end;

procedure TCnBigRational.Neg;
begin
  FNumerator.SetNegative(not FNumerator.IsNegative);
  if FNumerator.IsNegative and FDenominator.IsNegative then
  begin
    FNumerator.SetNegative(False);
    FDenominator.SetNegative(False);
  end;
end;

procedure TCnBigRational.Reciprocal;
var
  T: TCnBigNumber;
begin
  if FNumerator.IsZero then
    raise ECnBigRationalException.Create(SDivByZero);

  T := FLocalBigNumberPool.Obtain;
  try
    BigNumberCopy(T, FDenominator);
    BigNumberCopy(FDenominator, FNumerator);
    BigNumberCopy(FNumerator, T);
  finally
    FLocalBigNumberPool.Recycle(T);
  end;
end;

procedure TCnBigRational.Reduce;
begin
  if FDenominator.IsNegative and FNumerator.IsNegative then
  begin
    FDenominator.SetNegative(False);
    FNumerator.SetNegative(False);
  end
  else if FDenominator.IsNegative and not FNumerator.IsNegative then  // 分母的负号移到分子
  begin
    FDenominator.SetNegative(False);
    FNumerator.SetNegative(True);
  end;

  if FNumerator.IsZero then
  begin
    FDenominator.SetOne;
    Exit;
  end;

  if not IsInt then
    ReduceBigNumber(FNumerator, FDenominator);
end;

procedure TCnBigRational.SetIntValue(Value: Integer);
begin
  FNumerator.SetInteger(Value);
  FDenominator.SetOne;
end;

procedure TCnBigRational.SetFloat(AFloat: Extended);
var
  F: TFloatRec;
  I, L: Integer;
begin
  // Inf/NaN 不能用有理数表示：若不拦截，FloatToDecimal 会返回空 Digits 且
  // Exponent=9999，下面的循环将构造约 10^9999 的巨量中间值，白白消耗 CPU/内存。
  if ExtendedIsInfinite(AFloat) or ExtendedIsNan(AFloat) then
    raise ECnBigRationalException.Create(SInvalidOp);

  if AFloat = 0 then
  begin
    // FloatToDecimal(0) 返回空 Digits 且 Exponent=0，按下方逻辑会得到错误的 1/1，直接短路为零
    SetZero;
    Exit;
  end;

  // 分离出符号位、有效数字与指数
  FloatToDecimal(F, AFloat, fvExtended, 18, 9999);

  L := StrLen(PAnsiChar(@F.Digits[0]));
  // 分母是 10 的 L - F.Exponent 次方，分子读 Digits；当 Exponent > L 时，
  // 说明 FloatToDecimal 返回的是剥离尾随零的最短表示（如 1000 -> "1"/E=4），
  // 此时须给分子乘 10^(Exponent - L)，否则倍率被静默丢失
  FDenominator.SetOne;
  FNumerator.SetDec(PAnsiChar(@F.Digits[0]));
  FNumerator.SetNegative(F.Negative);
  if F.Exponent > L then
  begin
    for I := 1 to F.Exponent - L do
      FNumerator.MulWord(10);
  end
  else
    for I := 1 to L - F.Exponent do
      FDenominator.MulWord(10);
  Reduce;
end;

procedure TCnBigRational.SetIntValue(Value: TCnBigNumber);
begin
  BigNumberCopy(FNumerator, Value);
  FDenominator.SetOne;
end;

procedure TCnBigRational.SetOne;
begin
  FNumerator.SetOne;
  FDenominator.SetOne;
end;

procedure TCnBigRational.SetString(const Value: string);
var
  P: Integer;
  V, N, D: string;
  Num, Den: TCnBigNumber;
begin
  // 先去掉整个字符串两端的空白，其余规则不变（".5" 仍然非法）
  V := Trim(Value);
  P := Pos('/', V);
  if P > 1 then
  begin
    // 先解析到池临时对象，两者都成功后才写回自身，避免分母非法时
    // 分子已被覆盖而对象处于半更新状态。
    // ToString 输出的是"分子 / 分母"，斜杠两边带空格，这里去掉分子分母两端的空白，
    // 让自己能读回自己的输出
    N := Trim(Copy(V, 1, P - 1));
    D := Trim(Copy(V, P + 1, MaxInt));
    Num := FLocalBigNumberPool.Obtain;
    Den := FLocalBigNumberPool.Obtain;
    try
      if not Num.SetDec(AnsiString(N)) then
        raise ECnBigRationalException.Create(SCnErrorBigRationalStringIsInvalid);
      if not Den.SetDec(AnsiString(D)) then
        raise ECnBigRationalException.Create(SCnErrorBigRationalStringIsInvalid);
      if Den.IsZero then
        raise ECnBigRationalException.Create(SCnErrorBigRationalDenominatorZero);
      BigNumberCopy(FNumerator, Num);
      BigNumberCopy(FDenominator, Den);
      Reduce;
    finally
      FLocalBigNumberPool.Recycle(Den);
      FLocalBigNumberPool.Recycle(Num);
    end;
  end
  else
  begin
    P := Pos('.', V);
    if P > 1 then
    begin
      // 处理小数点。SetDec 失败时大数对象保持原值不变，先抛异常
      // 再动分母，保证非法输入不产生半更新对象。
      N := Copy(V, 1, P - 1);
      D := Copy(V, P + 1, MaxInt);
      if not FNumerator.SetDec(AnsiString(N + D)) then
        raise ECnBigRationalException.Create(SCnErrorBigRationalStringIsInvalid);
      FDenominator.SetOne;
      for P := 1 to Length(D) do
        FDenominator.MulWord(10);
      Reduce;
    end
    else
    begin
      if not FNumerator.SetDec(AnsiString(V)) then
        raise ECnBigRationalException.Create(SCnErrorBigRationalStringIsInvalid);
      FDenominator.SetOne;
    end;
  end;
end;

procedure TCnBigRational.SetValue(ANumerator, ADenominator: TCnBigNumber);
begin
  if ADenominator.IsZero then
    raise ECnBigRationalException.Create(SCnErrorBigRationalDenominatorZero);
  BigNumberCopy(FNumerator, ANumerator);
  BigNumberCopy(FDenominator, ADenominator);
  // 约分并归一符号（分母恒为正、分子为零时分母为 1），与 SetString 保持一致。
  // 不约分的话 4/2 这种形式会让 IsInt、EqualInt 给出与值不符的结果
  Reduce;
end;

procedure TCnBigRational.SetValue(const ANumerator, ADenominator: string);
var
  Num, Den: TCnBigNumber;
begin
  // 先解析到池临时对象，分子分母均解析成功且分母非零后才写回，
  // 保证字符串非法时对象的值保持不变、不出现半更新。
  Num := FLocalBigNumberPool.Obtain;
  Den := FLocalBigNumberPool.Obtain;
  try
    if not Num.SetDec(AnsiString(ANumerator)) then
      raise ECnBigRationalException.Create(SCnErrorBigRationalStringIsInvalid);
    if not Den.SetDec(AnsiString(ADenominator)) then
      raise ECnBigRationalException.Create(SCnErrorBigRationalStringIsInvalid);
    if Den.IsZero then
      raise ECnBigRationalException.Create(SCnErrorBigRationalDenominatorZero);
    BigNumberCopy(FNumerator, Num);
    BigNumberCopy(FDenominator, Den);
    // 约分并归一符号，与 SetValue(BigNumber, BigNumber)、SetString 保持一致
    Reduce;
  finally
    FLocalBigNumberPool.Recycle(Den);
    FLocalBigNumberPool.Recycle(Num);
  end;
end;

procedure TCnBigRational.SetZero;
begin
  FNumerator.SetZero;
  FDenominator.SetOne;
end;

procedure TCnBigRational.Sub(Value: Int64);
var
  N: TCnBigRational;
begin
  N := FLocalBigRationalPool.Obtain;
  try
    N.Denominator.SetOne;
    N.Numerator.SetInt64(Value);
    BigRationalSub(Self, Self, N);
  finally
    FLocalBigRationalPool.Recycle(N);
  end;
end;

procedure TCnBigRational.Sub(Value: TCnBigRational);
begin
  BigRationalSub(Self, Self, Value);
end;

procedure TCnBigRational.Sub(Value: TCnBigNumber);
var
  N: TCnBigRational;
begin
  N := FLocalBigRationalPool.Obtain;
  try
    N.Denominator.SetOne;
    BigNumberCopy(N.Numerator, Value);
    BigRationalSub(Self, Self, N);
  finally
    FLocalBigRationalPool.Recycle(N);
  end;
end;

function TCnBigRational.ToDec(Digits: Integer): string;
var
  Remain, Res, Num, Den: TCnBigNumber;
  I: Integer;
  R: string;
  IsNeg: Boolean;
begin
  if IsInt then
  begin
    Result := FNumerator.ToDec;
    if Length(Result) > 0 then
    begin
      if FDenominator.IsNegOne and not FNumerator.IsZero then // 分母是负一且分子非零时值要反符号
      begin
        if Result[1] <> '-' then
          Result := '-' + Result
        else
          Delete(Result, 1, 1);
      end;
    end;
    Exit;
  end;

  // 用分子分母的绝对值来算，符号最后单独处理。原先直接拿 FNumerator、FDenominator 去除，
  // 遇到 -3 / -4 这种分子分母同为负的形式就算错；原先还临时调用 Neg 去改对象自身，现在也不用了
  Num := nil;
  Den := nil;
  Remain := nil;
  Res := nil;
  IsNeg := IsNegative;

  try
    Num := FLocalBigNumberPool.Obtain;
    Den := FLocalBigNumberPool.Obtain;
    Remain := FLocalBigNumberPool.Obtain;
    Res := FLocalBigNumberPool.Obtain;

    BigNumberCopy(Num, FNumerator);
    BigNumberCopy(Den, FDenominator);
    Num.SetNegative(False);
    Den.SetNegative(False);

    // 基本思想是先除，得到整数部分，如果有余数，就计数加 0 求余
    BigNumberDiv(Res, Remain, Num, Den);
    Result := Res.ToDec;
    if IsNeg then
      Result := '-' + Result;

    if Remain.IsZero or (Digits <= 0) then
      Exit;

    R := '.';
    for I := 1 to Digits do
    begin
      // Remain * 10，如果够除就商，不够就加 0，下一轮继续乘 10
      Remain.MulWord(10);
      if BigNumberCompare(Remain, Den) >= 0 then
      begin
        BigNumberDiv(Res, Remain, Remain, Den);
        R := R + Res.ToDec;
        if Remain.IsZero then
          Break;                    // 余数已经是零，后面的位数全是 0
      end
      else
      begin
        R := R + '0';
      end;
    end;

    Result := Result + R;
  finally
    FLocalBigNumberPool.Recycle(Res);
    FLocalBigNumberPool.Recycle(Remain);
    FLocalBigNumberPool.Recycle(Den);
    FLocalBigNumberPool.Recycle(Num);
  end;
end;

function TCnBigRational.ToString: string;
begin
  if FNumerator.IsZero then
  begin
    Result := '0';
    Exit;
  end;

  if FDenominator.IsOne then
    Result := FNumerator.ToDec
  else if FDenominator.IsNegOne then
  begin
    Result := FNumerator.ToDec;
    if Length(Result) > 0 then
    begin
      if Result[1] <> '-' then
        Result := '-' + Result
      else
        Delete(Result, 1, 1);
    end;
  end
  else
    Result := FNumerator.ToDec + ' / ' + FDenominator.ToDec;
end;

function TCnBigRational.SaveToMem(Mem: Pointer): Integer;
var
  Ln, Ld: Integer;
  P1: PByte;
  P4: PInteger;
begin
  if Mem = nil then
  begin
    Result := SizeOf(Integer) + FNumerator.SaveToMem(nil) + FDenominator.SaveToMem(nil);
    Exit;
  end;

  Ln := FNumerator.SaveToMem(nil);
  Ld := FDenominator.SaveToMem(nil);
  Result := SizeOf(Integer) + Ln + Ld;

  P4 := PInteger(Mem);
  P4^ := Result;             // 4 字节总字节长度

  Inc(P4);
  P1 := PByte(P4);
  FNumerator.SaveToMem(P1);    // 分子
  Inc(P1, Ln);
  FDenominator.SaveToMem(P1);  // 分母
end;

function TCnBigRational.LoadFromMem(Mem: Pointer; Size: Integer): Integer;
var
  Ln: Integer;
  Num, Den: TCnBigNumber;
  P1: PByte;
  P4: PInteger;
begin
  Result := 0;
  if Mem = nil then
    Exit;

  if (Size > 0) and (Size < SizeOf(Integer)) then
    raise ECnBigRationalException.Create(SCnErrorBigRationalMemSize);

  P4 := PInteger(Mem);
  if (Size > 0) and (Cardinal(P4^) > Cardinal(Size)) then
    raise ECnBigRationalException.Create(SCnErrorBigRationalMemSize);
  if Cardinal(P4^) < Cardinal(SizeOf(Integer)) then
    raise ECnBigRationalException.Create(SCnErrorBigRationalMemSize);

  Result := P4^;             // 总字节长度
  Inc(P4);
  P1 := PByte(P4);

  // 剩余长度必须容得下最小的 BigNumber 块，否则传给内层的
  // 边界会小于等于 0 而被当作"无界"，读到声明缓冲区之外
  if (Size > 0) and (Size - SizeOf(Integer) < CN_MIN_BIGNUMBER_MEM_SIZE) then
    raise ECnBigRationalException.Create(SCnErrorBigRationalMemSize);

  // 先读进池临时对象，分子分母都读成功、且分母非零之后才写回自身。
  // 原先直接读进自身：数据中途出错会留下改了一半的对象，分母为零的数据也能载入
  Num := nil;
  Den := nil;
  try
    Num := FLocalBigNumberPool.Obtain;
    Den := FLocalBigNumberPool.Obtain;

    Ln := Num.LoadFromMem(P1, Size - SizeOf(Integer));       // 分子
    Inc(P1, Ln);

    if (Size > 0) and (Size - SizeOf(Integer) - Ln < CN_MIN_BIGNUMBER_MEM_SIZE) then
      raise ECnBigRationalException.Create(SCnErrorBigRationalMemSize);

    Den.LoadFromMem(P1, Size - SizeOf(Integer) - Ln);      // 分母
    if Den.IsZero then
      raise ECnBigRationalException.Create(SCnErrorBigRationalDenominatorZero);

    BigNumberCopy(FNumerator, Num);
    BigNumberCopy(FDenominator, Den);
  finally
    FLocalBigNumberPool.Recycle(Den);
    FLocalBigNumberPool.Recycle(Num);
  end;
end;

{ TCnBigRationalPool }

function TCnBigRationalPool.CreateObject: TObject;
begin
  Result := TCnBigRational.Create;
end;

function TCnBigRationalPool.Obtain: TCnBigRational;
begin
  Result := TCnBigRational(inherited Obtain);
  Result.SetZero;
end;

procedure TCnBigRationalPool.Recycle(Num: TCnBigRational);
begin
  inherited Recycle(Num);
end;

{ TCnBigRationalList }

function TCnBigRationalList.Add(ABigRational: TCnBigRational): Integer;
begin
  Result := inherited Add(ABigRational);
end;

function TCnBigRationalList.Add: TCnBigRational;
begin
  Result := TCnBigRational.Create;
  Add(Result);
end;

function TCnBigRationalList.Add(Num: Integer): TCnBigRational;
begin
  Result := TCnBigRational.Create;
  Result.SetIntValue(Num);
  Add(Result);
end;

procedure TCnBigRationalList.AddList(List: TCnBigRationalList);
var
  I: Integer;
  T: TCnBigRational;
begin
  if (List <> nil) and (List.Count > 0) then
  begin
    for I := 0 to List.Count - 1 do
    begin
      T := TCnBigRational.Create;
      BigRationalCopy(T, List[I]);
      Add(T);
    end;
  end;
end;

procedure TCnBigRationalList.BigRationalSort;
begin
  inherited Sort(DefBigRationalCompare);
end;

constructor TCnBigRationalList.Create;
begin
  inherited Create(True);
end;

destructor TCnBigRationalList.Destroy;
begin

  inherited;
end;

function TCnBigRationalList.GetItem(Index: Integer): TCnBigRational;
begin
  Result := TCnBigRational(inherited GetItem(Index));
end;

function TCnBigRationalList.IndexOfValue(ABigRational: TCnBigRational): Integer;
begin
  Result := 0;
  while (Result < Count) and (BigRationalCompare(Items[Result], ABigRational) <> 0) do
    Inc(Result);
  if Result = Count then
    Result := -1;
end;

procedure TCnBigRationalList.Insert(Index: Integer;
  ABigRational: TCnBigRational);
begin
  inherited Insert(Index, ABigRational);
end;

function TCnBigRationalList.Remove(ABigRational: TCnBigRational): Integer;
begin
  Result := inherited Remove(ABigRational);
end;

procedure TCnBigRationalList.RemoveDuplicated;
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

procedure TCnBigRationalList.SetItem(Index: Integer;
  ABigRational: TCnBigRational);
begin
  inherited SetItem(Index, ABigRational);
end;

procedure TCnBigRationalList.SumTo(Sum: TCnBigRational);
var
  I: Integer;
begin
  Sum.SetZero;
  for I := 0 to Count - 1 do
    BigRationalAdd(Sum, Sum, Items[I]);
end;

function TCnBigRationalList.ToString: string;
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

function TCnBigRationalList.LoadFromMem(Mem: Pointer; Size: Integer): Integer;
const
  MinItemSize = SizeOf(Integer) + 2 *
    (SizeOf(Byte) + SizeOf(Byte) + SizeOf(Integer) + SizeOf(Integer));
var
  I, C, L: Integer;
  P1: PByte;
  P4: PInteger;
  BN: TCnBigRational;
begin
  Result := 0;
  if Mem = nil then
    Exit;

  // 至少得放得下表示 Count 的 4 字节头部
  if Size <= 0 then
    raise ECnBigRationalException.Create(SCnErrorBigRationalMemSize);
  if Size < SizeOf(Integer) then
    raise ECnBigRationalException.Create(SCnErrorBigRationalMemSize);

  P4 := PInteger(Mem);
  C := P4^;
  if C < 0 then
    raise ECnBigRationalException.Create(SCnErrorBigRationalMemSize);
  if C > (Size - SizeOf(Integer)) div MinItemSize then
    raise ECnBigRationalException.Create(SCnErrorBigRationalMemSize);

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
        raise ECnBigRationalException.Create(SCnErrorBigRationalMemSize);
      BN := TCnBigRational.Create;
      try
        // 把剩余可用长度交给单项 LoadFromMem 做边界检查
        L := BN.LoadFromMem(P1, Size - Result);
        if (L <= 0) or (L > Size - Result) then  // 单项要么抛异常要么返回正数，<=0 视为异常
          raise ECnBigRationalException.Create(SCnErrorBigRationalMemSize);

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

function TCnBigRationalList.SaveToMem(Mem: Pointer): Integer;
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
  CnBigRationalOne := TCnBigRational.Create;
  CnBigRationalZero := TCnBigRational.Create;
  CnBigRationalOne.SetOne;
  CnBigRationalZero.SetZero;

  FLocalBigRationalPool := TCnBigRationalPool.Create;
  FLocalBigNumberPool := TCnBigNumberPool.Create;

finalization
  FLocalBigNumberPool.Free;
  FLocalBigRationalPool.Free;

  CnBigRationalOne.Free;
  CnBigRationalZero.Free;

end.
