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

unit CnBits;
{* |<PRE>
================================================================================
* 软件名称：开发包基础库
* 单元名称：位处理单元
* 单元作者：CnPack 开发组
* 备    注：本单元实现了针对位（Bit）的组装等操作的实现类 TCnBitBuilder，支持基于位的索引，
*           可增加内容及删除，不支持插入。另外也提供与 TBits 对象的交互。
*
*           索引的顺序如下：
*
*           第 0 字节 第 1 字节
*
*           +--------+-------+
*
*           |76543210|FEDCBA9| ...
*
*           +--------+-------+
*
* 开发平台：Win7 + Delphi 5.0
* 兼容测试：暂未进行
* 本 地 化：该单元无需本地化处理
* 修改记录：2027.01.01 V1.2
*               SetByteLength 与 SetBitLength 语义对齐：缩小清除多余字节、扩大部分清零，
*               避免缩小再放大后残留内容复活
*               AppendBit 增加位长上限防护，防止 FBitLength 整型回绕导致越界写
*               SetBits 与 ToBits 增加 nil 参数检查
*           2025.12.05 V1.1
*               将部分添加过程改为函数以方便级联调用
*           2023.09.09 V1.0
*               创建单元，实现功能
================================================================================
|</PRE>}

interface

{$I CnPack.inc}

uses
  Classes, SysUtils, CnNative;

type
// =============================================================================
//  位组装类，针对 Bit 提供索引方法，索引顺序如下
//
//  第 0 字节 第 1 字节
//  +--------+-------+
//  |76543210|FEDCBA9| ...
//  +--------+-------+
//
// =============================================================================

  TCnBitBuilder = class(TPersistent)
  {* 位组装类，只支持增加和删除内容，不支持插入}
  private
    FData: TBytes;
    FMaxByteCapacity: Integer;
    FBitLength: Integer;
    function GetByteCapacity: Integer;
    procedure SetByteCapacity(const Value: Integer);
    procedure SetByteLength(const Value: Integer);
    function GetByteLength: Integer;
    function GetBit(Index: Integer): Boolean;
    procedure SetBit(Index: Integer; const Value: Boolean);
    procedure SetBitLength(const Value: Integer);
  protected
    procedure AssignTo(Dest: TPersistent); override;
    {* 内部赋值方法}

    procedure ExpandCapacity(AMinCapacity: Integer = 0);
    {* 扩展内容区，至少保证满足 AMinCapacity 和 ByteLength，否则扩展至两倍，其次容量增长百分之五十}

    procedure EnsureCapacity(ABitSize: Integer);
    {* 确保至少 ABitSize 的容量，常用的调用办法是 FBitLength + Delta。

       参数：
         const ABitSize: Integer          - 确保至少 ABitSize 的容量

       返回值：（无）
    }

  public
    constructor Create; virtual;
    {* 构造函数}
    destructor Destroy; override;
    {* 析构函数}

    procedure Clear;
    {* 清空内容}

    function ToString: string; {$IFDEF OBJECT_HAS_TOSTRING} override; {$ENDIF}
    {* 按位转换成包含 0 和 1 的字符串，字符串最开始为最低位。

       参数：
         （无）

       返回值：string                     - 返回按位转换成包含 0 和 1 的字符串
    }

    function AppendBit(Value: Boolean): TCnBitBuilder;
    {* 增加一位至本对象，返回本对象。

       参数：
         Value: Boolean                   - 该位是否置 1

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendByteRange(Value: Byte; MaxRange: Integer): TCnBitBuilder;
    {* 增加一个字节中的 0 到 MaxRange 位至本对象，一共会增加 MaxRange + 1 位，返回本对象。

       参数：
         Value: Byte                      - 待增加的字节值
         MaxRange: Integer                - 待增加的位范围，0 到 7

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendWordRange(Value: Word; MaxRange: Integer): TCnBitBuilder;
    {* 增加一个双字节中的 0 到 MaxRange 位至本对象，一共会增加 MaxRange + 1 位，返回本对象。

       参数：
         Value: Word                      - 待增加的双字节值
         MaxRange: Integer                - 待增加的位范围，0 到 15

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendDWordRange(Value: Cardinal; MaxRange: Integer): TCnBitBuilder;
    {* 增加一个四字节中的 0 到 MaxRange 位至本对象，一共会增加 MaxRange + 1 位，返回本对象。

       参数：
         Value: Cardinal                  - 待增加的四字节值
         MaxRange: Integer                - 待增加的位范围，0 到 31

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendUInt64Range(Value: TUInt64; MaxRange: Integer): TCnBitBuilder;
    {* 增加一个八字节中的 0 到 MaxRange 位至本对象，一共会增加 MaxRange + 1 位，返回本对象。

       参数：
         Value: TUInt64                   - 待增加的八字节值
         MaxRange: Integer                - 待增加的位范围，0 到 63

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendByte(Value: Byte; Full: Boolean = True): TCnBitBuilder;
    {* 增加一个字节至本对象，Full 表示是 8 位都加上去还是忽略高位的所有 0，返回本对象。

       参数：
         Value: Byte                      - 待增加的字节值
         Full: Boolean                    - 完整 8 位还是忽略高位的所有 0

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendWord(Value: Word; Full: Boolean = True): TCnBitBuilder;
    {* 增加一个双字节至本对象，Full 表示是 16 位都加上去还是忽略高位的所有 0，返回本对象。

       参数：
         Value: Word                      - 待增加的双字节值
         Full: Boolean                    - 完整 16 位还是忽略高位的所有 0

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendDWord(Value: Cardinal; Full: Boolean = True): TCnBitBuilder;
    {* 增加一个四字节至本对象，Full 表示是 32 位都加上去还是忽略高位的所有 0，返回本对象。

       参数：
         Value: Cardinal                  - 待增加的四字节值
         Full: Boolean                    - 完整 32 位还是忽略高位的所有 0

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendUInt64(Value: TUInt64; Full: Boolean = True): TCnBitBuilder;
    {* 增加一个八字节至本对象，Full 表示是 64 位都加上去还是忽略高位的所有 0，返回本对象。

       参数：
         Value: TUInt64                   - 待增加的四字节值
         Full: Boolean                    - 完整 64 位还是忽略高位的所有 0

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendBytes(Value: TBytes): TCnBitBuilder;
    {* 增加一个字节数组至本对象，返回本对象。

       参数：
         Value: TBytes                    - 待增加的字节数组

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendData(Data: Pointer; DataByteLen: Integer): TCnBitBuilder;
    {* 增加一个数据块至本对象，返回本对象。

       参数：
         Data: Pointer                    - 待增加的数据块地址
         DataByteLen: Integer             - 待增加的数据块的字节长度

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendBitBuilder(Value: TCnBitBuilder): TCnBitBuilder;
    {* 增加一个 TCnBitBuilder 对象的位内容至本对象，返回本对象。

       参数：
         Value: TCnBitBuilder             - 待增加的 TCnBitBuilder 对象

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendByteMSBFirst(Value: Byte; Full: Boolean = True): TCnBitBuilder;
    {* 增加一个字节至本对象，但位顺序是倒序，也就是先添加高位。
       Full 表示是 8 位都加上去还是忽略高位的所有 0，返回本对象。

       参数：
         Value: Byte                      - 待增加的字节值
         Full: Boolean                    - 完整 8 位还是忽略高位的所有 0

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendWordMSBFirst(Value: Word; Full: Boolean = True): TCnBitBuilder;
    {* 增加一个双字节至本对象，但位顺序是倒序，也就是先添加高位。
       Full 表示是 16 位都加上去还是忽略高位的所有 0，返回本对象。

       参数：
         Value: Word                      - 待增加的双字节值
         Full: Boolean                    - 完整 16 位还是忽略高位的所有 0

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendDWordMSBFirst(Value: Cardinal; Full: Boolean = True): TCnBitBuilder;
    {* 增加一个四字节至本对象，但位顺序是倒序，也就是先添加高位。
       Full 表示是 32 位都加上去还是忽略高位的所有 0，返回本对象。

       参数：
         Value: Cardinal                  - 待增加的四字节值
         Full: Boolean                    - 完整 32 位还是忽略高位的所有 0

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendUInt64MSBFirst(Value: TUInt64; Full: Boolean = True): TCnBitBuilder;
    {* 增加一个八字节至本对象，但位顺序是倒序，也就是先添加高位。
       Full 表示是 64 位都加上去还是忽略高位的所有 0，返回本对象。

       参数：
         Value: TUInt64                   - 待增加的四字节值
         Full: Boolean                    - 完整 64 位还是忽略高位的所有 0

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendByteRangeMSBFirst(Value: Byte; MaxRange: Integer): TCnBitBuilder;
    {* 增加一个字节中的 0 到 MaxRange 位至本对象，但位顺序是倒序，也就是先添加高位。
       一共会增加 MaxRange + 1 位，返回本对象。

       参数：
         Value: Byte                      - 待增加的字节值
         MaxRange: Integer                - 待增加的位范围，0 到 7

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendWordRangeMSBFirst(Value: Word; MaxRange: Integer): TCnBitBuilder;
    {* 增加一个双字节中的 0 到 MaxRange 位至本对象，但位顺序是倒序，也就是先添加高位。
       一共会增加 MaxRange + 1 位，返回本对象。

       参数：
         Value: Word                      - 待增加的双字节值
         MaxRange: Integer                - 待增加的位范围，0 到 15

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendDWordRangeMSBFirst(Value: Cardinal; MaxRange: Integer): TCnBitBuilder;
    {* 增加一个四字节中的 0 到 MaxRange 位至本对象，但位顺序是倒序，也就是先添加高位。
       一共会增加 MaxRange + 1 位，返回本对象。

       参数：
         Value: Cardinal                  - 待增加的四字节值
         MaxRange: Integer                - 待增加的位范围，0 到 31

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    function AppendUInt64RangeMSBFirst(Value: TUInt64; MaxRange: Integer): TCnBitBuilder;
    {* 增加一个八字节中的 0 到 MaxRange 位至本对象，但位顺序是倒序，也就是先添加高位。
       一共会增加 MaxRange + 1 位，返回本对象。

       参数：
         Value: TUInt64                   - 待增加的八字节值
         MaxRange: Integer                - 待增加的位范围，0 到 63

       返回值：TCnBitBuilder              - 返回本对象，供继续添加内容
    }

    procedure DeleteBits(Index: Integer; Count: Integer);
    {* 删除从指定索引开始的指定数量的位，后部内容往前移动。

       参数：
         Index: Integer                   - 待删除的位的起始索引，该位会被删除
         Count: Integer                   - 待删除的位的数量

       返回值：（无）
    }

    function ToBytes: TBytes;
    {* 将全部内容拼凑成字节数组并返回，位数往字节数上凑整。

       参数：
         （无）

       返回值：TBytes                     - 返回全部内容转换的字节数组
    }

    procedure SetBytes(Data: TBytes);
    {* 将字节数组内容设置为整个位内容。

       参数：
         Data: TBytes                     - 待设置的字节数组

       返回值：（无）
    }

    function ReadFrom(AMem: Pointer; AByteLength: Integer): Integer;
    {* 清空自身后从内存区域读入全部内容，返回读入的字节长度。

       参数：
         AMem: Pointer                    - 待读入的内存地址
         AByteLength: Integer             - 待读入的字节长度

       返回值：Integer                    - 返回成功读入的字节长度
    }

    function WriteTo(AMem: Pointer): Integer;
    {* 将全部内容写入指定内存区域，返回写入的字节长度，如 AMem 传 nil 则返回所需的长度。

       参数：
         AMem: Pointer                    - 待写入的内存地址

       返回值：Integer                    - 返回写入所需的字节长度
    }

    function Copy(Index: Integer; Count: Integer): Cardinal;
    {* 从指定 Index 处复制 Count 个位放入结果中，如 Count 超长无法容纳则抛异常。

       参数：
         Index: Integer                   - 待复制的起始位偏移量
         Count: Integer                   - 待复制的位数，不能大于 32

       返回值：Cardinal                   - 复制的内容
    }

    function CopyMSBFirst(Index: Integer; Count: Integer): Cardinal;
    {* 从指定 Index 处复制 Count 个位放入结果中，但位顺序是倒序，也就是先复制高位到结果的低位。
       如 Count 超长无法容纳则抛异常。

       参数：
         Index: Integer                   - 待复制的起始位偏移量
         Count: Integer                   - 待复制的位数，不能大于 32

       返回值：Cardinal                   - 复制的内容
    }

    function ExtractBits(Index: Integer; Count: Integer): Cardinal;
    {* 从指定 Index 处抽取 Count 个位放入结果中，并将原始内容删除。
       如 Count 超长无法容纳则抛异常且不删除。

       参数：
         Index: Integer                   - 待抽取的起始位偏移量
         Count: Integer                   - 待抽取的位数，不能大于 32

       返回值：Cardinal                   - 抽取的内容
    }

    procedure SetBits(ABits: TBits);
    {* 从一个 Bits 对象中读入全部内容。

       参数：
         ABits: TBits                     - 待读取的 Bits 对象

       返回值：（无）
    }

    procedure ToBits(ABits: TBits);
    {* 将全部内容写入一个 Bits 对象。

       参数：
         ABits: TBits                     - 待写入的 Bits 对象

       返回值：（无）
    }

    property Bit[Index: Integer]: Boolean read GetBit write SetBit; default;
    {* 按索引访问位内容，1 为 True，0 为 False。索引范围为 0 到 BitLength - 1}

    property ByteCapacity: Integer read GetByteCapacity write SetByteCapacity;
    {* 以字节为单位的内部缓冲区的容量，设置时不能比 ByteLength 小}

    property ByteLength: Integer read GetByteLength write SetByteLength;
    {* 以字节为单位的内部已经拼凑的实际内容长度，由 BitLength 计算而来}

    property MaxByteCapacity: Integer read FMaxByteCapacity;
    {* 以字节为单位的可设置的最大容量长度}

    property BitLength: Integer read FBitLength write SetBitLength;
    {* 以位为单位的实际内容长度}
  end;

implementation

resourcestring
  SCnErrorByteCapacityFmt = 'Error New Capacity or Length Value %d';
  SCnErrorBitIndexFmt = 'Invalid Bit Index %d';
  SCnErrorBitTooLargeFmt = 'Bit Count Too Large %d';
  SCnErrorBitLengthTooLargeFmt = 'Bit Length Too Large %d';
  SCnErrorNilBitsObject = 'Nil Bits Object';

const
  BIT_BUILDER_DEFAULT_CAPACITY = 16;

{ TCnBitBuilder }

function TCnBitBuilder.AppendBit(Value: Boolean): TCnBitBuilder;
begin
  // 与 SetBitLength 的上限一致，防止 Inc(FBitLength) 回绕为负后按负索引越界写
  if FBitLength >= High(Integer) div 8 * 8 then
    raise ERangeError.CreateFmt(SCnErrorBitLengthTooLargeFmt, [FBitLength]);

  Inc(FBitLength);
  EnsureCapacity(FBitLength);
  if Value then
    FData[GetByteLength - 1] := FData[GetByteLength - 1] or (1 shl ((FBitLength - 1) mod 8))
  else
    FData[GetByteLength - 1] := FData[GetByteLength - 1] and not (1 shl ((FBitLength - 1) mod 8));
  Result := Self;
end;

function TCnBitBuilder.AppendBitBuilder(Value: TCnBitBuilder): TCnBitBuilder;
var
  B: TBytes;
  FullBytes, RemBits, I: Integer;
begin
  Result := Self;
  if (Value = nil) or (Value.BitLength <= 0) then
    Exit;

  B := Value.ToBytes;
  FullBytes := Value.BitLength div 8;
  RemBits := Value.BitLength mod 8;

  for I := 0 to FullBytes - 1 do
    AppendByte(B[I]);
  if RemBits > 0 then
    AppendByteRange(B[FullBytes], RemBits - 1);
end;

function TCnBitBuilder.AppendByte(Value: Byte; Full: Boolean): TCnBitBuilder;
var
  K, I: Integer;
begin
  K := 7;
  if not Full then
    K := GetUInt8HighBits(Value);

  Result := Self;
  if K < 0 then
    Exit;

  for I := 0 to K do
    AppendBit((Value and (1 shl I)) <> 0);
end;

function TCnBitBuilder.AppendByteRange(Value: Byte; MaxRange: Integer): TCnBitBuilder;
var
  I: Integer;
begin
  Result := Self;
  if MaxRange < 0 then
    Exit;

  if MaxRange > 7 then
    MaxRange := 7;

  for I := 0 to MaxRange do
    AppendBit((Value and (1 shl I)) <> 0);
end;

function TCnBitBuilder.AppendBytes(Value: TBytes): TCnBitBuilder;
var
  I: Integer;
begin
  Result := Self;
  if Length(Value) <= 0 then
    Exit;

  for I := 0 to Length(Value) - 1 do
    AppendByte(Value[I]);
end;

function TCnBitBuilder.AppendData(Data: Pointer; DataByteLen: Integer): TCnBitBuilder;
var
  I: Integer;
  P: PByte;
begin
  if (Data <> nil) and (DataByteLen > 0) then
  begin
    P := PByte(Data);
    for I := 0 to DataByteLen - 1 do
    begin
      AppendByte(P^);
      Inc(P);
    end;
  end;
  Result := Self;
end;

function TCnBitBuilder.AppendDWord(Value: Cardinal; Full: Boolean): TCnBitBuilder;
var
  H3, H2, H1, H0: Byte;
begin
  H3 := (Value and $FF000000) shr 24;
  H2 := (Value and $00FF0000) shr 16;
  H1 := (Value and $0000FF00) shr 8;
  H0 := Value and $000000FF;

  AppendByte(H0, Full or ((H3 or H2 or H1) <> 0)); // 有高位存在的话，低位必须 Full
  AppendByte(H1, Full or ((H3 or H2) <> 0));
  AppendByte(H2, Full or (H3 <> 0));
  AppendByte(H3, Full);
  Result := Self;
end;

function TCnBitBuilder.AppendDWordRange(Value: Cardinal; MaxRange: Integer): TCnBitBuilder;
var
  I: Integer;
begin
  Result := Self;
  if MaxRange < 0 then
    Exit;

  if MaxRange > 31 then
    MaxRange := 31;

  for I := 0 to MaxRange do
    AppendBit((Value and (1 shl I)) <> 0);
end;

function TCnBitBuilder.AppendUInt64(Value: TUInt64; Full: Boolean): TCnBitBuilder;
var
  H7, H6, H5, H4, H3, H2, H1, H0: Byte;
begin
  H7 := (Value and $FF00000000000000) shr 56;
  H6 := (Value and $00FF000000000000) shr 48;
  H5 := (Value and $0000FF0000000000) shr 40;
  H4 := (Value and $000000FF00000000) shr 32;
  H3 := (Value and $00000000FF000000) shr 24;
  H2 := (Value and $0000000000FF0000) shr 16;
  H1 := (Value and $000000000000FF00) shr 8;
  H0 := Value and $00000000000000FF;

  AppendByte(H0, Full or ((H7 or H6 or H5 or H4 or H3 or H2 or H1) <> 0)); // 有高位存在的话，低位必须 Full
  AppendByte(H1, Full or ((H7 or H6 or H5 or H4 or H3 or H2) <> 0));
  AppendByte(H2, Full or ((H7 or H6 or H5 or H4 or H3) <> 0));
  AppendByte(H3, Full or ((H7 or H6 or H5 or H4) <> 0));
  AppendByte(H4, Full or ((H7 or H6 or H5) <> 0));
  AppendByte(H5, Full or ((H7 or H6) <> 0));
  AppendByte(H6, Full or (H7 <> 0));
  AppendByte(H7, Full);
  Result := Self;
end;

function TCnBitBuilder.AppendUInt64Range(Value: TUInt64; MaxRange: Integer): TCnBitBuilder;
var
  I: Integer;
begin
  Result := Self;
  if MaxRange < 0 then
    Exit;

  if MaxRange > 63 then
    MaxRange := 63;

  for I := 0 to MaxRange do
    AppendBit((Value and (TUInt64(1) shl I)) <> 0);
end;

function TCnBitBuilder.AppendWord(Value: Word; Full: Boolean): TCnBitBuilder;
var
  H, L: Byte;
begin
  H := (Value and $FF00) shr 8;
  L := Value and $FF;

  AppendByte(L, Full or (H <> 0)); // 有高位存在的话，低 8 位必须 Full
  AppendByte(H, Full);
  Result := Self;
end;

function TCnBitBuilder.AppendWordRange(Value: Word; MaxRange: Integer): TCnBitBuilder;
var
  I: Integer;
begin
  Result := Self;
  if MaxRange < 0 then
    Exit;

  if MaxRange > 15 then
    MaxRange := 15;

  for I := 0 to MaxRange do
    AppendBit((Value and (1 shl I)) <> 0);
end;

function TCnBitBuilder.AppendByteMSBFirst(Value: Byte;
  Full: Boolean): TCnBitBuilder;
var
  K, I: Integer;
begin
  K := 7;
  if not Full then
    K := GetUInt8HighBits(Value);

  Result := Self;
  if K < 0 then
    Exit;

  for I := K downto 0 do
    AppendBit((Value and (1 shl I)) <> 0);
end;

function TCnBitBuilder.AppendByteRangeMSBFirst(Value: Byte;
  MaxRange: Integer): TCnBitBuilder;
var
  I: Integer;
begin
  Result := Self;
  if MaxRange < 0 then
    Exit;

  if MaxRange > 7 then
    MaxRange := 7;

  for I := MaxRange downto 0 do
    AppendBit((Value and (1 shl I)) <> 0);
end;

function TCnBitBuilder.AppendWordMSBFirst(Value: Word;
  Full: Boolean): TCnBitBuilder;
var
  H, L: Byte;
begin
  H := (Value and $FF00) shr 8;
  L := Value and $FF;

  AppendByteMSBFirst(H, Full);
  AppendByteMSBFirst(L, Full or (H <> 0)); // 有高位存在的话，低 8 位必须 Full
  Result := Self;
end;

function TCnBitBuilder.AppendWordRangeMSBFirst(Value: Word;
  MaxRange: Integer): TCnBitBuilder;
var
  I: Integer;
begin
  Result := Self;
  if MaxRange < 0 then
    Exit;

  if MaxRange > 15 then
    MaxRange := 15;

  for I := MaxRange downto 0 do
    AppendBit((Value and (1 shl I)) <> 0);
end;

function TCnBitBuilder.AppendDWordMSBFirst(Value: Cardinal;
  Full: Boolean): TCnBitBuilder;
var
  H3, H2, H1, H0: Byte;
begin
  H3 := (Value and $FF000000) shr 24;
  H2 := (Value and $00FF0000) shr 16;
  H1 := (Value and $0000FF00) shr 8;
  H0 := Value and $000000FF;

  AppendByteMSBFirst(H3, Full);
  AppendByteMSBFirst(H2, Full or (H3 <> 0));
  AppendByteMSBFirst(H1, Full or ((H3 or H2) <> 0));
  AppendByteMSBFirst(H0, Full or ((H3 or H2 or H1) <> 0)); // 有高位存在的话，低位必须 Full
  Result := Self;
end;

function TCnBitBuilder.AppendDWordRangeMSBFirst(Value: Cardinal;
  MaxRange: Integer): TCnBitBuilder;
var
  I: Integer;
begin
  Result := Self;
  if MaxRange < 0 then
    Exit;

  if MaxRange > 31 then
    MaxRange := 31;

  for I := MaxRange downto 0 do
    AppendBit((Value and (1 shl I)) <> 0);
end;

function TCnBitBuilder.AppendUInt64MSBFirst(Value: TUInt64; Full: Boolean): TCnBitBuilder;
var
  H7, H6, H5, H4, H3, H2, H1, H0: Byte;
begin
  H7 := (Value and $FF00000000000000) shr 56;
  H6 := (Value and $00FF000000000000) shr 48;
  H5 := (Value and $0000FF0000000000) shr 40;
  H4 := (Value and $000000FF00000000) shr 32;
  H3 := (Value and $00000000FF000000) shr 24;
  H2 := (Value and $0000000000FF0000) shr 16;
  H1 := (Value and $000000000000FF00) shr 8;
  H0 := Value and $00000000000000FF;

  AppendByteMSBFirst(H7, Full);
  AppendByteMSBFirst(H6, Full or (H7 <> 0));
  AppendByteMSBFirst(H5, Full or ((H7 or H6) <> 0));
  AppendByteMSBFirst(H4, Full or ((H7 or H6 or H5) <> 0));
  AppendByteMSBFirst(H3, Full or ((H7 or H6 or H5 or H4) <> 0));
  AppendByteMSBFirst(H2, Full or ((H7 or H6 or H5 or H4 or H3) <> 0));
  AppendByteMSBFirst(H1, Full or ((H7 or H6 or H5 or H4 or H3 or H2) <> 0));
  AppendByteMSBFirst(H0, Full or ((H7 or H6 or H5 or H4 or H3 or H2 or H1) <> 0)); // 有高位存在的话，低位必须 Full
  Result := Self;
end;

function TCnBitBuilder.AppendUInt64RangeMSBFirst(Value: TUInt64;
  MaxRange: Integer): TCnBitBuilder;
var
  I: Integer;
begin
  Result := Self;
  if MaxRange < 0 then
    Exit;

  if MaxRange > 63 then
    MaxRange := 63;

  for I := MaxRange downto 0 do
    AppendBit((Value and (TUInt64(1) shl I)) <> 0);
end;

procedure TCnBitBuilder.Clear;
begin
  FBitLength := 0;
  ByteCapacity := BIT_BUILDER_DEFAULT_CAPACITY;
  FillChar(FData[0], ByteCapacity, 0);
end;

function TCnBitBuilder.Copy(Index: Integer; Count: Integer): Cardinal;
var
  I: Integer;
begin
  if Count > SizeOf(Cardinal) * 8 then
    raise ERangeError.CreateFmt(SCnErrorBitTooLargeFmt, [Count]);

  Result := 0;
  for I := Index to Index + Count - 1 do
  begin
    if Bit[I] then
      Result := Result or (1 shl (I - Index))
    else
      Result := Result and not (1 shl (I - Index));
  end;
end;

function TCnBitBuilder.CopyMSBFirst(Index: Integer; Count: Integer): Cardinal;
var
  I: Integer;
begin
  if Count > SizeOf(Cardinal) * 8 then
    raise ERangeError.CreateFmt(SCnErrorBitTooLargeFmt, [Count]);

  Result := 0;
  for I := Index + Count - 1 downto Index do
  begin
    if Bit[I] then
      Result := Result or (1 shl (Index + Count - 1 - I))
    else
      Result := Result and not (1 shl (Index + Count - 1 - I));
  end;
end;

constructor TCnBitBuilder.Create;
begin
  inherited;
  FMaxByteCapacity := MaxInt div 2;
  ByteCapacity := BIT_BUILDER_DEFAULT_CAPACITY;
  FBitLength := 0;
end;

destructor TCnBitBuilder.Destroy;
begin
  SetLength(FData, 0);
  inherited;
end;

procedure TCnBitBuilder.DeleteBits(Index: Integer; Count: Integer);
var
  I, MoveCount, ActualCount: Integer;
  SourceBitIndex, DestBitIndex: Integer;
  SourceByteIndex, DestByteIndex: Integer;
  SourceBitOffset, DestBitOffset: Integer;
  T: Byte;
begin
  if (Index < 0) or (Index >= FBitLength) or (Count <= 0) then
    Exit;

  // 计算实际要删除的位数（不能超过剩余位数）
  if Count > FBitLength - Index then
    ActualCount := FBitLength - Index
  else
    ActualCount := Count;

  if ActualCount <= 0 then
    Exit;

  // 计算需要移动的位数
  MoveCount := FBitLength - (Index + ActualCount);

  if MoveCount > 0 then
  begin
    // 将删除位置后面的位向前移动
    for I := 0 to MoveCount - 1 do
    begin
      SourceBitIndex := Index + ActualCount + I;
      DestBitIndex := Index + I;

      // 获取源位的值
      SourceByteIndex := SourceBitIndex div 8;
      SourceBitOffset := SourceBitIndex mod 8;
      T := FData[SourceByteIndex];

      // 设置目标位的值
      DestByteIndex := DestBitIndex div 8;
      DestBitOffset := DestBitIndex mod 8;

      if (T and (1 shl SourceBitOffset)) <> 0 then // 源位为 1，设置目标位为 1
        FData[DestByteIndex] := FData[DestByteIndex] or (1 shl DestBitOffset)
      else // 源位为 0，清除目标位
        FData[DestByteIndex] := FData[DestByteIndex] and not (1 shl DestBitOffset);
    end;
  end;

  FBitLength := FBitLength - ActualCount;

  // 清除尾部可能残留的位（如果需要）
  if (FBitLength > 0) and (FBitLength mod 8 <> 0) then
  begin
    // 清除最后一个字节中超出当前位长度的位
    T := FData[GetByteLength - 1];
    for I := FBitLength mod 8 to 7 do
      T := T and not (1 shl I);

    FData[GetByteLength - 1] := T;
  end;
end;

function TCnBitBuilder.ExtractBits(Index, Count: Integer): Cardinal;
begin
  Result := Copy(Index, Count);
  DeleteBits(Index, Count);
end;

procedure TCnBitBuilder.EnsureCapacity(ABitSize: Integer);
var
  NeedBytes: Integer;
begin
  if ABitSize <= 0 then
    Exit;

  NeedBytes := (ABitSize - 1) div 8 + 1; // 通过位数算出容纳的最小字节数
  while ByteCapacity < NeedBytes do
    ExpandCapacity(NeedBytes);
end;

procedure TCnBitBuilder.ExpandCapacity(AMinCapacity: Integer);
var
  NC: Integer;
begin
  NC := ByteCapacity + ByteCapacity div 2;
  if NC <= ByteCapacity then
    NC := ByteCapacity + BIT_BUILDER_DEFAULT_CAPACITY;
  if ByteLength > NC then
    NC := ByteLength * 2;
  if AMinCapacity > NC then
    NC := AMinCapacity;
  if NC > FMaxByteCapacity then
    NC := FMaxByteCapacity;

  if NC <= ByteCapacity then
    raise ERangeError.CreateResFmt(@SCnErrorByteCapacityFmt, [AMinCapacity]);

  ByteCapacity := NC; // 增加实际的容量，同步扩大 ByteCapacity
end;

function TCnBitBuilder.GetBit(Index: Integer): Boolean;
begin
  if (Index >= 0) and (Index < FBitLength) then
    Result := (FData[Index div 8] and (1 shl (Index mod 8))) <> 0
  else
    raise ERangeError.CreateFmt(SCnErrorBitIndexFmt, [Index]);
end;

function TCnBitBuilder.GetByteCapacity: Integer;
begin
  Result := Length(FData);
end;

function TCnBitBuilder.GetByteLength: Integer;
begin
  Result := (FBitLength + 7) div 8;
end;

function TCnBitBuilder.ReadFrom(AMem: Pointer; AByteLength: Integer): Integer;
begin
  Result := 0;
  Clear;

  if (AMem = nil) or (AByteLength <= 0) then
    Exit;

  ByteLength := AByteLength;
  Move(AMem^, FData[0], AByteLength);
  Result := AByteLength;
end;

procedure TCnBitBuilder.SetBit(Index: Integer; const Value: Boolean);
begin
  if (Index >= 0) and (Index < FBitLength) then
  begin
    if Value then
      FData[Index div 8] := FData[Index div 8] or (1 shl (Index mod 8))
    else
      FData[Index div 8] := FData[Index div 8] and not (1 shl (Index mod 8));
  end
  else
    raise ERangeError.CreateFmt(SCnErrorBitIndexFmt, [Index]);
end;

procedure TCnBitBuilder.SetBitLength(const Value: Integer);
var
  OldBytes, NewBytes, RemBits: Integer;
begin
  if (Value < 0) or (Value > High(Integer) div 8 * 8) then
    raise ERangeError.CreateResFmt(@SCnErrorByteCapacityFmt, [Value]);

  EnsureCapacity(Value);
  OldBytes := (FBitLength + 7) div 8;
  NewBytes := (Value + 7) div 8;

  if Value > FBitLength then // 扩大 Bit 的话，变换成扩大 Byte 后，可能新内容未知，需要清零
  begin
    if NewBytes > OldBytes then
      FillChar(FData[OldBytes], NewBytes - OldBytes, 0);
  end
  else if Value < FBitLength then // 缩小 Bit 的话，变换成缩小 Byte 后，可能有残留 Bit，需要清零
  begin
    if OldBytes > NewBytes then
      FillChar(FData[NewBytes], OldBytes - NewBytes, 0);

    RemBits := Value mod 8;
    if RemBits > 0 then
      FData[Value div 8] := FData[Value div 8] and Byte((1 shl RemBits) - 1);
  end;
  FBitLength := Value;
end;

procedure TCnBitBuilder.SetByteCapacity(const Value: Integer);
begin
  if (Value < GetByteLength) or (Value > FMaxByteCapacity) then
    raise ERangeError.CreateResFmt(@SCnErrorByteCapacityFmt, [Value]);

  SetLength(FData, Value);
end;

procedure TCnBitBuilder.SetByteLength(const Value: Integer);
var
  OldBytes, NewBytes: Integer;
begin
  if (Value < 0) or (Value > FMaxByteCapacity) or (Value > High(Integer) div 8) then
    raise ERangeError.CreateResFmt(@SCnErrorByteCapacityFmt, [Value]);

  OldBytes := GetByteLength;
  NewBytes := Value;

  FBitLength := Value * 8;
  EnsureCapacity(FBitLength);

  // 与 SetBitLength 的语义保持一致：缩小清除多余字节，扩大部分清零，
  // 避免缩小再放大后残留内容复活
  if NewBytes > OldBytes then
    FillChar(FData[OldBytes], NewBytes - OldBytes, 0)
  else if NewBytes < OldBytes then
    FillChar(FData[NewBytes], OldBytes - NewBytes, 0);
end;

procedure TCnBitBuilder.SetBytes(Data: TBytes);
begin
  ByteLength := Length(Data);
  if FBitLength > 0 then
    Move(Data[0], FData[0], Length(Data));
end;

function TCnBitBuilder.ToBytes: TBytes;
begin
  SetLength(Result, GetByteLength);
  if Length(Result) > 0 then
    Move(FData[0], Result[0], Length(Result));
end;

function TCnBitBuilder.ToString: string;
var
  I: Integer;
begin
  SetLength(Result, FBitLength);
  if FBitLength > 0 then
  begin
    for I := 0 to FBitLength - 1 do
    begin
      if Bit[I] then
        Result[I + 1] := '1'
      else
        Result[I + 1] := '0';
    end;
  end;
end;

function TCnBitBuilder.WriteTo(AMem: Pointer): Integer;
begin
  Result := GetByteLength;
  if (AMem <> nil) and (Result > 0) then
    Move(FData[0], AMem^, Result);
end;

procedure TCnBitBuilder.AssignTo(Dest: TPersistent);
var
  B: TBytes;
begin
  if Dest is TCnBitBuilder then
  begin
    B := Self.ToBytes;
    TCnBitBuilder(Dest).SetBytes(B);
    TCnBitBuilder(Dest).BitLength := FBitLength;
  end
  else
    inherited;
end;

procedure TCnBitBuilder.SetBits(ABits: TBits);
var
  I: Integer;
begin
  if ABits = nil then
    raise ERangeError.Create(SCnErrorNilBitsObject);

  BitLength := ABits.Size;
  for I := 0 to FBitLength - 1 do
    Bit[I] := ABits[I];
end;

procedure TCnBitBuilder.ToBits(ABits: TBits);
var
  I: Integer;
begin
  if ABits = nil then
    raise ERangeError.Create(SCnErrorNilBitsObject);

  ABits.Size := FBitLength;
  for I := 0 to FBitLength - 1 do
    ABits[I] := Bit[I];
end;

end.
