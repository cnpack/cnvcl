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

unit CnZip;
{* |<PRE>
================================================================================
* 软件名称：CnPack 组件包
* 单元名称：CnPack 组件包 Zip 实现单元
* 单元作者：CnPack 开发组 Liu Xiao
* 备    注：本单元使用 Delphi 自带的 ZLib 实现压缩解压与传统密码支持。
*           Delphi/FPC、Windows/Mac 目前基本支持。
*
*           但 XE2 以上的 ZLib 才支持 WindowBits 参数，才兼容传统的 ZIP 软件。
*           内部注意压缩解压缩流创建时指定 ASkipHeader 为 True
*           才是兼容传统 ZIP 软件的关键。
*
*           C++Builder 5/6 不带 ZLib，因此暂时没法支持。
* 开发平台：PWinXP + Delphi 5
* 兼容测试：PWinXP/7 + Delphi 5 ~ XE
* 本 地 化：该单元中的字符串均符合本地化处理方式
* 修改记录：2026.10.17 V1.7
*                修复 PrepareStream 校验中央目录声明的本地头
*                偏移落在数据区内并预留完整固定头，本地头各字段与
*                文件名/额外字段读取改用 VerifyRead 校验实际字节数，
*                零长文件名不再访问首元素；截断或伪造归档抛出无效
*                本地头/读取异常，不再以垃圾字段构造解压流。
*                加密 Deflate 路径的 FPC 分支补 raw 开关（第二布尔参 True），
*                与非加密路径一致，不再产出 zlib-wrapped 违反 ZIP 规范的
*                加密归档（CM26）；CRC 计算循环判据 Longint 强转改 Int64，
*                修复 >=2GB 条目循环不执行、CRC 按 0 字节写入的问题（CM24）
*                解压时流式累计并校验 CRC32 与数据长度，不匹配时抛异常并删除
*                残留文件，修复损坏、篡改或长度不符的数据被静默写出的问题
*           2025.08.12 V1.6
*                支持 MacOS 及 FPC，文件时间统一使用 Windows 格式
*           2024.02.17 V1.5
*                新增流压缩解压缩函数，注意需 SUPPORT_ZLIB_WINDOWBITS 才兼容标准 Deflate
*           2022.03.30 V1.4
*                支持删除 Zip 包中的指定文件
*           2018.08.26 V1.3
*                存储/Deflate 模式下支持 Zip 传统的密码压缩解压缩算法
*           2018.08.22 V1.2
*                存储模式下支持 Zip 传统的密码压缩解压缩算法，但 Deflate 模式仍不支持密码
*           2018.08.07 V1.1
*                使用 ZLib 实现加压解压但 XE2 以下用 Zip 解压时仍有问题，XE2 或以上可兼容 Zip
*           2018.08.05 V1.0
*                创建单元
================================================================================
|</PRE>}

interface

{$I CnPack.inc}

{$IFNDEF SUPPORT_ZLIB_WINDOWBITS}
//  {$MESSAGE WARN 'NOT Compatible with WinZip/WinRAR etc.'}
{$ENDIF}

// {$DEFINE DEBUGZIP}

uses
  SysUtils, Classes, {$IFDEF MSWINDOWS} Windows, {$ELSE}
  {$IFDEF FPC} Unix, BaseUnix, DateUtils, {$ELSE}
  Posix.SysStat, System.DateUtils, {$ENDIF} {$ENDIF}
  Contnrs, CnCRC32, CnNative, ZLib {$IFDEF FPC}, ZStream {$ENDIF}
  {$IFNDEF DISABLE_DIRECTORY_SUPPORT}, CnFileUtils {$ENDIF}
  {$IFNDEF COMPILER6_UP}, CnWideStrings {$ENDIF};
  // D5 下需要用到 CnWideStrings 单元做 UTF8 支持

type
  ECnZipException = class(Exception);
  {* Zip 相关异常}

  TCnZipCompressionMethod = (
    zcStored, zcShrunk, zcReduce1, zcReduce2, zcReduce3, zcReduce4, zcImplode,
    zcTokenize, zcDeflate, zcDeflate64, zcPKImplode, zcReserved11, zcBZIP2,
    zcReserved13, zcLZMA, zcReserved15, zcReserved16, zcReserved17, zcTERSE,
    zcLZ77);
  {* Zip 压缩类型}

  TCnZipHeader = packed record
  {* Zip 文件头结构}
    MadeByVersion:      Word;     // Start of Central Header
    RequiredVersion:    Word;     // Start of Local Header
    Flag:               Word;
    CompressionMethod:  Word;
    ModifiedDateTime:   Cardinal;
    CRC32:              Cardinal;
    CompressedSize:     Cardinal;
    UncompressedSize:   Cardinal;
    FileNameLength:     Word;
    ExtraFieldLength:   Word;     // End of Local Header
    FileCommentLength:  Word;
    DiskNumberStart:    Word;
    InternalAttributes: Word;
    ExternalAttributes: Cardinal;
    LocalHeaderOffset:  Cardinal; // End of Central Header
    FileName:           AnsiString;
    ExtraField:         AnsiString;
    FileComment:        AnsiString;
  end;
  PCnZipHeader = ^TCnZipHeader;
  {* 指向 Zip 文件头结构的指针}

  TCnZipEndOfCentralHeader = packed record
  {* Zip Central 头结束部分结构}
    DiskNumber:          Word;
    CentralDirStartDisk: Word;
    NumEntriesThisDisk:  Word;
    CentralDirEntries:   Word;
    CentralDirSize:      Cardinal;
    CentralDirOffset:    Cardinal;
    CommentLength:       Word;
    {Comment: RawByteString}
  end;
  PCnZipEndOfCentralHeader = ^TCnZipEndOfCentralHeader;
  {* 指向 Zip Central 头结束部分结构的指针}

  TCnZipBase = class(TObject)
  {* Zip 工具类基类}
  private
    FUtf8: Boolean;
    FUtf8Forced: Boolean;  // 调用方把 Utf8 设成了 True：没有标志的条目和归档注释也按 UTF-8 解
    FFileList: TList;
    FComment: AnsiString;
    FPassword: AnsiString;
    procedure SetUtf8(const Value: Boolean);
    function GetComment: string;
    function GetFileComment(Index: Integer): string;
    function GetFileCount: Integer;
    function GetFileInfo(Index: Integer): PCnZipHeader;
    function GetFileName(Index: Integer): string;
    procedure SetComment(const Value: string);
    procedure SetFileComment(Index: Integer; const Value: string);
  protected
    FStartFileData: Int64;
    FEndFileData: Int64;
    procedure ClearFiles;
    function RawToString(Raw: AnsiString): string;
    function EntryRawToString(Index: Integer; Raw: AnsiString): string;
    function StringToRaw(Str: string): AnsiString;
    function GetHasPassword: Boolean; virtual;
    procedure SetPassword(const Value: AnsiString); virtual;

    property Password: AnsiString read FPassword write SetPassword;
    {* 该 Zip 文件的密码}
    property HasPassword: Boolean read GetHasPassword;
    {* 该 Zip 文件是否有密码}
  public
    constructor Create; virtual;
    {* 构造函数}
    destructor Destroy; override;
    {* 析构函数}

    function IndexOf(const FileName: string): Integer;
    {* 在该 Zip 文件中查找指定文件名，返回其顺序索引。
       Zip 里的文件名区分大小写：先找名字完全一致的，找不到再按不分大小写找。

       参数：
         const FileName: string           - 待查找的文件名

       返回值：Integer                    - 返回顺序索引号，找不到时返回 -1
    }

    property FileCount: Integer read GetFileCount;
    {* 该 Zip 文件包含的文件个数}
    property FileName[Index: Integer]: string read GetFileName;
    {* 该 Zip 文件包含的文件名}
    property FileInfo[Index: Integer]: PCnZipHeader read GetFileInfo;
    {* 该 Zip 文件包含的文件信息，从中央目录读出的}
    property FileComment[Index: Integer]: string read GetFileComment write SetFileComment;
    {* 该 Zip 文件包含的文件注释}
    property Comment: string read GetComment write SetComment;
    {* 该 Zip 文件包含的注释}
    property Utf8: Boolean read FUtf8 write SetUtf8;
    {* 该 Zip 文件是否支持 Utf8。打开归档后，条目的名字和注释各按各的标志解码；
       设成 True 则没有标志的条目和归档注释也按 UTF-8 解}
  end;

  TCnZipAbstractCompressionHandler = class(TObject)
  {* 压缩类型的实现基类}
  private

  public
    class function CanHandleCompressionMethod(AMethod: TCnZipCompressionMethod): Boolean; virtual; abstract;
    class function CreateCompressionStream(AMethod: TCnZipCompressionMethod;
      OutStream: TStream; const Item: PCnZipHeader; Zip: TCnZipBase): TStream; virtual; abstract;
    class function CreateDecompressionStream(AMethod: TCnZipCompressionMethod;
      InStream: TStream; const Item: PCnZipHeader; Zip: TCnZipBase): TStream; virtual; abstract;
  end;

  TCnZipCompressionHandlerClass = class of TCnZipAbstractCompressionHandler;
  {* 压缩类型的实现类型}

  TCnZipReader = class(TCnZipBase)
  {* 用来打开 Zip 文件可解压的工具类}
  private
    FInStream: TStream;
    FEndOfCentralOffset: Int64;   // EOCD 记录在流里的位置
    procedure ReadCentralHeader;
    function PrepareStream(Index: Integer; LocalHeader: PCnZipHeader): TStream;
    procedure ReadEntryToStream(CompressionStream: TStream; Index: Integer;
      OutStream: TStream; const AName: string);
  protected
    function GetHasPassword: Boolean; override;
    function SearchEndOfCentralHeader(Stream: TStream;
      Header: PCnZipEndOfCentralHeader): Boolean;

    procedure SetPassword(const Value: AnsiString); override;
  public
    constructor Create; override;
    destructor Destroy; override;

    procedure OpenZipFile(const ZipFileName: string);
    {* 打开一个 Zip 文件。

       参数：
         const ZipFileName: string        - 待打开的 Zip 文件名

       返回值：（无）
    }

    procedure OpenZipStream(AStream: TStream);
    {* 打开一个放在流里的 Zip 归档，比如从内存、资源里读出来的。归档关闭之前流不能释放，关闭时由 Reader 释放。

       参数：
         AStream: TStream                   - 存放 Zip 归档的流，从当前位置读起

       返回值：（无）
    }

    procedure ExtractAllTo(const Path: string);
    {* 将打开的 Zip 文件全部解压至指定目录。

       参数：
         const Path: string               - 解压目标目录

       返回值：（无）
    }

    procedure ExtractTo(Index: Integer; const Path: string; CreateSubdirs: Boolean = True);
    {* 解压指定序号的单个文件至指定目录

       参数：
         Index: Integer                   - 待解压的文件序号
         const Path: string               - 解压目标目录
         CreateSubdirs: Boolean           - 是否创建子目录

       返回值：（无）
    }

    procedure ExtractByFileName(const FileName: string; const Path: string; CreateSubdirs: Boolean = True);
    {* 解压指定文件至指定目录。

       参数：
         const FileName: string           - 待解压的文件名
         const Path: string               - 解压目标目录
         CreateSubdirs: Boolean           - 是否创建子目录

       返回值：（无）
    }

    procedure ExtractToStream(Index: Integer; OutStream: TStream);
    {* 把指定序号的条目解压到一个流里，不经过文件；内容和 CRC32 的校验与解压到文件相同。

       参数：
         Index: Integer                   - 待解压的文件序号
         OutStream: TStream               - 接收解压内容的流，从当前位置写起

       返回值：（无）
    }

    procedure Close;
    {* 关闭该 Zip 文件}

    property Password;
    {* 解压该 Zip 文件所需的密码}

    property HasPassword;
    {* 该 Zip 文件头里的标志是否需要密码才能解压}
  end;

  TCnZipWriter = class(TCnZipBase)
  {* 用来生成 Zip 文件的工具类}
  private
    FOutStream: TStream;
    FRemovePath: Boolean;
{$IFNDEF DISABLE_DIRECTORY_SUPPORT}
    FDirFiles: TStrings;
    procedure FindFileCallback(const FileName: string; const Info: TSearchRec;
      var Abort: Boolean);
{$ENDIF}
    procedure PackFileData;
  protected
    procedure AddStream(Data: TStream; LocalHeader: PCnZipHeader); overload;
  public
    destructor Destroy; override;

    procedure CreateZipFile(const ZipFileName: string);
    {* 创建一个空白的 Zip 文件。

       参数：
         const ZipFileName: string        - Zip 文件名

       返回值：（无）
    }

    procedure CreateZipStream(AStream: TStream);
    {* 在一个流里生成 Zip 归档，比如生成到内存里；之后的 AddStream、Save 都写在这个流上，流由 Writer 释放。

       参数：
         AStream: TStream                 - 接收 Zip 归档的流，从当前位置写起

       返回值：（无）
    }

    procedure AddStream(Data: TStream; const ArchiveFileName: string;
      Compression: TCnZipCompressionMethod = zcDeflate); overload;
    {* 把一段流里的内容当成一个条目加进 Zip，内容可以来自内存、资源、数据字段，不经过文件。
       条目的修改时间取当前时间。流由调用方释放，加进去的是流里从当前位置到末尾的内容。

       参数：
         Data: TStream                     - 内容所在的流
         const ArchiveFileName: string     - 要写入 Zip 的内部文件名，不能为空，目录用 / 分隔
         Compression: TCnZipCompressionMethod - 压缩方式

       返回值：（无）
    }

    procedure AddFile(const FileName: string; const ArchiveFileName: string = '';
      Compression: TCnZipCompressionMethod = zcDeflate);
    {* 向 Zip 文件中添加指定内容，FileName 为具体文件，ArchiveFileName 为要写入 Zip 内部的文件名。
       ArchiveFileName 为空时存入的就是传入的路径，Windows 上连盘符和反斜杠一起；
       不想带路径可以把 RemovePath 设为 True。

       参数：
         const FileName: string                           - 待添加的外部文件
         const ArchiveFileName: string                    - 待写入 Zip 的内部文件名，默认空表示和 FileName 一致
         Compression: TCnZipCompressionMethod             - 压缩方式

       返回值：（无）
    }

    function RemoveFile(const FileName: string): Boolean;
    {* 从 Zip 文件内删除一个文件，返回删除是否成功。
       文件名参数需根据 RemovePath 的值以对应是否包含路径。
       这里只把它从条目列表里去掉，Save 的时候才把它在文件里占的位置挪掉。

       参数：
         const FileName: string           - 待删除的文件名

       返回值：Boolean                    - 返回删除是否成功
    }

    function RemoveFileByIndex(FileIndex: Integer): Boolean;
    {* 从 Zip 文件内删除一个指定序号的文件，返回删除是否成功。
       这里只把它从条目列表里去掉，Save 的时候才把它在文件里占的位置挪掉。

       参数：
         FileIndex: Integer               - 待删除的文件序号，从 0 开始

       返回值：Boolean                    - 返回删除是否成功。
    }

{$IFNDEF DISABLE_DIRECTORY_SUPPORT}
    procedure AddDirectory(const DirName: string; Compression: TCnZipCompressionMethod = zcDeflate);
    {* 向 Zip 文件中添加指定目录下的所有文件。

       参数：
         const DirName: string                            - 待添加的目录名
         Compression: TCnZipCompressionMethod             - 压缩方式

       返回值：（无）
    }
{$ENDIF}

    procedure Save;
    {* 将压缩内容保存至 Zip 文件}
    procedure Close;
    {* 关闭压缩文件}

    property RemovePath: Boolean read FRemovePath write FRemovePath;
    {* 是否去除每个文件的路径信息只留文件名信息，只在 AddFile 中 ArchiveFileName
      为空的情况下有效}

    property Password;
    {* 设置该 Zip 文件的压缩密码，保存后才生效}
    property HasPassword;
    {* 是否设置了密码，等于判断 Password 属性是否不为空}
  end;

procedure RegisterCompressionHandlerClass(AClass: TCnZipCompressionHandlerClass);
{* 供外界提供对新的压缩方式的支持。

   参数：
     AClass: TCnZipCompressionHandlerClass                - 新压缩方式

   返回值：（无）
}

function CnZipFileIsValid(const FileName: string): Boolean;
{* 判断 Zip 文件是否合法。

   参数：
     const FileName: string               - 待判断的 Zip 文件名

   返回值：Boolean                        - 返回是否合法
}

{$IFNDEF DISABLE_DIRECTORY_SUPPORT}

function CnZipDirectory(const DirName: string; const FileName: string;
  Compression: TCnZipCompressionMethod = zcDeflate; const Password: string = ''): Boolean;
{* 将指定目录压缩为一个 Zip 文件。

   参数：
     const DirName: string                                - 待压缩的目录名
     const FileName: string                               - 压缩的目标文件名
     Compression: TCnZipCompressionMethod                 - 压缩方式
     const Password: string                               - Zip 文件密码

   返回值：Boolean                                        - 返回压缩是否成功，出错时返回 False，不抛异常
}

{$ENDIF}

function CnZipExtractTo(const FileName: string; const DirName: string;
  const Password: string = ''): Boolean;
{* 将指定 Zip 文件解压缩到指定目录。

   参数：
     const FileName: string               - 待解压的 Zip 文件名
     const DirName: string                - 解压目标目录名
     const Password: string               - Zip 文件密码

   返回值：Boolean                        - 返回解压是否成功，出错时返回 False，不抛异常
}

procedure CnZipCompressStream(InStream, OutZipStream: TStream;
  CompressionLevel: TCompressionLevel = clDefault);
{* 将 InStream 中的内容压缩并输出至 OutZipStream。
   注意，如果 Delphi 版本过低导致 CnPack.inc 中未定义 SUPPORT_ZLIB_WINDOWBITS
   压缩出的内容可能和标准 Deflate 不兼容。

   参数：
     InStream: TStream                    - 输入内容流
     OutZipStream: TStream                - 输出压缩流
     CompressionLevel: TCompressionLevel  - 压缩等级

   返回值：（无）
}

procedure CnZipUncompressStream(InZipStream, OutStream: TStream);
{* 将 InZipStream 中的压缩的内容解压缩并输出至 OutStream。
   注意，如果 Delphi 版本过低导致 CnPack.inc 中未定义 SUPPORT_ZLIB_WINDOWBITS
   则可能和标准 Deflate 不兼容，解压内容可能失败。
   另外，解压缩时会从 InZipStream 的 Position 读起，宜按需设为 0。

   参数：
     InZipStream: TStream                 - 输入压缩流
     OutStream: TStream                   - 输出内容流

   返回值：（无）
}

implementation

uses
  CnRandom {$IFDEF DEBUGZIP}, CnDebug {$ENDIF};

const
  CN_SIGNATURE_ZIPENDOFHEADER: Cardinal = $06054B50;
  CN_SIGNATURE_CENTRALHEADER:  Cardinal = $02014B50;
  CN_SIGNATURE_LOCALHEADER:    Cardinal = $04034B50;
  CN_SIGNATURE_ZIP64LOCATOR:   Cardinal = $07064B50;

  CN_KEY0_INIT: Cardinal = 305419896;
  CN_KEY1_INIT: Cardinal = 591751049;
  CN_KEY2_INIT: Cardinal = 878082192;
  CN_KEY_UPDATE: Cardinal = 134775813;

  CN_LOCAL_HEADERSIZE = 26;
  CN_CENTRAL_HEADERSIZE = 42;
  CN_UTF8_MASK = $0800;  // 1 shl 11
  CN_DATA_DESCRIPTOR_MASK = 8;  // 1 shl 3，数据后面跟着数据描述符
  CN_ZIP_CRYPT_HEAD_SIZE = 12;
  CN_ZIP_MAX_SIZE = $100000000;  // 4GB：条目的大小和偏移都是 32 位字段，到了这个数就装不下
  CN_ZIP_CRYPT_BUFSIZE = $F000;  // 加密写出时每块的字节数
  CN_ZIP64_LOCATOR_SIZE = 20;    // ZIP64 结束记录的定位器：签名 4 + 磁盘 4 + 偏移 8 + 磁盘总数 4
  CN_ZIP_COPY_BUFSIZE = $100000; // Save 时挪动条目数据，每块的字节数

resourcestring
  SCnZipErrorRead = 'Error Reading Zip File';
  SCnZipErrorWrite = 'Error Writing Zip File';
  SCnZipInvalidLocalHeader   = 'Invalid Zip Local Header';
  SCnZipInvalidCentralHeader = 'Invalid Zip Central Header';
  SCnFileNotFound = 'Error Finding File';
  SCnZipNotSupportFmt = 'Zip Compression Method NOT Support %d';
  SCnZipInvalidPassword = 'Invalid Password';
  SCnZipNotImplemented = 'Feature NOT Implemented';
  SCnZipUtf8NotSupport = 'UTF8 NOT Support';
  SCnZipInvalidFileName = 'Invalid File Name in Zip Archive';
  SCnZipCRCMismatch = 'CRC32 Check Failed: %s';
  SCnZipEntryTooLarge = 'Zip Entry Size Must Be Less Than 4 GB: %s';
  SCnZipArchiveTooLarge = 'Zip Archive Data Must Be Less Than 4 GB';
  SCnZipTooManyFiles = 'Too Many Files in Zip Archive (Max 65535)';
  SCnZipNameTooLong = 'File Name or Extra Field Too Long in Zip Archive (Max 65535 Bytes)';
  SCnZipZip64NotSupport = 'Zip64 Archive NOT Supported';
  SCnZipFileEmpty = 'Zip File Is Empty';

var
  FZipCompressionHandlers: TClassList = nil;

type
  TCnZipDefaultCompressionHandler = class(TCnZipAbstractCompressionHandler)
  {* 默认实现了 Stored 与 Deflate 模式并支持传统加解密的处理类}
  private

  public
    class function CanHandleCompressionMethod(AMethod: TCnZipCompressionMethod): Boolean; override;
    {* 是否支持特定的压缩方法}
    class function CreateCompressionStream(AMethod: TCnZipCompressionMethod;
      OutStream: TStream; const Item: PCnZipHeader; Zip: TCnZipBase): TStream; override;
    {* 创建针对特定输入流的压缩流。压缩流的概念是，压缩流有个输出流，当朝压缩流写入数据时，
      将自动把压缩后的数据写入输出流。所以压缩流要实现 Write 方法写明文，内部压缩加密后写输出流}
    class function CreateDecompressionStream(AMethod: TCnZipCompressionMethod;
      InStream: TStream; const Item: PCnZipHeader; Zip: TCnZipBase): TStream; override;
    {* 创建针对特定输入流的解压缩流。解压缩流的概念是，解压缩流有个输入流，当从解压缩流读数据时，
      将自动把解压缩后的数据提供出来到 Buffer。所以解压缩流要实现 Read 方法返回明文，内部从输入流读并解压缩解密之类的}
  end;

  TCnStoredStream = class(TStream)
  {* 存储方式的压缩流与解压缩流}
  private
    FStream: TStream;
  protected
{$IFDEF COMPILER7_UP}
    function GetSize: Int64; override;
{$ENDIF}
  public
    constructor Create(Stream: TStream);

    function Read(var Buffer; Count: Longint): Longint; override;
    function Write(const Buffer; Count: Longint): Longint; override;
    function Seek(Offset: Longint; Origin: Word): Longint; override;
  end;

  TCnZipCryptKeys = class(TObject)
  {* 用来给 Zip 内容流加密解密的工具类}
  private
    FKey0, FKey1, FKey2: Cardinal;
  protected
    function CalcDecryptByte: Byte;
  public
    procedure InitKeys(const Password: AnsiString);
    procedure UpdateKeys(C: Byte);

    procedure DecryptByte(var Value: Byte);
    procedure EncryptByte(var Value: Byte);
  end;

  TCnEncryptStoredStream = class(TStream)
  {* 存储也就是非压缩的加密流的实现，Write 时加密}
  private
    FKeys: TCnZipCryptKeys;
    FPassword: AnsiString;
    FOutStream: TStream;
    FZipHeader: PCnZipHeader;
  protected

  public
    constructor Create(OutStream: TStream; const APassword: AnsiString; const AZipHeader: PCnZipHeader);
    destructor Destroy; override;

    function Read(var Buffer; Count: Longint): Longint; override;    // 可无需实现
    function Seek(Offset: Longint; Origin: Word): Longint; override; // 可无需实现
    function Write(const Buffer; Count: Longint): Longint; override;
  end;

  TCnDecryptStoredStream = class(TStream)
  {* 存储也就是非压缩的解密流的实现，Read 时解密}
  private
    FZip: TStream;
    FKeys: TCnZipCryptKeys;
    FPassword: AnsiString;
    FStream: TStream;
    FZipHeader: PCnZipHeader;
  protected

  public
    constructor Create(AStream: TStream; const APassword: AnsiString;
      const AZipHeader: PCnZipHeader);
    destructor Destroy; override;

    function Read(var Buffer; Count: Longint): Longint; override;
    function Seek(Offset: Longint; Origin: Word): Longint; override; // 可无需实现
    function Write(const Buffer; Count: Longint): Longint; override; // 可无需实现
  end;

  TCnEncryptZipCompressStream = class(TStream)
  {* Deflate 压缩并且标准 Zip 加密的压缩流实现，使用内存流压缩，超大文件可能会 OOM
    实现顺序：在外界写入时先压缩至 FZipped，析构时再将 FZipped 就地加密、按块写出}
  private
    FZip: TStream;
    FZipped: TMemoryStream; // 存储压缩后但未加密的临时内容
    FKeys: TCnZipCryptKeys;
    FPassword: AnsiString;
    FOutStream: TStream;
    FZipHeader: PCnZipHeader;
  public
    constructor Create(OutStream: TStream; const APassword: AnsiString;
      const AZipHeader: PCnZipHeader);
    destructor Destroy; override;

    function Read(var Buffer; Count: Longint): Longint; override;    // 可无需实现
    function Seek(Offset: Longint; Origin: Word): Longint; override; // 可无需实现
    function Write(const Buffer; Count: Longint): Longint; override;
  end;

  TCnDecryptZipCompressStream = class(TStream)
  {* Deflate 压缩并且标准 Zip 加密的解压缩流实现，使用内存流解压缩，超大文件可能会 OOM
    实现顺序：在创建时先解密内容至 FDecrypted，外界读取时再将 FDecrypted 解压缩供读出}
  private
    FUnzip: TStream;
    FDecrypted: TMemoryStream; // 存储预先逐字节解密出来的压缩内容
    FKeys: TCnZipCryptKeys;
    FPassword: AnsiString;
    FInStream: TStream;
    FZipHeader: PCnZipHeader;
  public
    constructor Create(InStream: TStream; const APassword: AnsiString;
      const AZipHeader: PCnZipHeader);
    destructor Destroy; override;

    function Read(var Buffer; Count: Longint): Longint; override;
    function Seek(Offset: Longint; Origin: Word): Longint; override; // 可无需实现
    function Write(const Buffer; Count: Longint): Longint; override; // 可无需实现
  end;

procedure RegisterCompressionHandlerClass(AClass: TCnZipCompressionHandlerClass);
begin
  if FZipCompressionHandlers.IndexOf(AClass) < 0 then
    FZipCompressionHandlers.Add(AClass);
end;

// 是否支持指定的压缩方式
function SupportCompressionMethod(AMethod: TCnZipCompressionMethod): Boolean;
var
  I: Integer;
  AComp: TCnZipCompressionHandlerClass;
begin
  Result := False;
  for I := 0 to FZipCompressionHandlers.Count - 1 do
  begin
    AComp := TCnZipCompressionHandlerClass(FZipCompressionHandlers[I]);
    if AComp <> nil then
    begin
      if AComp.CanHandleCompressionMethod(AMethod) then
      begin
        Result := True;
        Exit;
      end;
    end;
  end;
end;

function CreateCompressStreamFromHandler(AMethod: TCnZipCompressionMethod;
  OutStream: TStream; const Item: PCnZipHeader; Zip: TCnZipBase): TStream;
var
  I: Integer;
  AComp: TCnZipCompressionHandlerClass;
begin
  Result := nil;
  for I := 0 to FZipCompressionHandlers.Count - 1 do
  begin
    AComp := TCnZipCompressionHandlerClass(FZipCompressionHandlers[I]);
    if AComp <> nil then
    begin
      if AComp.CanHandleCompressionMethod(AMethod) then
      begin
        Result := AComp.CreateCompressionStream(AMethod, OutStream, Item, Zip);
        Exit;
      end;
    end;
  end;
end;

function CreateDecompressStreamFromHandler(AMethod: TCnZipCompressionMethod;
  InStream: TStream; const Item: PCnZipHeader; Zip: TCnZipBase): TStream;
var
  I: Integer;
  AComp: TCnZipCompressionHandlerClass;
begin
  Result := nil;
  for I := 0 to FZipCompressionHandlers.Count - 1 do
  begin
    AComp := TCnZipCompressionHandlerClass(FZipCompressionHandlers[I]);
    if AComp <> nil then
    begin
      if AComp.CanHandleCompressionMethod(AMethod) then
      begin
        Result := AComp.CreateDecompressionStream(AMethod, InStream, Item, Zip);
        Exit;
      end;
    end;
  end;
end;

function ZipUtf8ToString(const Text: AnsiString): string;
begin
{$IFDEF UNICODE}
  Result := UTF8ToUnicodeString(PAnsiChar(Text));
{$ELSE}
  {$IFDEF COMPILER6_UP}
  Result := Utf8ToAnsi(Text);
  {$ELSE}
  // raise ECnZipException.CreateRes(@SZipUtf8NotSupport);
  Result := AnsiString(CnUtf8DecodeToWideString(Text));
  {$ENDIF}
{$ENDIF}
end;

function ZipRawToString(Raw: AnsiString; IsUtf8: Boolean): string;
begin
  if IsUtf8 then
  begin
  {$IFDEF FPC}
    // FPC/Lazarus 下 string 默认即为 UTF-8 编码的 AnsiString,
    // Raw 中的字节已是 UTF-8,直接类型转换即可,避免 Utf8ToAnsi 二次编码导致乱码
    Result := string(Raw);
  {$ELSE}
    Result := ZipUtf8ToString(Raw);
  {$ENDIF}
  end
  else
    Result := string(Raw);
end;

function ZipStringToUtf8(const Text: string): AnsiString;
begin
{$IFDEF UNICODE}
  Result := Utf8Encode(Text);
{$ELSE}
  {$IFDEF COMPILER6_UP}
  Result := AnsiToUtf8(Text);
  {$ELSE}
  // raise ECnZipException.CreateRes(@SZipUtf8NotSupport);
  Result := CnUtf8EncodeWideString(WideString(Text));
  {$ENDIF}
{$ENDIF}
end;

function CnZipFileIsValid(const FileName: string): Boolean;
var
  Z: TCnZipReader;
  Stream: TStream;
  Header: TCnZipEndOfCentralHeader;
begin
  Result := False;
  try
    Stream := nil;
    Z := nil;
    try
      Z := TCnZipReader.Create;
      Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
      // 0 字节的文件 OpenZipFile 也当空归档接受，所以先要求找得到 EOCD 记录。
      // 只找到签名还不算数，再把中央目录整个读一遍：签名坏了、条目被截断、ZIP64 的都会报错
      Result := Z.SearchEndOfCentralHeader(Stream, @Header);
      if Result then
      begin
        FreeAndNil(Stream);
        Z.OpenZipFile(FileName);
      end;
    finally
      Stream.Free;
      Z.Free;
    end;
  except
    // 文件打不开、不是 Zip、中央目录读不出来，都算不合法
    Result := False;
  end;
end;

{$IFNDEF DISABLE_DIRECTORY_SUPPORT}

function CnZipDirectory(const DirName: string; const FileName: string;
  Compression: TCnZipCompressionMethod; const Password: string): Boolean;
var
  Zip: TCnZipWriter;
begin
  Result := False;
  if not DirectoryExists(DirName) then
    Exit;

  Zip := TCnZipWriter.Create;
  try
    try
      Zip.Utf8 := True;
      Zip.Password := Password;
      Zip.CreateZipFile(FileName);
      Zip.AddDirectory(DirName, Compression);
      Zip.Save;
      Result := True;
    except
      // 声明的返回值就是成不成功：目标文件建不了、里面的文件读不了，这些出错也用 False 表示，不抛给调用方。
      // 要知道具体是哪种错，直接用 TCnZipWriter
      Result := False;
    end;
  finally
    Zip.Free;
  end;
end;

{$ENDIF}

function CnZipExtractTo(const FileName: string; const DirName: string;
  const Password: string): Boolean;
var
  Zip: TCnZipReader;
begin
  Result := False;
  if not FileExists(FileName) then
    Exit;

  Zip := TCnZipReader.Create;
  try
    try
      Zip.Password := Password;
      Zip.OpenZipFile(FileName);
      Zip.ExtractAllTo(DirName);
      Result := True;
    except
      // 同上：归档损坏、文件写不了这些出错都返回 False。要知道具体是哪种错，直接用 TCnZipReader
      Result := False;
    end;
  finally
    Zip.Free;
  end;
end;

procedure SetExtractedFileTime(const AFileName: string; ADateTime: Cardinal);
var
  Year, Month, Day, Hour, Min, Sec: Word;
  FileTime: TDateTime;
  FileDate: Integer;
{$IFDEF MSWINDOWS}
  Handle: Integer;
{$ENDIF}
begin
  // ADateTime 是 ZIP 里的 DOS 日期时间：低 16 位是时间，高 16 位是日期
  Sec := (ADateTime and 31) * 2;
  Min := (ADateTime shr 5) and 63;
  Hour := (ADateTime shr 11) and 31;
  Day := (ADateTime shr 16) and 31;
  Month := (ADateTime shr 21) and 15;
  Year := (ADateTime shr 25) + 1980;
  // 归档里没记时间（全是 0）或者记得不对的，保持解出来的当前时间
  if (Month = 0) or (Month > 12) or (Day = 0) or (Day > 31) or (Hour > 23) or (Min > 59) or (Sec > 59) then
    Exit;
  try
    FileTime := EncodeDate(Year, Month, Day) + EncodeTime(Hour, Min, Sec, 0);
    // Windows 上文件时间本来就是这个格式，绕一下 TDateTime 是为了各个平台用同一种算法
    FileDate := DateTimeToFileDate(FileTime);
    // 换算回去对不上的，是这个时间超出了平台能表示的范围（比如 2038 年以后），不改了
    if Abs(FileDateToDateTime(FileDate) - FileTime) > 1 / 86400 then
      Exit;
{$IFDEF MSWINDOWS}
    Handle := FileOpen(AFileName, fmOpenWrite or fmShareDenyWrite);
    if Handle <> -1 then
    begin
      FileSetDate(Handle, FileDate);
      FileClose(Handle);
    end;
{$ELSE}
    // 这里的按句柄设时间在 macOS 上不起作用，按文件名设
    FileSetDate(AFileName, FileDate);
{$ENDIF}
  except
    // 改不了时间不影响解出来的内容
  end;
end;

procedure VerifyRead(Stream: TStream; var Buffer; Count: Integer);
begin
  if Stream.Read(Buffer, Count) <> Count then
    raise ECnZipException.CreateRes(@SCnZipErrorRead);
end;

procedure VerifyWrite(Stream: TStream; var Buffer; Count: Integer);
begin
  if Stream.Write(Buffer, Count) <> Count then
    raise ECnZipException.CreateRes(@SCnZipErrorWrite);
end;

procedure CnZipCompressStream(InStream, OutZipStream: TStream;
  CompressionLevel: TCompressionLevel);
var
  Zip: TCompressionStream;
begin
  // 不能 Read 只能 Write，Write 时自动压缩并向创建时指定的关联流里写
  Zip := TCompressionStream.Create(CompressionLevel, OutZipStream);
  try
    Zip.CopyFrom(InStream, 0);
  finally
    Zip.Free;
  end;
end;

procedure CnZipUncompressStream(InZipStream, OutStream: TStream);
var
{$IFDEF ZLIB_STREAM_NOSIZE}
  InpBuf, OutBuf: Pointer;
  OutBytes, Cnt: Integer;
{$ELSE}
  UnZip: TDecompressionStream;
{$ENDIF}
begin
{$IFDEF ZLIB_STREAM_NOSIZE}
  InpBuf := nil;
  OutBuf := nil;

  // 低版本 TDecompressionStream 类不支持内部的 Seek 到 soEnd 操作，无法获取解压后的 Size
  // 只能全部读入内存后调 ZLIB 的 DecompressBuf 解压
  Cnt := InZipStream.Size - InZipStream.Position;
  if Cnt > 0 then
  begin
    try
{$IFDEF COMPILER5}
      CnGetMem(InpBuf, Cnt);
{$ELSE}
      GetMem(InpBuf, Cnt);
{$ENDIF}
      InZipStream.Read(InpBuf^, Cnt);
      DecompressBuf(InpBuf, Cnt, 0, OutBuf, OutBytes);
      OutStream.Write(OutBuf^, OutBytes);
    finally
      if InpBuf <> nil then
{$IFDEF COMPILER5}
        CnFreeMem(InpBuf);
{$ELSE}
        FreeMem(InpBuf);
{$ENDIF}
      if OutBuf <> nil then
        FreeMem(OutBuf);
    end;
  end;
{$ELSE}
  // 不能 Write 只能 Read，Read 时读出的是关联流里解压缩了的内容
  UnZip := TDecompressionStream.Create(InZipStream);
  try
    OutStream.CopyFrom(UnZip, 0);
    // 注意这里会用到 UnZip.Size，高版本 TDecompressionStream 类才可用
  finally
    UnZip.Free;
  end;
{$ENDIF}
  OutStream.Position := 0;
end;

{ TCnZipBase }

procedure TCnZipBase.ClearFiles;
var
  I: Integer;
  H: PCnZipHeader;
begin
  for I := FFileList.Count - 1 downto 0 do
  begin
    // 要按 TCnZipHeader 来 Dispose：TList 的元素是无类型指针，直接 Dispose 只释放记录本身，
    // 不析构里面的 FileName、ExtraField、FileComment，每打开关闭一次都泄漏这些字符串
    H := PCnZipHeader(FFileList[I]);
    Dispose(H);
  end;
  FFileList.Clear;
end;

constructor TCnZipBase.Create;
begin
  inherited;
  FFileList := TList.Create;
  FUtf8 := False;
end;

destructor TCnZipBase.Destroy;
begin
  ClearFiles;
  FFileList.Free;
  inherited;
end;

function TCnZipBase.GetComment: string;
begin
  Result := RawToString(FComment);
end;

function TCnZipBase.GetFileComment(Index: Integer): string;
begin
  Result := EntryRawToString(Index, FileInfo[Index]^.FileComment);
end;

function TCnZipBase.GetFileCount: Integer;
begin
  Result := FFileList.Count;
end;

function TCnZipBase.GetFileInfo(Index: Integer): PCnZipHeader;
begin
  Result := PCnZipHeader(FFileList[Index]);
end;

function TCnZipBase.GetFileName(Index: Integer): string;
begin
  Result := EntryRawToString(Index, FileInfo[Index]^.FileName);
end;

function TCnZipBase.GetHasPassword: Boolean;
begin
  Result := FPassword <> '';
end;

function TCnZipBase.IndexOf(const FileName: string): Integer;
var
  I: Integer;
begin
  // Zip 里的文件名是区分大小写的。先找名字完全一致的：归档里同时有 A.txt 和 a.txt 时，
  // 不分大小写比较会命中排在前面的那个，解出来、删掉的就都不是要找的文件
  Result := -1;
  for I := 0 to FFileList.Count - 1 do
  begin
    if EntryRawToString(I, FileInfo[I].FileName) = FileName then
    begin
      Result := I;
      Exit;
    end;
  end;

  // 没有完全一致的，再退回不分大小写的比较，原先不分大小写也能找到的用法保持可用
  for I := 0 to FFileList.Count - 1 do
  begin
    if SameText(EntryRawToString(I, FileInfo[I].FileName), FileName) then
    begin
      Result := I;
      Exit;
    end;
  end;
end;

function TCnZipBase.RawToString(Raw: AnsiString): string;
begin
  // 归档注释没有自己的编码标志：打开归档之后 Utf8 属性反映的是归档里有没有带标志的条目，
  // 调用方设成 True 的也算
  Result := ZipRawToString(Raw, FUtf8 or FUtf8Forced);
end;

function TCnZipBase.EntryRawToString(Index: Integer; Raw: AnsiString): string;
begin
  // 编码标志在每一项自己的 Flag 里，各按各的解：整个归档按最后一项的标志来解的话，
  // 标志不一样的那些条目名字就是乱码。调用方强制过 UTF-8 的，没有标志的也按 UTF-8 解
  Result := ZipRawToString(Raw, ((FileInfo[Index]^.Flag and CN_UTF8_MASK) <> 0) or FUtf8Forced);
end;

procedure TCnZipBase.SetComment(const Value: string);
begin
  FComment := StringToRaw(Value);
end;

procedure TCnZipBase.SetFileComment(Index: Integer; const Value: string);
var
  Comment: AnsiString;
begin
  // FileCommentLength 是写中央目录时使用的字节长度，必须与 FileComment 同步：
  // 否则新注释会以 0 长度写出，或按旧长度越界截取；超长注释与 Save 的归档注释一致，截断到 $FFFF
  Comment := StringToRaw(Value);
  if Length(Comment) > $FFFF then
    SetLength(Comment, $FFFF);
  FileInfo[Index]^.FileComment := Comment;
  FileInfo[Index]^.FileCommentLength := Length(Comment);
end;

procedure TCnZipBase.SetPassword(const Value: AnsiString);
begin
  FPassword := Value;
end;

procedure TCnZipBase.SetUtf8(const Value: Boolean);
begin
  FUtf8 := Value;
  FUtf8Forced := Value;
end;

function TCnZipBase.StringToRaw(Str: string): AnsiString;
begin
  if FUtf8 then
  begin
  {$IFDEF FPC}
    // FPC/Lazarus 下 string 默认即为 UTF-8 编码的 AnsiString,
    // 字节本身已是 UTF-8,直接类型转换即可,避免 AnsiToUtf8 二次编码导致乱码
    Result := AnsiString(Str);
  {$ELSE}
    Result := ZipStringToUtf8(Str);
  {$ENDIF}
  end
  else
    Result := AnsiString(Str);
end;

{ TCnZipReader }

procedure TCnZipReader.Close;
begin
  ClearFiles;
  FreeAndNil(FInStream);
  // 注释和编码标志是跟着归档走的：关掉归档、或者打开失败之后，不能还留着上一个归档的
  FComment := '';
  if not FUtf8Forced then
    FUtf8 := False;
end;

function TCnZipReader.PrepareStream(Index: Integer;
  LocalHeader: PCnZipHeader): TStream;
var
  Sig: Cardinal;
  LocalPos: Int64;
begin
  if (Index < 0) or (Index >= FileCount) then
    raise ECnZipException.CreateRes(@SCnFileNotFound);

  LocalHeader^.MadeByVersion := 0;
  SetLength(LocalHeader^.FileComment, 0);
  LocalHeader^.FileCommentLength  := 0;
  LocalHeader^.DiskNumberStart    := 0;
  LocalHeader^.InternalAttributes := 0;
  LocalHeader^.ExternalAttributes := 0;
  LocalHeader^.LocalHeaderOffset  := 0;

  // 校验中央目录声明的本地头偏移：必须落在数据区内并留得下完整
  // 固定头（4 字节签名 + 26 字节字段），防止伪造偏移指向中央目录
  // 或文件尾之外后，以垃圾字段继续构造解压流
  LocalPos := Int64(FileInfo[Index].LocalHeaderOffset) + FStartFileData;
  if LocalPos + 4 + CN_LOCAL_HEADERSIZE > FEndFileData then
    raise ECnZipException.CreateRes(@SCnZipInvalidLocalHeader);
  FInStream.Position := LocalPos;
  VerifyRead(FInStream, Sig, Sizeof(Sig));
  if Sig <> CN_SIGNATURE_LOCALHEADER then
    raise ECnZipException.CreateRes(@SCnZipInvalidLocalHeader);

  VerifyRead(FInStream, LocalHeader^.RequiredVersion,    Sizeof(Word));
  VerifyRead(FInStream, LocalHeader^.Flag,               Sizeof(Word));
  VerifyRead(FInStream, LocalHeader^.CompressionMethod,  Sizeof(Word));
  VerifyRead(FInStream, LocalHeader^.ModifiedDateTime,   Sizeof(Cardinal));
  VerifyRead(FInStream, LocalHeader^.CRC32,              Sizeof(Cardinal));
  VerifyRead(FInStream, LocalHeader^.CompressedSize,     Sizeof(Cardinal));
  VerifyRead(FInStream, LocalHeader^.UncompressedSize,   Sizeof(Cardinal));
  VerifyRead(FInStream, LocalHeader^.FileNameLength,     Sizeof(Word));
  VerifyRead(FInStream, LocalHeader^.ExtraFieldLength,   Sizeof(Word));

  SetLength(LocalHeader^.FileName, LocalHeader^.FileNameLength);
  if LocalHeader^.FileNameLength > 0 then
    VerifyRead(FInStream, LocalHeader^.FileName[1], LocalHeader^.FileNameLength);
  if LocalHeader^.ExtraFieldLength > 0 then
  begin
    SetLength(LocalHeader^.ExtraField, LocalHeader^.ExtraFieldLength);
    VerifyRead(FInStream, LocalHeader^.ExtraField[1], LocalHeader^.ExtraFieldLength);
  end;

  // 带数据描述符（标志位 3）的条目可能是边压缩边写出去的，写本地头时 CRC 和大小还没算出来，
  // 本地头里通常是 0，真实值在数据后面的描述符和中央目录里。
  // 后面的解密、解压一律按中央目录的来
  if (LocalHeader^.Flag and CN_DATA_DESCRIPTOR_MASK) <> 0 then
  begin
    LocalHeader^.CRC32 := FileInfo[Index]^.CRC32;
    LocalHeader^.CompressedSize := FileInfo[Index]^.CompressedSize;
    LocalHeader^.UncompressedSize := FileInfo[Index]^.UncompressedSize;
  end;

{$IFDEF DEBUGZIP}
  CnDebugger.LogMsg('Reader: Dump a Local Header for FileName: ' + LocalHeader^.FileName);
  CnDebugger.LogFmt('  RequiredVersion: %4.4d', [LocalHeader^.RequiredVersion]);
  CnDebugger.LogFmt('  Flag: $%4.4x', [LocalHeader^.Flag]);
  CnDebugger.LogFmt('  CompressionMethod: %4.4d', [LocalHeader^.CompressionMethod]);
  CnDebugger.LogFmt('  ModifiedDateTime: $%8.8x', [LocalHeader^.ModifiedDateTime]);
  CnDebugger.LogFmt('  CRC32: $%8.8x', [LocalHeader^.CRC32]);
  CnDebugger.LogFmt('  CompressedSize: %d', [LocalHeader^.CompressedSize]);
  CnDebugger.LogFmt('  UncompressedSize: %d', [LocalHeader^.UncompressedSize]);
  CnDebugger.LogFmt('  FileNameLength: %d', [LocalHeader^.FileNameLength]);
  CnDebugger.LogFmt('  ExtraFieldLength: %d', [LocalHeader^.ExtraFieldLength]);
  CnDebugger.LogFmt('  FileCommentLength: %d', [LocalHeader^.FileCommentLength]);
  CnDebugger.LogFmt('  DiskNumberStart: %d', [LocalHeader^.DiskNumberStart]);
  CnDebugger.LogFmt('  InternalAttributes: %d', [LocalHeader^.InternalAttributes]);
  CnDebugger.LogFmt('  ExternalAttributes: %d', [LocalHeader^.ExternalAttributes]);
  CnDebugger.LogFmt('  LocalHeaderOffset:  %8.8x', [LocalHeader^.LocalHeaderOffset]);
{$ENDIF}

  Result := CreateDecompressStreamFromHandler(TCnZipCompressionMethod(LocalHeader^.CompressionMethod),
    FInStream, LocalHeader, Self);
end;

destructor TCnZipReader.Destroy;
begin
  FreeAndNil(FInStream);
  inherited;
end;

procedure TCnZipReader.ExtractAllTo(const Path: string);
var
  I: Integer;
begin
  for I := 0 to FFileList.Count - 1 do
    ExtractTo(I, Path);
end;

procedure TCnZipReader.ExtractByFileName(const FileName, Path: string;
  CreateSubdirs: Boolean);
begin
  ExtractTo(IndexOf(FileName), Path, CreateSubdirs);
end;

procedure TCnZipReader.ExtractTo(Index: Integer; const Path: string;
  CreateSubdirs: Boolean);
var
  CompressionStream, OutStream: TStream;
  LocalHeader: TCnZipHeader;
  Dir, AFileName: string;
  Success: Boolean;
begin
  CompressionStream := PrepareStream(Index, @LocalHeader);
  if CompressionStream = nil then
    raise ECnZipException.CreateResFmt(@SCnZipNotSupportFmt, [LocalHeader.CompressionMethod]);

  try
    AFileName := EntryRawToString(Index, FileInfo[Index].FileName);
    if AFileName = '' then
      Exit;

    // 名字里有 NUL 的：拿去当文件名会从 NUL 处被截断（a + NUL + evil.txt 解出来叫 a），
    // 两个不同名的条目还会落到同一个文件上
    if Pos(#0, AFileName) > 0 then
      raise ECnZipException.Create(SCnZipInvalidFileName);

    // 有的工具（包括本单元 AddFile 不指定归档内名字时在 Windows 上的写法）把绝对路径连盘符
    // 一起存进来。开头是“盘符:\”或“盘符:/”的把盘符和这个分隔符去掉，剩下的按路径处理；
    // 形状不是这样的名字照旧拒绝，后面再出现冒号也拒绝
    if (Length(AFileName) >= 3) and (AFileName[2] = ':') and (AFileName[3] in ['\', '/']) and
      (UpCase(AFileName[1]) in ['A'..'Z']) then
    begin
      Delete(AFileName, 1, 3);
      if AFileName = '' then
        Exit;
    end;

{$IFDEF MSWINDOWS}
    AFileName := StringReplace(AFileName, '/', '\', [rfReplaceAll]);
{$ELSE}
    // 反斜杠也当目录分隔符：Windows 上做的归档里常有这种名字，Info-ZIP 的 unzip 也是这么处理的
    AFileName := StringReplace(AFileName, '\', '/', [rfReplaceAll]);
{$ENDIF}

    if (Pos('..', AFileName) > 0) or (Pos(':', AFileName) > 0) then
      raise ECnZipException.Create(SCnZipInvalidFileName);

    if CreateSubdirs then
      AFileName := IncludeTrailingBackslash(Path) + AFileName
    else
      AFileName := IncludeTrailingBackslash(Path) + ExtractFileName(AFileName);

    // 名字以分隔符结尾的是目录项：把目录建出来，空目录也能保留
    if AFileName[Length(AFileName)] in ['\', '/'] then
    begin
      Dir := ExcludeTrailingBackslash(AFileName);
      if Dir <> '' then
        ForceDirectories(Dir);
      Exit;
    end;

    Dir := ExtractFileDir(AFileName);
    if CreateSubdirs and (Dir <> '') then
      ForceDirectories(Dir);

    Success := False;
    OutStream := TFileStream.Create(AFileName, fmCreate);
    try
      ReadEntryToStream(CompressionStream, Index, OutStream, AFileName);
      Success := True;
    finally
      OutStream.Free;
      // 解压中途失败（数据比声明的短、解压流报错、写文件失败）或 CRC 不符时，关掉流之后删除
      // 残留文件，避免调用者把半截文件当作完整结果。原先只有 CRC 不符才删
      if not Success then
        SysUtils.DeleteFile(AFileName);
    end;
    if Success then
      // 解出来的文件本来是当前时间，换成归档里记着的修改时间
      SetExtractedFileTime(AFileName, FileInfo[Index].ModifiedDateTime);
  finally
    CompressionStream.Free;
  end;
end;

procedure TCnZipReader.ExtractToStream(Index: Integer; OutStream: TStream);
var
  CompressionStream: TStream;
  LocalHeader: TCnZipHeader;
begin
  CompressionStream := PrepareStream(Index, @LocalHeader);
  if CompressionStream = nil then
    raise ECnZipException.CreateResFmt(@SCnZipNotSupportFmt, [LocalHeader.CompressionMethod]);

  try
    ReadEntryToStream(CompressionStream, Index, OutStream, RawToString(FileInfo[Index].FileName));
  finally
    CompressionStream.Free;
  end;
end;

procedure TCnZipReader.ReadEntryToStream(CompressionStream: TStream;
  Index: Integer; OutStream: TStream; const AName: string);
var
  Buffer: TBytes;
  CRC: Cardinal;
  Remaining: Int64;
  C: Integer;
begin
  // 解压时按块读出并流式累计 CRC32，结束后与中央目录的声明值比对：
  // raw deflate 数据没有内嵌校验和，CRC32 是 ZIP 唯一的完整性防线，
  // 不校验则数据损坏、被篡改或长度不符（静默截断）都无法被发现
  SetLength(Buffer, $4000);
  CRC := 0;
  Remaining := FileInfo[Index].UncompressedSize;
  while Remaining > 0 do
  begin
    if Remaining > Length(Buffer) then
      C := Length(Buffer)
    else
      C := Remaining;
    C := CompressionStream.Read(Buffer[0], C);
    if C <= 0 then
      // 实际数据少于声明长度：中断解压（旧版由 CopyFrom 内部抛 EReadError）
      raise ECnZipException.CreateRes(@SCnZipErrorRead);
    OutStream.WriteBuffer(Buffer[0], C);
    CRC := CRC32Calc(CRC, Buffer[0], C);
    Dec(Remaining, C);
  end;

  // 空文件也校验（零字节的 CRC 期望为 0）；UncompressedSize 为 0 时不能
  // 调用 CopyFrom——Count <= 0 会重置源流位置并复制整条流
  if CRC <> FileInfo[Index].CRC32 then
    raise ECnZipException.CreateResFmt(@SCnZipCRCMismatch, [AName]);
end;

procedure TCnZipReader.OpenZipFile(const ZipFileName: string);
begin
  Close;
  OpenZipStream(TFileStream.Create(ZipFileName, fmOpenRead or fmShareDenyWrite));
end;

procedure TCnZipReader.OpenZipStream(AStream: TStream);
begin
  Close;

  FInStream := AStream;
  try
    FStartFileData := FInStream.Position;
    ReadCentralHeader;
  except
    // 读到一半失败：不能留下一份残缺的文件列表配着一个 nil 的流，
    // 否则接着调用 ExtractTo 会访问违规。关干净再把异常抛出去
    Close;
    raise;
  end;
end;

procedure TCnZipReader.ReadCentralHeader;
var
  I: Integer;
  Signature: Cardinal;
  EndHeader: TCnZipEndOfCentralHeader;
  Header: PCnZipHeader;
  HasUtf8: Boolean;
  DataOffset: Int64;
begin
  ClearFiles;
  // 0 字节文件不是 Zip 归档：合法的空归档也有一段 EOCD 记录
  if FInStream.Size = 0 then
    raise ECnZipException.CreateRes(@SCnZipFileEmpty);

  if not SearchEndOfCentralHeader(FInStream, @EndHeader) then
    raise ECnZipException.CreateRes(@SCnZipErrorRead);

  // ZIP64 归档的中央目录大小或位置在 32 位字段里装不下，EOCD 里写的是 $FFFFFFFF，真实值在
  // ZIP64 的结束记录里，它前面紧挨着 EOCD 的是定位器。这种归档这里读不了
  if ((EndHeader.CentralDirSize = $FFFFFFFF) or (EndHeader.CentralDirOffset = $FFFFFFFF)) and
    (FEndOfCentralOffset >= CN_ZIP64_LOCATOR_SIZE) then
  begin
    FInStream.Position := FEndOfCentralOffset - CN_ZIP64_LOCATOR_SIZE;
    VerifyRead(FInStream, Signature, Sizeof(Signature));
    if Signature = CN_SIGNATURE_ZIP64LOCATOR then
      raise ECnZipException.CreateRes(@SCnZipZip64NotSupport);
  end;

  // 自解压包这类归档前面有一段不是 Zip 的数据，EOCD 里的偏移是从这段数据之后算起的。
  // EOCD 的位置减去中央目录的偏移和大小就是这段数据的长度，正常归档是 0
  DataOffset := FEndOfCentralOffset - EndHeader.CentralDirOffset - EndHeader.CentralDirSize;
  if DataOffset > 0 then
  begin
    // 中央目录和 EOCD 之间夹着别的记录时这个差值也不为 0。
    // 按它算过去的位置不是中央目录，就当没有附加数据
    if (EndHeader.CentralDirEntries > 0) and
      (Int64(EndHeader.CentralDirOffset) + DataOffset + Sizeof(Signature) <= FEndOfCentralOffset) then
    begin
      FInStream.Position := Int64(EndHeader.CentralDirOffset) + DataOffset;
      VerifyRead(FInStream, Signature, Sizeof(Signature));
      if Signature <> CN_SIGNATURE_CENTRALHEADER then
        DataOffset := 0;
    end
    else if EndHeader.CentralDirEntries > 0 then
      DataOffset := 0;
  end
  else
    DataOffset := 0;

  FStartFileData := DataOffset;
  FInStream.Position := Int64(EndHeader.CentralDirOffset) + DataOffset;
  FEndFileData := Int64(EndHeader.CentralDirOffset) + DataOffset;
  HasUtf8 := False;

  for I := 0 to EndHeader.CentralDirEntries - 1 do
  begin
    // 签名也要校验实际读到的字节数：读到文件尾时 Signature 还是上一轮的值，不校验会误判为签名正确
    VerifyRead(FInStream, Signature, Sizeof(Signature));
    if Signature <> CN_SIGNATURE_CENTRALHEADER then
      raise ECnZipException.CreateRes(@SCnZipInvalidCentralHeader);

    New(Header);
    try
      VerifyRead(FInStream, Header^.MadeByVersion,      Sizeof(Word));
      VerifyRead(FInStream, Header^.RequiredVersion,    Sizeof(Word));
      VerifyRead(FInStream, Header^.Flag,               Sizeof(Word));
      VerifyRead(FInStream, Header^.CompressionMethod,  Sizeof(Word));
      VerifyRead(FInStream, Header^.ModifiedDateTime,   Sizeof(Cardinal));
      VerifyRead(FInStream, Header^.CRC32,              Sizeof(Cardinal));
      VerifyRead(FInStream, Header^.CompressedSize,     Sizeof(Cardinal));
      VerifyRead(FInStream, Header^.UncompressedSize,   Sizeof(Cardinal));
      VerifyRead(FInStream, Header^.FileNameLength,     Sizeof(Word));
      VerifyRead(FInStream, Header^.ExtraFieldLength,   Sizeof(Word));
      VerifyRead(FInStream, Header^.FileCommentLength,  Sizeof(Word));
      VerifyRead(FInStream, Header^.DiskNumberStart,    Sizeof(Word));
      VerifyRead(FInStream, Header^.InternalAttributes, Sizeof(Word));
      VerifyRead(FInStream, Header^.ExternalAttributes, Sizeof(Cardinal));
      VerifyRead(FInStream, Header^.LocalHeaderOffset,  Sizeof(Cardinal));

      if Header^.FileNameLength > 0 then
      begin
        SetLength(Header^.FileName, Header^.FileNameLength);
        VerifyRead(FInStream, Header^.FileName[1], Header^.FileNameLength);
      end;
      if Header^.ExtraFieldLength > 0 then
      begin
        SetLength(Header^.ExtraField, Header^.ExtraFieldLength);
        VerifyRead(FInStream, Header^.ExtraField[1], Header^.ExtraFieldLength);
      end;
      if Header^.FileCommentLength > 0 then
      begin
        SetLength(Header^.FileComment, Header^.FileCommentLength);
        VerifyRead(FInStream, Header^.FileComment[1], Header^.FileCommentLength);
      end;

      // 编码标志在每一项自己的 Flag 里，取名字和注释时各按各的解（EntryRawToString）。
      // 这里只记下归档里有没有带 UTF-8 标志的条目，归档注释没有标志可依据，按它来解
      if (Header^.Flag and CN_UTF8_MASK) <> 0 then
        HasUtf8 := True;

      // 条目不能越过 EOCD 记录：读到一半的条目会被 EOCD 记录的字节补齐，
      // 各字段都读得出来，却是垃圾值
      if FInStream.Position > FEndOfCentralOffset then
        raise ECnZipException.CreateRes(@SCnZipInvalidCentralHeader);
    except
      // 出错时释放刚 New 的这一项，再把异常抛出去。原先在这里把异常吞掉，
      // 损坏的归档会被当成完好的：读不出来的条目悄悄丢失，或者带着垃圾字段进入列表
      Dispose(Header);
      raise;
    end;
    FFileList.Add(Header);
  end;

  // 16 位的条目数装不下全部条目的 ZIP64 归档，EOCD 里写的是 65535，照旧只读得出这么多，
  // 解压时却报成功，后面的悄悄丢了。读完之后紧接着又是中央目录的签名，说明后面还有
  if FInStream.Position + Sizeof(Signature) <= FEndOfCentralOffset then
  begin
    VerifyRead(FInStream, Signature, Sizeof(Signature));
    if Signature = CN_SIGNATURE_CENTRALHEADER then
      raise ECnZipException.CreateRes(@SCnZipTooManyFiles);
  end;

  FUtf8 := HasUtf8;
end;

function TCnZipReader.SearchEndOfCentralHeader(Stream: TStream;
  Header: PCnZipEndOfCentralHeader): Boolean;
var
  I: Integer;
  BackRead, ReadSize, MaxBack: Longint;
  BackBuf: TBytes;
begin
  if Stream.Size < $FFFF then
    MaxBack := Stream.Size
  else
    MaxBack := $FFFF;

  BackRead := 4;
  SetLength(BackBuf, $404 - 1);
  while BackRead < MaxBack do
  begin
    if BackRead + Longint(Length(BackBuf) - 4) > MaxBack then
      BackRead := MaxBack
    else
      Inc(BackRead, Length(BackBuf) - 4);

    Stream.Position := Stream.Size - BackRead;
    if Length(BackBuf) < (Stream.Size - Stream.Position) then
      ReadSize := Length(BackBuf)
    else
      ReadSize := Stream.Size - Stream.Position;

    VerifyRead(Stream, BackBuf[0], ReadSize);
    for I := ReadSize - 4 downto 0 do
    begin
      if (BackBuf[I]     = ((CN_SIGNATURE_ZIPENDOFHEADER       ) and $FF)) and
         (BackBuf[I + 1] = ((CN_SIGNATURE_ZIPENDOFHEADER shr  8) and $FF)) and
         (BackBuf[I + 2] = ((CN_SIGNATURE_ZIPENDOFHEADER shr 16) and $FF)) and
         (BackBuf[I + 3] = ((CN_SIGNATURE_ZIPENDOFHEADER shr 24) and $FF)) then
      begin
        // 校验候选 EOCD：完整记录（18 字节）必须落在流尾之内，否则是残缺的
        // 尾部数据或数据区中的伪签名，跳过以免越界读取
        if I + 4 + SizeOf(Header^) > BackRead then
          Continue;

        // 从流中读取记录，而不是从块缓冲 Move：候选可能跨越块尾，缓冲中其后
        // 不足 18 字节，直接 Move 会越界读取堆内存
        FEndOfCentralOffset := Stream.Size - BackRead + I;
        Stream.Position := Stream.Size - BackRead + I + 4;
        VerifyRead(Stream, Header^, SizeOf(Header^));

        if Header^.CommentLength > 0 then
        begin
          Stream.Position := Stream.Size - BackRead + I + 4 + SizeOf(Header^);
          SetLength(FComment, Header^.CommentLength);
          Stream.Read(FComment[1], Header^.CommentLength);
        end
        else
          SetLength(FComment, 0);

        Result := True;
        Exit;
      end;
    end;
  end;
  Result := False;
end;

function TCnZipReader.GetHasPassword: Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 0 to GetFileCount - 1 do
  begin
    if GetFileInfo(I)^.Flag and 1 = 1 then
    begin
      Result := True;
      Exit;
    end;
  end;
end;

procedure TCnZipReader.SetPassword(const Value: AnsiString);
begin
  inherited;

end;

constructor TCnZipReader.Create;
begin
  inherited;

end;

{ TCnZipDefaultCompressionHandler }

class function TCnZipDefaultCompressionHandler.CanHandleCompressionMethod(
  AMethod: TCnZipCompressionMethod): Boolean;
begin
  Result := AMethod in [zcStored, zcDeflate];
end;

class function TCnZipDefaultCompressionHandler.CreateCompressionStream(
  AMethod: TCnZipCompressionMethod; OutStream: TStream; const Item: PCnZipHeader;
  Zip: TCnZipBase): TStream;
var
  HasPas: Boolean;
begin
  Result := nil;
  HasPas := (Item^.Flag and 1) = 1;

  if AMethod = zcStored then
  begin
    if HasPas then
      Result := TCnEncryptStoredStream.Create(OutStream, Zip.Password, Item)
    else
      Result := TCnStoredStream.Create(OutStream)
  end
  else if AMethod = zcDeflate then
  begin
    if HasPas then
    begin
      Result := TCnEncryptZipCompressStream.Create(OutStream, Zip.Password, Item);
    end
    else
    begin
{$IFDEF SUPPORT_ZLIB_WINDOWBITS}
      Result := TCompressionStream.Create(OutStream, zcDefault, -15);
{$ELSE}
      Result := TCompressionStream.Create(clDefault, OutStream {$IFDEF FPC} , True {$ENDIF});
{$ENDIF}
    end;
  end;
end;

class function TCnZipDefaultCompressionHandler.CreateDecompressionStream(
  AMethod: TCnZipCompressionMethod; InStream: TStream; const Item: PCnZipHeader;
  Zip: TCnZipBase): TStream;
var
  HasPas: Boolean;
begin
  Result := nil;
  HasPas := (Item^.Flag and 1) = 1;

  if AMethod = zcStored then
  begin
    if HasPas then
      Result := TCnDecryptStoredStream.Create(InStream, Zip.Password, Item)
    else
      Result := TCnStoredStream.Create(InStream);
  end
  else if AMethod = zcDeflate then
  begin
    if HasPas then
    begin
      Result := TCnDecryptZipCompressStream.Create(InStream, Zip.Password, Item);
    end
    else
    begin
{$IFDEF SUPPORT_ZLIB_WINDOWBITS}
      Result := TDecompressionStream.Create(InStream, -15);
{$ELSE}
      Result := TDecompressionStream.Create(InStream {$IFDEF FPC} , True {$ENDIF});
{$ENDIF}
    end;
  end;
end;

{ TCnStoredStream }

constructor TCnStoredStream.Create(Stream: TStream);
begin
  inherited Create;
  FStream := Stream;
end;

{$IFDEF COMPILER7_UP}
function TCnStoredStream.GetSize: Int64;
begin
  Result := FStream.Size;
end;
{$ENDIF}

function TCnStoredStream.Read(var Buffer; Count: Longint): Longint;
begin
  Result := FStream.Read(Buffer, Count);
end;

function TCnStoredStream.Seek(Offset: Longint; Origin: Word): Longint;
begin
  Result := FStream.Seek(Offset, Origin);
end;

function TCnStoredStream.Write(const Buffer; Count: Longint): Longint;
begin
  Result := FStream.Write(Buffer, Count);
end;

{ TCnZipWriter }

{$IFNDEF DISABLE_DIRECTORY_SUPPORT}

procedure TCnZipWriter.AddDirectory(const DirName: string;
  Compression: TCnZipCompressionMethod);
var
  I: Integer;
  Path, AFile: string;
begin
  if FDirFiles = nil then
    FDirFiles := TStringList.Create
  else
    FreeAndNil(FDirFiles);

  CnFindFile(DirName, '*', FindFileCallback);

  for I := 0 to FDirFiles.Count - 1 do
  begin
    Path := IncludeTrailingBackslash(DirName);
{$IFDEF MSWINDOWS}
    AFile := StringReplace(Copy(FDirFiles[I], Length(Path) + 1, Length(FDirFiles[I])), '\', '/', [rfReplaceAll]);
{$ELSE}
    AFile := Copy(FDirFiles[I], Length(Path) + 1, Length(FDirFiles[I]));
{$ENDIF}
    AddFile(FDirFiles[I], AFile, Compression);
  end;
end;

{$ENDIF}

// Zip 似乎专用 Win 格式的 FileDate，MacOS 等平台下不能使用系统自带版本
function WinDateTimeToFileDate(DateTime: TDateTime): Cardinal;
var
  Year, Month, Day, Hour, Min, Sec, MSec: Word;
begin
  DecodeDate(DateTime, Year, Month, Day);
  if (Year < 1980) or (Year > 2107) then
    Result := 0
  else
  begin
    DecodeTime(DateTime, Hour, Min, Sec, MSec);
    LongRec(Result).Lo := (Sec shr 1) or (Min shl 5) or (Hour shl 11);
    LongRec(Result).Hi := Day or (Month shl 5) or ((Year - 1980) shl 9);
  end;
end;

procedure TCnZipWriter.AddFile(const FileName, ArchiveFileName: string;
  Compression: TCnZipCompressionMethod);
var
  InStream: TStream;
  LocalHeader: PCnZipHeader;
  Archive: string;

  function GetFileDateTime(const FileName: string): TDateTime;
  var
  {$IFDEF MSWINDOWS}
    Handle: THandle;
    FindData: TWin32FindData;
    SystemTime: TSystemTime;
  {$ELSE}
    {$IFDEF FPC}
    StatBuf: Stat;
    {$ELSE}
    StatBuf: _stat;
    {$ENDIF}
    UTCTime: TDateTime;
    LocalTime: TDateTime;
    Year, Month, Day, Hour, Min, Sec, MSec: Word;
  {$ENDIF}
  begin
    Result := 0.0;
  {$IFDEF MSWINDOWS}
    Handle := FindFirstFile(PChar(FileName), FindData);
    if Handle <> INVALID_HANDLE_VALUE then
    begin
      Windows.FindClose(Handle);
      if (FindData.dwFileAttributes and FILE_ATTRIBUTE_DIRECTORY) = 0 then
      begin
        FileTimeToLocalFileTime(FindData.ftLastWriteTime, FindData.ftLastWriteTime);
        FileTimeToSystemTime(FindData.ftLastWriteTime, SystemTime);
        with SystemTime do
          Result := EncodeDate(wYear, wMonth, wDay) + EncodeTime(wHour, wMinute,
            wSecond, wMilliseconds);
      end;
    end;
  {$ELSE}
    FillChar(StatBuf, SizeOf(StatBuf), 0);

{$IFDEF FPC}
    if fpStat(PAnsiChar(FileName), StatBuf) <> 0 then
      Exit;
{$ELSE}
    if stat(PAnsiChar(UTF8Encode(FileName)), StatBuf) <> 0 then
      Exit;
{$ENDIF}

    if (StatBuf.st_mode and S_IFMT) = S_IFDIR then
      Exit;

    UTCTime := UnixToDateTime(StatBuf.st_mtime);
{$IFDEF FPC}
    LocalTime := UniversalTimeToLocal(UTCTime);
{$ELSE}
    LocalTime := TTimeZone.Local.ToLocalTime(UTCTime);
{$ENDIF}
    DecodeDateTime(LocalTime, Year, Month, Day, Hour, Min, Sec, MSec);

    // 设置毫秒为 0，因为 Unix 时间戳只有秒级精度
    Result := EncodeDate(Year, Month, Day) + EncodeTime(Hour, Min, Sec, 0);
  {$ENDIF}
  end;

begin
  if Trim(FileName) = '' then
    Exit;

  if not SupportCompressionMethod(Compression) then
    raise ECnZipException.CreateResFmt(@SCnZipNotSupportFmt, [Ord(Compression)]);

  New(LocalHeader);
  FillChar(LocalHeader^, SizeOf(LocalHeader^), 0);

  InStream := nil;
  try
    InStream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
    // 大小字段是 32 位的，文件到了 4GB 会被截断，以前照样返回成功，写出的是坏归档
    if InStream.Size >= CN_ZIP_MAX_SIZE then
      raise ECnZipException.CreateResFmt(@SCnZipEntryTooLarge, [FileName]);

    LocalHeader^.Flag := 0;
    LocalHeader^.CompressionMethod := Word(Compression);
    LocalHeader^.ModifiedDateTime := WinDateTimeToFileDate(GetFileDateTime(FileName));
    LocalHeader^.UncompressedSize := InStream.Size;
    LocalHeader^.InternalAttributes := 0;
    LocalHeader^.ExternalAttributes := 0;
    if ArchiveFileName <> '' then
      Archive := ArchiveFileName
    else if FRemovePath then
      Archive := ExtractFileName(FileName)
    else
      Archive := FileName;

    if FUtf8 then
      LocalHeader^.Flag := LocalHeader^.Flag or CN_UTF8_MASK;
    if HasPassword then
      LocalHeader^.Flag := LocalHeader^.Flag or 1;

    LocalHeader^.FileName := StringToRaw(Archive);
    LocalHeader^.FileNameLength := Length(LocalHeader^.FileName);

    LocalHeader^.ExtraFieldLength := 0;
    AddStream(InStream, LocalHeader);
    // AddStream 成功返回后，LocalHeader 的所有权已经移交给 FFileList，不能再释放
    LocalHeader := nil;
  finally
    InStream.Free;
    // 打开文件或写入流时若发生异常，释放尚未移交给 FFileList 的局部头，避免内存泄漏
    if LocalHeader <> nil then
      Dispose(LocalHeader);
  end;
end;

procedure TCnZipWriter.AddStream(Data: TStream; LocalHeader: PCnZipHeader);
var
  DataStart: Int64;
  CompressStream: TStream;
  Signature: Cardinal;
  LStartPos: Int64;
  C: Integer;
  Buffer: TBytes;
  CRC: Cardinal;
  Remaining: Int64;
begin
  // ZIP 格式（不含 ZIP64）里名字和额外字段的长度是 16 位的，偏移和大小是 32 位的。
  // 超出了字段装不下，以前被悄悄截断，写出的是坏归档，这里在往输出流里写东西之前就报错
  if (Length(LocalHeader^.FileName) > $FFFF) or (Length(LocalHeader^.ExtraField) > $FFFF) then
    raise ECnZipException.CreateRes(@SCnZipNameTooLong);
  if FEndFileData >= CN_ZIP_MAX_SIZE then
    raise ECnZipException.CreateRes(@SCnZipArchiveTooLarge);
  if Data.Size - Data.Position >= CN_ZIP_MAX_SIZE then
    raise ECnZipException.CreateResFmt(@SCnZipEntryTooLarge, [RawToString(LocalHeader^.FileName)]);

  FOutStream.Position := FEndFileData;
  LocalHeader^.LocalHeaderOffset := FEndFileData;

  if LocalHeader^.MadeByVersion < 20 then
    LocalHeader^.MadeByVersion := 20;
  if LocalHeader^.RequiredVersion < 20 then
    LocalHeader^.RequiredVersion := 20;

  LocalHeader^.FileNameLength   := Length(LocalHeader^.FileName);
  LocalHeader^.ExtraFieldLength := Length(LocalHeader^.ExtraField);

  Signature := CN_SIGNATURE_LOCALHEADER;
  VerifyWrite(FOutStream, Signature, SizeOf(Signature));

  VerifyWrite(FOutStream, LocalHeader^.RequiredVersion,    Sizeof(Word));
  VerifyWrite(FOutStream, LocalHeader^.Flag,               Sizeof(Word));
  VerifyWrite(FOutStream, LocalHeader^.CompressionMethod,  Sizeof(Word));
  VerifyWrite(FOutStream, LocalHeader^.ModifiedDateTime,   Sizeof(Cardinal));
  VerifyWrite(FOutStream, LocalHeader^.CRC32,              Sizeof(Cardinal));
  VerifyWrite(FOutStream, LocalHeader^.CompressedSize,     Sizeof(Cardinal));
  VerifyWrite(FOutStream, LocalHeader^.UncompressedSize,   Sizeof(Cardinal));
  VerifyWrite(FOutStream, LocalHeader^.FileNameLength,     Sizeof(Word));
  VerifyWrite(FOutStream, LocalHeader^.ExtraFieldLength,   Sizeof(Word));

  VerifyWrite(FOutStream, LocalHeader^.FileName[1], LocalHeader^.FileNameLength);
  if LocalHeader^.ExtraFieldLength > 0 then
    VerifyWrite(FOutStream, LocalHeader^.ExtraField[1], LocalHeader^.ExtraFieldLength);

  LStartPos := FOutStream.Position;
  DataStart := Data.Position;
  LocalHeader^.UncompressedSize := Data.Size - DataStart;

  // 计算原始的 CRC32 值：从 DataStart 起把剩下的数据读一遍，按剩余字节数控制循环。
  // 原先拿流的当前位置（绝对位置）去比剩余长度，流的位置不在开头、或者每次 Read
  // 返回的不足一块时，会少算
  SetLength(Buffer, $4000);
  CRC := 0;
  Remaining := LocalHeader^.UncompressedSize;
  while Remaining > 0 do
  begin
    // 最后一块只读剩下的那几个字节：流里的数据比它声明的大小多时（比如只是一个大流上的窗口），
    // 多读进来的会被算进 CRC，写进归档的却只有声明的那一段
    if Remaining < Length(Buffer) then
      C := Data.Read(Buffer[0], Remaining)
    else
      C := Data.Read(Buffer[0], Length(Buffer));
    // 输入流在它声明的大小读满之前就不给数据了，再读只会一直返回 0
    if C <= 0 then
      raise ECnZipException.CreateRes(@SCnZipErrorRead);
    CRC := CRC32Calc(CRC, Buffer[0], C);
    Dec(Remaining, C);
  end;
  LocalHeader^.CRC32 := CRC;

  // 重新回到原位，压缩
  Data.Position := DataStart;
  CompressStream := CreateCompressStreamFromHandler(TCnZipCompressionMethod(LocalHeader^.CompressionMethod),
    FOutStream, LocalHeader, Self);
  try
    CompressStream.CopyFrom(Data, LocalHeader^.UncompressedSize);
  finally
    CompressStream.Free;
  end;
  // 压缩后的大小同样受 32 位限制：压不动的内容用 Deflate 反而会略大一点，加密还要再加 12 字节
  if FOutStream.Position - LStartPos >= CN_ZIP_MAX_SIZE then
    raise ECnZipException.CreateResFmt(@SCnZipEntryTooLarge, [RawToString(LocalHeader^.FileName)]);
  LocalHeader^.CompressedSize := FOutStream.Position - LStartPos;

  FEndFileData := FOutStream.Position;
  FOutStream.Position := LocalHeader^.LocalHeaderOffset + SizeOf(Cardinal);
  VerifyWrite(FOutStream, LocalHeader^.RequiredVersion,    Sizeof(Word));
  VerifyWrite(FOutStream, LocalHeader^.Flag,               Sizeof(Word));
  VerifyWrite(FOutStream, LocalHeader^.CompressionMethod,  Sizeof(Word));
  VerifyWrite(FOutStream, LocalHeader^.ModifiedDateTime,   Sizeof(Cardinal));
  VerifyWrite(FOutStream, LocalHeader^.CRC32,              Sizeof(Cardinal));
  VerifyWrite(FOutStream, LocalHeader^.CompressedSize,     Sizeof(Cardinal));
  VerifyWrite(FOutStream, LocalHeader^.UncompressedSize,   Sizeof(Cardinal));
  VerifyWrite(FOutStream, LocalHeader^.FileNameLength,     Sizeof(Word));
  VerifyWrite(FOutStream, LocalHeader^.ExtraFieldLength,   Sizeof(Word));

  FFileList.Add(LocalHeader);
end;

procedure TCnZipWriter.AddStream(Data: TStream; const ArchiveFileName: string;
  Compression: TCnZipCompressionMethod);
var
  LocalHeader: PCnZipHeader;
begin
  if not SupportCompressionMethod(Compression) then
    raise ECnZipException.CreateResFmt(@SCnZipNotSupportFmt, [Ord(Compression)]);
  if ArchiveFileName = '' then
    raise ECnZipException.Create(SCnZipInvalidFileName);

  New(LocalHeader);
  try
    FillChar(LocalHeader^, SizeOf(LocalHeader^), 0);
    LocalHeader^.CompressionMethod := Word(Compression);
    // 内容不在文件里，没有文件时间可取，记当前时间
    LocalHeader^.ModifiedDateTime := WinDateTimeToFileDate(Now);
    // 和 AddFile 一样：带不带 UTF-8 标志、加不加密，都记在条目头的 Flag 里
    if FUtf8 then
      LocalHeader^.Flag := LocalHeader^.Flag or CN_UTF8_MASK;
    if HasPassword then
      LocalHeader^.Flag := LocalHeader^.Flag or 1;
    LocalHeader^.FileName := StringToRaw(ArchiveFileName);
    LocalHeader^.FileNameLength := Length(LocalHeader^.FileName);
    LocalHeader^.ExtraFieldLength := 0;

    AddStream(Data, LocalHeader);
    // 成功之后头归条目列表所有，不能再释放
    LocalHeader := nil;
  finally
    // 出错时头还没移交，由这里释放
    if LocalHeader <> nil then
      Dispose(LocalHeader);
  end;
end;

procedure TCnZipWriter.Close;
begin
  ClearFiles;
  FreeAndNil(FOutStream);
end;

procedure TCnZipWriter.CreateZipFile(const ZipFileName: string);
begin
  Close;
  CreateZipStream(TFileStream.Create(ZipFileName, fmCreate));
end;

procedure TCnZipWriter.CreateZipStream(AStream: TStream);
begin
  Close;

  FOutStream := AStream;
  FStartFileData := FOutStream.Position;
  FEndFileData := FStartFileData;
end;

destructor TCnZipWriter.Destroy;
begin
  FreeAndNil(FOutStream);
{$IFNDEF DISABLE_DIRECTORY_SUPPORT}
  FDirFiles.Free;
{$ENDIF}
  inherited;
end;

{$IFNDEF DISABLE_DIRECTORY_SUPPORT}

procedure TCnZipWriter.FindFileCallback(const FileName: string;
  const Info: TSearchRec; var Abort: Boolean);
begin
  if (FileName <> '.') and (FileName <> '..') then
    FDirFiles.Add(FileName);
end;

{$ENDIF}

function TCnZipWriter.RemoveFile(const FileName: string): Boolean;
var
  Idx: Integer;
  H: PCnZipHeader;
begin
  Result := False;
  Idx := IndexOf(FileName);
  if Idx >= 0 then
  begin
    H := PCnZipHeader(FFileList[Idx]);
    FFileList.Delete(Idx);
    Dispose(H);
    Result := True;
  end;
end;

function TCnZipWriter.RemoveFileByIndex(FileIndex: Integer): Boolean;
var
  H: PCnZipHeader;
begin
  Result := False;
  if (FileIndex >= 0) and (FileIndex < FileCount) then
  begin
    H := PCnZipHeader(FFileList[FileIndex]);
    FFileList.Delete(FileIndex);
    Dispose(H);
    Result := True;
  end;
end;

procedure TCnZipWriter.PackFileData;
var
  I, C: Integer;
  Header: PCnZipHeader;
  Buffer: TBytes;
  BufferReady: Boolean;
  NewPos, DataPos, Target, Remaining, DataSize: Int64;
begin
  // RemoveFile 只是把条目从列表里去掉，它的本地头和数据还留在文件里。
  // 把后面每一项挪到紧挨着上一项的位置，文件里就不留空隙了
  NewPos := FStartFileData;
  BufferReady := False;
  for I := 0 to FileCount - 1 do
  begin
    Header := FileInfo[I];
    DataSize := CN_LOCAL_HEADERSIZE + SizeOf(Cardinal) + Header^.FileNameLength +
      Header^.ExtraFieldLength + Header^.CompressedSize;
    if Header^.LocalHeaderOffset > NewPos then
    begin
      if not BufferReady then
      begin
        SetLength(Buffer, CN_ZIP_COPY_BUFSIZE);
        BufferReady := True;
      end;
      DataPos := Header^.LocalHeaderOffset;
      Target := NewPos;
      Remaining := DataSize;
      // 目的位置不会超过来源，从前往后一块一块地挪，不会盖掉还没读到的数据
      while Remaining > 0 do
      begin
        if Remaining > Length(Buffer) then
          C := Length(Buffer)
        else
          C := Remaining;
        FOutStream.Position := DataPos;
        VerifyRead(FOutStream, Buffer[0], C);
        FOutStream.Position := Target;
        VerifyWrite(FOutStream, Buffer[0], C);
        Inc(DataPos, C);
        Inc(Target, C);
        Dec(Remaining, C);
      end;
      // 挪完再改偏移：中途出错的话，下一次 Save 还能从原来的位置重新挪
      Header^.LocalHeaderOffset := NewPos;
    end;
    Inc(NewPos, DataSize);
  end;
  FEndFileData := NewPos;
end;

procedure TCnZipWriter.Save;
var
  Header: PCnZipHeader;
  EndOfHeader: TCnZipEndOfCentralHeader;
  I: Integer;
  Sig: Cardinal;
begin
  // 条目数是 16 位的，超出了写出的归档读不回来
  if FileCount > $FFFF then
    raise ECnZipException.CreateRes(@SCnZipTooManyFiles);

  // 先把删掉的条目留下的数据挪掉，再看数据区的位置有没有超出 32 位字段
  PackFileData;
  if FEndFileData >= CN_ZIP_MAX_SIZE then
    raise ECnZipException.CreateRes(@SCnZipArchiveTooLarge);

  FOutStream.Position := FEndFileData;
  Sig := CN_SIGNATURE_CENTRALHEADER;

  for I := 0 to FileCount - 1 do
  begin
    Header := FileInfo[I];
    VerifyWrite(FOutStream, Sig, SizeOf(Sig));
    VerifyWrite(FOutStream, Header^.MadeByVersion,      Sizeof(Word));
    VerifyWrite(FOutStream, Header^.RequiredVersion,    Sizeof(Word));
    VerifyWrite(FOutStream, Header^.Flag,               Sizeof(Word));
    VerifyWrite(FOutStream, Header^.CompressionMethod,  Sizeof(Word));
    VerifyWrite(FOutStream, Header^.ModifiedDateTime,   Sizeof(Cardinal));
    VerifyWrite(FOutStream, Header^.CRC32,              Sizeof(Cardinal));
    VerifyWrite(FOutStream, Header^.CompressedSize,     Sizeof(Cardinal));
    VerifyWrite(FOutStream, Header^.UncompressedSize,   Sizeof(Cardinal));
    VerifyWrite(FOutStream, Header^.FileNameLength,     Sizeof(Word));
    VerifyWrite(FOutStream, Header^.ExtraFieldLength,   Sizeof(Word));
    VerifyWrite(FOutStream, Header^.FileCommentLength,  Sizeof(Word));
    VerifyWrite(FOutStream, Header^.DiskNumberStart,    Sizeof(Word));
    VerifyWrite(FOutStream, Header^.InternalAttributes, Sizeof(Word));
    VerifyWrite(FOutStream, Header^.ExternalAttributes, Sizeof(Cardinal));
    VerifyWrite(FOutStream, Header^.LocalHeaderOffset,  Sizeof(Cardinal));

    if Header^.FileNameLength <> 0 then
      VerifyWrite(FOutStream, Header^.FileName[1], Header^.FileNameLength);
    if Header^.ExtraFieldLength <> 0 then
      VerifyWrite(FOutStream, Header^.ExtraField[1], Header^.ExtraFieldLength);
    if Header^.FileCommentLength <> 0 then
      VerifyWrite(FOutStream, Header^.FileComment[1], Header^.FileCommentLength);
  end;

  FillChar(EndOfHeader, Sizeof(EndOfHeader), 0);
  EndOfHeader.CentralDirEntries := FileCount;
  EndOfHeader.NumEntriesThisDisk := FileCount;
  EndOfHeader.CentralDirSize := FOutStream.Position - FEndFileData;
  EndOfHeader.CentralDirOffset := FEndFileData;

  if Length(FComment) > $FFFF then
    SetLength(FComment, $FFFF);
  EndOfHeader.CommentLength := Length(FComment);

  Sig := CN_SIGNATURE_ZIPENDOFHEADER;
  VerifyWrite(FOutStream, Sig, SizeOf(Sig));
  VerifyWrite(FOutStream, EndOfHeader.DiskNumber,          SizeOf(Word));
  VerifyWrite(FOutStream, EndOfHeader.CentralDirStartDisk, SizeOf(Word));
  VerifyWrite(FOutStream, EndOfHeader.NumEntriesThisDisk,  SizeOf(Word));
  VerifyWrite(FOutStream, EndOfHeader.CentralDirEntries,   SizeOf(Word));
  VerifyWrite(FOutStream, EndOfHeader.CentralDirSize,      SizeOf(Cardinal));
  VerifyWrite(FOutStream, EndOfHeader.CentralDirOffset,    SizeOf(Cardinal));
  VerifyWrite(FOutStream, EndOfHeader.CommentLength,       SizeOf(Word));

  if EndOfHeader.CommentLength > 0 then
    VerifyWrite(FOutStream, FComment[1], EndOfHeader.CommentLength);

  // 再次 Save 时如果中央目录或注释比上一次短，文件尾会留着上一次的中央目录尾巴和旧的 EOCD，
  // 读取方从文件尾往前找会先找到旧的，整个归档就坏了。写完把流截断到当前位置
  if FOutStream.Size > FOutStream.Position then
    FOutStream.Size := FOutStream.Position;
end;

{ TCnZipCryptKeys }

function TCnZipCryptKeys.CalcDecryptByte: Byte;
var
  T: Word;
begin
  T := FKey2 or 2;
  Result := Word(T * (T xor 1)) shr 8;
end;

procedure TCnZipCryptKeys.DecryptByte(var Value: Byte);
begin
  Value := Value xor CalcDecryptByte;
  UpdateKeys(Value);
end;

procedure TCnZipCryptKeys.EncryptByte(var Value: Byte);
var
  T: Byte;
begin
  T := CalcDecryptByte;
  UpdateKeys(Value);
  Value := Value xor T;
end;

procedure TCnZipCryptKeys.InitKeys(const Password: AnsiString);
var
  I: Integer;
begin
  FKey0 := CN_KEY0_INIT;
  FKey1 := CN_KEY1_INIT;
  FKey2 := CN_KEY2_INIT;

  for I := 1 to Length(Password) do
    UpdateKeys(Ord(Password[I]));
end;

procedure TCnZipCryptKeys.UpdateKeys(C: Byte);
begin
  FKey0 := CalcCRC32Byte(FKey0, C);
  FKey1 := FKey1 + (FKey0 and $FF);
  FKey1 := FKey1 * CN_KEY_UPDATE + 1;
  FKey2 := CalcCRC32Byte(FKey2, FKey1 shr 24);
end;

procedure VerifyZipCryptHeader(Stream: TStream; Keys: TCnZipCryptKeys;
  const Header: PCnZipHeader);
var
  H: array[0..CN_ZIP_CRYPT_HEAD_SIZE - 1] of Byte;
  I: Integer;
  Pass: Boolean;
begin
  // 读出条目开头 12 字节的加密头并解密，用最后一个字节判断密码对不对
  VerifyRead(Stream, H, Sizeof(H));
  for I := 0 to CN_ZIP_CRYPT_HEAD_SIZE - 1 do
    Keys.DecryptByte(H[I]);

  Pass := H[CN_ZIP_CRYPT_HEAD_SIZE - 1] = Byte(Header^.CRC32 shr 24);
  // 带数据描述符（标志位 3）的条目写加密头时 CRC 还没算出来，规范规定这里放的是
  // 修改时间的高字节。两种都认；万一放过了一个错的密码，后面还有 CRC32 校验
  if not Pass and ((Header^.Flag and CN_DATA_DESCRIPTOR_MASK) <> 0) then
    Pass := H[CN_ZIP_CRYPT_HEAD_SIZE - 1] = Byte(Header^.ModifiedDateTime shr 8);
  if not Pass then
    raise ECnZipException.CreateRes(@SCnZipInvalidPassword);
end;

{ TCnDecryptStoredStream }

constructor TCnDecryptStoredStream.Create(AStream: TStream;
  const APassword: AnsiString; const AZipHeader: PCnZipHeader);
begin
  inherited Create;
  FStream := AStream;
  FPassword := APassword;
  FZipHeader := AZipHeader;
  FKeys := TCnZipCryptKeys.Create;
  FKeys.InitKeys(FPassword);

  VerifyZipCryptHeader(FStream, FKeys, FZipHeader);
end;

destructor TCnDecryptStoredStream.Destroy;
begin
  FZip.Free;
  FKeys.Free;
  inherited;
end;

function TCnDecryptStoredStream.Read(var Buffer; Count: Longint): Longint;
var
  P: PByte;
  I: Integer;
begin
  Result := FStream.Read(Buffer, Count);
  P := @Buffer;
  for I := 1 to Result do
  begin
    FKeys.DecryptByte(P^);
    Inc(P);
  end;
end;

function TCnDecryptStoredStream.Seek(Offset: Longint; Origin: Word): Longint;
begin
  raise ECnZipException.CreateRes(@SCnZipNotImplemented);
end;

function TCnDecryptStoredStream.Write(const Buffer; Count: Longint): Longint;
begin
  raise ECnZipException.CreateRes(@SCnZipNotImplemented);
end;

{ TCnEncryptStoredStream }

constructor TCnEncryptStoredStream.Create(OutStream: TStream;
  const APassword: AnsiString; const AZipHeader: PCnZipHeader);
var
  H: array[0..CN_ZIP_CRYPT_HEAD_SIZE - 1] of Byte;
  I: Integer;
begin
  inherited Create;
  FOutStream := OutStream;
  FPassword := APassword;
  FZipHeader := AZipHeader;
  FKeys := TCnZipCryptKeys.Create;
  FKeys.InitKeys(FPassword);

  // 加密头的前 11 个字节是随机数，最后一个字节用来给读取方校验密码。
  if not CnRandomFillBytes2(@H[0], CN_ZIP_CRYPT_HEAD_SIZE - 1) then
    raise ECnRandomAPIError.Create(SCnErrorNoSecureRandom);
  H[CN_ZIP_CRYPT_HEAD_SIZE - 1] := (FZipHeader^.CRC32 shr 24);

  // 加密并写入
  for I := 0 to CN_ZIP_CRYPT_HEAD_SIZE - 1 do
    FKeys.EncryptByte(H[I]);
  FOutStream.Write(H, Sizeof(H));
end;

destructor TCnEncryptStoredStream.Destroy;
begin
  FKeys.Free;
  inherited;
end;

function TCnEncryptStoredStream.Read(var Buffer; Count: Longint): Longint;
begin
  raise ECnZipException.CreateRes(@SCnZipNotImplemented);
end;

function TCnEncryptStoredStream.Seek(Offset: Longint;
  Origin: Word): Longint;
begin
  raise ECnZipException.CreateRes(@SCnZipNotImplemented);
end;

function TCnEncryptStoredStream.Write(const Buffer; Count: Longint): Longint;
var
  B: TBytes;
  C, I: Integer;
  P: PByte;
begin
  Result := 0;
  if Count < CN_ZIP_CRYPT_BUFSIZE then
    SetLength(B, Count)
  else
    SetLength(B, CN_ZIP_CRYPT_BUFSIZE);

  P := @Buffer;
  while Count > 0 do
  begin
    C := Length(B);
    if Count < C then
      C := Count;

    Move(P^, B[0], C);
    Inc(P, C);
    for I := 0 to C - 1 do
      FKeys.EncryptByte(B[I]);

    Result := Result + FOutStream.Write(B[0], C);
    Count := Count - C;
  end;
end;

{ TCnEncryptZipCompressStream }

constructor TCnEncryptZipCompressStream.Create(OutStream: TStream;
  const APassword: AnsiString; const AZipHeader: PCnZipHeader);
var
  H: array[0..CN_ZIP_CRYPT_HEAD_SIZE - 1] of Byte;
  I: Integer;
begin
  inherited Create;
  FOutStream := OutStream;
  FPassword := APassword;
  FZipHeader := AZipHeader;
  FKeys := TCnZipCryptKeys.Create;
  FKeys.InitKeys(FPassword);

  FZipped := TMemoryStream.Create;
{$IFDEF SUPPORT_ZLIB_WINDOWBITS}
  FZip := TCompressionStream.Create(FZipped, zcDefault, -15);
{$ELSE}
  FZip := TCompressionStream.Create(clDefault, FZipped {$IFDEF FPC}, True {$ENDIF});
{$ENDIF}

  // 加密头的前 11 个字节是随机数，最后一个字节用来给读取方校验密码。
  if not CnRandomFillBytes2(@H[0], CN_ZIP_CRYPT_HEAD_SIZE - 1) then
    raise ECnRandomAPIError.Create(SCnErrorNoSecureRandom);
  H[CN_ZIP_CRYPT_HEAD_SIZE - 1] := (FZipHeader^.CRC32 shr 24);

  // 加密并写入
  for I := 0 to CN_ZIP_CRYPT_HEAD_SIZE - 1 do
    FKeys.EncryptByte(H[I]);
  FOutStream.Write(H, Sizeof(H));
end;

destructor TCnEncryptZipCompressStream.Destroy;
var
  I, N: Integer;
  P, Q: PByte;
  Remaining: Int64;
begin
  FZip.Free;

  // FZipped 现在是压缩内容，需要加密并写出至 FOutStream：就地加密，一块一块地写出。
  // 原先逐字节加密、逐字节 Write，压不动的大文件要调用几千万次 Write；
  // 循环变量还是 Integer，压缩内容超过 2GB 就溢出了
  Q := FZipped.Memory;
  Remaining := FZipped.Size;
  while Remaining > 0 do
  begin
    if Remaining > CN_ZIP_CRYPT_BUFSIZE then
      N := CN_ZIP_CRYPT_BUFSIZE
    else
      N := Remaining;
    P := Q;
    for I := 0 to N - 1 do
    begin
      FKeys.EncryptByte(P^);
      Inc(P);
    end;
    FOutStream.Write(Q^, N);
    Inc(Q, N);
    Dec(Remaining, N);
  end;

  FZipped.Free;
  FKeys.Free;
  inherited;
end;

function TCnEncryptZipCompressStream.Read(var Buffer;
  Count: Longint): Longint;
begin
  raise ECnZipException.CreateRes(@SCnZipNotImplemented);
end;

function TCnEncryptZipCompressStream.Seek(Offset: Longint;
  Origin: Word): Longint;
begin
  raise ECnZipException.CreateRes(@SCnZipNotImplemented);
end;

function TCnEncryptZipCompressStream.Write(const Buffer;
  Count: Longint): Longint;
begin
  // 外界写入的原始内容在这里要转写进 FZip 压缩流，压缩后内容则被 FZip 写进 FZipped
  Result := FZip.Write(Buffer, Count);
end;

{ TCnDecryptZipCompressStream }

constructor TCnDecryptZipCompressStream.Create(InStream: TStream;
  const APassword: AnsiString; const AZipHeader: PCnZipHeader);
var
  I: Integer;
  P: PByte;
begin
  inherited Create;
  FInStream := InStream;
  FPassword := APassword;
  FZipHeader := AZipHeader;
  FKeys := TCnZipCryptKeys.Create;
  FKeys.InitKeys(FPassword);

  VerifyZipCryptHeader(FInStream, FKeys, FZipHeader);

  // 加密条目的压缩大小至少要装得下 12 字节的加密头，不够说明大小字段或归档已经损坏。
  // 再往下减会下溢，CopyFrom 的长度成了负数或者 40 亿：要么读不进数据，
  // 要么把后面的内容整个读进内存
  if FZipHeader^.CompressedSize < CN_ZIP_CRYPT_HEAD_SIZE then
    raise ECnZipException.CreateRes(@SCnZipErrorRead);

  // 先从 FInStream 密文流中读出内容到 FDecrypted 并解密得到压缩后内容
  FDecrypted := TMemoryStream.Create;
  FDecrypted.CopyFrom(FInStream, FZipHeader^.CompressedSize - CN_ZIP_CRYPT_HEAD_SIZE);
  P := FDecrypted.Memory;
  for I := 1 to FDecrypted.Size do
  begin
    FKeys.DecryptByte(P^);
    Inc(P);
  end;

  FDecrypted.Position := 0;
{$IFDEF SUPPORT_ZLIB_WINDOWBITS}
  FUnzip := TDecompressionStream.Create(FDecrypted, -15);
{$ELSE}
  FUnzip := TDecompressionStream.Create(FDecrypted {$IFDEF FPC}, True {$ENDIF});
{$ENDIF}
end;

destructor TCnDecryptZipCompressStream.Destroy;
begin
  FUnzip.Free;      // FUnzip 流释放时内部要访问其引用的 FDecrypted 因此必须先释放 FUnzip
  FDecrypted.Free;
  FKeys.Free;
  inherited;
end;

function TCnDecryptZipCompressStream.Read(var Buffer;
  Count: Longint): Longint;
begin
  // 外界 Read 时从 FDecrypted 读出解压缩后的内容并解密
  Result := FUnzip.Read(Buffer, Count);
end;

function TCnDecryptZipCompressStream.Seek(Offset: Longint;
  Origin: Word): Longint;
begin
  raise ECnZipException.CreateRes(@SCnZipNotImplemented);
end;

function TCnDecryptZipCompressStream.Write(const Buffer;
  Count: Longint): Longint;
begin
  raise ECnZipException.CreateRes(@SCnZipNotImplemented);
end;

initialization
  FZipCompressionHandlers := TClassList.Create;
  RegisterCompressionHandlerClass(TCnZipDefaultCompressionHandler);

finalization
  FZipCompressionHandlers.Free;

end.
