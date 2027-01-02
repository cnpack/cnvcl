@ECHO OFF
SETLOCAL
CD /D "%~dp0"

REM ======================================================================
REM Build the Crypto test example with all Delphi versions, FPC and
REM C++Builder 5/6.
REM This script only verifies that compilation succeeds.  All compilers
REM write to the same Crypto.exe in the current directory, which is
REM overwritten by the next compiler, so no per-version EXE files are kept.
REM Compiler paths refer to cnwizards/Make/want.xml (D5/D6/D7 and
REM C++Builder paths refer to cnvcl/Package/BuildPackages.bat).
REM ======================================================================

REM Delphi command line compilers (32-bit)
SET "DCC5=C:\Program Files\Borland\Delphi5\Bin\dcc32.exe"
SET "DCC6=C:\Program Files\Borland\Delphi6\Bin\dcc32.exe"
SET "DCC7=C:\Program Files\Borland\Delphi7\Bin\dcc32.exe"
SET "DCC2005=C:\Program Files\Borland\BDS\3.0\Bin\dcc32.exe"
SET "DCC2006=C:\Program Files\Borland\BDS\4.0\Bin\dcc32.exe"
SET "DCC2007=C:\Program Files\CodeGear\RAD Studio\5.0\Bin\dcc32.exe"
SET "DCC2009=C:\Program Files\CodeGear\RAD Studio\6.0\Bin\dcc32.exe"
SET "DCC2010=C:\Program Files\Embarcadero\RAD Studio\7.0\Bin\dcc32.exe"
SET "DCCXE=C:\Program Files\Embarcadero\RAD Studio\8.0\Bin\dcc32.exe"
SET "DCCXE21=C:\Program Files\Embarcadero\RAD Studio\9.0_1\Bin\dcc32.exe"
SET "DCCXE2=C:\Program Files\Embarcadero\RAD Studio\9.0\Bin\dcc32.exe"
SET "DCCXE3=C:\Program Files\Embarcadero\RAD Studio\10.0\Bin\dcc32.exe"
SET "DCCXE4=C:\Program Files\Embarcadero\RAD Studio\11.0\Bin\dcc32.exe"
SET "DCCXE5=C:\Program Files\Embarcadero\RAD Studio\12.0\Bin\dcc32.exe"
SET "DCCXE6=C:\Program Files\Embarcadero\Studio\14.0\Bin\dcc32.exe"
SET "DCCXE7=C:\Program Files\Embarcadero\Studio\15.0\Bin\dcc32.exe"
SET "DCCXE8=C:\Program Files\Embarcadero\Studio\16.0\Bin\dcc32.exe"
SET "DCCXE81=C:\Program Files\Embarcadero\Studio\16.0_1\Bin\dcc32.exe"
SET "DCC10S=C:\Program Files\Embarcadero\Studio\17.0\Bin\dcc32.exe"
SET "DCC101B=C:\Program Files\Embarcadero\Studio\18.0\Bin\dcc32.exe"
SET "DCC102T=C:\Program Files\Embarcadero\Studio\19.0\Bin\dcc32.exe"
SET "DCC103R1=C:\Program Files\Embarcadero\Studio\20.0_1\Bin\dcc32.exe"
SET "DCC103R=C:\Program Files\Embarcadero\Studio\20.0\Bin\dcc32.exe"
SET "DCC104S1=C:\Program Files\Embarcadero\Studio\21.0_1\Bin\dcc32.exe"
SET "DCC104S=C:\Program Files\Embarcadero\Studio\21.0\Bin\dcc32.exe"
SET "DCC110A=C:\Program Files\Embarcadero\Studio\22.0\Bin\dcc32.exe"
SET "DCC120A1=C:\Program Files\Embarcadero\Studio\23.0_1\Bin\dcc32.exe"
SET "DCC120A2=C:\Program Files\Embarcadero\Studio\23.0_2\Bin\dcc32.exe"
SET "DCC120A=C:\Program Files\Embarcadero\Studio\23.0\Bin\dcc32.exe"
SET "DCC130F1=C:\Program Files\Embarcadero\Studio\37.0_1\Bin\dcc32.exe"
SET "DCC130F=C:\Program Files\Embarcadero\Studio\37.0\Bin\dcc32.exe"

REM Delphi command line compilers (64-bit)
SET "DCC104S_64=C:\Program Files\Embarcadero\Studio\21.0\Bin\dcc64.exe"
SET "DCC120A_64=C:\Program Files\Embarcadero\Studio\23.0\Bin\dcc64.exe"
SET "DCC130F1_64=C:\Program Files\Embarcadero\Studio\37.0_1\Bin\dcc64.exe"
SET "DCC130F_64=C:\Program Files\Embarcadero\Studio\37.0\Bin\dcc64.exe"

REM Unit scope names needed by Delphi XE2 and later (see Crypto.dproj and
REM cnvcl/Package/BuildPackages.bat)
SET "NSFLAG=-NSSystem;System.Win;Winapi;Vcl;Vcl.Imaging;Vcl.Touch;Vcl.Samples;Vcl.Shell;Data;Data.Win;Xml;Xml.Win;Bde;Datasnap;Datasnap.Win;Web;Web.Win;Soap;Soap.Win"

REM Free Pascal compiler and options (refer to Example/FPC/BuildFpcExamples.bat)
SET "FPC32=C:\lazarus\fpc\3.2.2\bin\i386-win32\fpc.exe"
SET "FPC_OPTIONS=-MDelphi -Scghi -O1 -gw2 -godwarfsets -gl -l -vewnhibq -Fi..\..\..\Source\Crypto -Fi..\..\..\Source\Common -Fu..\..\..\Source\Crypto -Fu..\..\..\Source\Common -Fu. -dPUREPASCAL"

REM C++Builder 5/6 build tools (bpr2mak converts the .bpr to a makefile)
SET "BCB5BIN=C:\Program Files\Borland\CBuilder5\Bin"
SET "BCB6BIN=C:\Program Files\Borland\CBuilder6\Bin"

SET /A OK_COUNT=0
SET /A SKIP_COUNT=0
SET /A FAIL_COUNT=0

CALL :BUILD_DELPHI "Delphi 5" "%DCC5%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 6" "%DCC6%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 7" "%DCC7%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 2005" "%DCC2005%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 2006" "%DCC2006%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 2007" "%DCC2007%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 2009" "%DCC2009%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 2010" "%DCC2010%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi XE" "%DCCXE%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi XE2 Update 4 or below" "%DCCXE21%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi XE2" "%DCCXE2%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi XE3" "%DCCXE3%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi XE4" "%DCCXE4%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi XE5" "%DCCXE5%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi XE6" "%DCCXE6%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi XE7" "%DCCXE7%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi XE8" "%DCCXE8%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi XE8 No Update" "%DCCXE81%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 10 Seattle" "%DCC10S%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 10.1 Berlin" "%DCC101B%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 10.2 Tokyo" "%DCC102T%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 10.3.1 Rio or below" "%DCC103R1%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 10.3 Rio" "%DCC103R%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 10.4.0 Sydney or below" "%DCC104S1%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 10.4 Sydney" "%DCC104S%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 10.4 Sydney 64-bit" "%DCC104S_64%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 11 Alexandria" "%DCC110A%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 12.1 Athens or below" "%DCC120A1%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 12.2 Athens" "%DCC120A2%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 12.3 Athens" "%DCC120A%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 12.3 Athens 64-bit" "%DCC120A_64%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 13.1 Florence or below" "%DCC130F1%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 13.1 Florence or below 64-bit" "%DCC130F1_64%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 13.2 Florence" "%DCC130F%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_DELPHI "Delphi 13.2 Florence 64-bit" "%DCC130F_64%" "%NSFLAG%" || GOTO :FAIL
CALL :BUILD_FPC "FPC 3.2.2" "%FPC32%" || GOTO :FAIL
CALL :BUILD_BCB "C++Builder 5" "%BCB5BIN%" "Crypto" || GOTO :FAIL

ECHO ============================================================
ECHO Build summary: OK=%OK_COUNT% SKIPPED=%SKIP_COUNT% FAILED=0
IF %OK_COUNT% EQU 0 (
  ECHO No compiler found. Build Crypto Example FAILED.
  PAUSE
  EXIT /B 1
)
ECHO Build Crypto Example Complete.
PAUSE
EXIT /B 0

:FAIL
ECHO ============================================================
ECHO Build summary: OK=%OK_COUNT% SKIPPED=%SKIP_COUNT% FAILED=%FAIL_COUNT%
ECHO Build Crypto Example FAILED.
PAUSE
EXIT /B 1

:BUILD_DELPHI
SET "CC_NAME=%~1"
SET "CC_PATH=%~2"
SET "CC_EXTRA=%~3"
IF NOT EXIST "%CC_PATH%" (
  ECHO [SKIP] %CC_NAME%: compiler not found: %CC_PATH%
  SET /A SKIP_COUNT+=1
  EXIT /B 0
)
ECHO ============================================================
ECHO [BUILD] %CC_NAME%: %CC_PATH%
CALL :CLEANTMP
"%CC_PATH%" %CC_EXTRA% "Crypto.dpr" < "Crypto.cfg"
IF ERRORLEVEL 1 (
  ECHO [FAIL] %CC_NAME%
  SET /A FAIL_COUNT+=1
  EXIT /B 1
)
ECHO [OK] %CC_NAME%
SET /A OK_COUNT+=1
GOTO :EOF

:BUILD_FPC
SET "CC_NAME=%~1"
SET "CC_PATH=%~2"
IF NOT EXIST "%CC_PATH%" (
  ECHO [SKIP] %CC_NAME%: compiler not found: %CC_PATH%
  SET /A SKIP_COUNT+=1
  EXIT /B 0
)
ECHO ============================================================
ECHO [BUILD] %CC_NAME%: %CC_PATH%
CALL :CLEANTMP
"%CC_PATH%" %FPC_OPTIONS% "Crypto.lpr"
IF ERRORLEVEL 1 (
  ECHO [FAIL] %CC_NAME%
  SET /A FAIL_COUNT+=1
  EXIT /B 1
)
ECHO [OK] %CC_NAME%
SET /A OK_COUNT+=1
GOTO :EOF

:BUILD_BCB
SET "CC_NAME=%~1"
SET "CC_BIN=%~2"
SET "BPR_BASE=%~3"
IF NOT EXIST "%CC_BIN%\bpr2mak.exe" (
  ECHO [SKIP] %CC_NAME%: compiler not found: %CC_BIN%\bpr2mak.exe
  SET /A SKIP_COUNT+=1
  EXIT /B 0
)
IF NOT EXIST "%CC_BIN%\make.exe" (
  ECHO [SKIP] %CC_NAME%: compiler not found: %CC_BIN%\make.exe
  SET /A SKIP_COUNT+=1
  EXIT /B 0
)
IF NOT EXIST "%BPR_BASE%.bpr" (
  ECHO [FAIL] %CC_NAME%: project file not found: %BPR_BASE%.bpr
  SET /A FAIL_COUNT+=1
  EXIT /B 1
)
REM The generated makefile expands $(BCB)\BIN tools without quotes.
REM Use the 8.3 short path so paths containing spaces (Program Files) work.
FOR %%I IN ("%CC_BIN%\..") DO SET "BCB_FULL=%%~fI"
FOR %%I IN ("%BCB_FULL%") DO SET "BCB=%%~sI"
SET "PATH=%CC_BIN%;%PATH%"
ECHO ============================================================
ECHO [BUILD] %CC_NAME%: %CC_BIN%
CALL :CLEANTMP
"%CC_BIN%\bpr2mak.exe" -t"%CC_BIN%\DEFAULT.BMK" "%BPR_BASE%.bpr" -q
IF ERRORLEVEL 1 (
  CALL :CLEANBCB
  ECHO [FAIL] %CC_NAME%: bpr2mak failed
  SET /A FAIL_COUNT+=1
  EXIT /B 1
)
SET "MAK_FILE=%BPR_BASE%.mak"
"%CC_BIN%\make.exe" -f%MAK_FILE%
IF ERRORLEVEL 1 (
  CALL :CLEANBCB
  ECHO [FAIL] %CC_NAME%: make failed
  SET /A FAIL_COUNT+=1
  EXIT /B 1
)
CALL :CLEANBCB
ECHO [OK] %CC_NAME%
SET /A OK_COUNT+=1
GOTO :EOF

REM Clean temporary build files from this directory and source directories
:CLEANTMP
  DEL /Q *.dcu 2> NUL
  DEL /Q *.hpp 2> NUL
  DEL /Q *.tds 2> NUL
  DEL /Q *.ppu 2> NUL
  DEL /Q *.o 2> NUL
  DEL /Q *.obj 2> NUL
  DEL /Q *.rsj 2> NUL
  DEL /Q *.or 2> NUL
  DEL /Q *.drc 2> NUL
  DEL /Q *.ilc 2> NUL
  DEL /Q *.ild 2> NUL
  DEL /Q *.map 2> NUL
  DEL /Q *.lib 2> NUL
  DEL /Q *.bpi 2> NUL
  DEL /Q Crypto.mak 2> NUL
  DEL /Q Crypto_CB6.mak 2> NUL
  DEL /Q Crypto.exe 2> NUL
  DEL /Q ..\..\..\Source\Common\*.dcu 2> NUL
  DEL /Q ..\..\..\Source\Crypto\*.dcu 2> NUL
  DEL /Q ..\..\..\Source\Common\*.hpp 2> NUL
  DEL /Q ..\..\..\Source\Crypto\*.hpp 2> NUL
  DEL /Q ..\..\..\Source\Common\*.tds 2> NUL
  DEL /Q ..\..\..\Source\Crypto\*.tds 2> NUL
  DEL /Q ..\..\..\Source\Common\*.ppu 2> NUL
  DEL /Q ..\..\..\Source\Crypto\*.ppu 2> NUL
  DEL /Q ..\..\..\Source\Common\*.o 2> NUL
  DEL /Q ..\..\..\Source\Crypto\*.o 2> NUL
  DEL /Q ..\..\..\Source\Common\*.obj 2> NUL
  DEL /Q ..\..\..\Source\Crypto\*.obj 2> NUL
  DEL /Q ..\..\..\Source\Common\*.rsj 2> NUL
  DEL /Q ..\..\..\Source\Crypto\*.rsj 2> NUL
  DEL /Q ..\..\..\Source\Common\*.drc 2> NUL
  DEL /Q ..\..\..\Source\Crypto\*.drc 2> NUL
  DEL /Q ..\..\..\Source\Common\*.lib 2> NUL
  DEL /Q ..\..\..\Source\Crypto\*.lib 2> NUL
  DEL /Q ..\..\..\Source\Common\*.bpi 2> NUL
  DEL /Q ..\..\..\Source\Crypto\*.bpi 2> NUL
GOTO :EOF

REM Clean C++Builder generated intermediate files
:CLEANBCB
  DEL /Q Crypto.mak 2> NUL
  DEL /Q Crypto_CB6.mak 2> NUL
  DEL /Q *.hpp 2> NUL
  DEL /Q *.tds 2> NUL
  DEL /Q *.obj 2> NUL
  DEL /Q *.dcu 2> NUL
  DEL /Q *.drc 2> NUL
  DEL /Q *.ilc 2> NUL
  DEL /Q *.ild 2> NUL
  DEL /Q *.map 2> NUL
  DEL /Q *.lib 2> NUL
  DEL /Q *.bpi 2> NUL
  DEL /Q ..\..\..\Source\Common\*.obj 2> NUL
  DEL /Q ..\..\..\Source\Crypto\*.obj 2> NUL
  DEL /Q ..\..\..\Source\Common\*.hpp 2> NUL
  DEL /Q ..\..\..\Source\Crypto\*.hpp 2> NUL
  DEL /Q ..\..\..\Source\Common\*.tds 2> NUL
  DEL /Q ..\..\..\Source\Crypto\*.tds 2> NUL
  DEL /Q ..\..\..\Source\Common\*.dcu 2> NUL
  DEL /Q ..\..\..\Source\Crypto\*.dcu 2> NUL
  DEL /Q ..\..\..\Source\Common\*.drc 2> NUL
  DEL /Q ..\..\..\Source\Crypto\*.drc 2> NUL
  DEL /Q ..\..\..\Source\Common\*.lib 2> NUL
  DEL /Q ..\..\..\Source\Crypto\*.lib 2> NUL
  DEL /Q ..\..\..\Source\Common\*.bpi 2> NUL
  DEL /Q ..\..\..\Source\Crypto\*.bpi 2> NUL
GOTO :EOF
