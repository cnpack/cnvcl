program SeaOrder;

{$MODE Delphi}
{$H+}
{$APPTYPE CONSOLE}

// ==================================================================
// CnSEA Elliptic Curve Point Count Tool (Command-Line)
//
// Computes #E(F_p) for y^2 = x^3 + Ax + B mod P using the
// Schoof-Elkies-Atkin (SEA) algorithm.
//
// Usage:
//   ./SeaOrder A B P       -- compute order for given curve
//   ./SeaOrder <name>      -- run a named curve (see no-argument usage list)
//   ./SeaOrder             -- run built-in tests from 48-bit through 224-bit
//   ./SeaOrder -h|--help   -- show usage and exit
//   Legacy names: secp224k1, brainpoolP224r1, 48bit ... 224bit, 256bit
//   21 named validation curves (256-bit unless noted):
//     secp256r1, secp256k1, brainpoolP256r1, brainpoolP256t1, FRP256v1,
//     SM2 (alias 256bit), SM9, GOST R 34.10-2001 CryptoPro-A/B/C,
//     GOST R 34.10-2012 256-paramSetA, GOST R 34.10-2001 gost256,
//     Curve25519, numsp256d1, BADA55-R-256, BADA55-VR-256, Fp256BN,
//     Tom-256, Vesta, ssc-256, bn254
//   Names ignore case, spaces, underscores, hyphens and dots, e.g.
//     ./SeaOrder FRP256v1
//     ./SeaOrder "GOST R 34.10-2001 CryptoPro-A"
//     ./SeaOrder gostpro-c
//
//   A, B, P are string parameters. Decimal if all digits,
//   hex if prefixed with 0x or contains non-digit characters.
//
// Modular polynomials are loaded from CnMP_*.txt files in the
// executable's directory, avoiding expensive on-the-fly computation.
// If a file is missing, it falls back to generation.
//
// Compile (macOS FPC, x86_64; 224-bit curves benefit from -O4/-CpCOREAVX2):
//   fpc -Mdelphi -Scghi -O4 -CpCOREAVX2 \
//     -Fu../../../Source/Common -Fu../../../Source/Crypto \
//     -Fi../../../Source/Common -Fi../../../Source/Crypto \
//     -XR/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX12.1.sdk \
//     -FE. SeaOrder.lpr
//   (use -O2 without -CpCOREAVX2 on non-AVX2 CPUs; check SDK path with
//    `xcodebuild -showsdks` -- see AGENTS.md section 8.2; add -dSEA_TRACE
//    to see per-L timing output)
// ==================================================================

uses
  SysUtils, Classes, Contnrs,
  CnNative, CnBigNumber, CnPrime, CnPolynomial, CnECC, CnSEA;

const
  MSecsPerDay = 86400000;

// Built-in named curves for manual validation. OrderHex is the expected
// #E(F_p) = n * h (public subgroup order times cofactor).
type
  TSeaOrderNamedCurve = record
    Name: string;
    Aliases: string;
    AHex: string;
    BHex: string;
    PHex: string;
    OrderHex: string;
    Title: string;
  end;

const
  SeaOrderNamedCurves: array[0..20] of TSeaOrderNamedCurve = (
    // 13 authoritative curves
    (Name: 'secp256r1';
     Aliases: 'NIST P-256|prime256v1|ansip256r1|nistp256|p256';
     AHex: 'FFFFFFFF00000001000000000000000000000000FFFFFFFFFFFFFFFFFFFFFFFC';
     BHex: '5AC635D8AA3A93E7B3EBBD55769886BC651D06B0CC53B0F63BCE3C3E27D2604B';
     PHex: 'FFFFFFFF00000001000000000000000000000000FFFFFFFFFFFFFFFFFFFFFFFF';
     OrderHex: 'FFFFFFFF00000000FFFFFFFFFFFFFFFFBCE6FAADA7179E84F3B9CAC2FC632551';
     Title: '256-bit secp256r1 (NIST P-256, SECG)'),
    (Name: 'secp256k1';
     Aliases: '';
     AHex: '0';
     BHex: '7';
     PHex: 'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEFFFFFC2F';
     OrderHex: 'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEBAAEDCE6AF48A03BBFD25E8CD0364141';
     Title: '256-bit secp256k1 (SECG)'),
    (Name: 'brainpoolP256r1';
     Aliases: 'bp256r1';
     AHex: '7D5A0975FC2C3057EEF67530417AFFE7FB8055C126DC5C6CE94A4B44F330B5D9';
     BHex: '26DC5C6CE94A4B44F330B5D9BBD77CBF958416295CF7E1CE6BCCDC18FF8C07B6';
     PHex: 'A9FB57DBA1EEA9BC3E660A909D838D726E3BF623D52620282013481D1F6E5377';
     OrderHex: 'A9FB57DBA1EEA9BC3E660A909D838D718C397AA3B561A6F7901E0E82974856A7';
     Title: '256-bit brainpoolP256r1 (RFC 5639 / 6932)'),
    (Name: 'brainpoolP256t1';
     Aliases: 'bp256t1';
     AHex: 'A9FB57DBA1EEA9BC3E660A909D838D726E3BF623D52620282013481D1F6E5374';
     BHex: '662C61C430D84EA4FE66A7733D0B76B7BF93EBC4AF2F49256AE58101FEE92B04';
     PHex: 'A9FB57DBA1EEA9BC3E660A909D838D726E3BF623D52620282013481D1F6E5377';
     OrderHex: 'A9FB57DBA1EEA9BC3E660A909D838D718C397AA3B561A6F7901E0E82974856A7';
     Title: '256-bit brainpoolP256t1 (RFC 5639)'),
    (Name: 'FRP256v1';
     Aliases: '';
     AHex: 'F1FD178C0B3AD58F10126DE8CE42435B3961ADBCABC8CA6DE8FCF353D86E9C00';
     BHex: 'EE353FCA5428A9300D4ABA754A44C00FDFEC0C9AE4B1A1803075ED967B7BB73F';
     PHex: 'F1FD178C0B3AD58F10126DE8CE42435B3961ADBCABC8CA6DE8FCF353D86E9C03';
     OrderHex: 'F1FD178C0B3AD58F10126DE8CE42435B53DC67E140D2BF941FFDD459C6D655E1';
     Title: '256-bit FRP256v1 (ANSSI)'),
    (Name: 'SM2';
     Aliases: '256bit|GM/T 0003|GB/T 32918';
     AHex: 'FFFFFFFEFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF00000000FFFFFFFFFFFFFFFC';
     BHex: '28E9FA9E9D9F5E344D5A9E4BCF6509A7F39789F515AB8F92DDBCBD414D940E93';
     PHex: 'FFFFFFFEFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF00000000FFFFFFFFFFFFFFFF';
     OrderHex: 'FFFFFFFEFFFFFFFFFFFFFFFFFFFFFFFF7203DF6B21C6052B53BBF40939D54123';
     Title: '256-bit SM2 (GM/T 0003)'),
    (Name: 'SM9';
     Aliases: 'GB/T 38635';
     AHex: '0';
     BHex: '5';
     PHex: 'B640000002A3A6F1D603AB4FF58EC74521F2934B1A7AEEDBE56F9B27E351457D';
     OrderHex: 'B640000002A3A6F1D603AB4FF58EC74449F2934B18EA8BEEE56EE19CD69ECF25';
     Title: '256-bit SM9 (GB/T 38635)'),
    (Name: 'GOST R 34.10-2001 CryptoPro-A';
     Aliases: 'gostpro-a|cryptopro-a|GOST_R_34.10-2001_CryptoPro-A|id-GostR3410-2001-CryptoPro-A';
     AHex: 'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFD94';
     BHex: 'A6';
     PHex: 'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFD97';
     OrderHex: 'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF6C611070995AD10045841B09B761B893';
     Title: '256-bit GOST R 34.10-2001 CryptoPro-A (RFC 4357)'),
    (Name: 'GOST R 34.10-2001 CryptoPro-B';
     Aliases: 'gostpro-b|cryptopro-b|GOST_R_34.10-2001_CryptoPro-B|id-GostR3410-2001-CryptoPro-B';
     AHex: '8000000000000000000000000000000000000000000000000000000000000C96';
     BHex: '3E1AF419A269A5F866A7D3C25C3DF80AE979259373FF2B182F49D4CE7E1BBC8B';
     PHex: '8000000000000000000000000000000000000000000000000000000000000C99';
     OrderHex: '800000000000000000000000000000015F700CFFF1A624E5E497161BCC8A198F';
     Title: '256-bit GOST R 34.10-2001 CryptoPro-B (RFC 4357)'),
    (Name: 'GOST R 34.10-2001 CryptoPro-C';
     Aliases: 'gostpro-c|cryptopro-c|GOST_R_34.10-2001_CryptoPro-C|id-GostR3410-2001-CryptoPro-C';
     AHex: '9B9F605F5A858107AB1EC85E6B41C8AACF846E86789051D37998F7B9022D7598';
     BHex: '805A';
     PHex: '9B9F605F5A858107AB1EC85E6B41C8AACF846E86789051D37998F7B9022D759B';
     OrderHex: '9B9F605F5A858107AB1EC85E6B41C8AA582CA3511EDDFB74F02F3A6598980BB9';
     Title: '256-bit GOST R 34.10-2001 CryptoPro-C (RFC 4357)'),
    (Name: 'GOST R 34.10-2012 256-paramSetA';
     Aliases: 'gost2012-paramseta|paramseta|gostpro-2012-a|GOST_R_34.10-2012_256-paramSetA|id-tc26-gost-3410-12-256-paramSetA';
     AHex: 'C2173F1513981673AF4892C23035A27CE25E2013BF95AA33B22C656F277E7335';
     BHex: '295F9BAE7428ED9CCC20E7C359A9D41A22FCCD9108E17BF7BA9337A6F8AE9513';
     PHex: 'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFD97';
     OrderHex: '1000000000000000000000000000000003F63377F21ED98D70456BD55B0D8319C';
     Title: '256-bit GOST R 34.10-2012 256-paramSetA (RFC 7836, h=4)'),
    (Name: 'GOST R 34.10-2001 gost256';
     Aliases: 'gost256|TestParamSet|gost256(TestParamSet)|GOST_R_34.10-2001_gost256';
     AHex: '7';
     BHex: '5FBFF498AA938CE739B8E022FBAFEF40563F6E6A3472FC2A514C0CE9DAE23B7E';
     PHex: '8000000000000000000000000000000000000000000000000000000000000431';
     OrderHex: '8000000000000000000000000000000150FE8A1892976154C59CFC193ACCF5B3';
     Title: '256-bit GOST R 34.10-2001 gost256 (RFC 5832)'),
    (Name: 'Curve25519';
     Aliases: 'X25519|RFC 7748';
     AHex: '2AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA984914A144';
     BHex: '7B425ED097B425ED097B425ED097B425ED097B425ED097B4260B5E9C7710C864';
     PHex: '7FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFED';
     OrderHex: '80000000000000000000000000000000A6F7CEF517BCE6B2C09318D2E7AE9F68';
     Title: '255-bit Curve25519 (RFC 7748, h=8)'),
    // 8 community supplementary curves
    (Name: 'numsp256d1';
     Aliases: 'NUMS';
     AHex: 'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF40';
     BHex: '25581';
     PHex: 'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF43';
     OrderHex: 'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFE43C8275EA265C6020AB20294751A825';
     Title: '256-bit numsp256d1 (NUMS)'),
    (Name: 'BADA55-R-256';
     Aliases: '';
     AHex: 'F1FD178C0B3AD58F10126DE8CE42435B3961ADBCABC8CA6DE8FCF353D86E9C00';
     BHex: 'BADA55BADA55BADA55BADA55BADA55BADA55BADA55BADA55BADA55BADA55BD48';
     PHex: 'F1FD178C0B3AD58F10126DE8CE42435B3961ADBCABC8CA6DE8FCF353D86E9C03';
     OrderHex: 'F1FD178C0B3AD58F10126DE8CE42435A1A8E3837861AA0EFA0E52AEC7379C967';
     Title: '256-bit BADA55-R-256'),
    (Name: 'BADA55-VR-256';
     Aliases: '';
     AHex: 'FFFFFFFF00000001000000000000000000000000FFFFFFFFFFFFFFFFFFFFFFFC';
     BHex: 'BADA55ECD8BBEAD3ADD6C534F92197DEB47FCEB9BE7E0E702A8D1DD56B5D0B0C';
     PHex: 'FFFFFFFF00000001000000000000000000000000FFFFFFFFFFFFFFFFFFFFFFFF';
     OrderHex: 'FFFFFFFF00000000FFFFFFFFFFFFFFFEBEDC2797003336661A49D76A903BDB91';
     Title: '256-bit BADA55-VR-256'),
    (Name: 'Fp256BN';
     Aliases: '';
     AHex: '0';
     BHex: '3';
     PHex: 'FFFFFFFFFFFCF0CD46E5F25EEE71A49F0CDC65FB12980A82D3292DDBAED33013';
     OrderHex: 'FFFFFFFFFFFCF0CD46E5F25EEE71A49E0CDC65FB1299921AF62D536CD10B500D';
     Title: '256-bit Fp256BN'),
    (Name: 'Tom-256';
     Aliases: 'tom256|ZKAttest';
     AHex: 'FFFFFFFF0000000100000000000000017E72B42B30E7317793135661B1C4B114';
     BHex: 'B441071B12F4A0366FB552F8E21ED4AC36B06ACEEB354224863E60F20219FC56';
     PHex: 'FFFFFFFF0000000100000000000000017E72B42B30E7317793135661B1C4B117';
     OrderHex: 'FFFFFFFF00000001000000000000000000000000FFFFFFFFFFFFFFFFFFFFFFFF';
     Title: '256-bit Tom-256 (ZKAttest)'),
    (Name: 'Vesta';
     Aliases: 'Pasta';
     AHex: '0';
     BHex: '5';
     PHex: '40000000000000000000000000000000224698FC0994A8DD8C46EB2100000001';
     OrderHex: '40000000000000000000000000000000224698FC094CF91B992D30ED00000001';
     Title: '255-bit Vesta (Pasta)'),
    (Name: 'ssc-256';
     Aliases: 'MIRACL';
     AHex: 'C90FDAA22168C234C4C6628B80DC1CD129024E088A67CC74020BBEA63B139C08';
     BHex: 'ADF85458A2BB4A9AAFDC5620273D3CF1D8B9C583CE2D3695A9E13641146434E1';
     PHex: 'C90FDAA22168C234C4C6628B80DC1CD129024E088A67CC74020BBEA63B139C0B';
     OrderHex: 'C90FDAA22168C234C4C6628B80DC1CD0FBEC42E940B37A88D9CAECA198A64437';
     Title: '256-bit ssc-256 (MIRACL)'),
    (Name: 'bn254';
     Aliases: 'BN254';
     AHex: '0';
     BHex: '2';
     PHex: '2523648240000001BA344D80000000086121000000000013A700000000000013';
     OrderHex: '2523648240000001BA344D8000000007FF9F800000000010A10000000000000D';
     Title: '254-bit bn254')
  );

// ------------------------------------------------------------------
// Parse a string into a TCnBigNumber.
//   "0x..." or "0X..."  -> hex (prefix stripped)
//   all digits [0-9]    -> decimal
//   otherwise           -> hex
// ------------------------------------------------------------------
procedure ParseBigNumber(BN: TCnBigNumber; const S: string);
var
  I: Integer;
  AllDigits: Boolean;
begin
  if (Length(S) >= 2) and ((Copy(S, 1, 2) = '0x') or (Copy(S, 1, 2) = '0X')) then
    BN.SetHex(Copy(S, 3, MaxInt))
  else
  begin
    AllDigits := True;
    for I := 1 to Length(S) do
      if not (S[I] in ['0'..'9']) then
      begin
        AllDigits := False;
        Break;
      end;
    if AllDigits then
      BN.SetDec(S)
    else
      BN.SetHex(S);
  end;
end;

// ------------------------------------------------------------------
// Return the directory where CnMP_*.txt files reside.
// Tries the executable directory first, then the current directory.
// ------------------------------------------------------------------
function GetModPolyDir: string;
begin
  Result := ExtractFilePath(ParamStr(0));
  if (Result = '') or not DirectoryExists(Result) then
    Result := GetCurrentDir + PathDelim;
end;

// ------------------------------------------------------------------
// Load (or generate) all modular polynomials needed for SEA on E/F_p.
//
// Iterates primes from CN_PRIME_NUMBERS_SQRT_UINT32, accumulating
// their product until it exceeds 4*sqrt(p) (Hasse bound).  For each
// prime L >= 3, loads CnMP_<L>.txt from disk; if the file is missing
// or fails to parse, falls back to CnGenerateClassicalModularPolynomial.
//
// Returns a TObjectList of TCnBigNumberBiPolynomial, one per L >= 3,
// in the same order CnSeaPointCount expects.
// ------------------------------------------------------------------
function LoadModPolys(P: TCnBigNumber; out ModPolys: TObjectList): Boolean;
var
  QMax, QMul, BQ: TCnBigNumber;
  I, L, J, SafetyBits: Integer;
  PhiL: TCnBigNumberBiPolynomial;
  SL: TStringList;
  FileName, Dir: string;
  T1, T2: TDateTime;
  LoadedCount, GeneratedCount: Integer;
begin
  Result := False;
  ModPolys := nil;
  QMax := nil; QMul := nil; BQ := nil; SL := nil;
  try
    QMax := TCnBigNumber.Create;
    QMul := TCnBigNumber.Create;
    BQ := TCnBigNumber.Create;
    SL := TStringList.Create;
    ModPolys := TObjectList.Create(True);
    Dir := GetModPolyDir;
    LoadedCount := 0;
    GeneratedCount := 0;

    // Determine the set of primes needed (same logic as CnSeaPointCount).
    // Extended threshold: product > 4*sqrt(p) * 2^SafetyBits to ensure strong Atkin
    // filtering, reducing false positives in the combine phase.
    // SafetyBits via CnSeaSafetyBits (piecewise: 0 for <=112-bit, 40 for 128-bit, etc.).
    // For fields up to 112 bit, CnSeaPointCount raises the threshold by another
    // CN_SEA_EXTRA_SAFETY_BITS when enough modular polynomials are supplied (see the
    // comment on that constant), so prepare the files for that as well.
    if not BigNumberSqrt(QMax, P) then
    begin
      Result := False;
      Exit;
    end;
    BigNumberAddWord(QMax, 1);
    BigNumberMulWord(QMax, 4);
    SafetyBits := CnSeaSafetyBits(BigNumberGetBitsCount(P));
    if BigNumberGetBitsCount(P) <= 112 then
      Inc(SafetyBits, CN_SEA_EXTRA_SAFETY_BITS);
    for J := 1 to SafetyBits do
      BigNumberShiftLeftOne(QMax, QMax);
    QMul.SetOne;
    I := Low(CN_PRIME_NUMBERS_SQRT_UINT32);

    while (BigNumberCompare(QMul, QMax) <= 0) and
          (I <= High(CN_PRIME_NUMBERS_SQRT_UINT32)) do
    begin
      L := CN_PRIME_NUMBERS_SQRT_UINT32[I];
      // Guard: stop at L=199 (max pre-computed CnMP file).
      // Beyond this, on-the-fly generation is extremely slow.
      if L > 199 then Break;
      BigNumberSetWord(BQ, L);
      if BigNumberCompare(BQ, P) <> 0 then   // skip L = P
      begin
        BigNumberMulWord(QMul, L);
        if L >= 3 then
        begin
          PhiL := TCnBigNumberBiPolynomial.Create;
          FileName := Dir + 'CnMP_' + IntToStr(L) + '.txt';
          if FileExists(FileName) then
          begin
            SL.LoadFromFile(FileName);
            if LoadModularPolynomialCoefficientsFromText(PhiL, SL) then
            begin
              ModPolys.Add(PhiL);
              Inc(LoadedCount);
              WriteLn(Format('    Loaded Phi_%d from file', [L]));
              Flush(Output);
            end
            else
            begin
              PhiL.Free;
              // Parse failed - regenerate
              T1 := Now;
              PhiL := TCnBigNumberBiPolynomial.Create;
              if CnGenerateClassicalModularPolynomial(PhiL, L) then
              begin
                ModPolys.Add(PhiL);
                Inc(GeneratedCount);
                T2 := Now;
                WriteLn(Format('    [Fallback] Generated Phi_%d (%d ms, parse failed)',
                  [L, Round((T2 - T1) * MSecsPerDay)]));
              end
              else
                PhiL.Free;
            end;
          end
          else
          begin
            // File not found - regenerate
            WriteLn(Format('    [Generating] Phi_%d (file not found, may take a while...)', [L]));
            Flush(Output);
            T1 := Now;
            if CnGenerateClassicalModularPolynomial(PhiL, L) then
            begin
              ModPolys.Add(PhiL);
              Inc(GeneratedCount);
              T2 := Now;
              WriteLn(Format('    [Fallback] Generated Phi_%d (%d ms, file not found)',
                [L, Round((T2 - T1) * MSecsPerDay)]));
            end
            else
              PhiL.Free;
          end;
        end;
      end;
      Inc(I);
    end;

    WriteLn(Format('  Modular polynomials: %d loaded from files, %d generated (L up to %d)',
      [LoadedCount, GeneratedCount, L]));
    WriteLn(Format('  Max prime L = %d, SafetyBits = %d', [L, SafetyBits]));
    Flush(Output);
    Result := True;
  finally
    SL.Free;
    BQ.Free;
    QMul.Free;
    QMax.Free;
  end;
end;

// ------------------------------------------------------------------
// Affine point on E over F_p (Inf = point at infinity)
// ------------------------------------------------------------------
type
  TAffinePoint = record
    X, Y: TCnBigNumber;
    Inf: Boolean;
  end;

procedure AffineInit(var Pt: TAffinePoint);
begin
  Pt.X := TCnBigNumber.Create;
  Pt.Y := TCnBigNumber.Create;
  Pt.Inf := True;
end;

procedure AffineFree(var Pt: TAffinePoint);
begin
  Pt.Y.Free;
  Pt.X.Free;
end;

// Res := P1 + P2 on y^2 = x^3 + A*x + B mod P (Res may alias P1 or P2)
procedure AffineAdd(var Res: TAffinePoint; const P1, P2: TAffinePoint;
  A, P: TCnBigNumber);
var
  X1, Y1, X2, Y2, T1, T2, Lam: TCnBigNumber;
begin
  if P1.Inf then
  begin
    BigNumberCopy(Res.X, P2.X);
    BigNumberCopy(Res.Y, P2.Y);
    Res.Inf := P2.Inf;
    Exit;
  end;
  if P2.Inf then
  begin
    BigNumberCopy(Res.X, P1.X);
    BigNumberCopy(Res.Y, P1.Y);
    Res.Inf := P1.Inf;
    Exit;
  end;

  X1 := TCnBigNumber.Create;
  Y1 := TCnBigNumber.Create;
  X2 := TCnBigNumber.Create;
  Y2 := TCnBigNumber.Create;
  T1 := TCnBigNumber.Create;
  T2 := TCnBigNumber.Create;
  Lam := TCnBigNumber.Create;
  try
    BigNumberCopy(X1, P1.X);
    BigNumberCopy(Y1, P1.Y);
    BigNumberCopy(X2, P2.X);
    BigNumberCopy(Y2, P2.Y);

    if BigNumberCompare(X1, X2) = 0 then
    begin
      // P + (-P) = O, and a 2-torsion point doubles to O
      if (BigNumberCompare(Y1, Y2) <> 0) or BigNumberIsZero(Y1) then
      begin
        Res.Inf := True;
        Exit;
      end;
      // Lam = (3*x^2 + A) / (2*y)
      BigNumberDirectMulMod(T1, X1, X1, P);
      BigNumberMulWordNonNegativeMod(T1, T1, 3, P);
      BigNumberAddMod(T1, T1, A, P);
      BigNumberAddMod(T2, Y1, Y1, P);
    end
    else
    begin
      // Lam = (y2 - y1) / (x2 - x1)
      BigNumberSubMod(T1, Y2, Y1, P);
      BigNumberSubMod(T2, X2, X1, P);
    end;
    if not BigNumberModularInverse(Lam, T2, P) then
      raise Exception.Create('Verification: modular inverse failed.');
    BigNumberDirectMulMod(Lam, Lam, T1, P);

    // x3 = Lam^2 - x1 - x2,  y3 = Lam*(x1 - x3) - y1
    BigNumberDirectMulMod(T1, Lam, Lam, P);
    BigNumberSubMod(T1, T1, X1, P);
    BigNumberSubMod(T1, T1, X2, P);
    BigNumberSubMod(T2, X1, T1, P);
    BigNumberDirectMulMod(T2, Lam, T2, P);
    BigNumberSubMod(T2, T2, Y1, P);
    BigNumberCopy(Res.X, T1);
    BigNumberCopy(Res.Y, T2);
    Res.Inf := False;
  finally
    Lam.Free;
    T2.Free;
    T1.Free;
    Y2.Free;
    X2.Free;
    Y1.Free;
    X1.Free;
  end;
end;

// Res := N * Pt (double and add over the hex digits of N)
procedure AffineMul(var Res: TAffinePoint; N: TCnBigNumber;
  const Pt: TAffinePoint; A, P: TCnBigNumber);
var
  Q: TAffinePoint;
  S: string;
  I, J, D: Integer;
begin
  AffineInit(Q);
  try
    Res.Inf := True;
    BigNumberCopy(Q.X, Pt.X);
    BigNumberCopy(Q.Y, Pt.Y);
    Q.Inf := Pt.Inf;
    S := UpperCase(N.ToHex);
    for I := Length(S) downto 1 do
    begin
      if S[I] in ['0'..'9'] then
        D := Ord(S[I]) - Ord('0')
      else
        D := Ord(S[I]) - Ord('A') + 10;
      for J := 0 to 3 do
      begin
        if ((D shr J) and 1) = 1 then
          AffineAdd(Res, Res, Q, A, P);
        AffineAdd(Q, Q, Q, A, P);
      end;
    end;
  finally
    AffineFree(Q);
  end;
end;

// ------------------------------------------------------------------
// Independent verification: pick affine points on E and check [N]P = O.
// Plain BigNumber arithmetic is used on purpose: TCnEcc.Load requires a
// non-zero generator and a prime order, while #E is usually composite.
// Returns True when every point tested was annihilated by N.
// ------------------------------------------------------------------
function VerifyCurveOrder(A, B, P, N: TCnBigNumber;
  NumPoints: Integer): Boolean;
var
  Pt, R: TAffinePoint;
  Rhs, Y: TCnBigNumber;
  XInt, Found, Failed: Integer;
begin
  Result := False;
  AffineInit(Pt);
  AffineInit(R);
  Rhs := TCnBigNumber.Create;
  Y := TCnBigNumber.Create;
  try
    Found := 0;
    Failed := 0;
    XInt := 0;
    while (Found < NumPoints) and (XInt <= 10000000) do
    begin
      Inc(XInt);
      Pt.X.SetInt64(XInt);
      // Rhs = x^3 + A*x + B mod P
      BigNumberDirectMulMod(Rhs, Pt.X, Pt.X, P);
      BigNumberDirectMulMod(Rhs, Rhs, Pt.X, P);
      BigNumberDirectMulMod(Y, Pt.X, A, P);
      BigNumberAddMod(Rhs, Rhs, Y, P);
      BigNumberAddMod(Rhs, Rhs, B, P);
      if Rhs.IsZero then
      begin
        Pt.Y.SetZero;
        Pt.Inf := False;
      end
      else if BigNumberSquareRootModPrime(Y, Rhs, P) then
      begin
        BigNumberCopy(Pt.Y, Y);
        Pt.Inf := False;
      end
      else
        Continue;

      Inc(Found);
      AffineMul(R, N, Pt, A, P);
      Write('    P = (' + Pt.X.ToDec + ', ' + Pt.Y.ToDec + '): [#E]P = ');
      if R.Inf then
        WriteLn('O  OK')
      else
      begin
        Inc(Failed);
        WriteLn('(' + R.X.ToDec + ', ' + R.Y.ToDec + ')  FAILED');
      end;
      Flush(Output);
    end;

    if Found = 0 then
      WriteLn('    Could not find a point on the curve for verification')
    else if Failed = 0 then
      WriteLn(Format('    VERIFIED! [#E]P = O on %d points', [Found]))
    else
      WriteLn(Format('    FAILED! [#E]P <> O on %d of %d points', [Failed, Found]));
    Result := (Found > 0) and (Failed = 0);
  finally
    Y.Free;
    Rhs.Free;
    AffineFree(R);
    AffineFree(Pt);
  end;
end;

// ------------------------------------------------------------------
// Run SEA point counting on y^2 = x^3 + Ax + B over F_p.
// Prints parameters, loads modular polynomials, runs CnSeaPointCount,
// and independently verifies the result with [#E]P = O.
// ------------------------------------------------------------------
procedure RunSEA(const AStr, BStr, PStr: string; const TestName: string;
  IsHex: Boolean; const ExpectedOrderStr: string = '');
var
  A, B, P, SeaResult, Tmp, Expected: TCnBigNumber;
  T1, T2: TDateTime;
  SeaMs, LoadMs: Int64;
  ModPolys: TObjectList;
  MaxL: Integer;
begin
  A := nil; B := nil; P := nil; SeaResult := nil; Tmp := nil; Expected := nil;
  ModPolys := nil;
  try
    A := TCnBigNumber.Create;
    B := TCnBigNumber.Create;
    P := TCnBigNumber.Create;
    SeaResult := TCnBigNumber.Create;
    Tmp := TCnBigNumber.Create;

    // Parse parameters
    if IsHex then
    begin
      A.SetHex(AStr);
      B.SetHex(BStr);
      P.SetHex(PStr);
    end
    else
    begin
      ParseBigNumber(A, AStr);
      ParseBigNumber(B, BStr);
      ParseBigNumber(P, PStr);
    end;

    if ExpectedOrderStr <> '' then
    begin
      Expected := TCnBigNumber.Create;
      Expected.SetHex(ExpectedOrderStr);
    end;

    // Validate
    if P.IsZero or P.IsNegative then
    begin
      WriteLn('  ERROR: P must be a positive prime.');
      Exit;
    end;

    // Reduce A and B mod P (SEA expects them in [0, P-1])
    BigNumberMod(Tmp, A, P);  BigNumberCopy(A, Tmp);
    BigNumberMod(Tmp, B, P);  BigNumberCopy(B, Tmp);

    WriteLn;
    WriteLn(Format('--- %s ---', [TestName]));
    WriteLn(Format('  E: y^2 = x^3 + %s*x + %s  over  F_p', [A.ToDec, B.ToDec]));
    WriteLn(Format('  p = %s', [P.ToDec]));
    WriteLn(Format('    (0x%s, %d bits)', [P.ToHex, P.GetBitsCount]));
    Flush(Output);

    // Show max required prime L
    MaxL := CnSeaMaxRequiredPrimeL(P);
    if MaxL > 0 then
      WriteLn(Format('  Max required prime L = %d', [MaxL]));
    Flush(Output);

    // Load modular polynomials from CnMP_*.txt files
    T1 := Now;
    if not LoadModPolys(P, ModPolys) then
    begin
      WriteLn('  ERROR: Failed to prepare modular polynomials.');
      Exit;
    end;
    T2 := Now;
    LoadMs := Round((T2 - T1) * MSecsPerDay);
    WriteLn(Format('  Modular polynomial preparation: %d ms', [LoadMs]));
    Flush(Output);

    // Run SEA
    T1 := Now;
    try
      if CnSeaPointCount(SeaResult, A, B, P, ModPolys) then
      begin
        T2 := Now;
        SeaMs := Round((T2 - T1) * MSecsPerDay);
        WriteLn(Format('  SEA result:   #E = %s  (%d ms)', [SeaResult.ToDec, SeaMs]));
        WriteLn(Format('           (0x%s)', [SeaResult.ToHex]));
        if Expected <> nil then
        begin
          if BigNumberCompare(SeaResult, Expected) = 0 then
            WriteLn('  Public order check: MATCH')
          else
            WriteLn(Format('  Public order check: MISMATCH! expected #E = %s (0x%s)',
              [Expected.ToDec, Expected.ToHex]));
        end;
        Flush(Output);

        // Independent verification: pick points P on E, check [#E]P = O
        WriteLn('  Verification ([#E]P = O):');
        Flush(Output);
        VerifyCurveOrder(A, B, P, SeaResult, 3);
      end
      else
      begin
        T2 := Now;
        SeaMs := Round((T2 - T1) * MSecsPerDay);
        WriteLn(Format('  SEA FAILED  (%d ms)', [SeaMs]));
      end;
    except
      on E: Exception do
      begin
        T2 := Now;
        SeaMs := Round((T2 - T1) * MSecsPerDay);
        WriteLn(Format('  SEA EXCEPTION (%d ms): %s', [SeaMs, E.Message]));
      end;
    end;
  finally
    ModPolys.Free;
    Expected.Free;
    Tmp.Free;
    SeaResult.Free;
    P.Free;
    B.Free;
    A.Free;
  end;
  Flush(Output);
end;

// ------------------------------------------------------------------
// Match a user-supplied curve name. Case, spaces, underscores,
// hyphens, dots and slashes are ignored so names like
// "GOST R 34.10-2001 CryptoPro-A", GOST_R_34.10-2001_CryptoPro-A
// and gostpro-a all resolve to the same curve.
// ------------------------------------------------------------------
function NormalizeCurveName(const S: string): string;
var
  I: Integer;
  T: string;
begin
  T := LowerCase(S);
  Result := '';
  for I := 1 to Length(T) do
    if T[I] in ['0'..'9', 'a'..'z'] then
      Result := Result + T[I];
end;

function CurveNameMatches(const InputName, Pattern: string): Boolean;
begin
  Result := NormalizeCurveName(InputName) = NormalizeCurveName(Pattern);
end;

function CurveAliasMatches(const InputName, Aliases: string): Boolean;
var
  P: Integer;
  S: string;
begin
  Result := False;
  S := Aliases;
  while S <> '' do
  begin
    P := Pos('|', S);
    if P = 0 then
    begin
      Result := CurveNameMatches(InputName, S);
      Exit;
    end;
    if CurveNameMatches(InputName, Copy(S, 1, P - 1)) then
    begin
      Result := True;
      Exit;
    end;
    S := Copy(S, P + 1, MaxInt);
  end;
end;

function TryRunOrderCurve(const InputName: string): Boolean;
var
  I: Integer;
  C: TSeaOrderNamedCurve;
begin
  Result := False;
  for I := Low(SeaOrderNamedCurves) to High(SeaOrderNamedCurves) do
  begin
    C := SeaOrderNamedCurves[I];
    if CurveNameMatches(InputName, C.Name) or
       CurveAliasMatches(InputName, C.Aliases) then
    begin
      WriteLn('Running ' + C.Name + ' test...');
      RunSEA(C.AHex, C.BHex, C.PHex, C.Title, True, C.OrderHex);
      Result := True;
      Exit;
    end;
  end;
end;

// ------------------------------------------------------------------
// Print command-line usage (also used by -h / --help).
// ------------------------------------------------------------------
procedure PrintUsage;
begin
  WriteLn('Usage: SeaOrder <A> <B> <P>');
  WriteLn('       SeaOrder <curve-name>');
  WriteLn('       SeaOrder -h | --help');
  WriteLn('  A, B: Weierstrass coefficients (decimal or hex string)');
  WriteLn('  P:    field prime (decimal or hex string)');
  WriteLn('  -h, --help: show this help and exit');
  WriteLn('  Special: SeaOrder 48bit / 64bit / 72bit / 96bit / 112bit / 128bit / 160bit / 192bit / 224bit / 256bit');
  WriteLn('           secp224k1 / brainpoolP224r1');
  WriteLn('  Named validation curves (256-bit unless noted; case/punctuation ignored):');
  WriteLn('    secp256r1 / secp256k1 / brainpoolP256r1 / brainpoolP256t1 / FRP256v1');
  WriteLn('    SM2 (alias 256bit) / SM9 / Curve25519 / numsp256d1 / Vesta');
  WriteLn('    gostpro-a / gostpro-b / gostpro-c / gost2012-paramseta / gost256');
  WriteLn('    BADA55-R-256 / BADA55-VR-256 / Fp256BN / Tom-256 / ssc-256 / bn254');
end;

function IsHelpSwitch(const S: string): Boolean;
var
  T: string;
begin
  T := LowerCase(S);
  Result := (T = '-h') or (T = '--help') or (T = 'help') or
            (T = '/?') or (T = '-?');
end;

// ------------------------------------------------------------------
// Main
// ------------------------------------------------------------------
var
  AStr, BStr, PStr: string;
begin
  WriteLn('CnSEA Elliptic Curve Point Count Tool');
  WriteLn('======================================');
  Flush(Output);

  if (ParamCount = 1) and IsHelpSwitch(ParamStr(1)) then
  begin
    PrintUsage;
    Flush(Output);
    Exit;
  end;

  if ParamCount >= 3 then
  begin
    AStr := ParamStr(1);
    BStr := ParamStr(2);
    PStr := ParamStr(3);
    WriteLn(Format('Parameters: A=%s  B=%s  P=%s', [AStr, BStr, PStr]));
    WriteLn('(decimal if all digits, hex if 0x-prefixed or non-digit chars)');
    RunSEA(AStr, BStr, PStr, 'Custom Curve', False);
  end
  else if (ParamCount = 1) and TryRunOrderCurve(ParamStr(1)) then
  begin
    // Named built-in curve already handled.
  end
  else if (ParamCount = 1) and (LowerCase(ParamStr(1)) = '48bit') then
  begin
    // 48-bit CM curve: p = 16777213^2 + 38^2, a=1, b=0
    WriteLn('Running 48-bit CM curve test...');
    RunSEA('1', '0', 'FFFFFA0005AD',
      '48-bit CM: y^2 = x^3 + x, p = 16777213^2 + 38^2', True);
  end
  else if (ParamCount = 1) and (LowerCase(ParamStr(1)) = '64bit') then
  begin
    // 64-bit CM curve: p = 3037000503^2 + 88^2, a=1, b=0
    WriteLn('Running 64-bit CM curve test...');
    RunSEA('1', '0', '8000000446C99411',
      '64-bit CM: y^2 = x^3 + x, p = 3037000503^2 + 88^2', True);
  end
  else if (ParamCount = 1) and (LowerCase(ParamStr(1)) = '72bit') then
  begin
    // 72-bit CM curve: p = 55000000000^2 + 21^2, a=1, b=0
    WriteLn('Running 72-bit CM curve test...');
    RunSEA('1', '0', 'A3FC4EE0DCF4A401B9',
      '72-bit CM: y^2 = x^3 + x, p = 55000000000^2 + 21^2', True);
  end
  else if (ParamCount = 1) and (LowerCase(ParamStr(1)) = '96bit') then
  begin
    // 96-bit CM curve: p = 200000000000000^2 + 3^2, a=1, b=0
    WriteLn('Running 96-bit CM curve test...');
    RunSEA('1', '0', '813F3978F894098440000009',
      '96-bit CM: y^2 = x^3 + x, p = 200000000000000^2 + 3^2', True);
  end
  else if (ParamCount = 1) and (LowerCase(ParamStr(1)) = '112bit') then
  begin
    // secp112r1 parameters
    // p = DB7C2ABF62E35E668076BEAD208B
    // a = DB7C2ABF62E35E668076BEAD2088
    // b = 659EF8BA043916EEDE8911702B22
    WriteLn('Running secp112r1 test...');
    RunSEA('DB7C2ABF62E35E668076BEAD2088',
           '659EF8BA043916EEDE8911702B22',
           'DB7C2ABF62E35E668076BEAD208B',
           '112-bit secp112r1', True);
  end
  else if (ParamCount = 1) and (LowerCase(ParamStr(1)) = '128bit') then
  begin
    // secp128r1 parameters
    // p = FFFFFFFDFFFFFFFFFFFFFFFFFFFFFFFF
    // a = FFFFFFFDFFFFFFFFFFFFFFFFFFFFFFFC
    // b = E87579C11079F43DD824993C2CEE5ED3
    WriteLn('Running secp128r1 test...');
    WriteLn('NOTE: This may take a while. Use -dSEA_TRACE compilation');
    WriteLn('      flag to see per-L timing output.');
    RunSEA('FFFFFFFDFFFFFFFFFFFFFFFFFFFFFFFC',
           'E87579C11079F43DD824993C2CEE5ED3',
           'FFFFFFFDFFFFFFFFFFFFFFFFFFFFFFFF',
           '128-bit secp128r1', True);
  end
  else if (ParamCount = 1) and (LowerCase(ParamStr(1)) = '160bit') then
  begin
    // secp160r1 parameters (SECG SEC 2)
    // p = FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF7FFFFFFF
    // a = FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF7FFFFFFC
    // b = 1C97BEFC54BD7A8B65ACF89F81D4D4ADC565FA45
    WriteLn('Running secp160r1 test...');
    WriteLn('NOTE: This may take a while. Use -dSEA_TRACE compilation');
    WriteLn('      flag to see per-L timing output.');
    RunSEA('FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF7FFFFFFC',
           '1C97BEFC54BD7A8B65ACF89F81D4D4ADC565FA45',
           'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF7FFFFFFF',
           '160-bit secp160r1', True);
  end
  else if (ParamCount = 1) and (LowerCase(ParamStr(1)) = '192bit') then
  begin
    // secp192r1 parameters (NIST P-192 / SEC 2)
    // p = FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEFFFFFFFFFFFFFFFF
    // a = FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEFFFFFFFFFFFFFFFC
    // b = 64210519E59C80E70FA7E9AB72243049FEB8DEECC146B9B1
    WriteLn('Running secp192r1 test...');
    WriteLn('NOTE: This may take a while. Use -dSEA_TRACE compilation');
    WriteLn('      flag to see per-L timing output.');
    RunSEA('FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEFFFFFFFFFFFFFFFC',
           '64210519E59C80E70FA7E9AB72243049FEB8DEECC146B9B1',
           'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEFFFFFFFFFFFFFFFF',
           '192-bit secp192r1', True);
  end
  else if (ParamCount = 1) and (LowerCase(ParamStr(1)) = '224bit') then
  begin
    // secp224r1 parameters (NIST P-224 / SEC 2)
    // p = FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF000000000000000000000001
    // a = FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEFFFFFFFFFFFFFFFFFFFFFFFE
    // b = B4050A850C04B3ABF54132565044B0B7D7BFD8BA270B39432355FFB4
    WriteLn('Running secp224r1 test...');
    WriteLn('NOTE: This may take a while. Use -dSEA_TRACE compilation');
    WriteLn('      flag to see per-L timing output.');
    RunSEA('FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEFFFFFFFFFFFFFFFFFFFFFFFE',
           'B4050A850C04B3ABF54132565044B0B7D7BFD8BA270B39432355FFB4',
           'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF000000000000000000000001',
           '224-bit secp224r1', True);
  end
  else if (ParamCount = 1) and (LowerCase(ParamStr(1)) = 'secp224k1') then
  begin
    // SEC 2 secp224k1 parameters
    // p = FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEFFFFE56D
    // a = 0, b = 5
    WriteLn('Running secp224k1 test...');
    RunSEA('0',
           '5',
           'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEFFFFE56D',
           '224-bit secp224k1', True);
  end
  else if (ParamCount = 1) and (LowerCase(ParamStr(1)) = 'brainpoolp224r1') then
  begin
    // RFC 5639 brainpoolP224r1 parameters
    // p = D7C134AA264366862A18302575D1D787B09F075797DA89F57EC8C0FF
    // a = 68A5E62CA9CE6C1C299803A6C1530B514E182AD8B0042A59CAD29F43
    // b = 2580F63CCFE44138870713B1A92369E33E2135D266DBB372386C400B
    WriteLn('Running brainpoolP224r1 test...');
    WriteLn('NOTE: This may take a while. Use -dSEA_TRACE compilation');
    WriteLn('      flag to see per-L timing output.');
    RunSEA('68A5E62CA9CE6C1C299803A6C1530B514E182AD8B0042A59CAD29F43',
           '2580F63CCFE44138870713B1A92369E33E2135D266DBB372386C400B',
           'D7C134AA264366862A18302575D1D787B09F075797DA89F57EC8C0FF',
           '224-bit brainpoolP224r1', True);
  end
  else
  begin
    WriteLn('No parameters. Running built-in test cases from 48-bit to 224-bit.');
    PrintUsage;
    WriteLn;

    // 48-bit CM curve: p = 16777213^2 + 38^2, a=1, b=0
    RunSEA('1', '0', 'FFFFFA0005AD',
      '48-bit CM: y^2 = x^3 + x, p = 16777213^2 + 38^2', True);

    // 64-bit CM curve: p = 3037000503^2 + 88^2, a=1, b=0
    RunSEA('1', '0', '8000000446C99411',
      '64-bit CM: y^2 = x^3 + x, p = 3037000503^2 + 88^2', True);

    // 72-bit CM curve: p = 55000000000^2 + 21^2, a=1, b=0
    RunSEA('1', '0', 'A3FC4EE0DCF4A401B9',
      '72-bit CM: y^2 = x^3 + x, p = 55000000000^2 + 21^2', True);

    // 96-bit CM curve: p = 200000000000000^2 + 3^2, a=1, b=0
    RunSEA('1', '0', '813F3978F894098440000009',
      '96-bit CM: y^2 = x^3 + x, p = 200000000000000^2 + 3^2', True);

    // secp112r1
    RunSEA('DB7C2ABF62E35E668076BEAD2088',
           '659EF8BA043916EEDE8911702B22',
           'DB7C2ABF62E35E668076BEAD208B',
           '112-bit secp112r1', True);

    // secp128r1
    RunSEA('FFFFFFFDFFFFFFFFFFFFFFFFFFFFFFFC',
           'E87579C11079F43DD824993C2CEE5ED3',
           'FFFFFFFDFFFFFFFFFFFFFFFFFFFFFFFF',
           '128-bit secp128r1', True);

    // secp160r1
    RunSEA('FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF7FFFFFFC',
           '1C97BEFC54BD7A8B65ACF89F81D4D4ADC565FA45',
           'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF7FFFFFFF',
           '160-bit secp160r1', True);

    // secp192r1
    RunSEA('FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEFFFFFFFFFFFFFFFC',
           '64210519E59C80E70FA7E9AB72243049FEB8DEECC146B9B1',
           'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEFFFFFFFFFFFFFFFF',
           '192-bit secp192r1', True);

    // secp224r1
    RunSEA('FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEFFFFFFFFFFFFFFFFFFFFFFFE',
           'B4050A850C04B3ABF54132565044B0B7D7BFD8BA270B39432355FFB4',
           'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF000000000000000000000001',
           '224-bit secp224r1', True);
  end;

  WriteLn;
  WriteLn('Done.');
end.
