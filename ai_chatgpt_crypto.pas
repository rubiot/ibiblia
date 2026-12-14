unit ai_chatgpt_crypto;

{$mode objfpc}{$H+}

interface

uses SysUtils;

type
  EChatGPTIdentityError = class(Exception);

function ChatGPTRandomURL: string;
function SHA256Hex(const Data: string): string;
function ChatGPTChallenge(const Verifier: string): string;
procedure ValidateChatGPTIDToken(const IDToken, JWKS, ClientID, Nonce: string;
  out Subject, Email: string);

implementation

uses Base64, DateUtils, FPJSON, JSONParser, JSONScanner, StrUtils;

resourcestring
  SCryptoUnavailable = 'Could not use Windows cryptography for ChatGPT sign-in.';
  SInvalidIdentity = 'The ChatGPT identity could not be verified. Please sign in again.';

procedure InvalidIdentity;
begin
  raise EChatGPTIdentityError.Create(SInvalidIdentity);
end;

function EncodeURL(const Data: string): string;
begin
  Result := EncodeStringBase64(Data);
  Result := StringReplace(Result, '+', '-', [rfReplaceAll]);
  Result := StringReplace(Result, '/', '_', [rfReplaceAll]);
  while (Length(Result) > 0) and (Result[Length(Result)] = '=') do
    SetLength(Result, Length(Result) - 1);
end;

function DecodeURL(const Value: string): string;
var
  S: string;
begin
  if (Value = '') or (Length(Value) mod 4 = 1) then InvalidIdentity;
  S := StringReplace(Value, '-', '+', [rfReplaceAll]);
  S := StringReplace(S, '_', '/', [rfReplaceAll]);
  Result := DecodeStringBase64(S, True);
  if EncodeURL(Result) <> Value then InvalidIdentity;
end;

{$IFDEF MSWINDOWS}
type
  TRSAPublicHeader = packed record
    Magic, BitLength, ExponentBytes, ModulusBytes, Prime1Bytes, Prime2Bytes: Cardinal;
  end;

const
  BCRYPT_USE_SYSTEM_PREFERRED_RNG = 2;
  BCRYPT_RSAPUBLIC_MAGIC = $31415352;
  BCRYPT_PAD_PKCS1 = 2;

function BCryptGenRandom(Algorithm, Buffer: Pointer; Size, Flags: Cardinal): LongInt;
  stdcall; external 'bcrypt.dll';
function BCryptOpenAlgorithmProvider(out Algorithm: Pointer; Name, Provider: PWideChar;
  Flags: Cardinal): LongInt; stdcall; external 'bcrypt.dll';
function BCryptCloseAlgorithmProvider(Algorithm: Pointer; Flags: Cardinal): LongInt;
  stdcall; external 'bcrypt.dll';
function BCryptHash(Algorithm, Secret: Pointer; SecretSize: Cardinal; Data: Pointer;
  Size: Cardinal; Digest: Pointer; DigestSize: Cardinal): LongInt; stdcall; external 'bcrypt.dll';
function BCryptImportKeyPair(Algorithm, ImportKey: Pointer; BlobType: PWideChar;
  out Key: Pointer; Data: Pointer; Size, Flags: Cardinal): LongInt; stdcall; external 'bcrypt.dll';
function BCryptDestroyKey(Key: Pointer): LongInt; stdcall; external 'bcrypt.dll';
function BCryptVerifySignature(Key, Padding, Hash: Pointer; HashSize: Cardinal;
  Signature: Pointer; SignatureSize, Flags: Cardinal): LongInt; stdcall; external 'bcrypt.dll';

procedure CheckCrypto(Status: LongInt);
begin
  if Status < 0 then raise EChatGPTIdentityError.Create(SCryptoUnavailable);
end;

function ChatGPTRandomURL: string;
var
  Bytes: string;
begin
  SetLength(Bytes, 32);
  CheckCrypto(BCryptGenRandom(nil, Pointer(Bytes), Length(Bytes), BCRYPT_USE_SYSTEM_PREFERRED_RNG));
  Result := EncodeURL(Bytes);
end;

function SHA256(const Data: string): string;
var
  Algorithm: Pointer;
begin
  CheckCrypto(BCryptOpenAlgorithmProvider(Algorithm, 'SHA256', nil, 0));
  try
    SetLength(Result, 32);
    CheckCrypto(BCryptHash(Algorithm, nil, 0, Pointer(Data), Length(Data),
      Pointer(Result), Length(Result)));
  finally
    BCryptCloseAlgorithmProvider(Algorithm, 0);
  end;
end;

procedure CheckRS256(const Modulus, Exponent, SignedPart, Signature: string);
var
  Header: TRSAPublicHeader;
  Blob, Digest: string;
  Algorithm, Key: Pointer;
  HashName: PWideChar;
begin
  if (Length(Modulus) < 256) or (Length(Modulus) > 1024) or
    (Ord(Modulus[1]) < 128) or (Length(Signature) <> Length(Modulus)) or
    (Exponent = '') or (Length(Exponent) > 8) then InvalidIdentity;
  // CNG expects a native header followed by the two unsigned big-endian JWK integers.
  Header := Default(TRSAPublicHeader);
  Header.Magic := BCRYPT_RSAPUBLIC_MAGIC;
  Header.BitLength := 8 * Length(Modulus);
  Header.ModulusBytes := Length(Modulus);
  Header.ExponentBytes := Length(Exponent);
  SetLength(Blob, SizeOf(Header));
  Move(Header, Blob[1], SizeOf(Header));
  Blob := Blob + Exponent + Modulus;
  Digest := SHA256(SignedPart);
  CheckCrypto(BCryptOpenAlgorithmProvider(Algorithm, 'RSA', nil, 0));
  try
    if BCryptImportKeyPair(Algorithm, nil, 'RSAPUBLICBLOB', Key, Pointer(Blob),
      Length(Blob), 0) < 0 then InvalidIdentity;
    try
      // BCRYPT_PKCS1_PADDING_INFO contains a single LPCWSTR.
      HashName := 'SHA256';
      if BCryptVerifySignature(Key, @HashName, Pointer(Digest), Length(Digest),
        Pointer(Signature), Length(Signature), BCRYPT_PAD_PKCS1) <> 0 then InvalidIdentity;
    finally
      BCryptDestroyKey(Key);
    end;
  finally
    BCryptCloseAlgorithmProvider(Algorithm, 0);
  end;
end;
{$ELSE}
function ChatGPTRandomURL: string;
begin
  raise EChatGPTIdentityError.Create(SCryptoUnavailable);
end;

function SHA256(const Data: string): string;
begin
  raise EChatGPTIdentityError.Create(SCryptoUnavailable);
end;

procedure CheckRS256(const Modulus, Exponent, SignedPart, Signature: string);
begin
  raise EChatGPTIdentityError.Create(SCryptoUnavailable);
end;
{$ENDIF}

function SHA256Hex(const Data: string): string;
var Digest: string; I: Integer;
begin
  Digest := SHA256(Data);
  Result := '';
  for I := 1 to Length(Digest) do Result := Result + IntToHex(Ord(Digest[I]), 2);
  Result := LowerCase(Result);
end;

function ChatGPTChallenge(const Verifier: string): string;
begin
  Result := EncodeURL(SHA256(Verifier));
end;

function ParseObject(const Data: string): TJSONObject;
var
  Parser: TJSONParser;
  Value: TJSONData;
begin
  Parser := TJSONParser.Create(Data, [joUTF8, joStrict]);
  try
    Value := Parser.Parse;
    if not (Value is TJSONObject) then
    begin
      Value.Free;
      InvalidIdentity;
    end;
    Result := TJSONObject(Value);
  finally
    Parser.Free;
  end;
end;

function RequiredText(Obj: TJSONObject; const Name: string): string;
var Value: TJSONData;
begin
  Value := Obj.Find(Name, jtString);
  if Value = nil then InvalidIdentity;
  Result := Value.AsString;
  if (Trim(Result) = '') or (Pos(#0, Result) > 0) or (Pos(#13, Result) > 0) or
    (Pos(#10, Result) > 0) then InvalidIdentity;
end;

function TimeClaim(Obj: TJSONObject; const Name: string): Int64;
var Value: TJSONData;
begin
  Value := Obj.Find(Name, jtNumber);
  if (Value = nil) or not TryStrToInt64(Value.AsString, Result) then InvalidIdentity;
end;

procedure CheckSignature(Header, KeySet: TJSONObject; const SignedPart, Signature: string);
var
  Kid: string;
  I: Integer;
  Keys: TJSONArray;
  Key, Candidate: TJSONObject;
begin
  if (RequiredText(Header, 'alg') <> 'RS256') or Assigned(Header.Find('crit')) or
    Assigned(Header.Find('b64')) then InvalidIdentity;
  Kid := RequiredText(Header, 'kid');
  if not KeySet.Find('keys', Keys) then InvalidIdentity;
  Key := nil;
  for I := 0 to Keys.Count - 1 do
    if Keys.Items[I] is TJSONObject then
    begin
      Candidate := TJSONObject(Keys.Items[I]);
      if Assigned(Candidate.Find('kid', jtString)) and (Candidate.Strings['kid'] = Kid) then
      begin
        if Assigned(Key) then InvalidIdentity;
        Key := Candidate;
      end;
    end;
  if (Key = nil) or (RequiredText(Key, 'kty') <> 'RSA') or
    (Assigned(Key.Find('alg')) and (RequiredText(Key, 'alg') <> 'RS256')) or
    (Assigned(Key.Find('use')) and (RequiredText(Key, 'use') <> 'sig')) then InvalidIdentity;
  CheckRS256(DecodeURL(RequiredText(Key, 'n')), DecodeURL(RequiredText(Key, 'e')),
    SignedPart, Signature);
end;

procedure CheckClaims(Claims: TJSONObject; const ClientID, Nonce: string);
var
  Audience: TJSONData;
  Timestamp: Int64;
begin
  Audience := Claims.Find('aud');
  // Only this client is trusted, even for an array-valued audience.
  if (Audience is TJSONArray) and (Audience.Count = 1) then Audience := Audience.Items[0];
  Timestamp := DateTimeToUnix(Now, False);
  if (RequiredText(Claims, 'iss') <> 'https://auth.openai.com') or
    (Audience = nil) or (Audience.JSONType <> jtString) or (Audience.AsString <> ClientID) or
    (Assigned(Claims.Find('azp')) and (RequiredText(Claims, 'azp') <> ClientID)) or
    (RequiredText(Claims, 'nonce') <> Nonce) or (TimeClaim(Claims, 'exp') <= Timestamp) or
    (Assigned(Claims.Find('nbf')) and (TimeClaim(Claims, 'nbf') > Timestamp)) then InvalidIdentity;
end;

procedure ValidateChatGPTIDToken(const IDToken, JWKS, ClientID, Nonce: string;
  out Subject, Email: string);
var
  First, Second: SizeInt;
  Header, KeySet, Claims: TJSONObject;
  Identity, Address: string;
begin
  Subject := '';
  Email := '';
  Header := nil;
  KeySet := nil;
  Claims := nil;
  try
    try
      if (ClientID = '') or (Nonce = '') or (Length(IDToken) > 65536) or
        (Length(JWKS) > 1048576) then InvalidIdentity;
      First := Pos('.', IDToken);
      Second := PosEx('.', IDToken, First+1);
      if (First < 2) or (Second <= First+1) or (PosEx('.', IDToken, Second+1) <> 0) then
        InvalidIdentity;
      Header := ParseObject(DecodeURL(Copy(IDToken, 1, First-1)));
      KeySet := ParseObject(JWKS);
      CheckSignature(Header, KeySet, Copy(IDToken, 1, Second-1),
        DecodeURL(Copy(IDToken, Second+1, MaxInt)));
      Claims := ParseObject(DecodeURL(Copy(IDToken, First+1, Second-First-1)));
      CheckClaims(Claims, ClientID, Nonce);
      Identity := RequiredText(Claims, 'sub');
      Address := '';
      if Assigned(Claims.Find('email', jtString)) then Address := RequiredText(Claims, 'email');
      Subject := Identity;
      Email := Address;
    finally
      Header.Free;
      KeySet.Free;
      Claims.Free;
    end;
  except
    on E: EChatGPTIdentityError do raise;
    // JSON and base64 parser diagnostics can contain parts of the credential.
    on E: Exception do InvalidIdentity;
  end;
end;

end.
