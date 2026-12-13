unit ai_chatgpt_crypto_test;

{$mode objfpc}{$H+}

interface

uses fpcunit, testregistry;

type
  TChatGPTCryptoTests = class(TTestCase)
  private
    procedure ExpectFailure(const Token, Keys, ClientID, Nonce: string);
  published
    procedure PKCES256MatchesRFC7636;
    procedure RandomVerifierIsFreshAndURLSafe;
    procedure AcceptsValidRS256AndOptionalEmail;
    procedure RejectsWrongClientNonceOrMissingSubject;
    procedure RejectsWrongIssuerAndExpiredIdentity;
    procedure RejectsChangedSignatureAndInvalidKeys;
    procedure RejectsInvalidTokenWithoutDisclosingContents;
  end;

implementation

uses SysUtils, ai_chatgpt_crypto;

const
  // Synthetic claims signed offline with a disposable RSA-2048 key.
  Header = 'eyJhbGciOiJSUzI1NiIsInR5cCI6IkpXVCIsImtpZCI6ImZpeHR1cmUifQ';
  PublicKeys = '{"keys":[{"kty":"RSA","kid":"fixture","use":"sig","alg":"RS256","e":"AQAB","n":"' +
    'vbW1jj2p1lqOA2Os0Y7-zn14BcLMA4ssn6nqRdQ2VMhydrNHOjNHcFZcWb9zXas3j7SL3dJFpiSNyfK4o_213RxcaisAmrH6kmAV' +
    'HJzMjmHJl9C74NddukpLIITN5qbsOtKuxf0lVl6NWzy6Ut0z2D94Drx5dBSZAxCA8QrC6gEgnkhw4j7cq_Y0y37I1q1ltDGEK68w' +
    'ySrqEL73hT6lb3cGO6h49HxeJk_uXBQSXFWX5PB5NPrRGI2EDMhsw8acdSyZ2eSP8ugzP7Wtl2Qxp7dgJN1PZDP9L2xUyAbMRsuQ' +
    'CE9zRYHmgp1s9rWsNKOBJmjc1eJRb120NuBf3HDBmQ' + '"}]}';
  TokenOk = Header + '.' +
    'eyJpc3MiOiJodHRwczovL2F1dGgub3BlbmFpLmNvbSIsInN1YiI6InRlc3QtdXNlciIsImF1ZCI6InRlc3QtY2xpZW50Iiwibm9u' +
    'Y2UiOiJ0ZXN0LW5vbmNlIiwiZXhwIjo0MTAyNDQ0ODAwLCJlbWFpbCI6ImZha2VAZXhhbXBsZS50ZXN0In0.jD6BIR3borXuOQF9' +
    '7jVP_mlRxDjgBJmz0mJpEDqkn8ZajNhJgACytRwDuE2GJbk0HyZ6oHoqQkC7X7RDJ8QT2LkooQ2irTcTStIX4Y3clr0-8JkrrGPG' +
    '_NidwyTwUn-fI46rbOjopcyKA33h44E3V-JIvFI8D-K-azk15GX-oHSI6F4hnle_3T6BedKX1AEhtqwua65_c5dzJ2fgY_TYOnsA' +
    '1KJ-FKKUrbzxBjmjZncZbgEwAqzqnHurhJe2lyrZQ-k_LoNt1d3UtQV0oj8m_REMp9-gDnsboBLPb1sBknw1s3oXBB2lqq3tCEZm' +
    'TSdig1j1eFmBwPiOGHvylhvPfA';
  TokenWrongIssuer = Header + '.' +
    'eyJpc3MiOiJodHRwczovL2V4YW1wbGUudGVzdCIsInN1YiI6InRlc3QtdXNlciIsImF1ZCI6InRlc3QtY2xpZW50Iiwibm9uY2Ui' +
    'OiJ0ZXN0LW5vbmNlIiwiZXhwIjo0MTAyNDQ0ODAwLCJlbWFpbCI6ImZha2VAZXhhbXBsZS50ZXN0In0.SGvawr_AiZ3VAyrB86UW' +
    '8Qxx8AHwBMYd8hwCvGCTZTXz11o134kfv038jnKWszKf5AoCQvOUKS75wBOZBX6QUojV6C_wY7VWwtNow9CH-MqBGhducUzmUE5N' +
    'IVjgShxcHUkyZ5VCYBQv1wNpC9xoyQAz1kDYBAkNbYUy7ECIk82INExKrHkZGI31jpPWVyhmXoS_bDCHydfroZMpbjH6srt_nxUk' +
    'EC00l2mwDdSopCaorYhvBA9UC7mTAllz2-Wt5vuEQJCT0rBQrKCHQ-emGoRP5FSRHA7I9LN7iLN-va6NOHusVdCxOl5YJcsK1SXf' +
    'j-7PRT83rmPl5ZsLA6vUIQ';
  TokenExpired = Header + '.' +
    'eyJpc3MiOiJodHRwczovL2F1dGgub3BlbmFpLmNvbSIsInN1YiI6InRlc3QtdXNlciIsImF1ZCI6InRlc3QtY2xpZW50Iiwibm9u' +
    'Y2UiOiJ0ZXN0LW5vbmNlIiwiZXhwIjoxLCJlbWFpbCI6ImZha2VAZXhhbXBsZS50ZXN0In0.Jy7SIU1A0tux6XmILBCFRUIxzyOt' +
    'N3vQPCAt9F7vl7t_F1qGrOJTSg-iNhk5ZBkSqXKkjagNzbturqyQa_jSjgwIqRtZvLheHfgcmyN-KYg2hjV5ZT1Ghn83-O-ILnlw' +
    'JA_BsvToDWQhoE6X4chm4PnFz9rKaovNpBtdlw0Y_UpSZZdedBx42Bd2UpsEVQnuaHosSaNOYvdO8vMiZcTF4DlTaqpLU8J0EaKO' +
    'r4CKTOwpHJ34ej2d8-VL7A9RhUvp4TzPHn107vvJ-WCUfODTkg7GrEmwHSDGlM2dzPcM3sjid-GikfMxKcNSS0sZoJM1z0PC_vY4' +
    'Ete0eGPqpB12Iw';
  TokenNoSub = Header + '.' +
    'eyJpc3MiOiJodHRwczovL2F1dGgub3BlbmFpLmNvbSIsInN1YiI6IiIsImF1ZCI6InRlc3QtY2xpZW50Iiwibm9uY2UiOiJ0ZXN0' +
    'LW5vbmNlIiwiZXhwIjo0MTAyNDQ0ODAwLCJlbWFpbCI6ImZha2VAZXhhbXBsZS50ZXN0In0.TMgoh4D1HMOna_G5UzzlrlolsnZY' +
    'RXNdjuzgYEqUxfsKnQB-uRLmZWtfL67Gny9oBSt434LCd1SJ_5E8JeGYFF7sw3H56iiiVTsjUhPXq4y8VRWFU6z5QK6yjnaWwZ0h' +
    'T18KPUy7S4y0IVJUwPM8omZ0jTTmM1c0dSOd_8GMBxyaG7Tpg7O2tUIWvq45u7WvmyUPxTBvwdDtkU2h_2mx6iBpPeVA3qE_6R48' +
    'fCQ3vqpOlXGP6ckzW99b54vSAA3ihQFYrzpeL9neUnL5l1hHA6S8XWVGEA0a5lwKwj8ZRSrb-3xbB7fvyCz0JhcxWNCuAO6rXXB5' +
    'BnWe7SXIuVuUMg';
  TokenNoEmail = Header + '.' +
    'eyJpc3MiOiJodHRwczovL2F1dGgub3BlbmFpLmNvbSIsInN1YiI6InRlc3QtdXNlciIsImF1ZCI6WyJ0ZXN0LWNsaWVudCJdLCJu' +
    'b25jZSI6InRlc3Qtbm9uY2UiLCJleHAiOjQxMDI0NDQ4MDB9.nbG4lrTEUXjZHkhelUFoZmaqzik-xzIoFjRkV-VE03zRx0ksaVA' +
    'jH7woMungAPcz73XNmCu9Q6XdFtcU8QNEcEUzhnm7x-_J0IOb8Lgz2YC4I6Ra96b3yOgnuapZ0a7v5w0NUTaHFmnVJXNlestL9mr' +
    'x1VpmgdrmAoMbbZxh7GvdJANy6jOw2FAgnE7GtW9jrykzlS8Va6EZHw076wGRrE9Z8yz9Wafy_wHW7xkACA-3w61CTChws2Jkiiu' +
    'yPwc7F3ylATxOZDRaB6pGY6diDqu41EhhysQJ3HKpUfw-GaXRtuv6g9xnXoxfBnIiKjALr3iKy5LNaJXvdWsjhj9dNA';
  Client = 'test-client';
  Challenge = 'test-nonce';

procedure TChatGPTCryptoTests.ExpectFailure(const Token, Keys, ClientID, Nonce: string);
var
  Subject, Email: string;
begin
  try
    ValidateChatGPTIDToken(Token, Keys, ClientID, Nonce, Subject, Email);
    Fail('Invalid identity accepted');
  except
    on E: EChatGPTIdentityError do
    begin
      AssertEquals('', Subject);
      AssertEquals('', Email);
      AssertEquals(0, Pos('sensitive-value', E.Message));
    end;
  end;
end;

procedure TChatGPTCryptoTests.PKCES256MatchesRFC7636;
begin
  AssertEquals('E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM',
    ChatGPTChallenge('dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk'));
end;

procedure TChatGPTCryptoTests.RandomVerifierIsFreshAndURLSafe;
var
  Verifier: string;
  C: Char;
begin
  Verifier := ChatGPTRandomURL;
  AssertEquals(43, Length(Verifier));
  AssertTrue(Verifier <> ChatGPTRandomURL);
  for C in Verifier do
    AssertTrue(C in ['A'..'Z','a'..'z','0'..'9','-','_']);
end;

procedure TChatGPTCryptoTests.AcceptsValidRS256AndOptionalEmail;
var
  Subject, Email: string;
begin
  ValidateChatGPTIDToken(TokenOk, PublicKeys, Client, Challenge, Subject, Email);
  AssertEquals('test-user', Subject);
  AssertEquals('fake@example.test', Email);
  ValidateChatGPTIDToken(TokenNoEmail, PublicKeys, Client, Challenge, Subject, Email);
  AssertEquals('test-user', Subject);
  AssertEquals('', Email);
end;

procedure TChatGPTCryptoTests.RejectsWrongClientNonceOrMissingSubject;
begin
  ExpectFailure(TokenOk, PublicKeys, 'other-client', Challenge);
  ExpectFailure(TokenOk, PublicKeys, Client, 'test-Nonce');
  ExpectFailure(TokenNoSub, PublicKeys, Client, Challenge);
end;

procedure TChatGPTCryptoTests.RejectsWrongIssuerAndExpiredIdentity;
begin
  ExpectFailure(TokenWrongIssuer, PublicKeys, Client, Challenge);
  ExpectFailure(TokenExpired, PublicKeys, Client, Challenge);
end;

procedure TChatGPTCryptoTests.RejectsChangedSignatureAndInvalidKeys;
var Changed: string;
begin
  Changed := TokenOk;
  if Changed[Length(Changed)-5] = 'a' then Changed[Length(Changed)-5] := 'b'
  else Changed[Length(Changed)-5] := 'a';
  ExpectFailure(Changed, PublicKeys, Client, Challenge);
  ExpectFailure(TokenOk, StringReplace(PublicKeys, 'fixture', 'other', []), Client, Challenge);
  ExpectFailure(TokenOk, StringReplace(PublicKeys, 'RS256', 'HS256', []), Client, Challenge);
  ExpectFailure(TokenOk, StringReplace(PublicKeys, '"sig"', '"enc"', []), Client, Challenge);
  ExpectFailure(TokenOk, '{"keys":[]}', Client, Challenge);
end;

procedure TChatGPTCryptoTests.RejectsInvalidTokenWithoutDisclosingContents;
begin
  ExpectFailure('sensitive-value', PublicKeys, Client, Challenge);
  ExpectFailure(TokenOk + '.extra', PublicKeys, Client, Challenge);
  ExpectFailure(TokenOk, '{"sensitive-value" : sensitive-value}', Client, Challenge);
  ExpectFailure(TokenOk + '=', PublicKeys, Client, Challenge);
end;

initialization
  {$IFDEF MSWINDOWS}
  RegisterTest(TChatGPTCryptoTests);
  {$ENDIF}
end.
