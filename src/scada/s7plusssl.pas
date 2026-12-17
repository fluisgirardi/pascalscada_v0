{$i ../common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Bindings dinâmicos mínimos de OpenSSL (libssl/libcrypto) para o túnel TLS do S7CommPlus.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Expõe só o necessário para um handshake TLS 1.2/1.3 baseado em par de BIOs de memória
  (sem tocar no socket TCP diretamente - o S7CommPlus tuneliza os registros TLS dentro dos
  frames de dados do COTP, então quem envia/recebe bytes é @link(S7PlusConnection), não
  esta unit). Carrega libssl/libcrypto dinamicamente em tempo de execução (várias tentativas
  de nome, por plataforma/versão do OpenSSL), sem criar dependência de pacote de
  desenvolvimento - só exige a lib do sistema operacional presente.
}
{$ELSE}
{:
  @abstract(Minimal dynamic OpenSSL (libssl/libcrypto) bindings for the S7CommPlus TLS tunnel.)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Exposes only what's needed for a TLS 1.2/1.3 handshake driven by a memory-BIO pair
  (never touches the TCP socket directly - S7CommPlus tunnels TLS records inside COTP
  data frames, so the actual byte I/O is done by @link(S7PlusConnection), not this unit).
  Loads libssl/libcrypto dynamically at runtime (several candidate names, per platform/
  OpenSSL version), so it doesn't add a build-time dependency - only requires the OS
  library to be present.
}
{$ENDIF}
unit S7PlusSSL;

{$mode Delphi}{$H+}

interface

uses
  Classes, SysUtils, dynlibs, ctypes;

type
  PSSLCTX = Pointer;
  PSSL    = Pointer;
  PBIO    = Pointer;

const
  //-- SSL_get_error() results.
  SSL_ERROR_NONE             = 0;
  SSL_ERROR_SSL              = 1;
  SSL_ERROR_WANT_READ        = 2;
  SSL_ERROR_WANT_WRITE       = 3;
  SSL_ERROR_SYSCALL          = 5;
  SSL_ERROR_ZERO_RETURN      = 6;

  //-- Certificate verification modes.
  SSL_VERIFY_NONE            = $00;
  SSL_VERIFY_PEER            = $01;

  //-- X509_STORE_set_flags(): trust a certificate of the store even when it is not a root
  //-- (a self-signed leaf, or an intermediate, given as the only anchor).
  X509_V_FLAG_PARTIAL_CHAIN  = $80000;
  //-- SSL_get_verify_result() when the chain was verified.
  X509_V_OK                  = 0;
  //-- SSL_CTX_ctrl(): add a certificate to the chain sent along with the own one.
  SSL_CTRL_EXTRA_CHAIN_CERT  = 14;

  //-- SSL_CTX_ctrl()/SSL_ctrl() command codes actually used here.
  SSL_CTRL_SET_MIN_PROTO_VERSION = 123;
  SSL_CTRL_SET_MAX_PROTO_VERSION = 124;
  SSL_CTRL_SET_GROUPS_LIST       = 92;

  //-- Protocol version numbers (as used by SSL_CTX_ctrl SET_MIN/MAX_PROTO_VERSION).
  TLS1_2_VERSION = $0303;
  TLS1_3_VERSION = $0304;

  //-- SSL_CTX_set_options() bits used to match Siemens PLC expectations.
  SSL_OP_NO_EXTENDED_MASTER_SECRET = UInt64(1) shl 0;
  SSL_OP_NO_TICKET                 = UInt64(1) shl 14;
  SSL_OP_NO_ENCRYPT_THEN_MAC       = UInt64(1) shl 19;

  //-- BIO_ctrl() command code used to query pending bytes (BIO_ctrl_pending macro).
  BIO_CTRL_PENDING = 10;

//: Loads libssl/libcrypto (tries several candidate names/versions). Safe to call more
//: than once (reference-counted). Returns @true if both libraries and every required
//: symbol were resolved.
function S7PlusSSLLoad:Boolean;
//: Releases the libraries loaded by @link(S7PlusSSLLoad), once the last caller releases it.
procedure S7PlusSSLUnload;
//: Tells if @link(S7PlusSSLLoad) has succeeded and the bindings below are usable.
function S7PlusSSLLoaded:Boolean;
//: Human-readable reason @link(S7PlusSSLLoad) failed, for diagnostics.
function S7PlusSSLLoadError:String;

type
  //-- Named procedural types, one per bound function - assigning a raw Pointer to an
  //-- anonymous "function(...):T; cdecl;" variable via Pointer(Var):=... is ambiguous
  //-- in FPC (it tries to CALL the variable instead of casting it), so every function
  //-- pointer below needs its own named type to cast through.
  TFn_TLS_client_method = function:Pointer; cdecl;
  TFn_SSL_CTX_new = function(meth:Pointer):PSSLCTX; cdecl;
  TFn_SSL_CTX_free = procedure(ctx:PSSLCTX); cdecl;
  TFn_SSL_CTX_set_cipher_list = function(ctx:PSSLCTX; const AStr:PAnsiChar):cint; cdecl;
  TFn_SSL_CTX_set_options = function(ctx:PSSLCTX; op:UInt64):UInt64; cdecl;
  TFn_SSL_CTX_ctrl = function(ctx:PSSLCTX; cmd:cint; larg:clong; parg:Pointer):clong; cdecl;
  TFn_SSL_CTX_set_verify = procedure(ctx:PSSLCTX; mode:cint; callback:Pointer); cdecl;
  TFn_SSL_new = function(ctx:PSSLCTX):PSSL; cdecl;
  TFn_SSL_free = procedure(assl:PSSL); cdecl;
  TFn_SSL_set_bio = procedure(assl:PSSL; rbio, wbio:PBIO); cdecl;
  TFn_SSL_set_connect_state = procedure(assl:PSSL); cdecl;
  TFn_SSL_do_handshake = function(assl:PSSL):cint; cdecl;
  TFn_SSL_read = function(assl:PSSL; buf:Pointer; num:cint):cint; cdecl;
  TFn_SSL_write = function(assl:PSSL; const buf:Pointer; num:cint):cint; cdecl;
  TFn_SSL_get_error = function(assl:PSSL; ret:cint):cint; cdecl;
  TFn_SSL_export_keying_material = function(assl:PSSL; outbuf:Pointer; olen:csize_t;
                                             const alabel:PAnsiChar; llen:csize_t;
                                             context:Pointer; contextlen:csize_t;
                                             use_context:cint):cint; cdecl;
  TFn_SSL_get_version = function(assl:PSSL):PAnsiChar; cdecl;
  TFn_SSL_get_current_cipher = function(assl:PSSL):Pointer; cdecl;
  TFn_SSL_CIPHER_get_name = function(cipher:Pointer):PAnsiChar; cdecl;
  TFn_SSL_CTX_get_cert_store = function(ctx:PSSLCTX):Pointer; cdecl;
  TFn_SSL_get_verify_result = function(assl:PSSL):clong; cdecl;
  TFn_SSL_get_peer_certificate = function(assl:PSSL):Pointer; cdecl;
  TFn_SSL_get_certificate = function(assl:PSSL):Pointer; cdecl;
  TFn_SSL_CTX_use_certificate = function(ctx:PSSLCTX; x509:Pointer):cint; cdecl;
  TFn_SSL_CTX_use_PrivateKey = function(ctx:PSSLCTX; pkey:Pointer):cint; cdecl;
  TFn_SSL_CTX_check_private_key = function(ctx:PSSLCTX):cint; cdecl;
  TFn_X509_STORE_add_cert = function(store:Pointer; x509:Pointer):cint; cdecl;
  TFn_X509_STORE_set_flags = function(store:Pointer; flags:culong):cint; cdecl;
  TFn_d2i_X509 = function(a:PPointer; pp:PPByte; len:clong):Pointer; cdecl;
  TFn_i2d_X509 = function(x509:Pointer; pp:PPByte):cint; cdecl;
  TFn_X509_free = procedure(x509:Pointer); cdecl;
  TFn_X509_verify_cert_error_string = function(n:clong):PAnsiChar; cdecl;
  TFn_BIO_new_mem_buf = function(const buf:Pointer; len:cint):PBIO; cdecl;
  TFn_PEM_read_bio = function(bp:PBIO; x:PPointer; cb:Pointer; u:Pointer):Pointer; cdecl;
  TFn_EVP_PKEY_free = procedure(pkey:Pointer); cdecl;
  TFn_d2i_PKCS12 = function(a:PPointer; pp:PPByte; len:clong):Pointer; cdecl;
  TFn_PKCS12_parse = function(p12:Pointer; const pass:PAnsiChar; pkey:PPointer; cert:PPointer; ca:PPointer):cint; cdecl;
  TFn_PKCS12_free = procedure(p12:Pointer); cdecl;
  TFn_sk_num = function(st:Pointer):cint; cdecl;
  TFn_sk_value = function(st:Pointer; i:cint):Pointer; cdecl;
  TFn_sk_free = procedure(st:Pointer); cdecl;
  TFn_ERR_get_error = function:culong; cdecl;
  TFn_ERR_error_string_n = procedure(e:culong; buf:PAnsiChar; len:csize_t); cdecl;
  TFn_ERR_clear_error = procedure; cdecl;

  TFn_BIO_new = function(AType:Pointer):PBIO; cdecl;
  TFn_BIO_s_mem = function:Pointer; cdecl;
  TFn_BIO_read = function(b:PBIO; data:Pointer; len:cint):cint; cdecl;
  TFn_BIO_write = function(b:PBIO; const data:Pointer; len:cint):cint; cdecl;
  TFn_BIO_ctrl = function(bp:PBIO; cmd:cint; larg:clong; parg:Pointer):clong; cdecl;
  TFn_BIO_free = function(b:PBIO):cint; cdecl;

  //-- libcrypto - EVP digest/cipher, used for S7CommPlus legitimation (password
  //-- authentication): SHA-1/SHA-256 for password hashing/key derivation, AES-256-CBC for
  //-- the "new"-style encrypted challenge response. See S7PlusSHA1/S7PlusSHA256/
  //-- S7PlusAES256CBCEncrypt below.
  TFn_EVP_sha1 = function:Pointer; cdecl;
  TFn_EVP_sha256 = function:Pointer; cdecl;
  TFn_EVP_Digest = function(const data:Pointer; count:csize_t; md:PByte; size:pcuint;
                             mdtype:Pointer; impl_:Pointer):cint; cdecl;
  TFn_EVP_CIPHER_CTX_new = function:Pointer; cdecl;
  TFn_EVP_CIPHER_CTX_free = procedure(ctx:Pointer); cdecl;
  TFn_EVP_aes_256_cbc = function:Pointer; cdecl;
  TFn_EVP_aes_128_ecb = function:Pointer; cdecl;
  TFn_EVP_EncryptInit_ex = function(ctx:Pointer; cipher:Pointer; impl_:Pointer;
                                     const key:PByte; const iv:PByte):cint; cdecl;
  TFn_EVP_EncryptUpdate = function(ctx:Pointer; outb:PByte; outl:pcint;
                                    const inb:PByte; inl:cint):cint; cdecl;
  TFn_EVP_EncryptFinal_ex = function(ctx:Pointer; outb:PByte; outl:pcint):cint; cdecl;
  TFn_EVP_CIPHER_CTX_set_padding = function(ctx:Pointer; padding:cint):cint; cdecl;
  TFn_RAND_bytes = function(buf:PByte; num_:cint):cint; cdecl;
  TFn_HMAC = function(evp_md:Pointer; const key:Pointer; key_len:cint; const d:PByte; n:csize_t;
                       md:PByte; md_len:pcuint):PByte; cdecl;
  //-- libcrypto - elliptic curves (NIST P-256), for the PLCSIM SessionKey seed (ECIES) of
  //-- S7PlusHarpoPlcSim. See S7PlusP256Multiply below.
  TFn_EC_GROUP_new_by_curve_name = function(nid:cint):Pointer; cdecl;
  TFn_EC_GROUP_free = procedure(group:Pointer); cdecl;
  TFn_EC_POINT_new = function(group:Pointer):Pointer; cdecl;
  TFn_EC_POINT_free = procedure(point:Pointer); cdecl;
  TFn_EC_POINT_affine = function(group, point, x, y, ctx:Pointer):cint; cdecl;
  TFn_EC_POINT_mul = function(group, r, n, q, m, ctx:Pointer):cint; cdecl;
  TFn_EC_POINT_is_on_curve = function(group, point, ctx:Pointer):cint; cdecl;
  TFn_BN_bin2bn = function(const s:PByte; len:cint; ret:Pointer):Pointer; cdecl;
  TFn_BN_bn2binpad = function(a:Pointer; to_:PByte; tolen:cint):cint; cdecl;
  TFn_BN_new = function:Pointer; cdecl;
  TFn_BN_free = procedure(a:Pointer); cdecl;
  TFn_BN_CTX_new = function:Pointer; cdecl;
  TFn_BN_CTX_free = procedure(ctx:Pointer); cdecl;

var
  //-- libssl
  TLS_client_method:TFn_TLS_client_method;
  SSL_CTX_new:TFn_SSL_CTX_new;
  SSL_CTX_free:TFn_SSL_CTX_free;
  SSL_CTX_set_cipher_list:TFn_SSL_CTX_set_cipher_list;
  SSL_CTX_set_options:TFn_SSL_CTX_set_options;
  SSL_CTX_ctrl:TFn_SSL_CTX_ctrl;
  SSL_CTX_set_verify:TFn_SSL_CTX_set_verify;
  SSL_new:TFn_SSL_new;
  SSL_free:TFn_SSL_free;
  SSL_set_bio:TFn_SSL_set_bio;
  SSL_set_connect_state:TFn_SSL_set_connect_state;
  SSL_do_handshake:TFn_SSL_do_handshake;
  SSL_read:TFn_SSL_read;
  SSL_write:TFn_SSL_write;
  SSL_get_error:TFn_SSL_get_error;
  SSL_export_keying_material:TFn_SSL_export_keying_material;
  SSL_get_version:TFn_SSL_get_version;
  SSL_get_current_cipher:TFn_SSL_get_current_cipher;
  SSL_CIPHER_get_name:TFn_SSL_CIPHER_get_name;
  SSL_CTX_get_cert_store:TFn_SSL_CTX_get_cert_store;
  SSL_get_verify_result:TFn_SSL_get_verify_result;
  //(SSL_get1_peer_certificate in OpenSSL 3, SSL_get_peer_certificate before it: whichever exists)
  SSL_get_peer_certificate:TFn_SSL_get_peer_certificate;
  SSL_get_certificate:TFn_SSL_get_certificate;
  SSL_CTX_use_certificate:TFn_SSL_CTX_use_certificate;
  SSL_CTX_use_PrivateKey:TFn_SSL_CTX_use_PrivateKey;
  SSL_CTX_check_private_key:TFn_SSL_CTX_check_private_key;

  //-- libcrypto
  BIO_new:TFn_BIO_new;
  BIO_s_mem:TFn_BIO_s_mem;
  BIO_read:TFn_BIO_read;
  BIO_write:TFn_BIO_write;
  BIO_ctrl:TFn_BIO_ctrl;
  BIO_free:TFn_BIO_free;
  X509_STORE_add_cert:TFn_X509_STORE_add_cert;
  X509_STORE_set_flags:TFn_X509_STORE_set_flags;
  d2i_X509:TFn_d2i_X509;
  i2d_X509:TFn_i2d_X509;
  X509_free:TFn_X509_free;
  X509_verify_cert_error_string:TFn_X509_verify_cert_error_string;
  BIO_new_mem_buf:TFn_BIO_new_mem_buf;
  PEM_read_bio_X509:TFn_PEM_read_bio;
  PEM_read_bio_PrivateKey:TFn_PEM_read_bio;
  EVP_PKEY_free:TFn_EVP_PKEY_free;
  d2i_PKCS12:TFn_d2i_PKCS12;
  PKCS12_parse:TFn_PKCS12_parse;
  PKCS12_free:TFn_PKCS12_free;
  OPENSSL_sk_num:TFn_sk_num;
  OPENSSL_sk_value:TFn_sk_value;
  OPENSSL_sk_free:TFn_sk_free;
  ERR_get_error:TFn_ERR_get_error;
  ERR_error_string_n:TFn_ERR_error_string_n;
  ERR_clear_error:TFn_ERR_clear_error;
  EVP_sha1:TFn_EVP_sha1;
  EVP_sha256:TFn_EVP_sha256;
  EVP_Digest:TFn_EVP_Digest;
  EVP_CIPHER_CTX_new:TFn_EVP_CIPHER_CTX_new;
  EVP_CIPHER_CTX_free:TFn_EVP_CIPHER_CTX_free;
  EVP_aes_256_cbc:TFn_EVP_aes_256_cbc;
  EVP_aes_128_ecb:TFn_EVP_aes_128_ecb;
  EVP_EncryptInit_ex:TFn_EVP_EncryptInit_ex;
  EVP_EncryptUpdate:TFn_EVP_EncryptUpdate;
  EVP_EncryptFinal_ex:TFn_EVP_EncryptFinal_ex;
  EVP_CIPHER_CTX_set_padding:TFn_EVP_CIPHER_CTX_set_padding;
  RAND_bytes:TFn_RAND_bytes;
  HMAC_:TFn_HMAC;
  //(optional: a libcrypto built without EC leaves them nil and only S7PlusP256Multiply fails)
  EC_GROUP_new_by_curve_name:TFn_EC_GROUP_new_by_curve_name;
  EC_GROUP_free:TFn_EC_GROUP_free;
  EC_POINT_new:TFn_EC_POINT_new;
  EC_POINT_free:TFn_EC_POINT_free;
  EC_POINT_set_affine_coordinates:TFn_EC_POINT_affine;
  EC_POINT_get_affine_coordinates:TFn_EC_POINT_affine;
  EC_POINT_mul:TFn_EC_POINT_mul;
  EC_POINT_is_on_curve:TFn_EC_POINT_is_on_curve;
  BN_bin2bn:TFn_BN_bin2bn;
  BN_bn2binpad:TFn_BN_bn2binpad;
  BN_new:TFn_BN_new;
  BN_free:TFn_BN_free;
  BN_CTX_new:TFn_BN_CTX_new;
  BN_CTX_free:TFn_BN_CTX_free;

//: BIO_ctrl_pending() macro equivalent: how many bytes are buffered and ready to read.
function S7PlusBIOCtrlPending(b:PBIO):clong;
//: SSL_CTX_set_min_proto_version() macro equivalent.
function S7PlusSSLCtxSetMinProtoVersion(ctx:PSSLCTX; version:cint):clong;
//: SSL_CTX_set_max_proto_version() macro equivalent.
function S7PlusSSLCtxSetMaxProtoVersion(ctx:PSSLCTX; version:cint):clong;
//: SSL_CTX_set1_groups_list() macro equivalent (restricts the offered EC groups).
function S7PlusSSLCtxSet1GroupsList(ctx:PSSLCTX; const AStr:PAnsiChar):clong;

//: Puts the X.509 certificates in Certs (DER, one per item) in the trust store of the SSL context,
//: as anchors that need not be roots (a leaf or an intermediate is enough), and turns on the
//: verification of the peer. Returns how many were accepted; -1 when one of them is not a
//: certificate (nothing is trusted then, the caller must not go on).
function S7PlusSSLCtxTrustCertificates(ctx:PSSLCTX; const Certs:array of TBytes):Integer;
//: Sets the certificate this side presents when the peer asks for one (mutual TLS) and its private
//: key. Data is the PEM text (the certificate, the rest of its chain and the key, in any order; an
//: encrypted key needs Password) or the DER of a PKCS#12 file (.p12/.pfx; Password opens it). The
//: first certificate is the own one, the others go along as its chain. False, with the reason in
//: Error, when nothing usable is found, the password is wrong or the key is not the one of the
//: certificate - the caller must not go on then.
function S7PlusSSLCtxUseClientCertificate(ctx:PSSLCTX; const Data:TBytes; const Password:AnsiString;
                                          out Error:String):Boolean;
//: The certificate this side presents (the one given to S7PlusSSLCtxUseClientCertificate), in DER.
function S7PlusSSLOwnCertificateDER(assl:PSSL):TBytes;
//: The certificate the peer presented, in DER ('' bytes if none or if the library cannot say).
function S7PlusSSLPeerCertificateDER(assl:PSSL):TBytes;
//: Why the verification of the peer failed ('' when it passed or was not asked for).
function S7PlusSSLVerifyErrorText(assl:PSSL):String;

//: SHA-1 digest of Data (20 bytes), via EVP_Digest. Empty result on any failure/unloaded lib.
function S7PlusSHA1(const Data:TBytes):TBytes;
//: SHA-256 digest of Data (32 bytes), via EVP_Digest. Empty result on any failure/unloaded lib.
function S7PlusSHA256(const Data:TBytes):TBytes;
//: AES-256-CBC encryption of Plaintext (Key must be 32 bytes, IV at least 16 - only the
//: first 16 are used), with PKCS7 padding (EVP's default). Empty result on any failure.
function S7PlusAES256CBCEncrypt(const Key, IV, Plaintext:TBytes):TBytes;
//: AES-128-ECB encryption of Plaintext (Key must be 16 bytes, Plaintext a multiple of 16
//: bytes) - padding disabled (matches Python's `cryptography` ECB mode, which never pads
//: implicitly). Used by the S7CommPlus SessionKey handshake (HarpoS7-derived, see
//: session_auth/s7plusharpoaes.pas) as a building block for its own non-standard CTR mode -
//: never as a standalone cipher. Empty result on any failure.
function S7PlusAES128ECBEncrypt(const Key, Plaintext:TBytes):TBytes;
//: Count cryptographically random bytes (OpenSSL RAND_bytes) - used for the
//: SessionKey handshake's client-generated key material. Empty result on failure.
function S7PlusRandomBytes(Count:Integer):TBytes;
//: HMAC-SHA256(Key, Data) - 32 bytes. Empty result on any failure/unloaded lib.
function S7PlusHMACSHA256(const Key, Data:TBytes):TBytes;
//: Scalar*Point on NIST P-256 (secp256r1). Scalar: 32 bytes big-endian. PointXY: 64 bytes,
//: big-endian x||y, or empty for the curve's base point G. Returns the product as 64 bytes
//: x||y. Raises an Exception when OpenSSL (or its EC support) is not loaded, the point is
//: not on the curve or the product is the point at infinity.
function S7PlusP256Multiply(const Scalar, PointXY:TBytes):TBytes;

implementation

var
  SSLLib, CryptoLib:TLibHandle;
  RefCount:Integer;
  LoadError:String;
  //every connection loads and releases the libraries from its own scan thread: without it two
  //of them lost a count between them and the libraries went away under a live TLS session
  LoadCS:TRTLCriticalSection;

{$IFDEF WINDOWS}
const
  SSLNames:array[0..4] of String = ('libssl-3-x64.dll','libssl-3.dll','libssl-1_1-x64.dll','libssl-1_1.dll','ssleay32.dll');
  CryptoNames:array[0..4] of String = ('libcrypto-3-x64.dll','libcrypto-3.dll','libcrypto-1_1-x64.dll','libcrypto-1_1.dll','libeay32.dll');
{$ELSE}
  {$IFDEF DARWIN}
const
  SSLNames:array[0..2] of String = ('libssl.3.dylib','libssl.1.1.dylib','libssl.dylib');
  CryptoNames:array[0..2] of String = ('libcrypto.3.dylib','libcrypto.1.1.dylib','libcrypto.dylib');
  {$ELSE}
    {$IFDEF ANDROID}
const
  { Bundled in the APK as libssl.so / libcrypto.so (no SONAME version). }
  SSLNames:array[0..3] of String = ('libssl.so','libssl.so.3','libssl.so.1.1','ssl');
  CryptoNames:array[0..3] of String = ('libcrypto.so','libcrypto.so.3','libcrypto.so.1.1','crypto');
    {$ELSE}
const
  SSLNames:array[0..2] of String = ('libssl.so.3','libssl.so.1.1','libssl.so');
  CryptoNames:array[0..2] of String = ('libcrypto.so.3','libcrypto.so.1.1','libcrypto.so');
    {$ENDIF}
  {$ENDIF}
{$ENDIF}

function TryLoad(const Names:array of String):TLibHandle;
var
  i:Integer;
begin
  Result := NilHandle;
  for i:=0 to High(Names) do begin
    Result := LoadLibrary(Names[i]);
    if Result<>NilHandle then exit;
  end;
end;

function Bind(Lib:TLibHandle; const AName:String; out Missing:String):Pointer;
begin
  Result := GetProcedureAddress(Lib, AName);
  if (Result=nil) and (Missing='') then
    Missing := AName;
end;

function DoSSLLoad:Boolean;
var
  Missing:String;
begin
  if RefCount>0 then begin
    Inc(RefCount);
    Result := (SSLLib<>NilHandle) and (CryptoLib<>NilHandle) and (LoadError='');
    exit;
  end;

  Missing := '';
{$IFDEF ANDROID}
  { libssl SONAME depends on libcrypto — load crypto first on Android. }
  CryptoLib := TryLoad(CryptoNames);
  SSLLib    := TryLoad(SSLNames);
  if CryptoLib=NilHandle then Missing := 'libcrypto';
  if (Missing='') and (SSLLib=NilHandle) then Missing := 'libssl';
{$ELSE}
  SSLLib    := TryLoad(SSLNames);
  CryptoLib := TryLoad(CryptoNames);
  if SSLLib=NilHandle then Missing := 'libssl';
  if (Missing='') and (CryptoLib=NilHandle) then Missing := 'libcrypto';
{$ENDIF}

  if Missing<>'' then begin
    LoadError := 'Nao foi possivel carregar '+Missing+' (necessario para TLS/S7CommPlus V2+).';
    Result := false;
    exit;
  end;

  TLS_client_method          := TFn_TLS_client_method(Bind(SSLLib, 'TLS_client_method', Missing));
  SSL_CTX_new                := TFn_SSL_CTX_new(Bind(SSLLib, 'SSL_CTX_new', Missing));
  SSL_CTX_free                := TFn_SSL_CTX_free(Bind(SSLLib, 'SSL_CTX_free', Missing));
  SSL_CTX_set_cipher_list    := TFn_SSL_CTX_set_cipher_list(Bind(SSLLib, 'SSL_CTX_set_cipher_list', Missing));
  SSL_CTX_set_options        := TFn_SSL_CTX_set_options(Bind(SSLLib, 'SSL_CTX_set_options', Missing));
  SSL_CTX_ctrl               := TFn_SSL_CTX_ctrl(Bind(SSLLib, 'SSL_CTX_ctrl', Missing));
  SSL_CTX_set_verify          := TFn_SSL_CTX_set_verify(Bind(SSLLib, 'SSL_CTX_set_verify', Missing));
  SSL_new                    := TFn_SSL_new(Bind(SSLLib, 'SSL_new', Missing));
  SSL_free                    := TFn_SSL_free(Bind(SSLLib, 'SSL_free', Missing));
  SSL_set_bio                 := TFn_SSL_set_bio(Bind(SSLLib, 'SSL_set_bio', Missing));
  SSL_set_connect_state       := TFn_SSL_set_connect_state(Bind(SSLLib, 'SSL_set_connect_state', Missing));
  SSL_do_handshake           := TFn_SSL_do_handshake(Bind(SSLLib, 'SSL_do_handshake', Missing));
  SSL_read                   := TFn_SSL_read(Bind(SSLLib, 'SSL_read', Missing));
  SSL_write                  := TFn_SSL_write(Bind(SSLLib, 'SSL_write', Missing));
  SSL_get_error              := TFn_SSL_get_error(Bind(SSLLib, 'SSL_get_error', Missing));
  SSL_export_keying_material := TFn_SSL_export_keying_material(Bind(SSLLib, 'SSL_export_keying_material', Missing));
  SSL_get_version            := TFn_SSL_get_version(Bind(SSLLib, 'SSL_get_version', Missing));
  SSL_get_current_cipher     := TFn_SSL_get_current_cipher(Bind(SSLLib, 'SSL_get_current_cipher', Missing));
  SSL_CIPHER_get_name        := TFn_SSL_CIPHER_get_name(Bind(SSLLib, 'SSL_CIPHER_get_name', Missing));
  SSL_CTX_get_cert_store     := TFn_SSL_CTX_get_cert_store(Bind(SSLLib, 'SSL_CTX_get_cert_store', Missing));
  SSL_get_verify_result      := TFn_SSL_get_verify_result(Bind(SSLLib, 'SSL_get_verify_result', Missing));
  //optional: OpenSSL 3 renamed it, and only the display of the certificate the PLC presented needs it
  SSL_get_peer_certificate   := TFn_SSL_get_peer_certificate(GetProcedureAddress(SSLLib, 'SSL_get1_peer_certificate'));
  if not Assigned(SSL_get_peer_certificate) then
    SSL_get_peer_certificate := TFn_SSL_get_peer_certificate(GetProcedureAddress(SSLLib, 'SSL_get_peer_certificate'));

  SSL_get_certificate        := TFn_SSL_get_certificate(Bind(SSLLib, 'SSL_get_certificate', Missing));
  SSL_CTX_use_certificate    := TFn_SSL_CTX_use_certificate(Bind(SSLLib, 'SSL_CTX_use_certificate', Missing));
  SSL_CTX_use_PrivateKey     := TFn_SSL_CTX_use_PrivateKey(Bind(SSLLib, 'SSL_CTX_use_PrivateKey', Missing));
  SSL_CTX_check_private_key  := TFn_SSL_CTX_check_private_key(Bind(SSLLib, 'SSL_CTX_check_private_key', Missing));

  BIO_new    := TFn_BIO_new(Bind(CryptoLib, 'BIO_new', Missing));
  BIO_s_mem  := TFn_BIO_s_mem(Bind(CryptoLib, 'BIO_s_mem', Missing));
  BIO_read   := TFn_BIO_read(Bind(CryptoLib, 'BIO_read', Missing));
  BIO_write  := TFn_BIO_write(Bind(CryptoLib, 'BIO_write', Missing));
  BIO_ctrl   := TFn_BIO_ctrl(Bind(CryptoLib, 'BIO_ctrl', Missing));
  BIO_free   := TFn_BIO_free(Bind(CryptoLib, 'BIO_free', Missing));
  X509_STORE_add_cert  := TFn_X509_STORE_add_cert(Bind(CryptoLib, 'X509_STORE_add_cert', Missing));
  X509_STORE_set_flags := TFn_X509_STORE_set_flags(Bind(CryptoLib, 'X509_STORE_set_flags', Missing));
  d2i_X509             := TFn_d2i_X509(Bind(CryptoLib, 'd2i_X509', Missing));
  i2d_X509             := TFn_i2d_X509(Bind(CryptoLib, 'i2d_X509', Missing));
  X509_free            := TFn_X509_free(Bind(CryptoLib, 'X509_free', Missing));
  X509_verify_cert_error_string := TFn_X509_verify_cert_error_string(Bind(CryptoLib, 'X509_verify_cert_error_string', Missing));
  BIO_new_mem_buf      := TFn_BIO_new_mem_buf(Bind(CryptoLib, 'BIO_new_mem_buf', Missing));
  PEM_read_bio_X509    := TFn_PEM_read_bio(Bind(CryptoLib, 'PEM_read_bio_X509', Missing));
  PEM_read_bio_PrivateKey := TFn_PEM_read_bio(Bind(CryptoLib, 'PEM_read_bio_PrivateKey', Missing));
  EVP_PKEY_free        := TFn_EVP_PKEY_free(Bind(CryptoLib, 'EVP_PKEY_free', Missing));
  d2i_PKCS12           := TFn_d2i_PKCS12(Bind(CryptoLib, 'd2i_PKCS12', Missing));
  PKCS12_parse         := TFn_PKCS12_parse(Bind(CryptoLib, 'PKCS12_parse', Missing));
  PKCS12_free          := TFn_PKCS12_free(Bind(CryptoLib, 'PKCS12_free', Missing));
  OPENSSL_sk_num       := TFn_sk_num(Bind(CryptoLib, 'OPENSSL_sk_num', Missing));
  OPENSSL_sk_value     := TFn_sk_value(Bind(CryptoLib, 'OPENSSL_sk_value', Missing));
  OPENSSL_sk_free      := TFn_sk_free(Bind(CryptoLib, 'OPENSSL_sk_free', Missing));
  ERR_get_error        := TFn_ERR_get_error(Bind(CryptoLib, 'ERR_get_error', Missing));
  ERR_error_string_n   := TFn_ERR_error_string_n(Bind(CryptoLib, 'ERR_error_string_n', Missing));
  ERR_clear_error      := TFn_ERR_clear_error(Bind(CryptoLib, 'ERR_clear_error', Missing));

  EVP_sha1             := TFn_EVP_sha1(Bind(CryptoLib, 'EVP_sha1', Missing));
  EVP_sha256           := TFn_EVP_sha256(Bind(CryptoLib, 'EVP_sha256', Missing));
  EVP_Digest           := TFn_EVP_Digest(Bind(CryptoLib, 'EVP_Digest', Missing));
  EVP_CIPHER_CTX_new   := TFn_EVP_CIPHER_CTX_new(Bind(CryptoLib, 'EVP_CIPHER_CTX_new', Missing));
  EVP_CIPHER_CTX_free  := TFn_EVP_CIPHER_CTX_free(Bind(CryptoLib, 'EVP_CIPHER_CTX_free', Missing));
  EVP_aes_256_cbc      := TFn_EVP_aes_256_cbc(Bind(CryptoLib, 'EVP_aes_256_cbc', Missing));
  EVP_aes_128_ecb      := TFn_EVP_aes_128_ecb(Bind(CryptoLib, 'EVP_aes_128_ecb', Missing));
  EVP_EncryptInit_ex   := TFn_EVP_EncryptInit_ex(Bind(CryptoLib, 'EVP_EncryptInit_ex', Missing));
  EVP_EncryptUpdate    := TFn_EVP_EncryptUpdate(Bind(CryptoLib, 'EVP_EncryptUpdate', Missing));
  EVP_EncryptFinal_ex  := TFn_EVP_EncryptFinal_ex(Bind(CryptoLib, 'EVP_EncryptFinal_ex', Missing));
  EVP_CIPHER_CTX_set_padding := TFn_EVP_CIPHER_CTX_set_padding(Bind(CryptoLib, 'EVP_CIPHER_CTX_set_padding', Missing));
  RAND_bytes := TFn_RAND_bytes(Bind(CryptoLib, 'RAND_bytes', Missing));
  HMAC_ := TFn_HMAC(Bind(CryptoLib, 'HMAC', Missing));
  EC_GROUP_new_by_curve_name := TFn_EC_GROUP_new_by_curve_name(GetProcedureAddress(CryptoLib, 'EC_GROUP_new_by_curve_name'));
  EC_GROUP_free := TFn_EC_GROUP_free(GetProcedureAddress(CryptoLib, 'EC_GROUP_free'));
  EC_POINT_new := TFn_EC_POINT_new(GetProcedureAddress(CryptoLib, 'EC_POINT_new'));
  EC_POINT_free := TFn_EC_POINT_free(GetProcedureAddress(CryptoLib, 'EC_POINT_free'));
  EC_POINT_set_affine_coordinates := TFn_EC_POINT_affine(GetProcedureAddress(CryptoLib, 'EC_POINT_set_affine_coordinates'));
  EC_POINT_get_affine_coordinates := TFn_EC_POINT_affine(GetProcedureAddress(CryptoLib, 'EC_POINT_get_affine_coordinates'));
  EC_POINT_mul := TFn_EC_POINT_mul(GetProcedureAddress(CryptoLib, 'EC_POINT_mul'));
  EC_POINT_is_on_curve := TFn_EC_POINT_is_on_curve(GetProcedureAddress(CryptoLib, 'EC_POINT_is_on_curve'));
  BN_bin2bn := TFn_BN_bin2bn(GetProcedureAddress(CryptoLib, 'BN_bin2bn'));
  BN_bn2binpad := TFn_BN_bn2binpad(GetProcedureAddress(CryptoLib, 'BN_bn2binpad'));
  BN_new := TFn_BN_new(GetProcedureAddress(CryptoLib, 'BN_new'));
  BN_free := TFn_BN_free(GetProcedureAddress(CryptoLib, 'BN_free'));
  BN_CTX_new := TFn_BN_CTX_new(GetProcedureAddress(CryptoLib, 'BN_CTX_new'));
  BN_CTX_free := TFn_BN_CTX_free(GetProcedureAddress(CryptoLib, 'BN_CTX_free'));

  if Missing<>'' then begin
    LoadError := 'Simbolo OpenSSL nao encontrado: '+Missing+'.';
    FreeLibrary(SSLLib); SSLLib := NilHandle;
    FreeLibrary(CryptoLib); CryptoLib := NilHandle;
    Result := false;
    exit;
  end;

  LoadError := '';
  Inc(RefCount);
  Result := true;
end;

function S7PlusSSLLoad:Boolean;
begin
  EnterCriticalSection(LoadCS);
  try
    Result := DoSSLLoad;
  finally
    LeaveCriticalSection(LoadCS);
  end;
end;

procedure DoSSLUnload;
begin
  if RefCount<=0 then exit;
  Dec(RefCount);
  if RefCount=0 then begin
    if SSLLib<>NilHandle then begin FreeLibrary(SSLLib); SSLLib := NilHandle; end;
    if CryptoLib<>NilHandle then begin FreeLibrary(CryptoLib); CryptoLib := NilHandle; end;
  end;
end;

procedure S7PlusSSLUnload;
begin
  EnterCriticalSection(LoadCS);
  try
    DoSSLUnload;
  finally
    LeaveCriticalSection(LoadCS);
  end;
end;

function S7PlusSSLLoaded:Boolean;
begin
  EnterCriticalSection(LoadCS);
  try
    Result := (RefCount>0) and (SSLLib<>NilHandle) and (CryptoLib<>NilHandle) and (LoadError='');
  finally
    LeaveCriticalSection(LoadCS);
  end;
end;

function S7PlusSSLLoadError:String;
begin
  EnterCriticalSection(LoadCS);
  try
    Result := LoadError;
  finally
    LeaveCriticalSection(LoadCS);
  end;
end;

function S7PlusBIOCtrlPending(b:PBIO):clong;
begin
  Result := BIO_ctrl(b, BIO_CTRL_PENDING, 0, nil);
end;

function S7PlusSSLCtxSetMinProtoVersion(ctx:PSSLCTX; version:cint):clong;
begin
  Result := SSL_CTX_ctrl(ctx, SSL_CTRL_SET_MIN_PROTO_VERSION, version, nil);
end;

function S7PlusSSLCtxSetMaxProtoVersion(ctx:PSSLCTX; version:cint):clong;
begin
  Result := SSL_CTX_ctrl(ctx, SSL_CTRL_SET_MAX_PROTO_VERSION, version, nil);
end;

function S7PlusSSLCtxSet1GroupsList(ctx:PSSLCTX; const AStr:PAnsiChar):clong;
begin
  Result := SSL_CTX_ctrl(ctx, SSL_CTRL_SET_GROUPS_LIST, 0, AStr);
end;

function S7PlusSSLCtxTrustCertificates(ctx:PSSLCTX; const Certs:array of TBytes):Integer;
var
  Store, X:Pointer;
  i:Integer;
  P:PByte;
begin
  Result := -1;
  if (ctx=nil) or (not S7PlusSSLLoaded) then exit;
  Store := SSL_CTX_get_cert_store(ctx);
  if Store=nil then exit;
  for i:=0 to High(Certs) do begin
    if Length(Certs[i])=0 then exit;
    P := @Certs[i][0];
    X := d2i_X509(nil, @P, Length(Certs[i]));
    if X=nil then exit;                       //not a certificate
    X509_STORE_add_cert(Store, X);            //(an equal one already there is not an error worth stopping for)
    X509_free(X);
  end;
  X509_STORE_set_flags(Store, X509_V_FLAG_PARTIAL_CHAIN);
  SSL_CTX_set_verify(ctx, SSL_VERIFY_PEER, nil);
  Result := Length(Certs);
end;

//the text of the last OpenSSL error on the queue (and clears the queue)
function LastSSLError:String;
var
  E:culong;
  Buf:array[0..255] of AnsiChar;
begin
  Result := '';
  repeat
    E := ERR_get_error();
    if E=0 then break;
    FillChar(Buf, SizeOf(Buf), 0);
    ERR_error_string_n(E, @Buf[0], SizeOf(Buf));
    Result := String(PAnsiChar(@Buf[0]));          //the last one is the most specific
  until false;
end;

//a failure that is a wrong password says so
function PasswordHint(const Err:String):String;
var
  L:String;
begin
  L := LowerCase(Err);
  if (Pos('mac verify', L)>0) or (Pos('bad decrypt', L)>0) or (Pos('bad password', L)>0) or
     (Pos('bad_decrypt', L)>0) then
    Result := 'senha incorreta ('+Err+')'
  else
    Result := Err;
end;

function DERof(X:Pointer):TBytes;
var
  Len:cint;
  P:PByte;
begin
  SetLength(Result, 0);
  if X=nil then exit;
  Len := i2d_X509(X, nil);
  if Len<=0 then exit;
  SetLength(Result, Len);
  P := @Result[0];
  if i2d_X509(X, @P)<=0 then SetLength(Result, 0);
end;

function S7PlusSSLCtxUseClientCertificate(ctx:PSSLCTX; const Data:TBytes; const Password:AnsiString;
  out Error:String):Boolean;
var
  Bio:PBIO;
  Own, Key, X, Chain:Pointer;
  Extra:array of Pointer;
  P12:Pointer;
  P:PByte;
  Text:AnsiString;
  PassPtr:PAnsiChar;
  i, N:Integer;
  IsPEM:Boolean;

  procedure FreeAll;
  var
    q:Integer;
  begin
    if Own<>nil then X509_free(Own);
    if Key<>nil then EVP_PKEY_free(Key);
    for q:=0 to High(Extra) do X509_free(Extra[q]);
    SetLength(Extra, 0);
    Own := nil; Key := nil;
  end;

begin
  Result := false;
  Error := '';
  Own := nil; Key := nil; Chain := nil;
  SetLength(Extra, 0);
  if (ctx=nil) or (not S7PlusSSLLoaded) then begin
    Error := 'OpenSSL nao carregado';
    exit;
  end;
  if Length(Data)=0 then begin
    Error := 'certificado de cliente vazio';
    exit;
  end;
  ERR_clear_error();
  //(never nil: with no password given OpenSSL would ask for one on the console)
  PassPtr := PAnsiChar(Password);

  SetString(Text, PAnsiChar(@Data[0]), Length(Data));
  IsPEM := Pos('-----BEGIN', Text)>0;

  if IsPEM then begin
    //the certificates, first the own one and then its chain
    Bio := BIO_new_mem_buf(@Data[0], Length(Data));
    if Bio=nil then begin Error := LastSSLError; exit; end;
    repeat
      X := PEM_read_bio_X509(Bio, nil, nil, nil);
      if X=nil then break;
      if Own=nil then
        Own := X
      else begin
        SetLength(Extra, Length(Extra)+1);
        Extra[High(Extra)] := X;
      end;
    until false;
    BIO_free(Bio);
    ERR_clear_error();                  //(the end of the text is how that loop stops)
    //the key, from the same text; a password on an encrypted one
    Bio := BIO_new_mem_buf(@Data[0], Length(Data));
    if Bio=nil then begin Error := LastSSLError; FreeAll; exit; end;
    Key := PEM_read_bio_PrivateKey(Bio, nil, nil, PassPtr);
    BIO_free(Bio);
    if Key=nil then begin
      Error := PasswordHint(LastSSLError);
      if Error='' then Error := 'nenhuma chave privada no texto PEM';
      FreeAll;
      exit;
    end;
  end else begin
    //a PKCS#12 file
    P := @Data[0];
    P12 := d2i_PKCS12(nil, @P, Length(Data));
    if P12=nil then begin
      Error := 'nem PEM nem PKCS#12 valido ('+LastSSLError+')';
      exit;
    end;
    try
      if PKCS12_parse(P12, PassPtr, @Key, @Own, @Chain)<>1 then begin
        Error := PasswordHint(LastSSLError);
        if Error='' then Error := 'senha do PKCS#12 incorreta';
        Key := nil; Own := nil; Chain := nil;
        exit;
      end;
    finally
      PKCS12_free(P12);
    end;
    if Chain<>nil then begin
      N := OPENSSL_sk_num(Chain);
      for i:=0 to N-1 do begin
        X := OPENSSL_sk_value(Chain, i);
        SetLength(Extra, Length(Extra)+1);
        Extra[High(Extra)] := X;        //(ours now: only the stack is freed)
      end;
      OPENSSL_sk_free(Chain);
    end;
  end;

  if Own=nil then begin
    Error := 'nenhum certificado em PEM/PKCS#12';
    FreeAll;
    exit;
  end;
  if (SSL_CTX_use_certificate(ctx, Own)<>1) or (SSL_CTX_use_PrivateKey(ctx, Key)<>1) then begin
    Error := LastSSLError;
    //(OpenSSL 3 checks the pair already when the key is set)
    if Pos('mismatch', LowerCase(Error))>0 then
      Error := 'a chave privada nao e a do certificado ('+Error+')';
    FreeAll;
    exit;
  end;
  if SSL_CTX_check_private_key(ctx)<>1 then begin
    Error := 'a chave privada nao e a do certificado ('+LastSSLError+')';
    FreeAll;
    exit;
  end;
  //(the context keeps its own reference of the certificate and of the key)
  for i:=0 to High(Extra) do
    if SSL_CTX_ctrl(ctx, SSL_CTRL_EXTRA_CHAIN_CERT, 0, Extra[i])=1 then
      Extra[i] := nil                   //taken: the context owns it now
    else
      X509_free(Extra[i]);
  SetLength(Extra, 0);
  X509_free(Own);
  EVP_PKEY_free(Key);
  Result := true;
end;

function S7PlusSSLOwnCertificateDER(assl:PSSL):TBytes;
begin
  SetLength(Result, 0);
  if (assl=nil) or (not S7PlusSSLLoaded) then exit;
  Result := DERof(SSL_get_certificate(assl));      //(not a new reference: nothing to free)
end;

function S7PlusSSLPeerCertificateDER(assl:PSSL):TBytes;
var
  X:Pointer;
  Len:cint;
  P:PByte;
begin
  SetLength(Result, 0);
  if (assl=nil) or (not S7PlusSSLLoaded) or (not Assigned(SSL_get_peer_certificate)) then exit;
  X := SSL_get_peer_certificate(assl);
  if X=nil then exit;
  try
    Len := i2d_X509(X, nil);
    if Len<=0 then exit;
    SetLength(Result, Len);
    P := @Result[0];
    if i2d_X509(X, @P)<=0 then SetLength(Result, 0);
  finally
    X509_free(X);
  end;
end;

function S7PlusSSLVerifyErrorText(assl:PSSL):String;
var
  R:clong;
begin
  Result := '';
  if (assl=nil) or (not S7PlusSSLLoaded) then exit;
  R := SSL_get_verify_result(assl);
  if R<>X509_V_OK then
    Result := Format('%s (codigo %d)', [String(X509_verify_cert_error_string(R)), R]);
end;

function S7PlusSHA1(const Data:TBytes):TBytes;
var
  Buf:array[0..63] of Byte; //EVP_MAX_MD_SIZE=64, SHA-1 only fills the first 20
  Size:cuint;
  DataPtr:Pointer;
begin
  SetLength(Result, 0);
  if not S7PlusSSLLoaded then exit;
  if Length(Data)>0 then DataPtr := @Data[0] else DataPtr := nil;
  Size := 0;
  if EVP_Digest(DataPtr, Length(Data), @Buf[0], @Size, EVP_sha1(), nil)<>1 then exit;
  SetLength(Result, Size);
  if Size>0 then Move(Buf[0], Result[0], Size);
end;

function S7PlusSHA256(const Data:TBytes):TBytes;
var
  Buf:array[0..63] of Byte;
  Size:cuint;
  DataPtr:Pointer;
begin
  SetLength(Result, 0);
  if not S7PlusSSLLoaded then exit;
  if Length(Data)>0 then DataPtr := @Data[0] else DataPtr := nil;
  Size := 0;
  if EVP_Digest(DataPtr, Length(Data), @Buf[0], @Size, EVP_sha256(), nil)<>1 then exit;
  SetLength(Result, Size);
  if Size>0 then Move(Buf[0], Result[0], Size);
end;

function S7PlusAES256CBCEncrypt(const Key, IV, Plaintext:TBytes):TBytes;
var
  Ctx:Pointer;
  OutBuf:array of Byte;
  OutLen1, OutLen2:cint;
  InPtr:PByte;
begin
  SetLength(Result, 0);
  if (Length(Key)<>32) or (Length(IV)<16) then exit;
  if not S7PlusSSLLoaded then exit;

  Ctx := EVP_CIPHER_CTX_new();
  if Ctx=nil then exit;
  try
    if EVP_EncryptInit_ex(Ctx, EVP_aes_256_cbc(), nil, @Key[0], @IV[0])<>1 then exit;

    SetLength(OutBuf, Length(Plaintext)+16); //PKCS7 padding adds at most one full block
    OutLen1 := 0;
    if Length(Plaintext)>0 then InPtr := @Plaintext[0] else InPtr := nil;
    if EVP_EncryptUpdate(Ctx, @OutBuf[0], @OutLen1, InPtr, Length(Plaintext))<>1 then exit;

    OutLen2 := 0;
    if EVP_EncryptFinal_ex(Ctx, @OutBuf[OutLen1], @OutLen2)<>1 then exit;

    SetLength(Result, OutLen1+OutLen2);
    if Length(Result)>0 then Move(OutBuf[0], Result[0], Length(Result));
  finally
    EVP_CIPHER_CTX_free(Ctx);
  end;
end;

function S7PlusAES128ECBEncrypt(const Key, Plaintext:TBytes):TBytes;
var
  Ctx:Pointer;
  OutBuf:array of Byte;
  OutLen1, OutLen2:cint;
  InPtr:PByte;
begin
  SetLength(Result, 0);
  if (Length(Key)<>16) or ((Length(Plaintext) mod 16)<>0) then exit;
  if not S7PlusSSLLoaded then exit;

  Ctx := EVP_CIPHER_CTX_new();
  if Ctx=nil then exit;
  try
    if EVP_EncryptInit_ex(Ctx, EVP_aes_128_ecb(), nil, @Key[0], nil)<>1 then exit;
    EVP_CIPHER_CTX_set_padding(Ctx, 0);

    SetLength(OutBuf, Length(Plaintext)+16);
    OutLen1 := 0;
    if Length(Plaintext)>0 then InPtr := @Plaintext[0] else InPtr := nil;
    if EVP_EncryptUpdate(Ctx, @OutBuf[0], @OutLen1, InPtr, Length(Plaintext))<>1 then exit;

    OutLen2 := 0;
    if EVP_EncryptFinal_ex(Ctx, @OutBuf[OutLen1], @OutLen2)<>1 then exit;

    SetLength(Result, OutLen1+OutLen2);
    if Length(Result)>0 then Move(OutBuf[0], Result[0], Length(Result));
  finally
    EVP_CIPHER_CTX_free(Ctx);
  end;
end;

function S7PlusRandomBytes(Count:Integer):TBytes;
begin
  SetLength(Result, 0);
  if Count<=0 then exit;
  if not S7PlusSSLLoaded then exit;
  SetLength(Result, Count);
  if RAND_bytes(@Result[0], Count)<>1 then begin
    SetLength(Result, 0);
    exit;
  end;
end;

function S7PlusHMACSHA256(const Key, Data:TBytes):TBytes;
var
  MdLen:cuint;
  KeyPtr, DataPtr:Pointer;
begin
  SetLength(Result, 0);
  if not S7PlusSSLLoaded then exit;
  SetLength(Result, 32);
  MdLen := 0;
  if Length(Key)>0 then KeyPtr := @Key[0] else KeyPtr := nil;
  if Length(Data)>0 then DataPtr := @Data[0] else DataPtr := nil;
  if HMAC_(EVP_sha256(), KeyPtr, Length(Key), PByte(DataPtr), Length(Data), @Result[0], @MdLen)=nil then begin
    SetLength(Result, 0);
    exit;
  end;
end;

function S7PlusP256Multiply(const Scalar, PointXY:TBytes):TBytes;
const
  NID_X9_62_prime256v1 = 415;
var
  Group, Point, Product, Ctx, K, X, Y:Pointer;
begin
  SetLength(Result, 0);
  if not S7PlusSSLLoaded then
    raise Exception.Create('P-256: OpenSSL nao carregado');
  if not (Assigned(EC_GROUP_new_by_curve_name) and Assigned(EC_GROUP_free) and Assigned(EC_POINT_new) and
          Assigned(EC_POINT_free) and Assigned(EC_POINT_set_affine_coordinates) and
          Assigned(EC_POINT_get_affine_coordinates) and Assigned(EC_POINT_mul) and
          Assigned(EC_POINT_is_on_curve) and Assigned(BN_bin2bn) and Assigned(BN_bn2binpad) and
          Assigned(BN_new) and Assigned(BN_free) and Assigned(BN_CTX_new) and Assigned(BN_CTX_free)) then
    raise Exception.Create('P-256: esta libcrypto nao tem as funcoes EC (OpenSSL 1.1.1 ou mais novo)');
  if Length(Scalar)<>32 then
    raise Exception.CreateFmt('P-256: o escalar deve ter 32 bytes, tem %d', [Length(Scalar)]);
  if (Length(PointXY)<>0) and (Length(PointXY)<>64) then
    raise Exception.CreateFmt('P-256: o ponto deve ter 64 bytes (x||y), tem %d', [Length(PointXY)]);

  Group := nil; Point := nil; Product := nil; Ctx := nil; K := nil; X := nil; Y := nil;
  try
    Group := EC_GROUP_new_by_curve_name(NID_X9_62_prime256v1);
    Ctx := BN_CTX_new();
    Product := EC_POINT_new(Group);
    K := BN_bin2bn(@Scalar[0], 32, nil);
    if (Group=nil) or (Ctx=nil) or (Product=nil) or (K=nil) then
      raise Exception.Create('P-256: falha ao alocar');
    if Length(PointXY)=64 then begin
      Point := EC_POINT_new(Group);
      X := BN_bin2bn(@PointXY[0], 32, nil);
      Y := BN_bin2bn(@PointXY[32], 32, nil);
      if (Point=nil) or (X=nil) or (Y=nil) then
        raise Exception.Create('P-256: falha ao alocar');
      if (EC_POINT_set_affine_coordinates(Group, Point, X, Y, Ctx)<>1) or
         (EC_POINT_is_on_curve(Group, Point, Ctx)<>1) then
        raise Exception.Create('P-256: o ponto nao esta na curva');
      if EC_POINT_mul(Group, Product, nil, Point, K, Ctx)<>1 then
        raise Exception.Create('P-256: falha na multiplicacao');
    end else begin
      if EC_POINT_mul(Group, Product, K, nil, nil, Ctx)<>1 then
        raise Exception.Create('P-256: falha na multiplicacao');
      X := BN_new();
      Y := BN_new();
    end;
    if (X=nil) or (Y=nil) then
      raise Exception.Create('P-256: falha ao alocar');
    if EC_POINT_get_affine_coordinates(Group, Product, X, Y, Ctx)<>1 then
      raise Exception.Create('P-256: o produto e o ponto no infinito');
    SetLength(Result, 64);
    if (BN_bn2binpad(X, @Result[0], 32)<>32) or (BN_bn2binpad(Y, @Result[32], 32)<>32) then
      raise Exception.Create('P-256: falha ao exportar o ponto');
  finally
    if X<>nil then BN_free(X);
    if Y<>nil then BN_free(Y);
    if K<>nil then BN_free(K);
    if Point<>nil then EC_POINT_free(Point);
    if Product<>nil then EC_POINT_free(Product);
    if Ctx<>nil then BN_CTX_free(Ctx);
    if Group<>nil then EC_GROUP_free(Group);
  end;
end;

initialization
  InitCriticalSection(LoadCS);
  RefCount := 0;
  SSLLib := NilHandle;
  CryptoLib := NilHandle;
  LoadError := '';
finalization
  while RefCount>0 do
    S7PlusSSLUnload;
  DoneCriticalSection(LoadCS);
end.
