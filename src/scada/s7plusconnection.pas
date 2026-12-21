{$i ../common/language.inc}
{$IFDEF PORTUGUES}
{:
  @abstract(Sessão/transporte do protocolo S7CommPlus (CLPs S7-1200/1500 da Siemens).)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Implementa o transporte ISO-on-TCP (TPKT+COTP, igual ao S7 clássico, porém com o TSAP
  remoto fixo "SIMATIC-ROOT-HMI") e o estabelecimento de sessão S7CommPlus versão V1
  (CreateObject + SetupSession, sem TLS). V2/V3/TLS ficam para uma fase futura - ver
  ActivateTLS/Authenticate (ainda não implementados).

  Portado de python-snap7/s7commplus/connection.py e client.py (referência:
  thomas-v2/S7CommPlusDriver, C#, LGPL-3.0).
}
{$ELSE}
{:
  @abstract(S7CommPlus session/transport (Siemens S7-1200/1500 PLCs).)
  @author(Fabio Luis Girardi <fabio@pascalscada.com>)

  Implements the ISO-on-TCP transport (TPKT+COTP, same as legacy S7, but with the fixed
  remote TSAP "SIMATIC-ROOT-HMI") and S7CommPlus V1 session establishment (CreateObject +
  SetupSession, no TLS). V2/V3/TLS are left for a future phase - see ActivateTLS/Authenticate
  (not yet implemented).

  Ported from python-snap7/s7commplus/connection.py and client.py (reference:
  thomas-v2/S7CommPlusDriver, C#, LGPL-3.0).
}
{$ENDIF}
unit S7PlusConnection;

{$mode Delphi}{$H+}

interface

uses
  Classes, SysUtils, Types, ctypes, CommPort, CommTypes, S7PlusTypes, S7PlusVLQ, S7PlusCodec, S7PlusSSL,
  S7PlusTypeInfo, S7PlusAlarms, S7PlusHarpoKeys, S7PlusHarpoLegacyAuth, S7PlusHarpoBlobMeta,
  S7PlusHarpoLegitimate, S7PlusHarpoPlcSim, S7PlusHarpoAuth, S7PlusCertificate, S7PlusReturnValue,
  S7PlusNetwork;

const
  //: Default of TS7PlusConnection.MaxItemsPerRequest: the largest number of items a PLC took in
  //: one Get/SetMultiVariables request when measured (101 was refused with an error code).
  S7PlusDefaultMaxItemsPerRequest = 100;

  //: How often a renewing session (see S7PlusFamilyRenewsSessionKey) would refresh its
  //: SessionKey, in ms (TIA uses ~25 min). A session that never renews (S7-1500/PLCSIM)
  //: ends on its own ~1h after connect, so a long-lived client must reconnect instead.
  S7PlusSessionKeyRenewIntervalMs = 25*60*1000;

type
  ES7PlusError = class(Exception);

  //: Called with a human-readable trace line for every relevant protocol step.
  //: Assign it (e.g. to a WriteLn wrapper) to diagnose a connection against real hardware.
  TS7PlusDebugEvent = procedure(Sender:TObject; const Msg:String) of object;

  //: One symbolic (LID-based) item to read in a single batched GetMultiVariables request -
  //: see TS7PlusConnection.ReadMultipleSymbolic. Items may span different DBs/areas (each
  //: carries its own AccessArea), matching how the reference implementation's
  //: _build_read_payload batches items freely across DB numbers.
  TS7PlusMultiReadItem = record
    AccessArea:Cardinal;
    Lids:TS7PlusLIDArray;
    //: Only used by BuildSubscriptionReferenceList (a plain GetMultiVariables read ignores
    //: this) - the variable's real SymbolCrc from BrowseDB/BrowseNativeArea's TS7PlusVarInfo.
    //: Defaults to 0 (a normal read's "skip layout check"), which is wrong for subscriptions.
    SymbolCrc:Cardinal;
    //: Only used by BuildSubscriptionReferenceList: the id the PLC echoes back in each
    //: notification for this item. 0 = the item's 1-based position in the request. Set it
    //: when several subscriptions share one connection so ids stay unique across all of them.
    RefId:Cardinal;
    //: Bytes this item's value is expected to take in the reply (TS7PlusVarInfo.DataSize);
    //: 0 = not known (S7PlusUnknownItemBytes is assumed). ReadMultipleSymbolic keeps the
    //: reply of each request inside one PDU with it.
    ExpectedSize:Integer;
  end;
  TS7PlusMultiReadItemArray = array of TS7PlusMultiReadItem;

  //: One item's result from ReadMultipleSymbolic: Ok=false means the PLC reported this
  //: specific item as failed (e.g. bad LID) while the rest of the batch still succeeded -
  //: distinct from ReadMultipleSymbolic itself returning false, which means the whole
  //: request failed (comm error, or the PLC rejected it outright with a nonzero returnValue).
  TS7PlusMultiReadResult = record
    Data:TBytes;
    Ok:Boolean;
  end;
  TS7PlusMultiReadResultArray = array of TS7PlusMultiReadResult;

  //: One item of a batched write (WriteMultipleSymbolic): the same addressing as a read item,
  //: plus the raw big-endian bytes to write and the target's SoftDataType (from BrowseDB), which
  //: the PLC needs to accept the value - it is encoded as the target's own typed PValue, never as
  //: a generic byte array (see EncodeTypedWriteValue).
  TS7PlusMultiWriteItem = record
    AccessArea:Cardinal;
    Lids:TS7PlusLIDArray;
    Data:TBytes;
    SoftDataType:Byte;
  end;
  TS7PlusMultiWriteItemArray = array of TS7PlusMultiWriteItem;

  //: One item's outcome of a batched write. Ok=false: the PLC refused that item (ErrorValue is
  //: the code it gave) while the rest of the batch may have been written.
  TS7PlusMultiWriteResult = record
    Ok:Boolean;
    ErrorValue:QWord;
  end;
  TS7PlusMultiWriteResultArray = array of TS7PlusMultiWriteResult;

  //: One value out of a parsed Notification (Core/Notification.cs): RefId is the same
  //: 1-based id BuildSubscriptionReferenceList assigned to the subscribed item, Data its
  //: raw bytes (same convention as TS7PlusMultiReadResult.Data).
  TS7PlusNotificationValue = record
    RefId:Cardinal;
    Data:TBytes;
  end;
  TS7PlusNotificationValueArray = array of TS7PlusNotificationValue;

  //: One per-item error out of a parsed Notification: the PLC could not deliver RefId
  //: (same 1-based id as TS7PlusNotificationValue.RefId) and says why with Status
  //: ($13 or $03). Seen live as the symptom of a wrong SymbolCrc in the reference list:
  //: the subscription is created fine, but every item reports an error instead of a value.
  TS7PlusNotificationError = record
    RefId:Cardinal;
    Status:Byte;
  end;
  TS7PlusNotificationErrorArray = array of TS7PlusNotificationError;

  { TS7PlusConnection }

  TS7PlusConnection = class
  private
    FCommPort:TCommPortDriver;
    FDriverID:Cardinal;

    FSequenceNumber:Word;
    FSessionId:Cardinal;
    FProtocolVersion:Byte;
    FConnected:Boolean;
    FStreamLost:Boolean;
    FServerSessionVersion:TBytes;
    //: AttrId 233 ("00:xxxxxxxxxxxxxxxx") and AttrId 303 (20-byte nonce), both seen in
    //: CreateObject's response alongside ServerSessionVersion - present on firmware that
    //: requires the legitimation handshake (SetupSession attribute 1830) even though
    //: ServerSessionVersion is also present (contradicts python-snap7's own assumption
    //: that the two are mutually exclusive - confirmed empirically wrong against a real
    //: S7-1513 FW2.9.2). Empty/nil when the PLC doesn't send them.
    FServerFingerprint:AnsiString;
    FServerChallenge:TBytes;
    //: The bundled key to try when the PLC advertises only its key family (KeyCandidate),
    //: whether this session uses it, the family such a PLC advertised to a session without a
    //: candidate (-1: none), and whether the PLC refused the candidate (gijzelaerr/s7commplus #321).
    FKeyCandidate:String;
    FUsingKeyCandidate:Boolean;
    FAdvertisedKeyFamily:Integer;
    FKeyCandidateRejected:Boolean;
    FKeyCandidateAccepted:Boolean;
    //: 24-byte key HarpoS7's DeriveSessionKey produces from the legitimation exchange -
    //: also the input to PostAuthLegitimation's challenge-solving step.
    FHarpoSessionKey:TBytes;
    //: PLC public key/family resolved during SetupSession's SecurityKey blob build -
    //: kept for PostAuthLegitimation, which needs the same key to solve its own
    //: (separate) challenge.
    FHarpoAuthPublicKey:TBytes;
    FHarpoAuthFamily:TS7PlusHarpoKeyFamily;
    //: Incrementing "RequestId" byte seen on each of TIA's post-legitimation system
    //: CreateObjects (ChangeCounter=4, then 5, 6, ... for the system Subscription_* ones)
    //: - a different counter than ItemNumber/IntegrityId, starts at 4 for the first one.
    FTiaSysObjectRequestId:Cardinal;
    FSessionSetupOK:Boolean;
    FSrcRef:Word;
    FTpduCode:Byte;      //TPDU size asked for at the COTP connect ($0A = 1024 bytes)
    FTpduBytes:Integer;  //the TPDU size in use (what the PLC confirmed)
    FLastReturnValue:QWord;
    //: Function code (opcode/func) of the last response header SendRequest received.
    //: A generic-error reply carries S7PlusFunc_Error ($04B1) here even though its first
    //: payload value has no sign bit and would otherwise read as a success returnValue
    //: (ported from gijzelaerr/s7commplus _last_response_function, #158).
    FLastResponseFunction:Word;
    FOnDebug:TS7PlusDebugEvent;

    //-- V2+ TLS/IntegrityId ---------------------------------------------------
    FUseTLS:Boolean;
    FServerCertificate:AnsiString;
    FClientCertificate, FClientCertificatePassword:AnsiString;
    FPeerCertificate:AnsiString;
    FTLSActive:Boolean;
    FSSLCtx:PSSLCTX;
    FSSL:PSSL;
    FReadBIO, FWriteBIO:PBIO;
    FWithIntegrityId:Boolean;
    FIntegrityIdRead, FIntegrityIdWrite:Cardinal;
    FRecvBuf:TBytes;
    //: Notification frames (body only, V3 hash prefix already stripped) that arrived while
    //: a request/response exchange was waiting for its own reply - see RecvApplicationFrame.
    //: Delivered in order by PollNotification/WaitForFrame.
    FNotifQueue:array of TBytes;
    //: Header fields of the last notification ParseNotification understood.
    FLastNotifSubscriptionId:Cardinal;
    FLastNotifSequence:Cardinal;
    //: Alarm subscription (AlarmSubscriptionCreate): its object id (0 = none), the languages of the
    //: texts, the credit limit now in force, and the alarms received and not yet taken.
    FAlarmSubObjectId:Cardinal;
    FAlarmNextCredit:SmallInt;
    FAlarmLanguages:TCardinalDynArray;
    FAlarmQueue:TS7PlusAlarmArray;

    //-- Subscriptions (on-change notifications, V2+) --------------------------
    //: ObjectId the PLC assigned to the nested ClassSubscriptions container created
    //: alongside the session in CreateSession (see the second StartOfObject/
    //: TerminatingObject pair in its request body) - CreateObject's response there
    //: returns TWO object ids (session, then this container), but the shared
    //: ParseCreateObjectSessionId helper only kept the first. Confirmed against real
    //: hardware to be the missing "parent object" a Subscription's CreateObject needs
    //: (SubscriptionCreate's envelope "unknown value 1", previously hardcoded 0, was
    //: rejected as "download: no parent object!"/"Download error (IDs & states [main,
    //: sub, TI, next])!"). The C# reference's SubscriptionDelete ("SessionId2") deletes it,
    //: which kills every later SubscriptionCreate of the session: never delete it (see
    //: SubscriptionDeleteById).
    FSubscriptionsContainerObjectId:Cardinal;
    FSubscriptionObjectId:Cardinal;
    FSubscriptionRelationId:Cardinal;
    FSubscriptionChangeCounter:Byte;
    FSubscriptionCreditLimit:SmallInt;

    //-- Symbolic (LID) resolution cache: the OMS type-info container is expensive to
    //-- EXPLORE (can be a large, multi-fragment response) - fetch it once per connection.
    FTypeInfoCached:Boolean;
    FLastBrowseTiRid:Cardinal;
    FTypeInfoObjects:TS7PlusObjectArray;
    //the names of the UDTs/FBs of the program (TS7PlusVarInfo.TypeName), from the program tree
    FTypeNames:TS7PlusTypeNames;
    FTypeNamesLoaded:Boolean;
    FExploreDelayMs:Integer;
    FMaxItemsPerRequest:Integer;
    procedure KeepTypeNames(const Objects:TS7PlusProgramObjectArray);
    procedure ApplyTypeNames(var Vars:TS7PlusVarInfoArray);
    procedure SetMaxItemsPerRequest(AValue:Integer);
    //Items of Items[First..] that go in ONE request (the item limit and the size of the reply);
    //Bytes is what their reply takes. One item alone goes out whatever its size.
    function PackReadRequest(const Items:TS7PlusMultiReadItemArray; First:Integer; out Bytes:Integer):Integer;

    function EnsureTypeInfoObjects:Boolean;
    //: Reads LID=1 of a DB to get its type-info RID (0 if the DB has no readable value) -
    //: needed because instance DBs' type-info RID differs from their own object RID.
    function ReadDBTypeInfoRid(DBAccessArea:Cardinal; out TiRid:Cardinal):Boolean;

    procedure Debug(const Msg:String);
    function NextSequenceNumber:Word;

    //-- TPKT/COTP transport --------------------------------------------------
    function CotpConnect:Boolean;
    function TransportSend(const Frame:TBytes):Boolean;
    function TransportRecv(out Frame:TBytes):TIOResult;

    //-- TLS tunnel (V2+), on top of the raw COTP transport above --------------
    function ActivateTLS:Boolean;
    procedure TLSFlushOutgoing;
    function TLSReadIncoming:Boolean;
    procedure DropStream;
    procedure ReleaseTLS;
    //: Routes a logical S7CommPlus frame through TLS (if active) or straight to the
    //: raw COTP transport (if not) - every session-handshake/request method below
    //: sends/receives through these instead of TransportSend/TransportRecv directly.
    function LogicalSend(const Frame:TBytes):Boolean;
    function LogicalRecv(out Frame:TBytes):TIOResult;
    //: Reads N bytes from FRecvBuf, topping it up via LogicalRecv as needed.
    function EnsureBuffered(N:Integer):Boolean;
    //: Receives a possibly multi-fragment S7CommPlus response (EXPLORE and other large
    //: responses split across several PDUs: [$72][ver][len:2][data] with no per-fragment
    //: trailer; a trailing len=0 fragment ends the sequence). Returns the concatenated data.
    function ReassembledRecv(out Data:TBytes):Boolean;
    function ReassembledRecvOnce(out Data:TBytes):Boolean;
    //: True when a fully reassembled message is an unsolicited Notification rather than a
    //: reply: its first byte is the Notification opcode, or (V3) the $20 hash length byte,
    //: 32 hash bytes, then the opcode. Exact byte checks only - a reply never starts with
    //: that opcode, so there is no way to mistake one for the other.
    class function IsNotificationMessage(const Data:TBytes):Boolean;

    //-- S7CommPlus session handshake (V1/V2) ----------------------------------
    function InitSSL:Boolean;
    function CreateSession:Boolean;
    function SetupSession:Boolean;
    //: The fingerprint of the key the SessionKey handshake uses: the PLC's own, or KeyCandidate
    //: when the PLC advertised only its family.
    function SessionKeyFingerprint:String;
    //: V1-initial SessionKey handshake, post-SetupSession steps - see python-snap7's
    //: _session_activate: writes USINT(5) to address 323 on the session object. Required
    //: before any data operation on a PLC that needed the SecurityKey blob.
    function SessionActivate:Boolean;
    //: V1-initial SessionKey handshake, final step - see python-snap7's
    //: _post_auth_legitimation: re-reads the 20-byte challenge from address 303, solves
    //: it (S7PlusHarpoLegitimate.SolveLegitimateChallengeRealPlc), writes the 248-byte
    //: result to address 1846. Required before the PLC allows any data operation on a
    //: session that went through the SecurityKey blob exchange.
    function PostAuthLegitimation(const Password:AnsiString):Boolean;
    //: Refreshes the in-session SessionKey by re-running the legitimation (challenge from
    //: 303, solve, write). Only the S7-1200 key family renews in-session, so this is a
    //: no-op (returns false) for S7-1500/PLCSIM, which must RECONNECT instead when their
    //: ~1h session lapses. It is NOT auto-scheduled: on the cert-authenticated TIA sessions
    //: this driver targets, re-legitimation poisons the session (see Connect's note), so
    //: renewal is left to an explicit caller. (gijzelaerr/s7commplus #171/#186/#158.)
    function RenewSessionKey(const Password:AnsiString):Boolean;
    //: Generic single-address V1 GetVarSubstreamed read, reused by the TIA-observed
    //: post-legitimation sequence below (each call in that sequence targets a different
    //: InObjectId/address/seq_field, unlike PostAuthLegitimation's own hardcoded one).
    function GetVarSubstreamedRaw(InObjectId, Address, SeqField:Cardinal; out RawResp:TBytes):Boolean;
    function CreateChangeCounterObject:Boolean;
    function CreateEmptySystemSubscription(CycleTimeMs:Cardinal; RouteMode:Byte; FunctionClassId:Byte; CreditLimit:SmallInt):Boolean;
    //: GetLink(InObjectId, Attr) - resolves a fixed system RID's "link" attribute to a list
    //: of related object RIDs. TIA uses InObjectId=11 (a fixed, always-present system
    //: object) with Attr=2699 to get the RID backing DB-value monitoring (TisMonitorJob) -
    //: see GetDB4Fingerprint/CreateTisMonitorJob.
    function GetLinkRaw(InObjectId, Attr:Cardinal; out RIDs:TS7PlusLIDArray):Boolean;
    //: Generic "read N raw attribute fields off an object" (the GetMultiVariables shape
    //: TIA uses for system objects addressed by field id, not by symbolic LID - distinct
    //: from BuildSymbolicPayload/BuildMultiSymbolicReadPayload which are LID-based).
    function GetMultiVariablesFields(InObjectId:Cardinal; const FieldIds:array of Cardinal; out Results:TS7PlusMultiReadResultArray):Boolean;
    //: Fetches DB4's live "fingerprint" chunk (13 bytes, itself read out of field 9505 off
    //: the RID GetLink(11,2699) resolves) that TIA embeds verbatim into every
    //: TisMonitorJob it creates for that DB - see CreateTisMonitorJob. Confirmed byte-for-
    //: byte identical between the read and 2 different real TisMonitorJob captures.
    function GetDB4Fingerprint(out Fingerprint:TBytes):Boolean;
    //: CreateTisMonitorJob is declared in the public section below (Lids are the plain
    //: LIDs, e.g. from BrowseDB on a PLC where that works, of the DB4 members to monitor;
    //: each becomes a 12-byte record [LID+$58][fixed 7-byte type tag][countdown][$80]
    //: [offset], offsets packed 4 bytes apart starting at 20 - reverse-engineered
    //: 2026-08-31 from 2 real TIA captures with different monitored-item counts).
    //: TIA Portal, after PostAuthLegitimation succeeds, reads a handful of session/system
    //: attributes (300=ServerSessionClientRID, 1842=EffectiveProtectionLevel, and two
    //: fixed small-RID system objects) before EXPLORE/GetMultiVariables are accepted -
    //: decoded byte-for-byte from a real TIA V15 capture against this exact PLC
    //: (subscription_capture2.pcapng). Skips the CreateObject "SPL_PlcProgram_
    //: ChangeCounter"/GetLink/batch-GetMultiVariables/Subscription_* objects also seen in
    //: that capture - those look Watch-Table-UI-specific (not needed for Subscriptions
    //: created from code, which already works end-to-end against .210 without any of
    //: this). If EXPLORE still fails after this, those are the next things to try.
    function PostLegitimationSessionInfo:Boolean;
    //: Returns True if Payload (a SystemEvent frame's data section, Version=0xFE) is
    //: safe to ignore (matches python-snap7's _check_system_event): a bare 16-byte
    //: payload, or one without a Struct(0x17) tag at offset 16, is purely informational.
    //: A Struct payload is only fatal if its ReturnValue member (id 0x9D71) is negative.
    function IsNonFatalSystemEvent(const Payload:TBytes):Boolean;
    //: Reads one full application response frame, transparently consuming (and logging)
    //: any non-fatal SystemEvent frames (Version=0xFE) received while waiting - matches
    //: python-snap7's _recv_response_frame. Confirmed live 2026-08-31: the PLC can send
    //: an unsolicited SystemEvent in between our request and its real response, and
    //: treating that SystemEvent AS the response (the previous behaviour here) silently
    //: discarded the real one.
    //: Application body of a received frame (header consumed, V3 hash prefix stripped).
    function FrameApplicationBody(const Frame:TBytes; out Version:Byte):TBytes;
    procedure QueueNotification(const Body:TBytes);
    function PopNotification(out Body:TBytes):Boolean;
    //: Takes a notification frame as an alarm notification of the alarm subscription: queues the alarms
    //: and renews the credit. False when it is not one.
    function TakeAlarmNotification(const Body:TBytes):Boolean;

    //-- payload builders/parsers ----------------------------------------------
    //: Picks the V1 fixed-width ObjectQualifier (KeyQualifier=1, matching TIA's own V1
    //: session-info reads byte-for-byte) when running under the legacy V1-initial/SecurityKey
    //: regime (FHarpoSessionKey set), otherwise the normal V2 VLQ-terminated one - every
    //: request builder that embeds an ObjectQualifier should go through this instead of
    //: calling EncodeObjectQualifier directly, so V1-only PLCs get the right wire shape
    //: everywhere, not just in the hand-ported GetVarSubstreamedRaw/SessionActivate calls.
    function CurrentObjectQualifier:TBytes;
    //: A V1 SessionKey session (no TLS) with a PLCSIM (key family 03): its replies carry the
    //: IntegrityId AFTER the body, its requests use the V2 ObjectQualifier, it gets no session
    //: activation and no SessionKey renewal (gijzelaerr/s7commplus, PLCSIM Advanced).
    function PlcSimSessionKey:Boolean;
    function BuildAreaPayload(AccessArea, AccessSubArea:Cardinal; Start:Integer; const WriteData:TBytes; IsWrite:Boolean; SizeIfRead:Integer):TBytes;
    function BuildSymbolicPayload(AccessArea:Cardinal; const Lids:TS7PlusLIDArray; const WriteData:TBytes; IsWrite:Boolean; SymbolCrc:Cardinal; WriteSoftDataType:Byte=0):TBytes;
    function ParseSingleReadResponse(const Response:TBytes; out Data:TBytes):Boolean;
    function ParseSingleWriteResponse(const Response:TBytes):Boolean;
    function BuildMultiSymbolicReadPayload(const Items:TS7PlusMultiReadItemArray):TBytes;
    function ParseMultiReadResponse(const Response:TBytes; ItemCount:Integer; out Results:TS7PlusMultiReadResultArray):Boolean;

    //: Best-effort scan of a tagged-object error/fault structure (the PLC attaches one
    //: after a non-zero returnValue) for any WSTRING-typed attributes, which usually
    //: carry a human-readable description of what was rejected and why (e.g. "Request
    //: GetVariableSubrangeStreamed"). Returns them joined by " | ", or '' if none found.
    function ExtractErrorText(const Data:TBytes):String;

    //: Sends the AES-256-CBC encrypted response (SetVariable on Legitimate).
    function SendLegitimationNew(const EncryptedResponse:TBytes):Boolean;
    //: Sends the legacy SHA-1/XOR response (SetVariable on ServerSessionResponse).
    function SendLegitimationLegacy(const Response:TBytes):Boolean;

    //-- Subscriptions (on-change notifications, V2+) - see SubscriptionCreate.
    //: Builds the SubscriptionReferenceList attribute value (Subscriptions/Subscription.cs's
    //: GetSubscriptionListArray): a UDInt array (Flags=$20, the same "Addressarray" flavor
    //: GetVarSubstreamedRequest uses) encoding a create/unsubscribe header followed by, per
    //: item, its 1-based reference id and full symbolic address (AccessArea/SymbolCrc/
    //: AccessSubArea/Lids). Items[i]'s reference id is its RefId, or i+1 when that is 0 - callers use that same mapping
    //: to route Notification values back to their originating item.
    function BuildSubscriptionReferenceList(const Items:TS7PlusMultiReadItemArray):TBytes;
  protected
    //: Receives the next frame that is a reply (not a system event, not a notification:
    //: those are skipped or, for notifications, queued for PollNotification).
    function RecvApplicationFrame(out ResponseFrame:TBytes):Boolean;
    //: Sends one S7CommPlus message of the given version, split into fragments that fit the
    //: PDU (S7PlusMaxFragmentSize): each fragment is [$72][version][length] + its share of Body,
    //: sent as a packet of its own, and only the last one is followed by the trailer
    //: [$72][version][0][0] - as the reference driver does (SendS7plusPDUdata).
    function SendFragmented(Version:Byte; const Body:TBytes):Boolean;
    //: Frame is a received packet. When it is the first fragment of a message (big, and with no
    //: trailer after its data) takes in the following fragments and replaces Frame with ONE frame
    //: holding all of the message's data, so callers never see a fragmented message.
    function CompleteFragments(var Frame:TBytes):Boolean;
    //: True when SendRequest puts the real IntegrityId into the request (V2+ sessions with
    //: tracking enabled) - the payload builders must then NOT carry an IntegrityId of their own.
    function IntegrityIdIsSpliced:Boolean;
    //: Marks the connection as established without a handshake. Only for tests, which feed
    //: frames through a fake port and never speak to a PLC.
    procedure AssumeConnected;
    //: Turns on IntegrityId counting as a V2 session does after its setup (counters at 0). Only for tests.
    procedure AssumeIntegrityTracking;
    //: SetMultiVariables request payload for N symbolic items: the item count, the SUM of the
    //: items' field counts, every item's address back-to-back, then [item number][typed value]
    //: per item and a closing $00 - the same shape as the single-item write (N=1 is byte for
    //: byte what BuildSymbolicPayload builds), as in the reference's _build_write_payload.
    function BuildMultiSymbolicWritePayload(const Items:TS7PlusMultiWriteItemArray):TBytes;
    //: Reads a SetMultiVariables reply: the overall ReturnValue, then [ItemNr VLQ][ErrValue VLQ64]
    //: pairs ended by ItemNr=0 (1-based, in request order) - as in the reference's
    //: _parse_write_response, except that a nonzero ReturnValue followed by a well formed list
    //: of failed items is a partial success (what a PLC really answers when one item of a
    //: batch is bad; the other items are written). Result=false only for a whole-request failure.
    function ParseMultiWriteResponse(const Response:TBytes; ItemCount:Integer; out Results:TS7PlusMultiWriteResultArray):Boolean;
  public

    //-- Legitimation (password authentication, V2+ with TLS) - see Authenticate.
    //: Derives the 32-byte OMS exporter secret from the active TLS session (RFC 5705,
    //: label "EXPERIMENTAL_OMS"), used as the AES-256-CBC key material for "new"-style
    //: legitimation. Requires TLS to be active.
    function GetOMSSecret(out Secret:TBytes):Boolean;
    //: Serializes the {LegitimationType, Username, Password/PasswordHash} ValueStruct sent
    //: (encrypted, for the "new" style) as the legitimation response payload.
    function BuildLegitimationPayload(const Password, Username:AnsiString):TBytes;
    //: Legacy response: SHA-1(password) XORed with the challenge (first 20 bytes).
    function BuildLegacyLegitimationResponse(const Password:AnsiString; const Challenge:TBytes):TBytes;
    //: New-style response: the legitimation payload, AES-256-CBC encrypted with
    //: key=SHA-256(OmsSecret) and iv=challenge[:16].
    function BuildNewLegitimationResponse(const Password:AnsiString; const Challenge, OmsSecret:TBytes; const Username:AnsiString):TBytes;
    //: Requests the legitimation challenge from the PLC (GetVarSubStreamed on
    //: ServerSessionRequest).
    function GetLegitimationChallenge(out Challenge:TBytes):Boolean;
    //: Requests the session's current access level (GetVarSubStreamed on
    //: EffectiveProtectionLevel) - the reference always checks this before attempting
    //: legitimation, and skips it entirely if already at FullAccess (1). See
    //: S7PlusAccessLevel_* constants.
    function GetEffectiveProtectionLevel(out AccessLevel:Cardinal):Boolean;

    constructor Create(ACommPort:TCommPortDriver; ADriverID:Cardinal);
    destructor Destroy; override;

    //: Establishes the COTP connection and the S7CommPlus V1 session (CreateObject+SetupSession).
    //: Password is only used on a V1-initial/no-TLS SecurityKey session (see
    //: PostAuthLegitimation) - ignored otherwise, matching every PLC that doesn't need it.
    function Connect(const Password:AnsiString=''):Boolean;
    procedure Disconnect;

    //: Sends a request and returns the response payload (after the 10-byte response header).
    //: IntegrityTail is how many trailing payload bytes the V2 IntegrityId is spliced
    //: before (4 for GetMultiVariables/SetMultiVariables, 5 for Explore). Reassemble
    //: receives a possibly multi-fragment response (needed for Explore).
    function SendRequest(FunctionCode:Word; const Payload:TBytes; out RespPayload:TBytes;
                         IntegrityTail:Integer=4; Reassemble:Boolean=false):Boolean;

    //: DIAGNOSTIC: sends a caller-provided request body verbatim (header + V3/HMAC framing
    //: added, but NO IntegrityId splicing - the body is sent exactly as given). Used by the
    //: block-download replay experiment to re-send captured TIA transaction requests. If
    //: PatchIntegrityAtEnd>=0, our own IntegrityId(write) VLQ is spliced at position
    //: Length(Body)-PatchIntegrityAtEnd (mirroring SendRequest) and the counter advanced;
    //: pass -1 to send with no integrity at all (sequenced ops carry none). Reassemble picks
    //: the multi-fragment response path (for Explore).
    function SendReplayRaw(FunctionCode:Word; const Body:TBytes; PatchIntegrityAtEnd:Integer;
                           out RespPayload:TBytes; Reassemble:Boolean=false):Boolean;

    //: Reads raw bytes from a controller memory area (M/I/Q/counters/timers), by native RID.
    //: Only works for areas/DBs whose value isn't symbol/LID addressed (rare in practice -
    //: see ReadSymbolic). Kept for Phase 1 compatibility/diagnostics.
    function ReadArea(AreaRID:Cardinal; Start, Size:Integer; out Data:TBytes):Boolean;
    //: Writes raw bytes to a controller memory area (M/I/Q/counters/timers), by native RID.
    function WriteArea(AreaRID:Cardinal; Start:Integer; const Data:TBytes):Boolean;
    //: Reads raw bytes from a data block by byte offset. See ReadArea's caveat: real
    //: S7-1200/1500 firmware requires symbolic (LID) access for DB variables - use
    //: ReadSymbolic/BrowseDB instead for actual data, not this.
    function DBRead(DBNumber, Start, Size:Integer; out Data:TBytes):Boolean;
    //: Writes raw bytes to a data block by byte offset. See DBRead's caveat.
    function DBWrite(DBNumber, Start:Integer; const Data:TBytes):Boolean;
    //: Creates a "TisMonitorJob" system object - the mechanism TIA Portal's DB declaration-
    //: table "Monitor all" actually uses to read live DB values on the V1-initial/
    //: SecurityKey firmware fallback, where the normal class-1001 Subscription is rejected
    //: with a constant fatal SystemEvent regardless of addressing style. See the private
    //: declaration below for the full explanation.
    function CreateTisMonitorJob(const Lids:array of Cardinal; out JobRID:Cardinal):Boolean;

    //-- Symbolic (LID-based) access - the only way to reliably read/write DB variables
    //-- and native-area (M/I/Q/Timers/Counters) named tags on real S7-1200/1500 firmware.

    //: Reads a variable's raw bytes by its resolved LID path (see BrowseDB/BrowseNativeArea).
    function ReadSymbolic(AccessArea:Cardinal; const Lids:TS7PlusLIDArray; out Data:TBytes; SymbolCrc:Cardinal=0):Boolean;
    //: Writes a variable's raw bytes by its resolved LID path.
    function WriteSymbolic(AccessArea:Cardinal; const Lids:TS7PlusLIDArray; const Data:TBytes; SymbolCrc:Cardinal=0; SoftDataType:Byte=0):Boolean;
    //: Reads several symbolic (LID-based) items in a single GetMultiVariables round-trip -
    //: items may span different DBs/areas. Result=false means the whole request failed
    //: (comm error or the PLC rejected it outright); on Result=true, check each item's own
    //: Results[i].Ok, since the PLC can report individual items as failed within an
    //: otherwise-successful batch (e.g. one bad LID among several good ones).
    function ReadMultipleSymbolic(const Items:TS7PlusMultiReadItemArray; out Results:TS7PlusMultiReadResultArray):Boolean;
    //: What is left in the LAST request ReadMultipleSymbolic would send for Items: how many more
    //: items and how many bytes of reply (the reply of an item takes its ExpectedSize, or
    //: S7PlusUnknownItemBytes, plus S7PlusReplyItemOverhead). With no items, a whole empty
    //: request is left. Items added up to that room go in the same round-trip, at no cost.
    procedure ReadRoomLeft(const Items:TS7PlusMultiReadItemArray; out ItemsLeft, BytesLeft:Integer);
    //: The reply bytes an item takes in the budget of a request (see ReadRoomLeft).
    class function ReadItemReplyBytes(const Item:TS7PlusMultiReadItem):Integer;
    //: Writes several symbolic items (any DBs/areas) in as few requests as possible
    //: (MaxItemsPerRequest items each). Result=false means a request failed as a whole (comm error, or the PLC rejected
    //: it outright): Results then holds what the earlier requests did, and the items of the
    //: failed one and after it are not Ok - some items may already have been written, check
    //: Results. On Result=true each item's own Results[i].Ok says whether the PLC took it.
    function WriteMultipleSymbolic(const Items:TS7PlusMultiWriteItemArray; out Results:TS7PlusMultiWriteResultArray):Boolean;
    //: Sends an EXPLORE request for ExploreId (a RID) and reassembles the (possibly
    //: multi-fragment) response payload.
    function Explore(ExploreId:Cardinal; const AttributeIds:array of Cardinal; out RespPayload:TBytes):Boolean;
    //: Explore with an ExploreRequestId (the alarm subsystem's EXPLORE names what it wants in it).
    function ExploreRequest(ExploreId, ExploreRequestId:Cardinal; const AttributeIds:array of Cardinal; out RespPayload:TBytes):Boolean;
    //: Reads the alarms that are active now (EXPLORE of the alarm subsystem, no subscription): the
    //: DAI objects the PLC keeps, with the texts of the languages asked for (Languages empty = all of
    //: them; e.g. S7PlusLang_Portuguese_BR). False when the request failed or the reply is not understood.
    function ReadActiveAlarms(const Languages:array of Cardinal; out Alarms:TS7PlusAlarmArray):Boolean;
    //: Browses a DB's variables via EXPLORE + the compiled type-info tree, returning a
    //: flat list of (name, LID path, softdatatype) - the only reliable way to know a DB
    //: variable's real address on S7CommPlus. The type-info container is cached after the
    //: first call (any DB/area), so subsequent browses of other DBs/areas are cheap.
    function BrowseDB(DBNumber:Cardinal; out Vars:TS7PlusVarInfoArray):Boolean;
    //: Browses a native process area (Inputs/Outputs/Flags/Timers/Counters) the same way,
    //: using its fixed, well-known type-info RID (no per-DB LID=1 lookup needed).
    function BrowseNativeArea(AreaRID, TiRid:Cardinal; const AreaName:String; out Vars:TS7PlusVarInfoArray):Boolean;
    //: Lists every DB in the PLC program with its symbolic (TIA Portal) name and numeric
    //: DB number, via a structured EXPLORE of the whole PLC program object tree. Used to
    //: resolve a Path given by symbolic DB name (e.g. "BlocoSimbolico_4") to its "DB<n>"
    //: form, since all other Path resolution is number-based.
    //: Forgets the type information read from the PLC (the structures and UDTs every browse is
    //: built from, read once per connection): the next BrowseDB/BrowseNativeArea reads it again.
    //: Needed after a download to the PLC, which adds and changes types.
    procedure RefreshTypeInfo;
    //: The modification time (attribute 529) of one type-info object, by a small EXPLORE of its
    //: own. Result=False: the request failed. Value is empty when the PLC does not report a time.
    function ReadTypeInfoModTime(TiRid:Cardinal; out Value:TBytes):Boolean;
    //: The type-info RID of the DB the last successful BrowseDB read.
    property LastBrowseTiRid:Cardinal read FLastBrowseTiRid;
    function ListDataBlocks(out Blocks:TS7PlusDataBlockInfoArray):Boolean;
    //: Every object of the PLC program tree (the same EXPLORE as ListDataBlocks), whatever its
    //: class, with its RelationId, ClassId and ObjectVariableTypeName.
    function ListProgramObjects(out Objects:TS7PlusProgramObjectArray):Boolean;
    //: The attributes AttrIds of one object of the PLC (an EXPLORE of RelationId, e.g. $8A0E0000+DB number
    //: for a DB), decoded; see S7PlusParseObjectAttrs. Reads the object and everything below it.
    function ReadObjectAttributes(RelationId:Cardinal; const AttrIds:array of Cardinal;
      out Values:TS7PlusAttrValues):Boolean;
    //: Every attribute an EXPLORE of RelationId returns when no attribute list is given (what the
    //: PLC sends by default), with the ids. For diagnostics.
    function ReadObjectAllAttributes(RelationId:Cardinal; out Ids:TCardinalDynArray;
      out Values:TS7PlusAttrValues):Boolean;
    //: The station name: the name of the CPU in the TIA project, e.g. 'PLC_1' (one EXPLORE of the CPU
    //: object, see S7PlusNetwork); '' when the PLC sends none. False when the read fails.
    function ReadStationName(out Name:String):Boolean;
    //: The IP address, subnet mask, router and PROFINET device name of the interface X1 (one EXPLORE,
    //: see S7PlusNetwork). False when the read fails or the reply does not carry them.
    function ReadNetworkParameters(out Params:TS7PlusNetworkParameters):Boolean;
    //: Performs PLC password authentication (legitimation), required by some PLCs before
    //: SetMultiVariables/DB writes are accepted even though reads are open (a protection
    //: level configured in TIA Portal). Must be called after Connect, with TLS active.
    //: Tries the "new" AES-256-CBC style first, falling back to legacy SHA-1/XOR if that's
    //: rejected. Username is only needed for the new-style with an explicit login name;
    //: leave it empty for a plain password.
    function Authenticate(const Password:AnsiString; const Username:AnsiString=''):Boolean;

    //: Creates a subscription (CreateObject, ClassId=ClassSubscription) that makes the PLC
    //: push on-change Notifications for Items instead of having to poll them via
    //: GetMultiVariables - see Subscriptions/Subscription.cs. Items[i]'s Notification
    //: reference id is i+1 (1-based, matching insertion order) - see
    //: BuildSubscriptionReferenceList. CycleTimeMs is the PLC-side sampling interval
    //: (~100ms minimum in practice). On success, SubscriptionObjectId identifies the
    //: subscription for SubscriptionSetCreditLimit/SubscriptionDelete.
    //: RouteMode/UseFixedRelationId/IncludeAttr1055/CreditLimitOverride are exploratory
    //: knobs (default to the values already validated as correct against the reference and
    //: real hardware) - see the "Download error (IDs & states [main, sub, TI, next])!"
    //: investigation in s7commplus_subscription_test.lpr's combo-sweep mode.
    function SubscriptionCreate(const Items:TS7PlusMultiReadItemArray; CycleTimeMs:Word;
                                 RouteMode:Byte=$14; UseFixedRelationId:Boolean=false;
                                 IncludeAttr1055:Boolean=true; CreditLimitOverride:SmallInt=10):Boolean;
    //: Renews the subscription's notification "credit" - the PLC stops pushing
    //: Notifications once NotificationCreditTick reaches the last limit set, so this must
    //: be called again (with a higher limit) before that happens to keep updates flowing.
    //: Fire-and-forget (TransportFlags=0x74 - the reference marks this "no response needed").
    function SubscriptionSetCreditLimit(Limit:SmallInt):Boolean;
    //: Deletes the last subscription created (LastSubscriptionObjectId); false when there is
    //: none. The session's other subscriptions keep running.
    function SubscriptionDelete:Boolean;
    //: Deletes one subscription by its object id (DeleteObject of that object only, not of
    //: the session's subscription container, so new subscriptions can still be created).
    //: An id of 0 sends nothing and returns false.
    function SubscriptionDeleteById(ObjectId:Cardinal):Boolean;
    //: Parses one incoming Notification frame (unsolicited, Opcode=Notification - arrives
    //: interleaved with ordinary responses on the same connection, so callers must peek the
    //: opcode of whatever LogicalRecv returns before assuming it's a reply to their own
    //: last request). Values are keyed by the same 1-based reference id
    //: BuildSubscriptionReferenceList assigned to each subscribed item.
    function ParseNotification(const Frame:TBytes; out CreditTick:Byte; out Values:TS7PlusNotificationValueArray):Boolean; overload;
    //: Same as above, also reporting the items the PLC flagged with an error status (no value).
    function ParseNotification(const Frame:TBytes; out CreditTick:Byte; out Values:TS7PlusNotificationValueArray;
                               out Errors:TS7PlusNotificationErrorArray):Boolean; overload;
    //: One fragment of a V3 message without its [$20][32-byte HMAC] prefix (other versions as they are).
    class function StripV3FragmentHash(Version:Byte; const Fragment:TBytes):TBytes;
    //: V3 frames carry a [hashLen byte][hashLen-byte HMAC] prefix before the actual body.
    //: Returns Body without it (unchanged for other versions, or when Body already starts at
    //: a Notification opcode). SendRequest strips the same prefix from ordinary responses.
    class function StripV3HashPrefix(Version:Byte; const Body:TBytes):TBytes;
    //: Blocks (up to the CommPort's own configured Timeout) for one incoming frame and
    //: returns its body starting at the Opcode byte (same slice ParseNotification expects,
    //: or what SendRequest would treat as a response body's Opcode..TransportFlags prefix).
    //: Only meaningful when nothing else is concurrently expecting a reply on this
    //: connection - see SubscriptionWaitNotification in TS7CommPlusDriver.
    function WaitForFrame(out FrameBody:TBytes):Boolean;
    //: Waits up to WaitMs for the next notification and parses it. Queued notifications
    //: (the ones that arrived during another request's round-trip) come first and never
    //: wait. Got=false with a True result means nothing arrived in time (not an error:
    //: unlike WaitForFrame this does not run into the port's read timeout nor count a
    //: communication error). A False result is a real failure (connection broken, or a
    //: frame that could not be read) - the caller should treat the session as lost.
    //: Frames that are neither notifications nor ignorable system events are discarded.
    function PollNotification(WaitMs:LongInt; out Got:Boolean; out CreditTick:Byte;
                              out Values:TS7PlusNotificationValueArray;
                              out Errors:TS7PlusNotificationErrorArray):Boolean;
    //: How many notifications are waiting in the queue (see PollNotification).
    function PendingNotificationCount:Integer;
    //: Subscribes to the alarms (S7-1200/1500): the PLC then sends a notification for each alarm that
    //: comes or goes, which PollNotification (and so WaitAlarms) collects. Languages are the languages of
    //: the texts to keep (empty = all). SendTextsAndFilter asks the PLC to send the texts with the
    //: notification; S7-1200 without TLS refuse it (the creation fails): use False there. CreditLimit as in
    //: SubscriptionCreate (-1 = unlimited); it is renewed by WaitAlarms. Returns False when the PLC refuses.
    function AlarmSubscriptionCreate(const Languages:array of Cardinal; SendTextsAndFilter:Boolean=true;
                                     CreditLimit:SmallInt=10):Boolean;
    //: Removes the alarm subscription (only that object; the data subscriptions are not touched).
    function AlarmSubscriptionDelete:Boolean;
    //: True while there is an alarm subscription in this session.
    function AlarmSubscriptionActive:Boolean;
    //: Waits up to WaitMs for the traffic of the alarm subscription and returns the alarms that came in
    //: (the ones queued by an earlier PollNotification too); the credit is renewed here. False when the
    //: connection broke. Alarms empty = none arrived.
    function WaitAlarms(WaitMs:LongInt; out Alarms:TS7PlusAlarmArray):Boolean;
    //: The alarms already received and not yet handed over, without waiting for anything.
    procedure TakeQueuedAlarms(out Alarms:TS7PlusAlarmArray);
    //: ObjectId the PLC assigned to the most recent successful SubscriptionCreate.
    property LastSubscriptionObjectId:Cardinal read FSubscriptionObjectId;
    //: True when the session got the ClassSubscriptions container a subscription needs as
    //: its parent object (not the case for every session, e.g. the legacy V1 one).
    function HasSubscriptionContainer:Boolean;
    //: Subscription object id and notification sequence number of the last notification
    //: ParseNotification understood (a connection can hold several subscriptions; the
    //: credit of each is tracked separately).
    property LastNotificationSubscriptionId:Cardinal read FLastNotifSubscriptionId;
    property LastNotificationSequence:Cardinal read FLastNotifSequence;
    //: Same as SubscriptionSetCreditLimit, for a specific subscription object (a
    //: connection can hold several: one per SubscriptionCreate).
    function SubscriptionSetCreditLimitFor(ObjectId:Cardinal; Limit:SmallInt):Boolean;

    //-- Block upload (read-only, Phase 4 first slice) ------------------------
    //: Uploads (reads) a compiled block's raw body from the PLC via GetVarSubStreamed, using
    //: the same "Addressarray" shape confirmed for GetLegitimationChallenge/
    //: GetEffectiveProtectionLevel, generalized to a 2-element address (BlockType,
    //: BlockNumber) instead of a single attribute id. BlockType uses the same numbering as
    //: TS7PlusSoftDataType's BLOCK_* values (e.g. 25=DB, 24=FC, 23=FB, 36=OB) - neither
    //: available reference (python-snap7, thomas-v2/S7CommPlusDriver) has a validated
    //: implementation of this; this is a first attempt, iterated against real hardware.
    //: Does not (yet) reassemble multi-fragment responses - large blocks may fail.
    function UploadBlock(BlockType, BlockNumber:Cardinal; out Data:TBytes):Boolean;

    property Connected:Boolean read FConnected;
    //: A request failed on the wire (send, receive or reassembly): the bytes of the stream can
    //: no longer be trusted, so the session was dropped (Connected=false) and only a new TCP
    //: connection can carry another one. Cleared by Connect.
    property StreamLost:Boolean read FStreamLost;
    property SessionId:Cardinal read FSessionId;
    //: The SubscriptionContainer object id the PLC assigned at session setup (the live equivalent of the
    //: ES-session container the download references); used to seed the block-download id remap.
    property SubscriptionsContainerObjectId:Cardinal read FSubscriptionsContainerObjectId;
    property ProtocolVersion:Byte read FProtocolVersion;
    property SessionSetupOK:Boolean read FSessionSetupOK;
    //: A PLC without TLS that advertises only its key family ("00", "01" in attribute 233) and not
    //: which key it holds takes the SessionKey of one of the family's bundled keys: KeyCandidate
    //: is the fingerprint ("FF:HHHHHHHHHHHHHHHH") Connect tries with such a PLC. Without one,
    //: Connect fails with AdvertisedKeyFamily set, so that the caller tries the candidates of
    //: S7PlusHarpoKeys.FingerprintsForFamily, each on a new TCP connection; a full fingerprint
    //: from the PLC wins over the candidate. (gijzelaerr/s7commplus #321)
    property KeyCandidate:String read FKeyCandidate write FKeyCandidate;
    //: The key family the PLC advertised without a key, when the last Connect failed for want of a
    //: KeyCandidate; -1 otherwise.
    property AdvertisedKeyFamily:Integer read FAdvertisedKeyFamily;
    //: The last Connect failed because the PLC refused the SessionKey of KeyCandidate (or the
    //: candidate is of another family than the PLC's).
    property KeyCandidateRejected:Boolean read FKeyCandidateRejected;
    //: The PLC took the SessionKey of KeyCandidate in the last Connect (even if the session failed
    //: later, for another reason).
    property KeyCandidateAccepted:Boolean read FKeyCandidateAccepted;
    //: Return value (VLQ64) parsed from the last GetMultiVariables/SetMultiVariables
    //: response; 0 means the PLC reported success on that request.
    property LastReturnValue:QWord read FLastReturnValue;
    //: Function code of the last response header SendRequest read (see FLastResponseFunction).
    property LastResponseFunction:Word read FLastResponseFunction;
    //: True when the last response was the generic error frame (S7PlusFunc_Error): the PLC
    //: refused the request outright, regardless of what its first payload value looks like.
    function LastResponseWasError:Boolean;
    property OnDebug:TS7PlusDebugEvent read FOnDebug write FOnDebug;
    //: Whether to activate TLS (after InitSSL, before CreateObject; without TLS no InitSSL is
    //: sent at all, which some CPUs require of a clear session). Most S7-1200/1500
    //: firmware from TIA Portal V15+ requires this for anything beyond the initial
    //: handshake - default true. Set to false only for known-legacy V1-only firmware.
    //: TPDU size asked for at the COTP connect, as the ISO 8073 code: $07=128, $08=256, $09=512,
    //: $0A=1024 (default), $0B=2048, $0C=4096, $0D=8192. The PLC answers with the one it takes;
    //: a bigger TPDU makes every PDU of the session bigger (fragments, replies).
    property TpduSizeCode:Byte read FTpduCode write FTpduCode;
    //: The TPDU size in bytes the PLC confirmed (1024 until a connection is made).
    property TpduBytes:Integer read FTpduBytes;
    //: The certificate(s) of the PLC to trust, as one base64 string of the DER (see
    //: S7PlusCertificate). Empty: whatever certificate the PLC presents is accepted. With a value,
    //: the TLS handshake only succeeds if the PLC presents a certificate that chains to one of them
    //: (or is one of them); the name in the certificate is not compared. Read at each connection.
    property ServerCertificate:AnsiString read FServerCertificate write FServerCertificate;
    //: The certificate THIS side presents when the PLC asks for one (mutual TLS) and its private key:
    //: a PEM text (the certificate, its chain and the key), the name of a file (PEM or PKCS#12, read
    //: at each connection) or the base64 of a PKCS#12. Empty: no client certificate. When set but
    //: unusable (wrong password, key of another certificate...) the connection fails, with the
    //: reason on OnDebug; it never goes on without it. Read at each connection.
    property ClientCertificate:AnsiString read FClientCertificate write FClientCertificate;
    //: The password of an encrypted private key (PEM) or of the PKCS#12 of ClientCertificate.
    property ClientCertificatePassword:AnsiString read FClientCertificatePassword write FClientCertificatePassword;
    //: The certificate the PLC presented in the last TLS handshake, as base64 of its DER ('' until
    //: one succeeded). Copy it into ServerCertificate to trust that very PLC from then on.
    property PeerCertificate:AnsiString read FPeerCertificate;
    property UseTLS:Boolean read FUseTLS write FUseTLS;
    //: True once the TLS tunnel is established and in use for all further messages.
    property TLSActive:Boolean read FTLSActive;
    //: Diagnostic only: milliseconds to sleep right before sending the structured
    //: Explore(OMS TypeInfo container) request in EnsureTypeInfoObjects. Used to test
    //: whether the PLC needs breathing room between the preceding GetMultiVariables
    //: call and Explore. Default 0 (no delay).
    property ExploreDelayMs:Integer read FExploreDelayMs write FExploreDelayMs;
    //: Most items sent in ONE GetMultiVariables/SetMultiVariables request; ReadMultipleSymbolic
    //: and WriteMultipleSymbolic split bigger batches into several requests. Default 100
    //: (S7PlusDefaultMaxItemsPerRequest): the PLC refuses a request with 101 or more items with
    //: an error code - measured on a PLCSim; the reference drivers do not document a limit, so
    //: raise it only after checking the PLC at hand. Minimum 1.
    property MaxItemsPerRequest:Integer read FMaxItemsPerRequest write SetMaxItemsPerRequest;
  end;

//: Formats bytes as a space-separated hex string, for debug traces.
function S7PlusHexStr(const B:TBytes):String;

//: Whether a PLC of this key family refreshes its SessionKey in-session (vs. ending the
//: session, which forces a reconnect). Only the S7-1200 family renews; an S7-1500 without
//: TLS refuses the key write and drops the link, and PLCSIM resets (gijzelaerr/s7commplus
//: #186). See S7PlusSessionKeyRenewIntervalMs and TS7PlusConnection.RenewSessionKey.
function S7PlusFamilyRenewsSessionKey(Family:TS7PlusHarpoKeyFamily):Boolean;

//: The ServerSessionVersion a PLCSIM (key family 03) SetupSession echoes: the device string
//: (element 319, the "PAOM string") emptied, as TIA Portal does, and elements 315-318 rewritten
//: to the real S7-1500 values - PLCSIM Advanced refuses the later password legitimation when
//: the echo carries its own (gijzelaerr/s7commplus _patch_plcsim_server_session_version). The
//: struct is walked at element boundaries; from the first element whose size is unknown on,
//: the bytes are copied as they are.
function S7PlusPlcSimServerSessionVersion(const Raw:TBytes):TBytes;

implementation

function S7PlusFamilyRenewsSessionKey(Family:TS7PlusHarpoKeyFamily):Boolean;
begin
  Result := Family=hkfS7_1200;
end;

function S7PlusHexStr(const B:TBytes):String;
const
  HexDigits:array[0..15] of Char = '0123456789ABCDEF';
var
  i, p:Integer;
begin
  if Length(B)=0 then begin
    Result := '';
    exit;
  end;
  SetLength(Result, Length(B)*3-1);
  p := 1;
  for i:=0 to High(B) do begin
    if i>0 then begin
      Result[p] := ' ';
      inc(p);
    end;
    Result[p]   := HexDigits[B[i] shr 4];
    Result[p+1] := HexDigits[B[i] and $0F];
    inc(p, 2);
  end;
end;

function BytesConcat(const A, B:TBytes):TBytes;
begin
  SetLength(Result, Length(A)+Length(B));
  if Length(A)>0 then Move(A[0], Result[0], Length(A));
  if Length(B)>0 then Move(B[0], Result[Length(A)], Length(B));
end;

function BytesOf(const B:array of Byte):TBytes;
begin
  SetLength(Result, Length(B));
  if Length(B)>0 then
    Move(B[0], Result[0], Length(B));
end;

function BytesCopy(const A:TBytes; Start, Len:Integer):TBytes;
begin
  if Len<0 then Len := 0;
  if (Start+Len)>Length(A) then Len := Length(A)-Start;
  if Len<0 then Len := 0;
  SetLength(Result, Len);
  if Len>0 then
    Move(A[Start], Result[0], Len);
end;

function S7PlusPlcSimServerSessionVersion(const Raw:TBytes):TBytes;
var
  Offset, ValueStart, ElemEnd, Cursor, c:Integer;
  Key, Len_:Cardinal;
  Flags, DataType:Byte;
  Replacement:TBytes;
  Known:Boolean;
begin
  Result := Raw;
  if (Length(Raw)<6) or (Raw[1]<>S7PlusType_STRUCT) then exit;
  SetLength(Result, 0);
  Cursor := 0;
  Offset := 6; //flags + datatype + 4-byte struct id
  try
    while Offset<Length(Raw) do begin
      Key := DecodeUInt32VLQ(Raw, Offset, c);
      Inc(Offset, c);
      if Key=0 then break; //terminator
      if Offset+2>Length(Raw) then break;
      Flags := Raw[Offset];
      DataType := Raw[Offset+1];
      ValueStart := Offset+2;
      if (Flags and $10)<>0 then break; //an array: size not walked
      if DataType=S7PlusType_UDINT then begin
        DecodeUInt32VLQ(Raw, ValueStart, c);
        ElemEnd := ValueStart+c;
      end else if DataType in [S7PlusType_WSTRING, S7PlusType_BLOB] then begin
        Len_ := DecodeUInt32VLQ(Raw, ValueStart, c);
        ElemEnd := ValueStart+c+Integer(Len_);
        if ElemEnd>Length(Raw) then break;
      end else
        break;
      Known := true;
      case Key of
        315, 316: Replacement := TBytes.Create($84, $00);
        317, 318: Replacement := TBytes.Create($84, $81, $82, $40);
        319: if DataType=S7PlusType_WSTRING then Replacement := TBytes.Create($00) //length 0
             else Known := false;
      else
        Known := false;
      end;
      if Known then begin
        //only the value changes: key, flags and datatype stay
        Result := BytesConcat(Result, BytesCopy(Raw, Cursor, ValueStart-Cursor));
        Result := BytesConcat(Result, Replacement);
        Cursor := ElemEnd;
      end;
      Offset := ElemEnd;
    end;
  except
    //a damaged value: copy the rest as it is
  end;
  Result := BytesConcat(Result, BytesCopy(Raw, Cursor, Length(Raw)-Cursor));
end;


//: Scalar response trailer used by some S7-1200 firmware for single-byte reads: 00 04 00 00 00 00.
const
  ScalarResponseSuffix:array[0..5] of Byte = ($00,$04,$00,$00,$00,$00);

function EndsWithScalarSuffix(const Data:TBytes):Boolean;
var
  i, base:Integer;
begin
  Result := Length(Data)>=Length(ScalarResponseSuffix);
  if not Result then exit;
  base := Length(Data)-Length(ScalarResponseSuffix);
  for i:=0 to High(ScalarResponseSuffix) do
    if Data[base+i]<>ScalarResponseSuffix[i] then begin
      Result := false;
      exit;
    end;
end;

{ TS7PlusConnection }

procedure TS7PlusConnection.SetMaxItemsPerRequest(AValue:Integer);
begin
  if AValue<1 then AValue := 1;
  FMaxItemsPerRequest := AValue;
end;

constructor TS7PlusConnection.Create(ACommPort:TCommPortDriver; ADriverID:Cardinal);
begin
  inherited Create;
  FMaxItemsPerRequest := S7PlusDefaultMaxItemsPerRequest;
  FCommPort := ACommPort;
  FDriverID := ADriverID;
  FAdvertisedKeyFamily := -1;
  FSequenceNumber := 0;
  FSessionId := 0;
  FProtocolVersion := S7PlusVersion_V1;
  FConnected := false;
  FSessionSetupOK := false;
  FSrcRef := $0001;
  FTpduCode := $0A;
  FTpduBytes := 1024;
  //Most S7-1200/1500 firmware from TIA Portal V15+ requires TLS for anything beyond
  //the initial handshake (InitSSL/CreateObject) - default to on.
  FUseTLS := true;
  FTLSActive := false;
  FWithIntegrityId := false;
  FIntegrityIdRead := 0;
  FIntegrityIdWrite := 0;
end;

destructor TS7PlusConnection.Destroy;
begin
  ReleaseTLS;
  inherited Destroy;
end;

function TS7PlusConnection.NextSequenceNumber:Word;
begin
  Result := FSequenceNumber;
  FSequenceNumber := (FSequenceNumber+1) and $FFFF;
end;

procedure TS7PlusConnection.Debug(const Msg:String);
begin
  if Assigned(FOnDebug) then
    FOnDebug(Self, Msg);
end;

//===========================================================================
// TPKT/COTP transport
//===========================================================================

function TS7PlusConnection.CotpConnect:Boolean;
var
  BasePDU, Params, CallingTSAP, CalledTSAP, PDUSizeParam, CotpPDU, Frame:TBytes;
  TotalLen:Byte;
  IOResult1, IOResult2:TIOPacket;
  res:LongInt;
  RemoteTSAPBytes:TBytes;
  i, RespLen:Integer;
begin
  Result := false;
  FConnected := false;
  if (FCommPort=nil) or (not FCommPort.ReallyActive) then exit;

  //-- Calling (local) TSAP: fixed 2-byte value $0600.
  CallingTSAP := BytesOf([$C1, 2, Hi(S7PlusLocalTSAP), Lo(S7PlusLocalTSAP)]);

  //-- Called (remote) TSAP: fixed 16-byte ASCII string "SIMATIC-ROOT-HMI".
  SetLength(RemoteTSAPBytes, Length(S7PlusRemoteTSAP));
  for i:=1 to Length(S7PlusRemoteTSAP) do
    RemoteTSAPBytes[i-1] := Byte(S7PlusRemoteTSAP[i]);
  CalledTSAP := BytesConcat(BytesOf([$C2, Length(RemoteTSAPBytes)]), RemoteTSAPBytes);

  //-- Requested TPDU size (default code $0A = 1024 bytes).
  PDUSizeParam := BytesOf([$C0, 1, FTpduCode]);

  Params := BytesConcat(BytesConcat(CallingTSAP, CalledTSAP), PDUSizeParam);

  //-- COTP CR base: PDU type + dst-ref(0) + src-ref + class/option(0).
  BasePDU := BytesOf([$E0, 0,0, Hi(FSrcRef),Lo(FSrcRef), $00]);
  TotalLen := 6 + Length(Params);

  CotpPDU := BytesConcat(BytesConcat(BytesOf([TotalLen]), BasePDU), Params);

  SetLength(Frame, 4+Length(CotpPDU));
  Frame[0] := 3; Frame[1] := 0;
  Frame[2] := Hi(Word(Length(Frame)));
  Frame[3] := Lo(Word(Length(Frame)));
  Move(CotpPDU[0], Frame[4], Length(CotpPDU));

  Debug('COTP CR >> '+S7PlusHexStr(Frame));

  res := FCommPort.IOCommandSync(iocWriteRead, Length(Frame), Frame, 4, FDriverID, 0, @IOResult1);
  if (res=0) or (IOResult1.ReadIOResult<>iorOK) or (IOResult1.Received<>4) then begin
    Debug(Format('COTP CC << falha ao ler cabecalho TPKT (res=%d ioresult=%d received=%d)',[res,Ord(IOResult1.ReadIOResult),IOResult1.Received]));
    exit;
  end;

  RespLen := IOResult1.BufferToRead[2]*$100 + IOResult1.BufferToRead[3];
  if RespLen<4 then begin
    Debug(Format('COTP CC << tamanho TPKT invalido (%d)',[RespLen]));
    exit;
  end;

  res := FCommPort.IOCommandSync(iocRead, 0, nil, RespLen-4, FDriverID, 0, @IOResult2);
  if (res=0) or (IOResult2.ReadIOResult<>iorOK) or (IOResult2.Received<>Cardinal(RespLen-4)) then begin
    Debug(Format('COTP CC << falha ao ler corpo (res=%d ioresult=%d received=%d esperado=%d)',[res,Ord(IOResult2.ReadIOResult),IOResult2.Received,RespLen-4]));
    exit;
  end;

  Debug('COTP CC << '+S7PlusHexStr(IOResult1.BufferToRead)+' '+S7PlusHexStr(IOResult2.BufferToRead));

  //-- Response must be a COTP Connection Confirm ($D0).
  if (Length(IOResult2.BufferToRead)<2) or (IOResult2.BufferToRead[1]<>$D0) then begin
    Debug('COTP CC << PDU nao e Connection Confirm ($D0)');
    exit;
  end;

  //-- The TPDU size the PLC takes: parameter $C0 of the Connection Confirm (it may be smaller).
  FTpduBytes := 1 shl 10;
  i := 6;       //after length, type, dst-ref(2), src-ref(2), class
  while i+1<Length(IOResult2.BufferToRead) do begin
    if (IOResult2.BufferToRead[i]=$C0) and (IOResult2.BufferToRead[i+1]=1) and (i+2<Length(IOResult2.BufferToRead)) and
       (IOResult2.BufferToRead[i+2]>=7) and (IOResult2.BufferToRead[i+2]<=$0D) then
      FTpduBytes := 1 shl IOResult2.BufferToRead[i+2];
    Inc(i, 2+IOResult2.BufferToRead[i+1]);
  end;
  Debug(Format('COTP: TPDU pedido %d, confirmado %d bytes.', [1 shl FTpduCode, FTpduBytes]));

  Result := true;
  FConnected := true;
  Debug('COTP conectado.');
end;

function TS7PlusConnection.TransportSend(const Frame:TBytes):Boolean;
var
  Msg:TBytes;
  res:LongInt;
begin
  Result := false;
  if (FCommPort=nil) or (not FCommPort.ReallyActive) then exit;

  //-- COTP Data-Transfer header (3 bytes: len=2, type=$F0, EOT+seq=$80) + TPKT header (4 bytes).
  SetLength(Msg, 7+Length(Frame));
  Msg[4] := $02; Msg[5] := $F0; Msg[6] := $80;
  if Length(Frame)>0 then
    Move(Frame[0], Msg[7], Length(Frame));
  Msg[0] := 3; Msg[1] := 0;
  Msg[2] := Hi(Word(Length(Msg)));
  Msg[3] := Lo(Word(Length(Msg)));

  Debug('TPKT/COTP-DT >> '+S7PlusHexStr(Msg));

  res := FCommPort.IOCommandSync(iocWrite, Length(Msg), Msg, 0, FDriverID, 0, nil);
  Result := res<>0;
  if not Result then
    Debug('TPKT/COTP-DT >> falha ao escrever no socket');
end;

function TS7PlusConnection.TransportRecv(out Frame:TBytes):TIOResult;
var
  IOResult1, IOResult2:TIOPacket;
  res, len:LongInt;
begin
  SetLength(Frame, 0);
  Result := iorNotReady;

  res := FCommPort.IOCommandSync(iocRead, 0, nil, 7, FDriverID, 0, @IOResult1);
  if res=0 then begin
    Debug('TPKT/COTP-DT << falha ao ler cabecalho (porta indisponivel)');
    exit;
  end;
  if (IOResult1.ReadIOResult<>iorOK) or (IOResult1.Received<>7) then begin
    Result := IOResult1.ReadIOResult;
    Debug(Format('TPKT/COTP-DT << falha ao ler cabecalho (ioresult=%d received=%d)',[Ord(IOResult1.ReadIOResult),IOResult1.Received]));
    exit;
  end;

  len := IOResult1.BufferToRead[2]*$100 + IOResult1.BufferToRead[3];
  if len<=7 then begin
    Result := iorOK;
    Debug('TPKT/COTP-DT << frame vazio (len<=7)');
    exit;
  end;

  res := FCommPort.IOCommandSync(iocRead, 0, nil, len-7, FDriverID, 0, @IOResult2);
  if res=0 then begin
    Debug('TPKT/COTP-DT << falha ao ler corpo (porta indisponivel)');
    exit;
  end;
  if (IOResult2.ReadIOResult<>iorOK) or (IOResult2.Received<>Cardinal(len-7)) then begin
    Result := IOResult2.ReadIOResult;
    Debug(Format('TPKT/COTP-DT << falha ao ler corpo (ioresult=%d received=%d esperado=%d)',[Ord(IOResult2.ReadIOResult),IOResult2.Received,len-7]));
    exit;
  end;

  SetLength(Frame, len-7);
  if Length(Frame)>0 then
    Move(IOResult2.BufferToRead[0], Frame[0], Length(Frame));
  Result := iorOK;
  Debug('TPKT/COTP-DT << '+S7PlusHexStr(Frame));
end;

//===========================================================================
// TLS tunnel (V2+) - TLS records travel as the payload of plain COTP DT frames;
// TPKT/COTP framing itself is never encrypted. Uses a memory-BIO pair so OpenSSL
// never touches the socket directly - every byte it wants to send/receive is
// pumped through TransportSend/TransportRecv above.
//===========================================================================

procedure TS7PlusConnection.TLSFlushOutgoing;
var
  Buf:TBytes;
  Pending, N:clong;
begin
  Pending := BIO_ctrl(FWriteBIO, BIO_CTRL_PENDING, 0, nil);
  while Pending>0 do begin
    SetLength(Buf, Pending);
    N := BIO_read(FWriteBIO, @Buf[0], Pending);
    if N>0 then begin
      SetLength(Buf, N);
      TransportSend(Buf);
    end;
    Pending := BIO_ctrl(FWriteBIO, BIO_CTRL_PENDING, 0, nil);
  end;
end;

function TS7PlusConnection.TLSReadIncoming:Boolean;
var
  Buf:TBytes;
begin
  Result := TransportRecv(Buf)=iorOK;
  if Result and (Length(Buf)>0) then
    BIO_write(FReadBIO, @Buf[0], Length(Buf))
  else
    Result := false;
end;

function TS7PlusConnection.ActivateTLS:Boolean;
var
  Ret, Err:cint;
  Retries:Integer;
  Trusted:TS7PlusCertDERArray;
  Why:String;
  Cred:TBytes;
begin
  Result := false;

  if not S7PlusSSLLoad then begin
    Debug('ActivateTLS: '+S7PlusSSLLoadError);
    exit;
  end;

  FSSLCtx := SSL_CTX_new(TLS_client_method());
  if FSSLCtx=nil then begin
    Debug('ActivateTLS: SSL_CTX_new falhou');
    S7PlusSSLUnload;
    exit;
  end;

  //Matches the cipher/group/option set known to be accepted by S7-1200/1500 firmware
  //(TIA Portal V15+): TLS >=1.2, ECDHE/AES-GCM preferred, EC groups restricted to
  //P-256/X25519/P-384 (the PLC RSTs the connection on unsupported groups like X448/
  //ffdhe*). P-256 listed FIRST: OpenSSL only pre-generates a proactive TLS 1.3 key_share
  //for the first group in this list (the rest are only advertised in supported_groups,
  //needing a HelloRetryRequest to actually get used) - confirmed against a S7-1513 FW
  //2.9.2 that RSTs the connection right after ClientHello when the only key_share offered
  //is X25519 (its embedded TLS stack apparently doesn't do HelloRetryRequest and needs a
  //key_share it can use immediately). P-256 is supported near-universally, including by
  //that older firmware, so putting it first keeps both old and new firmware happy without
  //needing a second round trip.
  S7PlusSSLCtxSetMinProtoVersion(FSSLCtx, TLS1_2_VERSION);
  SSL_CTX_set_cipher_list(FSSLCtx,
    'ECDHE-RSA-AES128-GCM-SHA256:ECDHE-RSA-AES256-GCM-SHA384:'+
    'AES128-GCM-SHA256:AES256-GCM-SHA384:AES128-SHA256:AES256-SHA256');
  S7PlusSSLCtxSet1GroupsList(FSSLCtx, 'P-256:X25519:P-384');
  SSL_CTX_set_options(FSSLCtx, SSL_OP_NO_TICKET or SSL_OP_NO_ENCRYPT_THEN_MAC or SSL_OP_NO_EXTENDED_MASTER_SECRET);
  //The certificate of this side, for a PLC that asks for one. If what is configured cannot be
  //used, the connection fails: going on without it would only be refused later, with no hint why.
  if Trim(FClientCertificate)<>'' then begin
    if not S7PlusClientCredentialToBytes(FClientCertificate, Cred, Why) then begin
      Debug('ActivateTLS: ClientCertificate invalido ('+Why+') - conexao recusada.');
      SSL_CTX_free(FSSLCtx); FSSLCtx := nil;
      S7PlusSSLUnload;
      exit;
    end;
    if not S7PlusSSLCtxUseClientCertificate(FSSLCtx, Cred, FClientCertificatePassword, Why) then begin
      Debug('ActivateTLS: o OpenSSL nao aceitou o ClientCertificate ('+Why+') - conexao recusada.');
      SSL_CTX_free(FSSLCtx); FSSLCtx := nil;
      S7PlusSSLUnload;
      exit;
    end;
    Debug('ActivateTLS: certificado de cliente carregado.');
  end;
  if FServerCertificate='' then
    //No certificate configured: accept whatever the PLC presents, as the reference
    //implementation does without tls_ca.
    SSL_CTX_set_verify(FSSLCtx, SSL_VERIFY_NONE, nil)
  else begin
    //A certificate was configured: the PLC must prove it is that one (or signed by it). If what
    //is configured cannot be used, the connection fails - it must never fall back to "accept all".
    if not S7PlusCertBase64ToDER(FServerCertificate, Trusted) then begin
      Debug('ActivateTLS: ServerCertificate nao e um certificado (base64 de DER) valido - conexao recusada.');
      SSL_CTX_free(FSSLCtx); FSSLCtx := nil;
      S7PlusSSLUnload;
      exit;
    end;
    if S7PlusSSLCtxTrustCertificates(FSSLCtx, Trusted)<=0 then begin
      Debug('ActivateTLS: o OpenSSL nao aceitou o ServerCertificate - conexao recusada.');
      SSL_CTX_free(FSSLCtx); FSSLCtx := nil;
      S7PlusSSLUnload;
      exit;
    end;
    Debug(Format('ActivateTLS: verificando o certificado do CLP contra %d certificado(s) configurado(s).', [Length(Trusted)]));
  end;

  FSSL := SSL_new(FSSLCtx);
  if FSSL=nil then begin
    Debug('ActivateTLS: SSL_new falhou');
    SSL_CTX_free(FSSLCtx); FSSLCtx := nil;
    exit;
  end;

  FReadBIO  := BIO_new(BIO_s_mem());
  FWriteBIO := BIO_new(BIO_s_mem());
  SSL_set_bio(FSSL, FReadBIO, FWriteBIO); //FSSL now owns both BIOs

  SSL_set_connect_state(FSSL);

  Debug('ActivateTLS: iniciando handshake TLS (tunelado em frames COTP)...');

  Retries := 0;
  repeat
    Ret := SSL_do_handshake(FSSL);
    if Ret=1 then begin
      TLSFlushOutgoing;
      break;
    end;

    Err := SSL_get_error(FSSL, Ret);
    if Err=SSL_ERROR_WANT_READ then begin
      TLSFlushOutgoing;
      if not TLSReadIncoming then begin
        Debug('ActivateTLS: falha ao ler frame COTP durante o handshake');
        ReleaseTLS;
        exit;
      end;
    end else if Err=SSL_ERROR_WANT_WRITE then
      TLSFlushOutgoing
    else begin
      Debug(Format('ActivateTLS: handshake falhou (SSL_get_error=%d, ret=%d)',[Err,Ret]));
      Why := S7PlusSSLVerifyErrorText(FSSL);
      if Why<>'' then
        Debug('ActivateTLS: o certificado do CLP nao confere com o ServerCertificate: '+Why);
      if Trim(FClientCertificate)<>'' then
        Debug('ActivateTLS: (um ClientCertificate estava configurado: o CLP pode ter recusado esse certificado)');
      ReleaseTLS;
      exit;
    end;

    inc(Retries);
  until Retries>200; //generous cap - a real handshake takes a handful of round-trips

  if Retries>200 then begin
    Debug('ActivateTLS: handshake nao terminou dentro do limite de tentativas');
    ReleaseTLS;
    exit;
  end;

  FTLSActive := true;
  //the certificate the PLC presented, for the user to copy into ServerCertificate
  FPeerCertificate := S7PlusDerToBase64(S7PlusSSLPeerCertificateDER(FSSL));
  Debug(Format('ActivateTLS: OK - versao=%s cipher=%s',
               [SSL_get_version(FSSL), SSL_CIPHER_get_name(SSL_get_current_cipher(FSSL))]));
  Result := true;
end;

procedure TS7PlusConnection.ReleaseTLS;
begin
  if FSSL<>nil then begin
    SSL_free(FSSL); //also frees FReadBIO/FWriteBIO (ownership transferred by SSL_set_bio)
    FSSL := nil;
    FReadBIO := nil;
    FWriteBIO := nil;
  end;
  if FSSLCtx<>nil then begin
    SSL_CTX_free(FSSLCtx);
    FSSLCtx := nil;
  end;
  if FTLSActive then
    S7PlusSSLUnload;
  FTLSActive := false;
end;

function TS7PlusConnection.LogicalSend(const Frame:TBytes):Boolean;
var
  N:cint;
begin
  if not FTLSActive then begin
    Result := TransportSend(Frame);
    exit;
  end;

  Result := false;
  if Length(Frame)=0 then exit;

  N := SSL_write(FSSL, @Frame[0], Length(Frame));
  TLSFlushOutgoing;
  Result := N=Length(Frame);
  if not Result then
    Debug(Format('LogicalSend: SSL_write retornou %d (esperado %d)',[N,Length(Frame)]));
end;

function TS7PlusConnection.LogicalRecv(out Frame:TBytes):TIOResult;
var
  Buf:array[0..65535] of Byte;
  N, Err:cint;
  Retries:Integer;
begin
  SetLength(Frame, 0);
  if not FTLSActive then begin
    Result := TransportRecv(Frame);
    exit;
  end;

  Result := iorNotReady;
  Retries := 0;
  repeat
    N := SSL_read(FSSL, @Buf[0], SizeOf(Buf));
    if N>0 then begin
      SetLength(Frame, N);
      Move(Buf[0], Frame[0], N);
      Result := iorOK;
      Debug(Format('LogicalRecv: SSL_read decifrou %d bytes: ',[N])+S7PlusHexStr(Frame));
      exit;
    end;

    Err := SSL_get_error(FSSL, N);
    if Err=SSL_ERROR_WANT_READ then begin
      if not TLSReadIncoming then begin
        Debug('LogicalRecv: falha ao ler frame COTP');
        Result := iorTimeOut;
        exit;
      end;
    end else begin
      Debug(Format('LogicalRecv: SSL_read falhou (SSL_get_error=%d)',[Err]));
      Result := iorNotReady;
      exit;
    end;

    inc(Retries);
  until Retries>200;

  Debug('LogicalRecv: excedeu o limite de tentativas de leitura TLS');
end;

function TS7PlusConnection.EnsureBuffered(N:Integer):Boolean;
var
  Chunk:TBytes;
begin
  Result := true;
  while Length(FRecvBuf)<N do begin
    if LogicalRecv(Chunk)<>iorOK then begin
      Result := false;
      exit;
    end;
    if Length(Chunk)=0 then begin
      Result := false;
      exit;
    end;
    FRecvBuf := BytesConcat(FRecvBuf, Chunk);
  end;
end;

class function TS7PlusConnection.IsNotificationMessage(const Data:TBytes):Boolean;
begin
  Result := ((Length(Data)>0) and (Data[0]=S7PlusOpcode_Notification)) or
            ((Length(Data)>33) and (Data[0]=$20) and (Data[33]=S7PlusOpcode_Notification));
end;

//: Receives one complete reply (all its fragments). A Notification that arrives instead of
//: (or before) the reply is queued for PollNotification and the wait continues - it is
//: judged on the whole reassembled message, never on a fragment's version byte (see the
//: note in ReassembledRecvOnce about why fragments must not be second-guessed).
function TS7PlusConnection.ReassembledRecv(out Data:TBytes):Boolean;
const
  MaxInterleavedNotifications = 256;
var
  Notifications:Integer;
begin
  Notifications := 0;
  repeat
    Result := ReassembledRecvOnce(Data);
    if (not Result) or (not IsNotificationMessage(Data)) then exit;
    Debug(Format('ReassembledRecv: notificacao intercalada enfileirada (%d bytes)',[Length(Data)]));
    QueueNotification(StripV3HashPrefix(S7PlusVersion_V3, Data));
    Inc(Notifications);
  until Notifications>MaxInterleavedNotifications;
  Debug('ReassembledRecv: excesso de notificacoes antes da resposta');
  Result := false;
end;

function TS7PlusConnection.ReassembledRecvOnce(out Data:TBytes):Boolean;
const
  MaxFragments = 4096;
  MaxTotalBytes = 16*1024*1024;
var
  FragLen:Integer;
  Fragments:Integer;
  FragVersion:Byte;
begin
  Result := false;
  SetLength(Data, 0);
  Fragments := 0;

  while true do begin
    Debug(Format('ReassembledRecv: buffer atual = %d bytes, pedindo 4 (cabecalho)',[Length(FRecvBuf)]));
    if not EnsureBuffered(4) then begin
      Debug('ReassembledRecv: falha ao ler cabecalho de fragmento');
      exit;
    end;
    if FRecvBuf[0]<>S7Plus_PROTOCOL_ID then begin
      Debug('ReassembledRecv: cabecalho de fragmento inesperado (nao comeca com $72): '+S7PlusHexStr(BytesCopy(FRecvBuf,0,4)));
      exit;
    end;

    //Note: the fragment's version byte (FRecvBuf[1]) is NOT checked here - continuation
    //fragments of a large reassembled response (e.g. Explore) can legitimately carry a
    //different version marker than the session's protocol version. The reference
    //implementation (python-snap7's _recv_reassembled_payload) only checks the leading
    //protocol id byte and otherwise treats every fragment identically, appending its
    //data to the accumulated payload regardless of the version byte. Special-casing an
    //unexpected version as an unsolicited notification to discard was found to
    //corrupt/truncate the reassembled payload - do not reintroduce that.
    FragVersion := FRecvBuf[1];
    FragLen := (FRecvBuf[2] shl 8) or FRecvBuf[3];
    FRecvBuf := BytesCopy(FRecvBuf, 4, Length(FRecvBuf)-4);
    Debug(Format('ReassembledRecv: cabecalho de fragmento: fragLen=%d (buffer apos remover cabecalho=%d bytes)',[FragLen, Length(FRecvBuf)]));

    if FragLen=0 then break; //standalone trailer (defensive)

    if not EnsureBuffered(FragLen) then begin
      Debug('ReassembledRecv: falha ao ler corpo do fragmento');
      exit;
    end;
    //each fragment of a V3 (SessionKey) message carries its own [$20][HMAC] prefix
    Data := BytesConcat(Data, StripV3FragmentHash(FragVersion, BytesCopy(FRecvBuf, 0, FragLen)));
    FRecvBuf := BytesCopy(FRecvBuf, FragLen, Length(FRecvBuf)-FragLen);
    Debug(Format('ReassembledRecv: fragmento %d consumido (%d bytes), total acumulado=%d, sobra no buffer=%d',
                 [Fragments+1, FragLen, Length(Data), Length(FRecvBuf)]));

    inc(Fragments);
    if (Fragments>MaxFragments) or (Length(Data)>MaxTotalBytes) then begin
      Debug('ReassembledRecv: resposta excede os limites de reassemblagem');
      exit;
    end;

    //Next 4 bytes are either the trailer ($72 ver 0000) or the next fragment's header.
    if not EnsureBuffered(4) then begin
      Debug('ReassembledRecv: falha ao ler cabecalho seguinte (nem trailer nem proximo fragmento chegaram)');
      exit;
    end;
    Debug('ReassembledRecv: proximos 4 bytes (trailer ou proximo cabecalho): '+S7PlusHexStr(BytesCopy(FRecvBuf,0,4)));
    if (FRecvBuf[0]=S7Plus_PROTOCOL_ID) and (FRecvBuf[2]=0) and (FRecvBuf[3]=0) then begin
      FRecvBuf := BytesCopy(FRecvBuf, 4, Length(FRecvBuf)-4); //consume trailer - last fragment
      Debug('ReassembledRecv: trailer encontrado, resposta completa.');
      break;
    end;
  end;

  Result := true;
end;

//===========================================================================
// S7CommPlus session handshake (V1/V2)
//===========================================================================

function TS7PlusConnection.InitSSL:Boolean;
var
  Seq:Word;
  Request, Frame, Response:TBytes;
  Version:Byte;
  DataLen:Word;
  Consumed:Integer;
begin
  Result := false;
  Seq := NextSequenceNumber;

  Request := EncodeRequestHeader(S7PlusFunc_InitSSL, Seq, 0, $30);
  Request := BytesConcat(Request, EncodeUInt32(0)); //trailing padding

  Frame := BytesConcat(EncodeS7PlusHeader(S7PlusVersion_V1, Length(Request)), Request);
  Frame := BytesConcat(Frame, EncodeS7PlusHeader(S7PlusVersion_V1, 0)); //trailer

  if not TransportSend(Frame) then exit;
  if TransportRecv(Response)<>iorOK then exit;
  if Length(Response)<4 then exit;

  Consumed := DecodeS7PlusHeader(Response, 0, Version, DataLen);
  if (Length(Response)-Consumed)<10 then exit; //InitSSL response too short

  Result := true;
  Debug(Format('InitSSL: version=V%d dataLen=%d',[Version,DataLen]));
end;

function TS7PlusConnection.CreateSession:Boolean;
var
  Seq:Word;
  Header, Body, Request, Frame, ResponseFrame, Response:TBytes;
  Version:Byte;
  DataLen:Word;
  Consumed, BodyOffset:Integer;
  RespBody, RawAttrBytes:TBytes;
  SessId:Cardinal;
  RetVal:QWord;
  HasSessId:Boolean;
  ObjCount, i, c:Integer;
  ObjId:Cardinal;
  Values233:TS7PlusBytesArray;
  Text233:String;
  Family233:TS7PlusHarpoKeyFamily;
begin
  Result := false;
  Seq := NextSequenceNumber;

  Header := EncodeRequestHeader(S7PlusFunc_CreateObject, Seq, S7PlusObjId_ObjectNullServerSession, $36);

  Body := EncodeUInt32(S7PlusObjId_ObjectServerSessionContainer); //RequestId
  Body := BytesConcat(Body, BytesOf([$00, S7PlusType_UDINT]));
  Body := BytesConcat(Body, EncodeUInt32VLQ(0)); //RequestValue = ValueUDInt(0)
  Body := BytesConcat(Body, EncodeUInt32(0)); //unknown padding

  Body := BytesConcat(Body, BytesOf([S7PlusElement_StartOfObject]));
  Body := BytesConcat(Body, EncodeUInt32(S7PlusObjId_GetNewRIDOnServer)); //RelationId
  Body := BytesConcat(Body, EncodeUInt32VLQ(S7PlusObjId_ClassServerSession)); //ClassId
  Body := BytesConcat(Body, EncodeUInt32VLQ(0)); //ClassFlags
  Body := BytesConcat(Body, EncodeUInt32VLQ(0)); //AttributeId

  Body := BytesConcat(Body, BytesOf([S7PlusElement_Attribute]));
  Body := BytesConcat(Body, EncodeUInt32VLQ(S7PlusObjId_ServerSessionClientRID));
  Body := BytesConcat(Body, BytesOf([$00]));
  Body := BytesConcat(Body, EncodeTypedValueRID($80C3C901));

  Body := BytesConcat(Body, BytesOf([S7PlusElement_StartOfObject]));
  Body := BytesConcat(Body, EncodeUInt32(S7PlusObjId_GetNewRIDOnServer));
  Body := BytesConcat(Body, EncodeUInt32VLQ(S7PlusObjId_ClassSubscriptions));
  Body := BytesConcat(Body, EncodeUInt32VLQ(0)); //ClassFlags
  Body := BytesConcat(Body, EncodeUInt32VLQ(0)); //AttributeId
  Body := BytesConcat(Body, BytesOf([S7PlusElement_TerminatingObject]));

  Body := BytesConcat(Body, BytesOf([S7PlusElement_TerminatingObject]));
  Body := BytesConcat(Body, EncodeUInt32(0)); //trailing padding

  Request := BytesConcat(Header, Body);

  Frame := BytesConcat(EncodeS7PlusHeader(S7PlusVersion_V1, Length(Request)), Request);
  Frame := BytesConcat(Frame, EncodeS7PlusHeader(S7PlusVersion_V1, 0)); //trailer

  if not LogicalSend(Frame) then exit;
  if LogicalRecv(ResponseFrame)<>iorOK then exit;
  if Length(ResponseFrame)<4 then exit;

  Consumed := DecodeS7PlusHeader(ResponseFrame, 0, Version, DataLen);
  Debug(Format('CreateSession: PLC ofereceu version=V%d (antes de qualquer override)',[Version]));
  Response := BytesCopy(ResponseFrame, Consumed, DataLen);
  if Length(Response)<10 then exit; //CreateObject response too short

  RespBody := BytesCopy(Response, 10, Length(Response)-10);
  HasSessId := ParseCreateObjectSessionId(RespBody, SessId, BodyOffset, RetVal);

  if HasSessId then
    FSessionId := SessId
  else if Length(Response)>=13 then
    FSessionId := DecodeUInt32(Response, 9); //best-effort fallback, mirrors reference driver

  //ParseCreateObjectSessionId only keeps the FIRST of possibly several object ids in the
  //response - the request above creates the session AND (nested inside it) a
  //ClassSubscriptions container, so a successful response carries two: [0]=session,
  //[1]=that container. Re-walk the same list here (independently, since
  //ParseCreateObjectSessionId's own BodyOffset already points past all of them on return)
  //to also capture the second one - see FSubscriptionsContainerObjectId.
  FSubscriptionsContainerObjectId := 0;
  ObjCount := 0;
  if HasSessId then begin
    RetVal := DecodeUInt64VLQ(RespBody, 0, c); //re-skip ReturnValue the same way
    BodyOffset := c;
    if BodyOffset<Length(RespBody) then
      ObjCount := RespBody[BodyOffset]
    else
      ObjCount := 0;
    inc(BodyOffset);
    for i:=1 to ObjCount do begin
      ObjId := DecodeUInt32VLQ(RespBody, BodyOffset, c);
      BodyOffset := BodyOffset+c;
      if i=2 then FSubscriptionsContainerObjectId := ObjId;
    end;
  end;
  Debug(Format('CreateSession: ObjCount=%d sessionId=0x%.8x subscriptionsContainerObjectId=0x%.8x',
               [ObjCount, FSessionId, FSubscriptionsContainerObjectId]));

  FProtocolVersion := Version;
  FLastReturnValue := RetVal;

  //RetVal<>0 usually means the PLC requires TLS (not yet implemented here) - Connect will
  //still try SetupSession and report failure through SessionSetupOK.
  FServerSessionVersion := ParseServerSessionVersion(BytesCopy(Response, 10+BodyOffset, Length(Response)-(10+BodyOffset)));

  SetLength(FServerChallenge, 0);
  FServerFingerprint := '';
  //233 is also the class name of other objects of the reply (ServerSession...): only a key
  //fingerprint or a family-only key id is the session's key (gijzelaerr/s7commplus #321)
  Values233 := ParseAttributeRawValues(BytesCopy(Response, 10+BodyOffset, Length(Response)-(10+BodyOffset)),
                                       S7PlusObjId_ServerCertificateFingerprint);
  for i:=0 to High(Values233) do begin
    Text233 := StringOf(Values233[i]);
    if IsKeyFingerprint(Text233) or ParseFamilyIdentifier(Text233, Family233) then begin
      FServerFingerprint := Text233;
      break;
    end;
  end;
  if ParseAttributeRawValue(BytesCopy(Response, 10+BodyOffset, Length(Response)-(10+BodyOffset)),
                             S7PlusObjId_ServerSessionRequest, RawAttrBytes) then
    FServerChallenge := RawAttrBytes;

  Debug(Format('CreateObject: version=V%d sessionId=0x%.8x returnValue=%d serverSessionVersionLen=%d fingerprint=%s challengeLen=%d',
               [Version, FSessionId, RetVal, Length(FServerSessionVersion), FServerFingerprint, Length(FServerChallenge)]));
  if Length(FServerSessionVersion)>0 then
    Debug('CreateObject: ServerSessionVersion = '+S7PlusHexStr(FServerSessionVersion));

  Result := true;
end;

//: Reads B[Offset..Offset+7] (stored little-endian, as every 8-byte key-id in the blob
//: is) and returns them reinterpreted as a big-endian QWord - matches a real TIA Portal
//: SetupSession capture byte-for-byte (see BuildAttr1830Value).
function QWordFromLEBytesReversed(const B:TBytes; Offset:Integer):QWord;
var i:Integer;
begin
  Result := 0;
  for i:=7 downto 0 do
    Result := (Result shl 8) or B[Offset+i];
end;

//: Builds the value for attribute 1830 (SessionSetupLegitimation) - decoded byte-for-byte
//: from a real TIA Portal V15 capture against this exact PLC (2026-08-30, see
//: SUBSCRIPTIONS_INVESTIGATION.md): a STRUCT(id=1800) with 5 members, not the flat byte
//: array/BLOB previously guessed (which the PLC accepted structurally but rejected with
//: an undocumented error). Two nested STRUCT(id=1825) members carry the public and
//: symmetric key identities as 64-bit ints - each is exactly the matching 8-byte KeyId
//: already embedded (little-endian) in the blob's own plaintext metadata header
//: (S7PlusHarpoBlobMeta.WriteMetadata: offset 32 for the server/public key, offset 16 for
//: the client/symmetric key), just reinterpreted big-endian. Confirmed identical across
//: 4 independent real sessions except for the client/symmetric key id (expected - a fresh
//: session key is generated every connection) and the blob itself.
function BuildAttr1830Value(const LegitBlob:TBytes; ServerKeyId:QWord; PublicKeyFlags:Cardinal;
                            ClientKeyId:QWord; ClientKeyFlags:Cardinal):TBytes;
begin

  Result := BytesOf([$00, S7PlusType_STRUCT]);
  Result := BytesConcat(Result, EncodeUInt32(1800));

  Result := BytesConcat(Result, EncodeUInt32VLQ(1801));
  Result := BytesConcat(Result, BytesOf([$00, S7PlusType_UDINT]));
  Result := BytesConcat(Result, EncodeUInt32VLQ(0));

  Result := BytesConcat(Result, EncodeUInt32VLQ(1802));
  Result := BytesConcat(Result, BytesOf([$00, S7PlusType_USINT, 0]));

  Result := BytesConcat(Result, EncodeUInt32VLQ(1803));
  Result := BytesConcat(Result, BytesOf([$00, S7PlusType_STRUCT]));
  Result := BytesConcat(Result, EncodeUInt32(1825));
  Result := BytesConcat(Result, EncodeUInt32VLQ(1826));
  Result := BytesConcat(Result, BytesOf([$00, S7PlusType_ULINT]));
  Result := BytesConcat(Result, EncodeUInt64VLQ(ServerKeyId));
  Result := BytesConcat(Result, EncodeUInt32VLQ(1827));
  Result := BytesConcat(Result, BytesOf([$00, S7PlusType_UDINT]));
  Result := BytesConcat(Result, EncodeUInt32VLQ(PublicKeyFlags));
  Result := BytesConcat(Result, EncodeUInt32VLQ(1828));
  Result := BytesConcat(Result, BytesOf([$00, S7PlusType_UDINT]));
  Result := BytesConcat(Result, EncodeUInt32VLQ(0));
  Result := BytesConcat(Result, EncodeUInt32VLQ(0)); //terminator, struct 1825 (key 1803)

  Result := BytesConcat(Result, EncodeUInt32VLQ(1804));
  Result := BytesConcat(Result, BytesOf([$00, S7PlusType_STRUCT]));
  Result := BytesConcat(Result, EncodeUInt32(1825));
  Result := BytesConcat(Result, EncodeUInt32VLQ(1826));
  Result := BytesConcat(Result, BytesOf([$00, S7PlusType_ULINT]));
  Result := BytesConcat(Result, EncodeUInt64VLQ(ClientKeyId));
  Result := BytesConcat(Result, EncodeUInt32VLQ(1827));
  Result := BytesConcat(Result, BytesOf([$00, S7PlusType_UDINT]));
  Result := BytesConcat(Result, EncodeUInt32VLQ(ClientKeyFlags)); //65537 on the S7-1500 (all 4 real sessions)
  Result := BytesConcat(Result, EncodeUInt32VLQ(1828));
  Result := BytesConcat(Result, BytesOf([$00, S7PlusType_UDINT]));
  Result := BytesConcat(Result, EncodeUInt32VLQ(0));
  Result := BytesConcat(Result, EncodeUInt32VLQ(0)); //terminator, struct 1825 (key 1804)

  Result := BytesConcat(Result, EncodeUInt32VLQ(1805));
  Result := BytesConcat(Result, EncodePValueBlob(LegitBlob));

  Result := BytesConcat(Result, EncodeUInt32VLQ(0)); //terminator, struct 1800
end;

function TS7PlusConnection.SetupSession:Boolean;
var
  Seq:Word;
  Header, Payload, Request, Frame, ResponseFrame, Response:TBytes;
  Version:Byte;
  DataLen:Word;
  Consumed:Integer;
  RespPayload:TBytes;
  RetVal:QWord;
  c, i:Integer;
  AttrIds:array of Cardinal;
  NeedsLegitimation:Boolean;
  Family:TS7PlusHarpoKeyFamily;
  KeyId:String;
  ServerKeyId:QWord;
  PublicKey, LegitBlob, SessionVersionEcho:TBytes;
  ClientKeyId:QWord;
  ClientKeyFlags:Cardinal;
  Fingerprint:String;
begin
  Result := false;
  if Length(FServerSessionVersion)=0 then exit;
  SetLength(FHarpoSessionKey, 0);
  SetLength(FHarpoAuthPublicKey, 0);
  ClientKeyId := 0;
  ClientKeyFlags := 0;

  //Confirmed live against a real S7-1513 FW2.9.2 (.211, no TLS): even though
  //ServerSessionVersion is present (which python-snap7's own reference assumes means
  //the legitimation handshake is NOT needed), this firmware still RSTs a SetupSession
  //that only echoes attribute 306 - it also expects attribute 1830 with the HarpoS7
  //SecurityKeyEncryptedKey blob, built from the fingerprint (attribute 233) and 20-byte
  //nonce (attribute 303, S7PlusObjId_ServerSessionRequest) CreateObject's response
  //already carried.
  //Gated on "not FTLSActive": .210 (real TLS active) ALSO sends the fingerprint/challenge
  //in CreateObject, but attempting this same legitimation there gets the TLS connection
  //dropped right after SetupSession is sent - regressing a path that was already fully
  //validated (session/browse/read/write, no legitimation needed). TLS already provides
  //its own server authentication (certificate), so the plaintext-only SessionKey
  //handshake is presumably specifically the substitute for that when TLS isn't used.
  Fingerprint := SessionKeyFingerprint;
  NeedsLegitimation := (not FTLSActive) and (Fingerprint<>'') and (Length(FServerChallenge)=20);
  if NeedsLegitimation then begin
    try
      //S7PlusRandomBytes (used throughout the Harpo key/blob generation) silently
      //returns empty if OpenSSL isn't loaded yet - normally done by ActivateTLS, which
      //this path skips entirely when UseTLS=false.
      if not S7PlusSSLLoaded then begin
        if not S7PlusSSLLoad then
          raise Exception.Create('nao foi possivel carregar OpenSSL: '+S7PlusSSLLoadError);
      end;
      ParseFingerprint(Fingerprint, Family, KeyId);
      ServerKeyId := StrToQWord('$'+KeyId);
      PublicKey := GetPublicKey(Fingerprint);
      if Family=hkfPLCSIM then begin
        //PLCSIM (key family 03): its own 216-byte blob (ECIES over P-256), and the
        //symmetric key descriptor names the session key, with the family's flags
        //(gijzelaerr/s7commplus _encode_security_key_struct)
        AuthenticatePlcSim(FServerChallenge, PublicKey, LegitBlob, FHarpoSessionKey);
        ClientKeyId := QWordFromLEBytesReversed(DeriveKeyId(FHarpoSessionKey), 0);
        ClientKeyFlags := S7PlusHarpoBlobMeta.GetSymmetricKeyFlags(Family) or $10000;
      end else begin
        AuthenticateRealPlc(FServerChallenge, PublicKey, Family, LegitBlob, FHarpoSessionKey);
        ClientKeyId := QWordFromLEBytesReversed(LegitBlob, 16);
        ClientKeyFlags := 65537;
      end;
      FHarpoAuthPublicKey := PublicKey;
      FHarpoAuthFamily := Family;
      Debug(Format('SetupSession: blob de legitimacao construido (fingerprint=%s, %d bytes)',
                   [Fingerprint, Length(LegitBlob)]));
    except
      on E:Exception do begin
        Debug('SetupSession: falha ao construir blob de legitimacao: '+E.Message);
        NeedsLegitimation := false;
        SetLength(FHarpoSessionKey, 0);
        SetLength(FHarpoAuthPublicKey, 0);
      end;
    end;
  end;

  Seq := NextSequenceNumber;
  //TransportFlags=$34 (not $36) - confirmed 2026-08-31 against a real, live-successful
  //SetupSession from python-snap7 (which hardcodes 0x34 here unconditionally, unlike its
  //own generic send_request's 0x34/0x36 branch): our .211 SetupSession kept getting
  //rejected with a "ServerSession"-class error even with an otherwise byte-perfect
  //attribute 1830 struct, and this was the one remaining difference from the working
  //Python request.
  Header := EncodeRequestHeader(S7PlusFunc_SetMultiVariables, Seq, FSessionId, $34);

  //Wire shape decoded byte-for-byte (2026-08-30) from a real TIA Portal V15 capture of a
  //SUCCESSFUL SetupSession against this same PLC (SUBSCRIPTIONS_INVESTIGATION.md): the
  //AttrIds are listed ALL UP FRONT (not interleaved as [AttrId,ItemNumber,Value] per
  //attribute, which is what every earlier guess here got wrong), THEN one
  //[ItemNumber VLQ][Value] pair per attribute, in the same order. ItemNumber is
  //per-attribute (1,2,...), not shared.
  //Attribute 299 dropped 2026-08-31: the TIA capture above included it (as a literal
  //UDINT 1), but python-snap7's own live-successful SetupSession against this same PLC
  //never sends it at all (just [1830,306], ItemCount=2) - apparently optional/ignored by
  //the PLC either way; omitted here to match the reference actually exercised live.
  if NeedsLegitimation then begin
    SetLength(AttrIds, 2);
    AttrIds[0] := S7PlusObjId_SessionSetupLegitimation;
    AttrIds[1] := S7PlusObjId_ServerSessionVersion;
  end else begin
    SetLength(AttrIds, 1);
    AttrIds[0] := S7PlusObjId_ServerSessionVersion;
  end;

  Payload := EncodeUInt32(FSessionId); //InObjectId
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(Length(AttrIds))); //item count
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(Length(AttrIds))); //field count
  for i:=0 to High(AttrIds) do
    Payload := BytesConcat(Payload, EncodeUInt32VLQ(AttrIds[i]));

  for i:=0 to High(AttrIds) do begin
    Payload := BytesConcat(Payload, EncodeUInt32VLQ(i+1)); //ItemNumber
    case AttrIds[i] of
      S7PlusObjId_SessionSetupLegitimation:
        Payload := BytesConcat(Payload, BuildAttr1830Value(LegitBlob, ServerKeyId,
                                           S7PlusHarpoBlobMeta.GetPublicKeyFlags(Family),
                                           ClientKeyId, ClientKeyFlags));
      S7PlusObjId_ServerSessionVersion: begin
        //echoed verbatim; a PLCSIM SessionKey session echoes it with the real-PLC 315-318
        //values and no device string (S7PlusPlcSimServerSessionVersion)
        if NeedsLegitimation and (Family=hkfPLCSIM) then
          SessionVersionEcho := S7PlusPlcSimServerSessionVersion(FServerSessionVersion)
        else
          SessionVersionEcho := FServerSessionVersion;
        Payload := BytesConcat(Payload, SessionVersionEcho);
      end;
      299:
        Payload := BytesConcat(Payload, BytesConcat(BytesOf([$00, S7PlusType_UDINT]), EncodeUInt32VLQ(1)));
    end;
  end;

  Payload := BytesConcat(Payload, BytesOf([$00])); //fill byte
  Payload := BytesConcat(Payload, EncodeObjectQualifier);
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //trailing padding

  Request := BytesConcat(Header, Payload);

  Frame := BytesConcat(EncodeS7PlusHeader(FProtocolVersion, Length(Request)), Request);
  Frame := BytesConcat(Frame, EncodeS7PlusHeader(FProtocolVersion, 0)); //trailer

  if not LogicalSend(Frame) then exit;
  if LogicalRecv(ResponseFrame)<>iorOK then exit;
  if Length(ResponseFrame)<4 then exit;

  Consumed := DecodeS7PlusHeader(ResponseFrame, 0, Version, DataLen);
  Response := BytesCopy(ResponseFrame, Consumed, DataLen);
  if Length(Response)<10 then exit;

  RespPayload := BytesCopy(Response, 10, Length(Response)-10);
  if Length(RespPayload)=0 then exit;

  RetVal := DecodeUInt64VLQ(RespPayload, 0, c);
  FLastReturnValue := RetVal;
  Result := RetVal=0;
  if Result then
    Debug(Format('SetupSession: returnValue=%d -> %s',[RetVal, BoolToStr(Result,true)]))
  else
    Debug(Format('SetupSession: returnValue=%d (0x%.16x) -> False: %s',
                 [RetVal, RetVal, ExtractErrorText(BytesCopy(RespPayload, c, Length(RespPayload)-c))]));
end;

//: Ported from python-snap7's _session_activate (validated live against a real .211 -
//: matches TIA Portal frame 17 of TIAPortalWatchDB7.pcapng, GH-710): writes USINT(5) to
//: address 323 on the session object, using the V1-fixed-width ObjectQualifier
//: (KeyQualifier = the sequence number in use just before this request, not this
//: request's own - matches the reference's self._sequence_number read before
//: send_request internally advances it).
function TS7PlusConnection.GetVarSubstreamedRaw(InObjectId, Address, SeqField:Cardinal; out RawResp:TBytes):Boolean;
var
  Payload:TBytes;
begin
  Payload := EncodeUInt32(InObjectId);
  Payload := BytesConcat(Payload, BytesOf([$20, S7PlusType_UDINT]));
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(1)); //field count
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(Address));
  //KeyQualifier is fixed at 1 for every read in this TIA-observed post-legitimation
  //sequence (confirmed byte-for-byte across all 5 real reads in the capture, even
  //though seq_field itself increments 1..5) - NOT derived from FSequenceNumber, unlike
  //SessionActivate/PostAuthLegitimation's own ObjectQualifier usage.
  Payload := BytesConcat(Payload, EncodeObjectQualifierV1(1));
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(SeqField));
  Payload := BytesConcat(Payload, BytesOf([0,0,0])); //fill; IntegrityId splices before these

  Result := SendRequest(S7PlusFunc_GetVarSubstreamed, Payload, RawResp, 3);
end;

//: TIA Portal creates this object (inside the ClassSubscriptions container, same
//: CreateObject shape as SubscriptionCreate's own) right after the 5 reads in
//: PostLegitimationSessionInfo, before EXPLORE/GetMultiVariables are accepted - decoded
//: byte-for-byte from the same real TIA V15 capture (subscription_capture2.pcapng). Its
//: SubscriptionReferenceList isn't the normal per-variable one (SymbolCrc/AccessArea/
//: Lids) - it's some other fixed system reference whose exact meaning isn't understood
//: yet, so those 9 UDINT values are reproduced verbatim rather than derived.
function TS7PlusConnection.CreateChangeCounterObject:Boolean;
var
  Attrs:TS7PlusPObjectAttributeArray;
  ObjBytes, Payload, Resp:TBytes;
  RefListValues:array[0..8] of Cardinal;

  procedure AddAttr(AttrId:Cardinal; const Value:TBytes);
  var n:Integer;
  begin
    n := Length(Attrs);
    SetLength(Attrs, n+1);
    Attrs[n].AttrId := AttrId;
    Attrs[n].Value := Value;
  end;

begin
  RefListValues[0] := $80010000;
  RefListValues[1] := 0;
  RefListValues[2] := 1;
  RefListValues[3] := $80150001;
  RefListValues[4] := 1;
  RefListValues[5] := 1;
  RefListValues[6] := 3;
  RefListValues[7] := 0;
  RefListValues[8] := $9AF;

  SetLength(Attrs, 0);
  AddAttr(S7PlusIds_ObjectVariableTypeName, EncodeValuePWString('SPL_PlcProgram_ChangeCounter'));
  AddAttr(S7PlusObjId_SubscriptionFunctionClassId, EncodeValuePUSInt(1));
  AddAttr(S7PlusObjId_SubscriptionMissedSendings, EncodeValuePUInt(0));
  AddAttr(S7PlusObjId_SubscriptionSubsystemError, EncodeValuePLInt(0));
  AddAttr(S7PlusObjId_SubscriptionRouteMode, EncodeValuePUSInt(1));
  AddAttr(S7PlusObjId_SubscriptionActive, EncodeValuePBool(true));
  AddAttr(S7PlusObjId_SubscriptionReferenceList, EncodeValuePUDIntArray(RefListValues, $20));
  AddAttr(S7PlusObjId_SubscriptionCycleTime, EncodeValuePUDInt(0));
  AddAttr(S7PlusObjId_SubscriptionDisabled, EncodeValuePUSInt(0));
  AddAttr(S7PlusObjId_SubscriptionCount, EncodeValuePUSInt(0));
  AddAttr(S7PlusObjId_SubscriptionCreditLimit, EncodeValuePInt(-1));
  AddAttr(S7PlusObjId_SubscriptionTicks, EncodeValuePUInt(65535));
  AddAttr(1055, EncodeValuePUSInt(0));

  ObjBytes := EncodePObject(S7PlusObjId_GetNewRIDOnServer, S7PlusObjId_ClassSubscription, 0, 0, Attrs);

  Payload := EncodeUInt32(FSubscriptionsContainerObjectId); //InObjectId
  Payload := BytesConcat(Payload, EncodeValuePUDInt(0)); //RequestValue = ValueUDInt(0)
  //4 zero padding bytes + an incrementing "RequestId" byte before the object starts -
  //present verbatim in the real capture for this and the system Subscription_* objects
  //(4, then 5, 6, ...) but NOT for a normal user SubscriptionCreate (which only has the
  //4 zero bytes and no 5th byte); meaning unconfirmed, reproduced as observed.
  Payload := BytesConcat(Payload, BytesOf([0,0,0,0]));
  Payload := BytesConcat(Payload, BytesOf([Byte(FTiaSysObjectRequestId)]));
  Inc(FTiaSysObjectRequestId);
  Payload := BytesConcat(Payload, ObjBytes);
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //trailing padding

  Result := SendRequest(S7PlusFunc_CreateObject, Payload, Resp, Length(ObjBytes)+4);
  if Result then
    Debug('CreateChangeCounterObject: OK')
  else
    Debug('CreateChangeCounterObject: falha');
end;

//: The two "Subscription_<n>" objects TIA creates right after ChangeCounter, both empty
//: (SubscriptionReferenceList = [changeCounterHead, 0 unsubscribe, 0 subscribe] - no
//: actual items) with different cycle/route/function-class/credit-limit parameters -
//: decoded byte-for-byte from the same real capture. Only the simpler of the two
//: (no nested sub-object) is reproduced here.
function TS7PlusConnection.CreateEmptySystemSubscription(CycleTimeMs:Cardinal; RouteMode:Byte;
                                                           FunctionClassId:Byte; CreditLimit:SmallInt):Boolean;
var
  Attrs:TS7PlusPObjectAttributeArray;
  ObjBytes, Payload, Resp:TBytes;
  RefListValues:array[0..2] of Cardinal;

  procedure AddAttr(AttrId:Cardinal; const Value:TBytes);
  var n:Integer;
  begin
    n := Length(Attrs);
    SetLength(Attrs, n+1);
    Attrs[n].AttrId := AttrId;
    Attrs[n].Value := Value;
  end;

begin
  RefListValues[0] := $80010000;
  RefListValues[1] := 0;
  RefListValues[2] := 0;

  SetLength(Attrs, 0);
  AddAttr(S7PlusIds_ObjectVariableTypeName, EncodeValuePWString('Subscription_'+IntToStr(FSubscriptionChangeCounter)));
  AddAttr(S7PlusObjId_SubscriptionFunctionClassId, EncodeValuePUSInt(FunctionClassId));
  AddAttr(S7PlusObjId_SubscriptionMissedSendings, EncodeValuePUInt(0));
  AddAttr(S7PlusObjId_SubscriptionSubsystemError, EncodeValuePLInt(0));
  AddAttr(S7PlusObjId_SubscriptionRouteMode, EncodeValuePUSInt(RouteMode));
  AddAttr(S7PlusObjId_SubscriptionActive, EncodeValuePBool(true));
  AddAttr(S7PlusObjId_SubscriptionReferenceList, EncodeValuePUDIntArray(RefListValues, $20));
  AddAttr(S7PlusObjId_SubscriptionCycleTime, EncodeValuePUDInt(CycleTimeMs));
  AddAttr(S7PlusObjId_SubscriptionDisabled, EncodeValuePUSInt(0));
  AddAttr(S7PlusObjId_SubscriptionCount, EncodeValuePUSInt(0));
  AddAttr(S7PlusObjId_SubscriptionCreditLimit, EncodeValuePInt(CreditLimit));
  AddAttr(S7PlusObjId_SubscriptionTicks, EncodeValuePUInt(65535));
  AddAttr(1055, EncodeValuePUSInt(0));

  ObjBytes := EncodePObject(S7PlusObjId_GetNewRIDOnServer, S7PlusObjId_ClassSubscription, 0, 0, Attrs);

  Payload := EncodeUInt32(FSubscriptionsContainerObjectId); //InObjectId
  Payload := BytesConcat(Payload, EncodeValuePUDInt(0)); //RequestValue = ValueUDInt(0)
  Payload := BytesConcat(Payload, BytesOf([0,0,0,0]));
  Payload := BytesConcat(Payload, BytesOf([Byte(FTiaSysObjectRequestId)]));
  Inc(FTiaSysObjectRequestId);
  Payload := BytesConcat(Payload, ObjBytes);
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //trailing padding

  Result := SendRequest(S7PlusFunc_CreateObject, Payload, Resp, Length(ObjBytes)+4);
  if Result then
    Debug('CreateEmptySystemSubscription: OK')
  else
    Debug('CreateEmptySystemSubscription: falha');
end;

function TS7PlusConnection.GetLinkRaw(InObjectId, Attr:Cardinal; out RIDs:TS7PlusLIDArray):Boolean;
var
  Payload, Resp:TBytes;
  Offset, c, i:Integer;
  ItemCount:Cardinal;
begin
  Result := false;
  SetLength(RIDs, 0);
  Payload := EncodeUInt32(InObjectId);
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(Attr));
  Payload := BytesConcat(Payload, BytesOf([0,0]));
  Payload := BytesConcat(Payload, BytesOf([0,0,0])); //fill; IntegrityId splices before these
  if not SendRequest(S7PlusFunc_GetLink, Payload, Resp, 3) then exit;
  Offset := 0;
  ItemCount := DecodeUInt32VLQ(Resp, Offset, c);
  Offset := Offset+c;
  if Integer(ItemCount)<0 then exit;
  SetLength(RIDs, ItemCount);
  for i:=0 to Integer(ItemCount)-1 do begin
    if Offset+4>Length(Resp) then begin
      SetLength(RIDs, 0);
      exit;
    end;
    RIDs[i] := DecodeUInt32(Resp, Offset);
    Offset := Offset+4;
  end;
  Result := true;
end;

function TS7PlusConnection.GetMultiVariablesFields(InObjectId:Cardinal; const FieldIds:array of Cardinal; out Results:TS7PlusMultiReadResultArray):Boolean;
var
  Payload, Resp:TBytes;
  i:Integer;
begin
  Payload := EncodeUInt32(InObjectId);
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(Length(FieldIds)));
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(Length(FieldIds)));
  for i:=0 to High(FieldIds) do
    Payload := BytesConcat(Payload, EncodeUInt32VLQ(FieldIds[i]));
  Payload := BytesConcat(Payload, CurrentObjectQualifier);
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //trailing padding
  Result := SendRequest(S7PlusFunc_GetMultiVariables, Payload, Resp);
  if not Result then exit;
  Result := ParseMultiReadResponse(Resp, Length(FieldIds), Results);
end;

//: DB4's live fingerprint (13 bytes) - read out of field 9505 off the RID that
//: GetLink(11,2699) resolves, at a fixed offset (skipping that field's own 4-byte
//: "40 <size> 32 <count>"-shaped preamble). Confirmed byte-for-byte identical between
//: this read and the same 13 bytes embedded in 2 different real TisMonitorJob captures
//: (21 and 23 monitored items respectively) - see CreateTisMonitorJob.
function TS7PlusConnection.GetDB4Fingerprint(out Fingerprint:TBytes):Boolean;
const
  FieldIds:array[0..4] of Cardinal = (9500, 9501, 9506, 9505, 9507);
var
  RIDs:TS7PlusLIDArray;
  Results:TS7PlusMultiReadResultArray;
begin
  Result := false;
  SetLength(Fingerprint, 0);
  if not GetLinkRaw(11, 2699, RIDs) or (Length(RIDs)=0) then begin
    Debug('GetDB4Fingerprint: falha no GetLink(11,2699)');
    exit;
  end;
  if not GetMultiVariablesFields(RIDs[0], FieldIds, Results) then begin
    Debug('GetDB4Fingerprint: falha ao ler os campos do objeto de tipo');
    exit;
  end;
  if (Length(Results)<4) or (not Results[3].Ok) or (Length(Results[3].Data)<17) then begin
    Debug('GetDB4Fingerprint: campo 9505 ausente ou curto demais');
    exit;
  end;
  Fingerprint := Copy(Results[3].Data, 4, 13);
  Result := true;
end;

function TS7PlusConnection.CreateTisMonitorJob(const Lids:array of Cardinal; out JobRID:Cardinal):Boolean;
var
  Fingerprint, BlobData, Payload, Resp, ObjBytes:TBytes;
  Attrs:TS7PlusPObjectAttributeArray;
  N, i, Offs, TotalLen:Integer;
  RelId:Cardinal;
begin
  Result := false;
  JobRID := 0;
  if not GetDB4Fingerprint(Fingerprint) then begin
    Debug('CreateTisMonitorJob: falha ao obter a fingerprint da DB');
    exit;
  end;

  N := Length(Lids);
  TotalLen := 20 + 4*N; //ResponsePrefix(20) + N x 4-byte values
  SetLength(BlobData, 0);
  BlobData := BytesConcat(BlobData, BytesOf([$40, Byte(TotalLen+20)]));
  BlobData := BytesConcat(BlobData, BytesOf([$32, $01]));
  BlobData := BytesConcat(BlobData, Fingerprint);
  BlobData := BytesConcat(BlobData, BytesOf([$80, $10]));
  for i:=0 to N-1 do begin
    Offs := 20 + i*4;
    BlobData := BytesConcat(BlobData, BytesOf([Byte(Lids[i]+$58)]));
    BlobData := BytesConcat(BlobData, BytesOf([$04,$03,$F0,$00,$05,$D0,$12]));
    BlobData := BytesConcat(BlobData, BytesOf([Byte(TotalLen-Offs)]));
    BlobData := BytesConcat(BlobData, BytesOf([$80, Byte(Offs)]));
  end;

  SetLength(Attrs, 2);
  Attrs[0].AttrId := S7PlusIds_ObjectVariableTypeName;
  Attrs[0].Value := EncodeValuePWString('TisMonitorJob_'+IntToStr(FTiaSysObjectRequestId));
  Attrs[1].AttrId := 2693;
  Attrs[1].Value := EncodePValueBlob(BlobData);

  RelId := $7FFFC000 + FTiaSysObjectRequestId;
  ObjBytes := EncodePObject(RelId, 2709, 0, 0, Attrs);

  Payload := EncodeUInt32(FSubscriptionsContainerObjectId);
  Payload := BytesConcat(Payload, EncodeValuePUDInt(0));
  Payload := BytesConcat(Payload, BytesOf([0,0,0,0]));
  Payload := BytesConcat(Payload, BytesOf([Byte(FTiaSysObjectRequestId)]));
  Inc(FTiaSysObjectRequestId);
  Payload := BytesConcat(Payload, ObjBytes);
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //trailing padding

  Result := SendRequest(S7PlusFunc_CreateObject, Payload, Resp, Length(ObjBytes)+4);
  if Result then begin
    if Length(Resp)>=8 then
      JobRID := DecodeUInt32(Resp, Length(Resp)-8); //best-effort, verified against live response
    Debug(Format('CreateTisMonitorJob: OK jobRID=0x%.8x',[JobRID]));
  end else
    Debug('CreateTisMonitorJob: falha');
end;

function TS7PlusConnection.PostLegitimationSessionInfo:Boolean;
var
  Resp:TBytes;
begin
  Result := false;
  if not GetVarSubstreamedRaw(FSessionId, 300, 1, Resp) then exit;
  if not GetVarSubstreamedRaw($31, 3753, 2, Resp) then exit;
  if not GetVarSubstreamedRaw(FSessionId, 1842, 3, Resp) then exit;
  if not GetVarSubstreamedRaw(FSessionId, 300, 4, Resp) then exit;
  if not GetVarSubstreamedRaw(FSessionId, 1842, 5, Resp) then exit;
  FTiaSysObjectRequestId := 4;
  if not CreateChangeCounterObject then exit;
  if not GetVarSubstreamedRaw(FSessionId, 300, 6, Resp) then exit;
  if not GetVarSubstreamedRaw(FSessionId, 1842, 7, Resp) then exit;
  if not CreateEmptySystemSubscription(900, 1, 3, -1) then exit;
  Result := true;
  Debug('PostLegitimationSessionInfo: OK');
end;

function TS7PlusConnection.SessionActivate:Boolean;
var
  Payload, Resp:TBytes;
begin
  Payload := EncodeUInt32(FSessionId);
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(1)); //AddressCount
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(323));
  Payload := BytesConcat(Payload, BytesOf([$00, S7PlusType_USINT]));
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(5));
  Payload := BytesConcat(Payload, EncodeObjectQualifierV1(FSequenceNumber));
  Payload := BytesConcat(Payload, BytesOf([0,0,0])); //trailing zeros; IntegrityId splices before these

  Result := SendRequest(S7PlusFunc_SetVariable, Payload, Resp, 3);
  if Result then
    Debug('SessionActivate: OK')
  else
    Debug('SessionActivate: falha ao enviar/receber');
end;

//: Ported from python-snap7's _post_auth_legitimation (validated live against a real
//: .211): re-reads the 20-byte challenge from address 303 (a fresh one, distinct from
//: the one CreateObject carried), solves it via S7PlusHarpoLegitimate, writes the
//: 248-byte solved blob to address 1846. Required before the PLC allows any data
//: operation on a session that went through the SecurityKey blob exchange.
function TS7PlusConnection.LastResponseWasError:Boolean;
begin
  Result := FLastResponseFunction=S7PlusFunc_Error;
end;

function TS7PlusConnection.RenewSessionKey(const Password:AnsiString):Boolean;
begin
  Result := false;
  if not FConnected then exit;
  //Gate strictly on the key family: only S7-1200 renews in-session. For S7-1500/PLCSIM
  //this is a no-op - they must reconnect when the ~1h session lapses. (Not auto-called;
  //see the declaration's note on cert sessions.)
  if not S7PlusFamilyRenewsSessionKey(FHarpoAuthFamily) then begin
    Debug(Format('RenewSessionKey: familia %d nao renova a SessionKey em sessao - ignorado (reconecte)',[Ord(FHarpoAuthFamily)]));
    exit;
  end;
  Result := PostAuthLegitimation(Password);
end;

function TS7PlusConnection.PostAuthLegitimation(const Password:AnsiString):Boolean;
var
  Payload, Resp, LegitChallenge, LegitBlob, Svs:TBytes;
  Offset_, c, Tail:Integer;
  RetVal:QWord;
  Len_:Cardinal;
begin
  Result := false;

  //Step 1: re-read the legitimation challenge from address 303.
  Payload := EncodeUInt32(FSessionId);
  Payload := BytesConcat(Payload, BytesOf([$20, S7PlusType_UDINT]));
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(1)); //field count
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(S7PlusObjId_ServerSessionRequest));
  if PlcSimSessionKey then begin
    //PLCSIM: V2 qualifier, a 2-byte request field and a 4-byte fill (gijzelaerr/s7commplus
    //_build_get_var_substreamed_payload)
    Payload := BytesConcat(Payload, EncodeObjectQualifier);
    Payload := BytesConcat(Payload, BytesOf([0,1])); //seq_field
    Payload := BytesConcat(Payload, BytesOf([0,0,0,0])); //fill
    Tail := 4;
  end else begin
    Payload := BytesConcat(Payload, EncodeObjectQualifierV1(FSequenceNumber));
    Payload := BytesConcat(Payload, EncodeUInt32VLQ(1)); //seq_field
    Payload := BytesConcat(Payload, BytesOf([0,0,0])); //fill
    Tail := 3;
  end;

  if not SendRequest(S7PlusFunc_GetVarSubstreamed, Payload, Resp, Tail) then begin
    Debug('PostAuthLegitimation: falha ao ler desafio (endereco 303)');
    exit;
  end;

  //Response shape, AFTER SendRequest's own IntegrityId strip (2026-08-31 fix - see its
  //comment): ReturnValue(VLQ) + Flags(1) + DataType(1) + Length(VLQ) + data. python-
  //snap7's own inline ad-hoc parser here has a real bug (double-counts IntegrityId,
  //since its generic send_request ALSO already strips it) that happens to fail its own
  //"length==20" sanity check and silently fall back to the session's original challenge;
  //traced live 2026-08-31 against a real .211 that this re-read DOES return a genuinely
  //different 20-byte value than the original, and using this correctly-parsed one - not
  //the original - is what the PLC actually expects here.
  LegitChallenge := nil;
  Offset_ := 0;
  DecodeUInt64VLQ(Resp, Offset_, c); Inc(Offset_, c); //ReturnValue
  if Offset_+2<=Length(Resp) then begin
    Inc(Offset_, 2); //Flags, DataType (already known to be $10/USINT array here)
    Len_ := DecodeUInt32VLQ(Resp, Offset_, c); Inc(Offset_, c);
    if (Len_=20) and (Offset_+Integer(Len_)<=Length(Resp)) then
      LegitChallenge := BytesCopy(Resp, Offset_, 20);
  end;

  if Length(LegitChallenge)<20 then begin
    Debug('PostAuthLegitimation: nao foi possivel decodificar o desafio lido');
    exit;
  end;
  //Step 2: solve the challenge.
  if (Length(FHarpoSessionKey)=0) or (Length(FHarpoAuthPublicKey)=0) then begin
    Debug('PostAuthLegitimation: sem session key / chave publica (SetupSession nao rodou a legitimacao)');
    exit;
  end;
  try
    if FHarpoAuthFamily=hkfPLCSIM then
      LegitBlob := SolveLegitimateChallengePlcSim(LegitChallenge, FHarpoAuthPublicKey, FHarpoSessionKey, Password)
    else
      LegitBlob := SolveLegitimateChallengeRealPlc(LegitChallenge, FHarpoAuthPublicKey, FHarpoAuthFamily,
                                                    FHarpoSessionKey, Password);
  except
    on E:Exception do begin
      Debug('PostAuthLegitimation: falha ao resolver desafio: '+E.Message);
      exit;
    end;
  end;

  //Step 3: write the solved blob to address 1846 (S7PlusObjId_Legitimate).
  Svs := EncodeUInt32(FSessionId);
  Svs := BytesConcat(Svs, BytesOf([$20, S7PlusType_UDINT]));
  if PlcSimSessionKey then begin
    //PLCSIM (HarpoS7's capture): no item number, key qualifier 1, the BLOB, a 4-byte fill
    //(gijzelaerr/s7commplus _build_v1_legitimation_payload)
    Svs := BytesConcat(Svs, BytesOf([$01]));
    Svs := BytesConcat(Svs, EncodeUInt32VLQ(S7PlusObjId_Legitimate));
    Svs := BytesConcat(Svs, EncodeObjectQualifierV1(1));
    Svs := BytesConcat(Svs, EncodePValueBlob(LegitBlob));
    Svs := BytesConcat(Svs, BytesOf([0,0,0,0]));
    Tail := 4;
  end else begin
    Svs := BytesConcat(Svs, EncodeUInt32VLQ(1));
    Svs := BytesConcat(Svs, EncodeUInt32VLQ(S7PlusObjId_Legitimate));
    Svs := BytesConcat(Svs, EncodeObjectQualifierV1(FSequenceNumber));
    Svs := BytesConcat(Svs, EncodeUInt32VLQ(1));
    Svs := BytesConcat(Svs, EncodePValueBlob(LegitBlob));
    Svs := BytesConcat(Svs, EncodeUInt32VLQ(FSequenceNumber));
    Svs := BytesConcat(Svs, BytesOf([0,0,0]));
    Tail := 3;
  end;

  if not SendRequest(S7PlusFunc_SetVarSubstreamed, Svs, Resp, Tail) then begin
    Debug('PostAuthLegitimation: falha ao enviar blob resolvido (endereco 1846)');
    exit;
  end;

  //A generic-error reply (S7PlusFunc_Error) refuses the write even though its first
  //payload value has no sign bit and would read as a success returnValue - so check the
  //response function before trusting the value (gijzelaerr/s7commplus #158).
  if LastResponseWasError then begin
    Debug('PostAuthLegitimation: rejeitado - PLC respondeu com a funcao de erro generico ($04B1)');
    exit;
  end;

  if Length(Resp)>=1 then begin
    RetVal := DecodeUInt64VLQ(Resp, 0, c);
    if S7PlusReturnValueFailed(RetVal) then begin
      Debug('PostAuthLegitimation: rejeitado pela PLC ('+S7PlusDescribeReturnValue(RetVal)+')');
      exit;
    end;
  end;

  Result := true;
  Debug('PostAuthLegitimation: OK');
end;

//===========================================================================
// Public connect/disconnect
//===========================================================================

function TS7PlusConnection.SessionKeyFingerprint:String;
begin
  if FUsingKeyCandidate then
    Result := FKeyCandidate
  else
    Result := FServerFingerprint;
end;

function TS7PlusConnection.Connect(const Password:AnsiString):Boolean;
var
  AdvertisedFamily, CandidateFamily:TS7PlusHarpoKeyFamily;
  CandidateId:String;
begin
  Result := false;
  FAdvertisedKeyFamily := -1;
  FKeyCandidateRejected := false;
  FKeyCandidateAccepted := false;
  FUsingKeyCandidate := false;
  FStreamLost := false;
  FSessionSetupOK := false;
  FWithIntegrityId := false;
  FIntegrityIdRead := 0;
  FIntegrityIdWrite := 0;
  FLastResponseFunction := 0;

  if not CotpConnect then exit;

  //InitSSL (always unencrypted) prepares the PLC for the TLS handshake, so it is sent only
  //when TLS follows. A session that goes on in the clear after it is ended by a CPU 1511-1 PN
  //FW V2.9.9 ("System initiated session termination" after SetupSession or the first V3
  //request), and served without it; WinCC Advanced V15.1 never sends it either
  //(gijzelaerr/s7commplus #254).
  if FUseTLS then begin
    if not InitSSL then exit;
    if not ActivateTLS then begin
      Debug('Connect: falha ao ativar TLS - abortando conexao.');
      Disconnect;                //CotpConnect set Connected: without TLS this must not look like a session
      exit;
    end;
  end;

  if not CreateSession then exit; //frame header still says V1; TLS (if active) already wraps it

  //A PLC without TLS that names only its key family, not its key: its SessionKey needs one of
  //the family's bundled keys, and which one only the PLC knows - the caller tries them, each on
  //a new connection (KeyCandidate). A full fingerprint from the PLC wins over the candidate.
  if (not FTLSActive) and ParseFamilyIdentifier(FServerFingerprint, AdvertisedFamily) then begin
    if FKeyCandidate='' then begin
      FAdvertisedKeyFamily := Ord(AdvertisedFamily);
      Debug(Format('Connect: o CLP anunciou so a familia %.2X da chave, sem a chave - '+
                   'e preciso tentar as chaves conhecidas da familia (KeyCandidate).', [FAdvertisedKeyFamily]));
      Disconnect;
      exit;
    end;
    try
      ParseFingerprint(FKeyCandidate, CandidateFamily, CandidateId);
    except
      CandidateFamily := AdvertisedFamily;
      FKeyCandidateRejected := true;
    end;
    if FKeyCandidateRejected or (CandidateFamily<>AdvertisedFamily) then begin
      FKeyCandidateRejected := true;
      Debug(Format('Connect: a chave candidata %s nao e da familia %.2X do CLP.', [FKeyCandidate, Ord(AdvertisedFamily)]));
      Disconnect;
      exit;
    end;
    FUsingKeyCandidate := true;
  end;

  //Previously gated on FTLSActive ("once TLS is active, subsequent PDUs use V2"), matching
  //both available references (C# and python-snap7) - but confirmed WRONG against a real
  //S7-1513 FW2.9.2/TIA Portal V15 capture: TIA escalates to V2 for SetupSession right after
  //CreateObject regardless of whether TLS is active (that capture is fully plaintext, no TLS
  //records at all, yet SetupSession's S7+ header already says V2). The escalation is tied to
  //CreateObject having succeeded, not to TLS.
  FProtocolVersion := S7PlusVersion_V2;

  if Length(FServerSessionVersion)>0 then begin
    FSessionSetupOK := SetupSession;
    if not FSessionSetupOK then begin
      //the PLC did not take the SessionKey: the session never switches to HMAC framing
      SetLength(FHarpoSessionKey, 0);
      SetLength(FHarpoAuthPublicKey, 0);
      if FUsingKeyCandidate then begin
        //not this key: the caller tries the next one on a new connection
        FKeyCandidateRejected := true;
        Debug('Connect: o CLP recusou a chave candidata '+FKeyCandidate+'.');
        Disconnect;
        exit;
      end;
    end else
      FKeyCandidateAccepted := FUsingKeyCandidate;
  end else begin
    FSessionSetupOK := false; //older FW band (Struct-314 SessionKey handshake) - not implemented yet
    Debug('Connect: PLC nao enviou ServerSessionVersion escalar - SetupSession pulado (SessionSetupOK=false).');
  end;

  if FProtocolVersion>=S7PlusVersion_V3 then begin
    if not FTLSActive then
      Debug('Connect: PLC negociou V3 mas TLS nao esta ativo - a conexao pode nao funcionar.');
  end else if FProtocolVersion=S7PlusVersion_V2 then begin
    //Previously aborted here if TLS wasn't active ("V2 exige TLS") - also confirmed wrong by
    //the same TIA capture (V2 SetupSession succeeded, and IntegrityId-tracked reads/writes
    //kept working, entirely without TLS). IntegrityId is a plain per-read/write wire counter,
    //unrelated to encryption - no reason it would require TLS.
    FWithIntegrityId := true;
    FIntegrityIdRead := 0;
    FIntegrityIdWrite := 0;
    Debug('Connect: rastreamento de IntegrityId habilitado (V2).');
  end;

  FConnected := true;

  //V1-initial/no-TLS SecurityKey sessions (FHarpoSessionKey set by SetupSession) need two
  //more steps before the PLC allows any data operation - see SessionActivate/
  //PostAuthLegitimation's own comments. Ported from python-snap7's connect(): `if
  //self._session_key is not None and self._session_setup_ok: self._session_activate();
  //self._post_auth_legitimation(password)`.
  if FSessionSetupOK and PlcSimSessionKey then begin
    //PLCSIM: no address-323 activation - PLCSIM Advanced resets the connection on the next
    //CreateObject (a subscription) when it was sent (gijzelaerr/s7commplus #66) - and none of
    //TIA's session-info reads. The password, when there is one, is legitimated here; without
    //one the session works at the access level the PLCSIM grants without a password.
    if Password<>'' then begin
      if PostAuthLegitimation(Password) then
        Debug('Connect: PLCSIM - senha legitimada.')
      else
        Debug('Connect: PLCSIM - legitimacao da senha recusada; a sessao segue no nivel sem senha.');
    end;
  end else if FSessionSetupOK and (Length(FHarpoSessionKey)>0) then begin
    if not SessionActivate then
      Debug('Connect: falha na ativacao de sessao (SessionActivate) - operacoes de dados podem continuar bloqueadas.')
    else begin
      //TIA Portal never does this read(303)/write(1846) exchange at all (confirmed
      //2026-08-31 against a real TIA V15 capture: its first post-activation read already
      //uses IntegrityId(read)=0) - it authenticates via a different channel (a configured
      //communication certificate) that skips this entirely. Re-tested 2026-08-31: calling
      //PostAuthLegitimation here - even though the PLC accepts it and returns a positive
      //retval - poisons the session: the very same GetVarSubstreamedRaw(300) read that
      //succeeds when PostAuthLegitimation is skipped instead comes back with the exact
      //same FATAL SystemEvent as the later DB reads (member 0x9D71 = A2013B00029BFF88).
      //So PostAuthLegitimation must stay skipped entirely, matching TIA's own behavior.
      FIntegrityIdRead := 0;
      FIntegrityIdWrite := 0;
      if not PostLegitimationSessionInfo then
        Debug('Connect: falha na leitura de info pos-legitimacao - EXPLORE/leituras podem continuar bloqueadas.');
    end;
  end;

  Result := true;
  Debug(Format('Connect: OK - version=V%d sessionId=0x%.8x sessionSetupOK=%s tls=%s',
               [FProtocolVersion, FSessionId, BoolToStr(FSessionSetupOK,true), BoolToStr(FTLSActive,true)]));
end;

procedure TS7PlusConnection.DropStream;
begin
  Debug('DropStream: falha de E/S - a sessao foi descartada, so uma nova conexao TCP serve.');
  Disconnect;
  FStreamLost := true;
end;

procedure TS7PlusConnection.Disconnect;
begin
  FConnected := false;
  FSessionSetupOK := false;
  FSessionId := 0;
  FSequenceNumber := 0;
  FWithIntegrityId := false;
  FIntegrityIdRead := 0;
  FIntegrityIdWrite := 0;
  SetLength(FServerSessionVersion, 0);
  SetLength(FHarpoSessionKey, 0);
  SetLength(FHarpoAuthPublicKey, 0);
  SetLength(FNotifQueue, 0);
  FAlarmSubObjectId := 0;
  SetLength(FAlarmLanguages, 0);
  SetLength(FAlarmQueue, 0);
  ReleaseTLS;
end;

//===========================================================================
// Generic request/response
//===========================================================================

const
  //Largest S7CommPlus data share of one fragment: the 1024 byte PDU requested at COTP connect
  //(CotpConnect) minus 4 TPKT, 3 ISO, 5+17 of TLS record overhead, 4 of S7CommPlus header and
  //4 of trailer (the trailer has to fit into the last PDU) - the reference driver's MaxSize.
  //A request bigger than this in ONE packet makes the PLC drop the connection.
  //(the TPDU size is the one the PLC confirmed: TpduBytes - S7PlusFragmentOverhead)
  S7PlusFragmentOverhead = 4 + 3 + 5 + 17 + 4 + 4;
  S7PlusMaxFragmentSize = 1024 - S7PlusFragmentOverhead;
  //A received fragment this big, with no trailer after it, is not the end of the message
  //(TpduBytes - S7PlusFullFragmentMargin).
  S7PlusFullFragmentMargin = 124;
  //What the reply of a batched read takes besides the values: a fixed part, and per item the
  //item number, the PValue header and its length.
  S7PlusReplyHeaderBytes = 16;
  S7PlusReplyItemOverhead = 8;
  //Assumed size of an item whose size is not known (a structure).
  S7PlusUnknownItemBytes = 32;
  S7PlusFullFragmentMin = 1024 - S7PlusFullFragmentMargin;
  S7PlusVersion_SystemEvent = $FE;
  S7PlusSystemEventReturnValueId = $9D71; //: 40305 - matches python-snap7's _SYSTEM_EVENT_RETURN_VALUE_ID.

function TS7PlusConnection.IsNonFatalSystemEvent(const Payload:TBytes):Boolean;
var
  Offset, c, MemberId:Integer;
  Flags, DataType:Byte;
  Size_:Integer;
  RawVal:QWord;
  Signed:Int64;
begin
  Result := true; //unrecognized/malformed shapes are treated as non-fatal, same as the reference falling through to "return None".
  if Length(Payload)<16 then exit;
  if Length(Payload)=16 then exit;
  if (Length(Payload)<20) or (DecodeUInt32(Payload, 16)<>Cardinal(S7PlusType_STRUCT)) then exit;

  Offset := 24;
  while Offset+4<=Length(Payload) do begin
    MemberId := DecodeUInt32(Payload, Offset);
    Inc(Offset, 4);
    if MemberId=0 then break;
    if Offset+4>Length(Payload) then exit;
    Flags := Payload[Offset+1];
    DataType := Payload[Offset+3];
    Inc(Offset, 4);
    case DataType of
      $01,$02,$06,$0A: Size_ := 1;
      $03,$07,$0B: Size_ := 2;
      $04,$08,$0C,$0E,$12,$13: Size_ := 4;
      $05,$09,$0D,$0F,$10,$11: Size_ := 8;
    else
      exit; //unknown scalar type - can't reliably keep walking, treat as non-fatal (best-effort)
    end;
    if Offset+Size_>Length(Payload) then exit;
    if MemberId=S7PlusSystemEventReturnValueId then begin
      RawVal := 0;
      for c:=0 to Size_-1 do RawVal := (RawVal shl 8) or Payload[Offset+c];
      if Size_<8 then begin
        Signed := Int64(RawVal);
        if (RawVal and (QWord(1) shl (Size_*8-1)))<>0 then
          Signed := Signed - (Int64(1) shl (Size_*8));
      end else
        Signed := Int64(RawVal);
      Result := Signed>=0;
      exit;
    end;
    Inc(Offset, Size_);
    if Flags=0 then; //silence unused-var warning - Flags isn't otherwise consulted, matching the reference
  end;
  //A Struct payload that never carries a ReturnValue member is fatal (matches the
  //reference: "S7CommPlus SystemEvent Struct has no ReturnValue").
  Result := false;
end;

function TS7PlusConnection.FrameApplicationBody(const Frame:TBytes; out Version:Byte):TBytes;
var
  Consumed:Integer;
  DataLen:Word;
begin
  SetLength(Result, 0);
  Version := 0;
  if Length(Frame)<4 then exit;
  Consumed := DecodeS7PlusHeader(Frame, 0, Version, DataLen);
  if Consumed+DataLen>Length(Frame) then exit;
  Result := StripV3HashPrefix(Version, BytesCopy(Frame, Consumed, DataLen));
end;

procedure TS7PlusConnection.QueueNotification(const Body:TBytes);
const
  MaxQueued = 512;
var
  n, i:Integer;
begin
  n := Length(FNotifQueue);
  if n>=MaxQueued then begin
    //Never grow without bound if nobody is polling: drop the oldest.
    Debug('QueueNotification: fila cheia, descartando a notificacao mais antiga');
    for i:=1 to n-1 do
      FNotifQueue[i-1] := FNotifQueue[i];
    n := n-1;
    SetLength(FNotifQueue, n);
  end;
  SetLength(FNotifQueue, n+1);
  FNotifQueue[n] := Body;
end;

function TS7PlusConnection.PopNotification(out Body:TBytes):Boolean;
var
  i:Integer;
begin
  Result := Length(FNotifQueue)>0;
  if not Result then begin
    SetLength(Body, 0);
    exit;
  end;
  Body := FNotifQueue[0];
  for i:=1 to High(FNotifQueue) do
    FNotifQueue[i-1] := FNotifQueue[i];
  SetLength(FNotifQueue, Length(FNotifQueue)-1);
end;

function TS7PlusConnection.PendingNotificationCount:Integer;
begin
  Result := Length(FNotifQueue);
end;

procedure TS7PlusConnection.AssumeIntegrityTracking;
begin
  FProtocolVersion := S7PlusVersion_V2;
  FWithIntegrityId := true;
  FIntegrityIdRead := 0;
  FIntegrityIdWrite := 0;
end;

function TS7PlusConnection.IntegrityIdIsSpliced:Boolean;
begin
  Result := FWithIntegrityId and (FProtocolVersion>=S7PlusVersion_V2);
end;

procedure TS7PlusConnection.AssumeConnected;
begin
  FConnected := true;
end;

function TS7PlusConnection.HasSubscriptionContainer:Boolean;
begin
  Result := FSubscriptionsContainerObjectId<>0;
end;

function TS7PlusConnection.SendFragmented(Version:Byte; const Body:TBytes):Boolean;
var
  Pos, N:Integer;
  Fragment:TBytes;
begin
  Result := false;
  Pos := 0;
  repeat
    N := Length(Body)-Pos;
    if N>FTpduBytes-S7PlusFragmentOverhead then N := FTpduBytes-S7PlusFragmentOverhead;
    Fragment := BytesConcat(EncodeS7PlusHeader(Version, N), BytesCopy(Body, Pos, N));
    Inc(Pos, N);
    if Pos>=Length(Body) then
      Fragment := BytesConcat(Fragment, EncodeS7PlusHeader(Version, 0)); //trailer, last fragment only
    if not LogicalSend(Fragment) then exit;
  until Pos>=Length(Body);
  Result := true;
end;

function TS7PlusConnection.CompleteFragments(var Frame:TBytes):Boolean;
var
  Consumed, Consumed2:Integer;
  Version, Version2:Byte;
  DataLen, DataLen2:Word;
  AllData, NextFrame:TBytes;
  More:Boolean;
begin
  Result := true;
  if Length(Frame)<4 then exit;
  Consumed := DecodeS7PlusHeader(Frame, 0, Version, DataLen);
  if Version=S7PlusVersion_SystemEvent then exit;
  //Only a big fragment with nothing after its data can be a first fragment: the last one of a
  //message is always followed by the trailer, and ordinary short frames stay untouched.
  if (Length(Frame)<>Consumed+DataLen) or (DataLen<FTpduBytes-S7PlusFullFragmentMargin) then exit;

  AllData := BytesCopy(Frame, Consumed, DataLen);
  repeat
    if LogicalRecv(NextFrame)<>iorOK then begin
      Debug('CompleteFragments: falha ao ler um fragmento seguinte');
      Result := false;
      exit;
    end;
    if Length(NextFrame)<4 then begin
      Result := false;
      exit;
    end;
    Consumed2 := DecodeS7PlusHeader(NextFrame, 0, Version2, DataLen2);
    //every fragment of a V3 (SessionKey) message carries its own HMAC prefix; the first
    //one's is taken off later with the message's (FrameApplicationBody/SendRequest)
    AllData := BytesConcat(AllData, StripV3FragmentHash(Version2, BytesCopy(NextFrame, Consumed2, DataLen2)));
    More := (Length(NextFrame)=Consumed2+DataLen2) and (DataLen2>=FTpduBytes-S7PlusFullFragmentMargin);
  until not More;
  if Length(AllData)>$FFFF then begin
    Debug(Format('CompleteFragments: mensagem fragmentada grande demais (%d bytes)',[Length(AllData)]));
    Result := false;
    exit;
  end;
  Debug(Format('CompleteFragments: mensagem remontada de fragmentos (%d bytes)',[Length(AllData)]));
  Frame := BytesConcat(EncodeS7PlusHeader(Version, Length(AllData)), AllData);
end;

function TS7PlusConnection.RecvApplicationFrame(out ResponseFrame:TBytes):Boolean;
const
  MaxSystemEvents = 8;
  //Notifications are legitimate traffic (an active subscription can deliver several while
  //a request waits for its reply), so they get their own, much larger, allowance: it only
  //exists to stop a misbehaving peer from keeping us here forever.
  MaxInterleavedNotifications = 256;
var
  SystemEvents, Notifications, Consumed:Integer;
  Version:Byte;
  DataLen:Word;
  EventBody, AppBody:TBytes;
begin
  Result := false;
  SystemEvents := 0;
  Notifications := 0;
  while true do begin
    if LogicalRecv(ResponseFrame)<>iorOK then exit;
    if Length(ResponseFrame)<4 then exit;
    Consumed := DecodeS7PlusHeader(ResponseFrame, 0, Version, DataLen);
    if Version=S7PlusVersion_SystemEvent then begin
      EventBody := BytesCopy(ResponseFrame, Consumed, DataLen);
      if not IsNonFatalSystemEvent(EventBody) then begin
        Debug('RecvApplicationFrame: SystemEvent FATAL recebido: '+S7PlusHexStr(EventBody));
        exit;
      end;
      Debug(Format('RecvApplicationFrame: SystemEvent nao-fatal ignorado (%d bytes)',[Length(EventBody)]));
      Inc(SystemEvents);
      if SystemEvents>MaxSystemEvents then begin
        Debug('RecvApplicationFrame: excesso de SystemEvents consecutivos');
        exit;
      end;
      continue;
    end;

    //A message bigger than one PDU arrives in fragments (see CompleteFragments).
    if not CompleteFragments(ResponseFrame) then exit;
    Consumed := DecodeS7PlusHeader(ResponseFrame, 0, Version, DataLen);

    //An unsolicited notification can show up where this request's reply was expected.
    //It is not the reply: keep it for PollNotification and go on waiting.
    AppBody := FrameApplicationBody(ResponseFrame, Version);
    if (Length(AppBody)>0) and (AppBody[0]=S7PlusOpcode_Notification) then begin
      Debug(Format('RecvApplicationFrame: notificacao intercalada enfileirada (%d bytes)',[Length(AppBody)]));
      QueueNotification(AppBody);
      Inc(Notifications);
      if Notifications>MaxInterleavedNotifications then begin
        Debug('RecvApplicationFrame: excesso de notificacoes antes da resposta');
        exit;
      end;
      continue;
    end;

    Result := true;
    exit;
  end;
end;

function TS7PlusConnection.SendRequest(FunctionCode:Word; const Payload:TBytes; out RespPayload:TBytes;
                                        IntegrityTail:Integer; Reassemble:Boolean):Boolean;
var
  Seq:Word;
  TransportFlags:Byte;
  Header, ActualPayload, Request, Frame, ResponseFrame, Response, IntegrityBytes, FrameData:TBytes;
  Version, SendVersion:Byte;
  DataLen:Word;
  Consumed, HashLen, c:Integer;
  IsReadFunc:Boolean;
begin
  Result := false;
  SetLength(RespPayload, 0);
  if not FConnected then exit;

  Seq := NextSequenceNumber;
  //After a successful SessionKey/legitimation handshake (FHarpoSessionKey<>nil), TIA
  //Portal uses transport flags 0x34 for every request, not just GetMultiVariables/Explore.
  if (Length(FHarpoSessionKey)>0) or (FunctionCode=S7PlusFunc_GetMultiVariables) or (FunctionCode=S7PlusFunc_Explore) then
    TransportFlags := $34
  else
    TransportFlags := $36;

  //V2+: the IntegrityId (a per read/write monotonic counter) is spliced into the payload
  //just before its trailing IntegrityTail bytes of padding (4 for GetMultiVariables/
  //SetMultiVariables, 5 for Explore - see BuildAreaPayload/Explore's request builder).
  IsReadFunc := IsS7PlusReadFunctionCode(FunctionCode);
  if FWithIntegrityId and (FProtocolVersion>=S7PlusVersion_V2) then begin
    if IsReadFunc then
      IntegrityBytes := EncodeUInt32VLQ(FIntegrityIdRead)
    else
      IntegrityBytes := EncodeUInt32VLQ(FIntegrityIdWrite);

    if Length(Payload)>=IntegrityTail then
      ActualPayload := BytesConcat(BytesConcat(BytesCopy(Payload,0,Length(Payload)-IntegrityTail), IntegrityBytes), BytesCopy(Payload,Length(Payload)-IntegrityTail,IntegrityTail))
    else
      ActualPayload := BytesConcat(IntegrityBytes, Payload);

    if IsReadFunc then
      Debug(Format('SendRequest: IntegrityId (read) = %d',[FIntegrityIdRead]))
    else
      Debug(Format('SendRequest: IntegrityId (write) = %d',[FIntegrityIdWrite]));
  end else
    ActualPayload := Payload;

  Header := EncodeRequestHeader(FunctionCode, Seq, FSessionId, TransportFlags);
  Request := BytesConcat(Header, ActualPayload);

  //Once a SessionKey/legitimation handshake has produced FHarpoSessionKey, TIA Portal
  //switches EVERY subsequent frame to V3 framing with a 32-byte HMAC-SHA256 digest
  //(computed over the whole request, keyed with the session key's first 24 bytes)
  //prepended before the request bytes - confirmed live 2026-08-31: SessionActivate's
  //plain V2 frame was accepted, but the PLC dropped the connection on the very next
  //(also plain V2) frame, matching python-snap7's send_request doing exactly this
  //switch unconditionally as soon as self._session_key is not None.
  if Length(FHarpoSessionKey)>0 then begin
    FrameData := BytesConcat(BytesOf([$20]), S7PlusHMACSHA256(Copy(FHarpoSessionKey,0,24), Request));
    FrameData := BytesConcat(FrameData, Request);
    SendVersion := S7PlusVersion_V3;
  end else begin
    FrameData := Request;
    SendVersion := FProtocolVersion;
  end;

  Debug(Format('SendRequest: functionCode=$%.4x seq=%d',[FunctionCode,Seq])+' payload='+S7PlusHexStr(ActualPayload));

  if not SendFragmented(SendVersion, FrameData) then begin
    Debug('SendRequest: falha ao enviar');
    DropStream;
    exit;
  end;

  if FWithIntegrityId and (FProtocolVersion>=S7PlusVersion_V2) then begin
    if IsReadFunc then
      FIntegrityIdRead := (FIntegrityIdRead+1) and $FFFFFFFF
    else
      FIntegrityIdWrite := (FIntegrityIdWrite+1) and $FFFFFFFF;
  end;

  if Reassemble then begin
    if not ReassembledRecv(Response) then begin
      Debug('SendRequest: falha ao reassemblar resposta multi-fragmento');
      DropStream;
      exit;
    end;
    if Length(Response)<10 then begin
      Debug('SendRequest: resposta reassemblada menor que o cabecalho de 10 bytes');
      exit;
    end;
    FLastResponseFunction := (Response[3] shl 8) or Response[4];
    RespPayload := BytesCopy(Response, 10, Length(Response)-10);
    Result := true;
    Debug(Format('SendRequest: respPayload reassemblado (%d bytes)',[Length(RespPayload)]));
    exit;
  end;

  if not RecvApplicationFrame(ResponseFrame) then begin
    Debug(Format('SendRequest: falha ao receber resposta (funcao $%.4x)',[FunctionCode]));
    DropStream;
    exit;
  end;
  if Length(ResponseFrame)<4 then begin
    Debug(Format('SendRequest: frame de resposta vazio/curto demais (%d bytes)',[Length(ResponseFrame)]));
    exit;
  end;

  Consumed := DecodeS7PlusHeader(ResponseFrame, 0, Version, DataLen);
  Response := BytesCopy(ResponseFrame, Consumed, DataLen);

  //V3 responses carry a [hashLen byte][hashLen-byte HMAC] prefix before the actual
  //10-byte response header + payload - strip it (matches python-snap7's send_request).
  if (Version=S7PlusVersion_V3) and (Length(Response)>33) then begin
    HashLen := Response[0];
    if 1+HashLen<Length(Response) then
      Response := BytesCopy(Response, 1+HashLen, Length(Response)-(1+HashLen));
  end;

  if Length(Response)<10 then begin
    Debug('SendRequest: resposta menor que o cabecalho de 10 bytes');
    exit;
  end;

  FLastResponseFunction := (Response[3] shl 8) or Response[4];
  RespPayload := BytesCopy(Response, 10, Length(Response)-10);

  //SessionKey/HMAC (V3) responses prepend an IntegrityId VLQ before the actual
  //ReturnValue - ordinary V2 responses don't carry this. Missing this strip was
  //confirmed live 2026-08-31 to make PostAuthLegitimation always misread a garbled
  //[IntegrityId+ReturnValue] blob as if it were the ReturnValue alone - reliably
  //producing a sign-bit-set (looks like failure) value regardless of the real result.
  //A PLCSIM puts it after the body instead (as the V2 replies do): nothing to strip there.
  if (Length(FHarpoSessionKey)>0) and (not PlcSimSessionKey) and (Length(RespPayload)>1) then begin
    //A rejected legitimation can begin with a value too large for an IntegrityId (a
    //64-bit ReturnValue), which DecodeUInt32VLQ now rejects as out of range. In that
    //case leave the payload unstripped so the caller still sees the real ReturnValue
    //(python-snap7/s7commplus _strip_response_integrity_id does the same, #155).
    try
      DecodeUInt32VLQ(RespPayload, 0, c);
      RespPayload := BytesCopy(RespPayload, c, Length(RespPayload)-c);
    except
      on E:Exception do
        Debug('SendRequest: IntegrityId prefix out of range, resposta deixada sem strip: '+E.Message);
    end;
  end;

  Result := true;
  Debug('SendRequest: respPayload='+S7PlusHexStr(RespPayload));
end;

function TS7PlusConnection.SendReplayRaw(FunctionCode:Word; const Body:TBytes; PatchIntegrityAtEnd:Integer;
                                          out RespPayload:TBytes; Reassemble:Boolean):Boolean;
var
  Seq:Word;
  TransportFlags:Byte;
  Header, ActualPayload, Request, Frame, ResponseFrame, Response, IntegrityBytes, FrameData:TBytes;
  Version:Byte;
  DataLen:Word;
  Consumed, HashLen, c:Integer;
begin
  Result := false;
  SetLength(RespPayload, 0);
  if not FConnected then exit;

  Seq := NextSequenceNumber;
  TransportFlags := $34; //V3/SessionKey regime always uses 0x34

  if PatchIntegrityAtEnd>=0 then begin
    IntegrityBytes := EncodeUInt32VLQ(FIntegrityIdWrite);
    if Length(Body)>=PatchIntegrityAtEnd then
      ActualPayload := BytesConcat(BytesConcat(BytesCopy(Body,0,Length(Body)-PatchIntegrityAtEnd), IntegrityBytes), BytesCopy(Body,Length(Body)-PatchIntegrityAtEnd,PatchIntegrityAtEnd))
    else
      ActualPayload := Body;
    Debug(Format('SendReplayRaw: IntegrityId(write)=%d spliced @end-%d',[FIntegrityIdWrite,PatchIntegrityAtEnd]));
  end else
    ActualPayload := Body;

  Header := EncodeRequestHeader(FunctionCode, Seq, FSessionId, TransportFlags);
  Request := BytesConcat(Header, ActualPayload);

  if Length(FHarpoSessionKey)>0 then begin
    FrameData := BytesConcat(BytesOf([$20]), S7PlusHMACSHA256(Copy(FHarpoSessionKey,0,24), Request));
    FrameData := BytesConcat(FrameData, Request);
    Frame := BytesConcat(EncodeS7PlusHeader(S7PlusVersion_V3, Length(FrameData)), FrameData);
    Frame := BytesConcat(Frame, EncodeS7PlusHeader(S7PlusVersion_V3, 0));
  end else begin
    Frame := BytesConcat(EncodeS7PlusHeader(FProtocolVersion, Length(Request)), Request);
    Frame := BytesConcat(Frame, EncodeS7PlusHeader(FProtocolVersion, 0));
  end;

  Debug(Format('SendReplayRaw: functionCode=$%.4x seq=%d bodylen=%d',[FunctionCode,Seq,Length(ActualPayload)]));

  if not LogicalSend(Frame) then begin
    Debug('SendReplayRaw: falha ao enviar');
    DropStream;
    exit;
  end;

  if PatchIntegrityAtEnd>=0 then
    FIntegrityIdWrite := (FIntegrityIdWrite+1) and $FFFFFFFF;

  if Reassemble then begin
    if not ReassembledRecv(Response) then begin
      Debug('SendReplayRaw: falha ao reassemblar resposta');
      DropStream;
      exit;
    end;
    if Length(Response)<10 then exit;
    RespPayload := BytesCopy(Response, 10, Length(Response)-10);
    Result := true;
    exit;
  end;

  if not RecvApplicationFrame(ResponseFrame) then begin
    Debug('SendReplayRaw: falha ao receber resposta');
    DropStream;
    exit;
  end;
  if Length(ResponseFrame)<4 then exit;

  Consumed := DecodeS7PlusHeader(ResponseFrame, 0, Version, DataLen);
  Response := BytesCopy(ResponseFrame, Consumed, DataLen);
  if (Version=S7PlusVersion_V3) and (Length(Response)>33) then begin
    HashLen := Response[0];
    if 1+HashLen<Length(Response) then
      Response := BytesCopy(Response, 1+HashLen, Length(Response)-(1+HashLen));
  end;
  if Length(Response)<10 then exit;
  RespPayload := BytesCopy(Response, 10, Length(Response)-10);
  if (Length(FHarpoSessionKey)>0) and (not PlcSimSessionKey) and (Length(RespPayload)>1) then begin
    //Leave the payload unstripped if the leading value is not a valid IntegrityId
    //(see the matching note in SendRequest, #155).
    try
      DecodeUInt32VLQ(RespPayload, 0, c);
      RespPayload := BytesCopy(RespPayload, c, Length(RespPayload)-c);
    except
      on E:Exception do
        Debug('SendReplayRaw: IntegrityId prefix out of range, resposta deixada sem strip: '+E.Message);
    end;
  end;
  Result := true;
  Debug('SendReplayRaw: respPayload='+S7PlusHexStr(RespPayload));
end;

function TS7PlusConnection.ExtractErrorText(const Data:TBytes):String;
var
  Offset, c, i:Integer;
  Tag:Byte;
  Flags, DataType:Byte;
  Len:Cardinal;
  Txt:String;
begin
  Result := '';
  Offset := 0;
  while Offset<Length(Data) do begin
    Tag := Data[Offset];

    if Tag=S7PlusElement_Attribute then begin
      inc(Offset);
      if Offset>=Length(Data) then break;
      DecodeUInt32VLQ(Data, Offset, c); //AttrId - not needed here, just advancing Offset
      Offset := Offset+c;
      if (Offset+2)>Length(Data) then break;
      Flags := Data[Offset];
      DataType := Data[Offset+1];
      Offset := Offset+2;

      if (DataType=S7PlusType_WSTRING) and ((Flags and $10)=0) then begin
        Len := DecodeUInt32VLQ(Data, Offset, c);
        Offset := Offset+c;
        if (Offset+Integer(Len))<=Length(Data) then begin
          SetString(Txt, PAnsiChar(@Data[Offset]), Len);
          if Result<>'' then Result := Result+' | ';
          Result := Result+Txt;
        end;
        Offset := Offset+Integer(Len);
      end else
        Offset := SkipTypedValue(Data, Offset, DataType, Flags);

    end else if Tag=S7PlusElement_StartOfObject then begin
      inc(Offset);
      if (Offset+4)>Length(Data) then break;
      Offset := Offset+4; //RelationId (fixed)
      for i:=1 to 3 do begin //ClassId, ClassFlags, AttributeId (each VLQ)
        DecodeUInt32VLQ(Data, Offset, c);
        Offset := Offset+c;
      end;

    end else
      inc(Offset); //TerminatingObject/null/unknown tag - just skip one byte
  end;
end;

//===========================================================================
// Legitimation (PLC password authentication, V2+ with TLS)
//===========================================================================

function StrToByteArray(const S:AnsiString):TBytes;
begin
  SetLength(Result, Length(S));
  if Length(S)>0 then Move(S[1], Result[0], Length(S));
end;

function TS7PlusConnection.GetOMSSecret(out Secret:TBytes):Boolean;
const
  ExporterLabel = 'EXPERIMENTAL_OMS';
var
  Buf:array[0..31] of Byte;
begin
  Result := false;
  SetLength(Secret, 0);
  if (FSSL=nil) or (not FTLSActive) then exit;
  if SSL_export_keying_material(FSSL, @Buf[0], 32, PAnsiChar(ExporterLabel), Length(ExporterLabel), nil, 0, 0)<>1 then exit;
  SetLength(Secret, 32);
  Move(Buf[0], Secret[0], 32);
  Result := true;
end;

//: Mirrors python-snap7's _build_legitimation_payload: a Struct of 3 elements
//: (LegitimationType:UDINT, Username:BLOB, Password[Hash]:BLOB).
//: Mirrors the reference's ValueStruct.Serialize() (Core/PValue.cs) and buildLegitimationPayload
//: (Legitimation/Legitimation.cs): a fixed UInt32 struct-id - Ids.LID_LegitimationPayloadStruct
//: (40400), NOT an arbitrary/zero value: the PLC validates the struct-id against the known
//: "LegitimationPayload" schema, so any other value (0 included) gets rejected outright. Then
//: [VLQ elem-id][elem PValue] pairs (40401=LegitimationType, 40402=Username, 40403=Password),
//: terminated by a $00 list-terminator byte.
function TS7PlusConnection.BuildLegitimationPayload(const Password, Username:AnsiString):TBytes;
var
  LegitType:Cardinal;
  PasswordData, UsernameData:TBytes;
begin
  UsernameData := StrToByteArray(Username);
  if Username<>'' then begin
    LegitType := 2;
    PasswordData := StrToByteArray(Password);
  end else begin
    LegitType := 1;
    PasswordData := S7PlusSHA1(StrToByteArray(Password));
  end;

  Result := BytesOf([$00, S7PlusType_STRUCT]);
  Result := BytesConcat(Result, EncodeUInt32(S7PlusObjId_LegitimationPayloadStruct)); //fixed UInt32, not VLQ

  Result := BytesConcat(Result, EncodeUInt32VLQ(S7PlusObjId_LegitimationPayloadType));
  Result := BytesConcat(Result, BytesOf([$00, S7PlusType_UDINT]));
  Result := BytesConcat(Result, EncodeUInt32VLQ(LegitType));

  Result := BytesConcat(Result, EncodeUInt32VLQ(S7PlusObjId_LegitimationPayloadUsername));
  Result := BytesConcat(Result, EncodePValueBlob(UsernameData));

  Result := BytesConcat(Result, EncodeUInt32VLQ(S7PlusObjId_LegitimationPayloadPassword));
  Result := BytesConcat(Result, EncodePValueBlob(PasswordData));

  Result := BytesConcat(Result, BytesOf([$00])); //list terminator
end;

function TS7PlusConnection.BuildLegacyLegitimationResponse(const Password:AnsiString; const Challenge:TBytes):TBytes;
var
  Hash:TBytes;
  i, n:Integer;
begin
  Hash := S7PlusSHA1(StrToByteArray(Password));
  n := Length(Hash);
  if Length(Challenge)<n then n := Length(Challenge);
  SetLength(Result, n);
  for i:=0 to n-1 do
    Result[i] := Hash[i] xor Challenge[i];
end;

function TS7PlusConnection.BuildNewLegitimationResponse(const Password:AnsiString; const Challenge, OmsSecret:TBytes; const Username:AnsiString):TBytes;
var
  Key, IV, Payload:TBytes;
begin
  Key := S7PlusSHA256(OmsSecret);
  SetLength(IV, 16);
  FillChar(IV[0], 16, 0);
  if Length(Challenge)>0 then begin
    if Length(Challenge)>=16 then
      Move(Challenge[0], IV[0], 16)
    else
      Move(Challenge[0], IV[0], Length(Challenge));
  end;

  Payload := BuildLegitimationPayload(Password, Username);
  Result := S7PlusAES256CBCEncrypt(Key, IV, Payload);
end;

//: Mirrors the reference's GetVarSubstreamedRequest/Response (Core/GetVarSubstreamedRequest.cs,
//: Core/GetVarSubstreamedResponse.cs) - a genuinely different wire shape from GetMultiVariables/
//: SetVariable, confirmed against the C# reference: InObjectId, an "Addressarray" ($20 marker +
//: element datatype + array size + the address VLQ - not the field-count scheme used elsewhere),
//: an ObjectQualifier, then 2 unknown bytes (0x0001) before the (spliced) IntegrityId/padding.
//: The response carries ReturnValue, 1 unknown byte, then the challenge as a typed PValue.
function TS7PlusConnection.GetLegitimationChallenge(out Challenge:TBytes):Boolean;
var
  Payload, Resp:TBytes;
  Offset, c:Integer;
  RetVal:QWord;
begin
  Result := false;
  SetLength(Challenge, 0);

  Payload := EncodeUInt32(FSessionId); //InObjectId
  Payload := BytesConcat(Payload, BytesOf([$20])); //Addressarray marker
  Payload := BytesConcat(Payload, BytesOf([S7PlusType_UDINT])); //datatype of the address array elements
  Payload := BytesConcat(Payload, BytesOf([1])); //array size = 1
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(S7PlusObjId_ServerSessionRequest));
  Payload := BytesConcat(Payload, EncodeObjectQualifier);
  Payload := BytesConcat(Payload, EncodeUInt16(1)); //2 bytes unknown = 0x0001
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //trailing padding

  if not SendRequest(S7PlusFunc_GetVarSubstreamed, Payload, Resp) then exit;

  Offset := 0;
  RetVal := DecodeUInt64VLQ(Resp, Offset, c);
  Offset := Offset+c;
  FLastReturnValue := RetVal;
  if RetVal<>0 then begin
    Debug(Format('GetLegitimationChallenge: PLC retornou erro (returnValue=%d)',[RetVal]));
    exit;
  end;

  if Offset>=Length(Resp) then begin
    Debug('GetLegitimationChallenge: resposta curta demais (sem byte desconhecido)');
    exit;
  end;
  Offset := Offset+1; //1 unknown byte before the PValue

  if (Offset+2)>Length(Resp) then begin
    Debug('GetLegitimationChallenge: resposta curta demais (sem PValue)');
    exit;
  end;
  Challenge := DecodePValueToBytes(Resp, Offset, c);
  Result := true;
end;

function TS7PlusConnection.GetEffectiveProtectionLevel(out AccessLevel:Cardinal):Boolean;
var
  Payload, Resp, Value:TBytes;
  Offset, c, i:Integer;
  RetVal:QWord;
begin
  Result := false;
  AccessLevel := 0;

  Payload := EncodeUInt32(FSessionId); //InObjectId
  Payload := BytesConcat(Payload, BytesOf([$20])); //Addressarray marker
  Payload := BytesConcat(Payload, BytesOf([S7PlusType_UDINT])); //datatype of the address array elements
  Payload := BytesConcat(Payload, BytesOf([1])); //array size = 1
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(S7PlusObjId_EffectiveProtectionLevel));
  Payload := BytesConcat(Payload, EncodeObjectQualifier);
  Payload := BytesConcat(Payload, EncodeUInt16(1)); //2 bytes unknown = 0x0001
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //trailing padding

  if not SendRequest(S7PlusFunc_GetVarSubstreamed, Payload, Resp) then exit;

  Offset := 0;
  RetVal := DecodeUInt64VLQ(Resp, Offset, c);
  Offset := Offset+c;
  FLastReturnValue := RetVal;
  if RetVal<>0 then begin
    Debug(Format('GetEffectiveProtectionLevel: PLC retornou erro (returnValue=%d)',[RetVal]));
    exit;
  end;

  if Offset>=Length(Resp) then exit;
  Offset := Offset+1; //1 unknown byte before the PValue

  if (Offset+2)>Length(Resp) then exit;
  Value := DecodePValueToBytes(Resp, Offset, c);
  for i:=0 to High(Value) do
    AccessLevel := (AccessLevel shl 8) or Value[i];
  Result := true;
end;

//: Mirrors the reference's SetVariableRequest (Core/SetVariableRequest.cs): InObjectId,
//: VLQ(1) ("always 1"), the address VLQ, the value's own PValue.Serialize(), then
//: ObjectQualifier + 1 unknown byte before the (spliced) IntegrityId/padding - the same
//: framing gap (missing ObjectQualifier + unknown byte) that caused every write/legitimation
//: attempt built like SetMultiVariables to be rejected.
function TS7PlusConnection.SendLegitimationNew(const EncryptedResponse:TBytes):Boolean;
var
  Payload, Resp:TBytes;
  RetVal:QWord;
  c:Integer;
begin
  Result := false;

  Payload := EncodeUInt32(FSessionId); //InObjectId
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(1)); //count, always 1
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(S7PlusObjId_Legitimate));
  Payload := BytesConcat(Payload, EncodePValueBlob(EncryptedResponse));
  Payload := BytesConcat(Payload, EncodeObjectQualifier);
  Payload := BytesConcat(Payload, BytesOf([$00])); //1 byte unknown
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //trailing padding

  if not SendRequest(S7PlusFunc_SetVariable, Payload, Resp) then exit;
  if Length(Resp)=0 then exit;

  RetVal := DecodeUInt64VLQ(Resp, 0, c);
  FLastReturnValue := RetVal;
  Result := RetVal=0;
  if not Result then
    Debug(Format('SendLegitimationNew: PLC rejeitou (returnValue=%d)',[RetVal]));
end;

function TS7PlusConnection.SendLegitimationLegacy(const Response:TBytes):Boolean;
var
  Payload, Resp:TBytes;
  RetVal:QWord;
  c:Integer;
begin
  Result := false;

  Payload := EncodeUInt32(FSessionId); //InObjectId
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(1)); //count, always 1
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(S7PlusObjId_ServerSessionResponse));
  Payload := BytesConcat(Payload, BytesOf([$10, S7PlusType_USINT])); //ValueUSIntArray: flags=array
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(Length(Response)));
  Payload := BytesConcat(Payload, Response);
  Payload := BytesConcat(Payload, EncodeObjectQualifier);
  Payload := BytesConcat(Payload, BytesOf([$00])); //1 byte unknown
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //trailing padding

  if not SendRequest(S7PlusFunc_SetVariable, Payload, Resp) then exit;
  if Length(Resp)=0 then exit;

  RetVal := DecodeUInt64VLQ(Resp, 0, c);
  FLastReturnValue := RetVal;
  Result := RetVal=0;
  if not Result then
    Debug(Format('SendLegitimationLegacy: PLC rejeitou (returnValue=%d)',[RetVal]));
end;

function TS7PlusConnection.Authenticate(const Password:AnsiString; const Username:AnsiString):Boolean;
var
  Challenge, OmsSecret, Response:TBytes;
  AccessLevel:Cardinal;
begin
  Result := false;
  if not FConnected then begin
    Debug('Authenticate: nao conectado');
    exit;
  end;

  //The reference always queries this before attempting legitimation, and skips
  //legitimation entirely if the session already has FullAccess - possibly required
  //session-state sequencing, not just an optimization (untested either way against real
  //hardware until now, since it was omitted here originally).
  if GetEffectiveProtectionLevel(AccessLevel) then begin
    Debug(Format('Authenticate: EffectiveProtectionLevel=%d',[AccessLevel]));
    if AccessLevel<=S7PlusAccessLevel_FullAccess then begin
      Debug('Authenticate: sessao ja tem FullAccess - legitimacao desnecessaria');
      Result := true;
      exit;
    end;
  end else
    Debug('Authenticate: falha ao consultar EffectiveProtectionLevel - prosseguindo mesmo assim');

  if not GetOMSSecret(OmsSecret) then begin
    Debug('Authenticate: legitimacao requer TLS ativo (falha ao derivar o OMS exporter secret)');
    exit;
  end;

  if not GetLegitimationChallenge(Challenge) then begin
    Debug('Authenticate: falha ao obter o desafio (challenge) do CLP');
    exit;
  end;
  Debug(Format('Authenticate: desafio recebido (%d bytes)',[Length(Challenge)]));

  Response := BuildNewLegitimationResponse(Password, Challenge, OmsSecret, Username);
  if (Length(Response)>0) and SendLegitimationNew(Response) then begin
    Debug('Authenticate: legitimacao (AES-256-CBC) bem-sucedida');
    Result := true;
    exit;
  end;

  Debug('Authenticate: legitimacao AES-256-CBC falhou/indisponivel, tentando legado (SHA1 XOR)');
  Response := BuildLegacyLegitimationResponse(Password, Challenge);
  if SendLegitimationLegacy(Response) then begin
    Debug('Authenticate: legitimacao (legado SHA1 XOR) bem-sucedida');
    Result := true;
  end else
    Debug('Authenticate: legitimacao legada tambem falhou');
end;

//===========================================================================
// Subscriptions (on-change notifications, V2+) - Subscriptions/Subscription.cs
//===========================================================================

//: Mirrors GetSubscriptionListArray: a UDInt array (Flags=$20) encoding
//: [create-header][unsubscribe-count=0][subscribe-count], then per item
//: [head][refid][0][AccessArea][SymbolCrc][AccessSubArea][Lids...], where head packs
//: "1+LID count" into its low 16 bits (the "1" accounts for AccessSubArea).
function TS7PlusConnection.BuildSubscriptionReferenceList(const Items:TS7PlusMultiReadItemArray):TBytes;
var
  Values:array of Cardinal;
  i, j, n:Integer;
  Head, AccessSubArea:Cardinal;

  procedure AddVal(V:Cardinal);
  begin
    SetLength(Values, Length(Values)+1);
    Values[High(Values)] := V;
  end;

begin
  SetLength(Values, 0);
  AddVal($80000000 or (Cardinal(FSubscriptionChangeCounter) shl 16)); //create-header
  AddVal(0); //number of items to unsubscribe
  AddVal(Cardinal(Length(Items))); //number of items to subscribe

  for i:=0 to High(Items) do begin
    if Items[i].AccessArea>=S7PlusIds_DBAccessAreaBase then
      AccessSubArea := S7PlusIds_DBValueActual
    else
      AccessSubArea := S7PlusIds_ControllerAreaValueActual;

    Head := $80040000 or Cardinal(1+Length(Items[i].Lids));
    AddVal(Head);
    if Items[i].RefId<>0 then
      AddVal(Items[i].RefId)
    else
      AddVal(Cardinal(i+1)); //1-based reference id
    AddVal(0); //unknown 1
    AddVal(Items[i].AccessArea);
    //SymbolCrc=0 (not the variable's real SymbolCrc): a prior comment here claimed the
    //opposite ("the reference uses the real SymbolCrc, unlike a plain read/write") based
    //on reading the C# reference's source, but that was never actually confirmed against
    //a working subscription - confirmed live 2026-08-31, comparing byte-for-byte against
    //python-snap7's build_subscription_request (proven working: real values received),
    //that it sends 0 for every item here, same as a plain read/write. Sending the real
    //SymbolCrc instead was the actual cause of every item coming back with per-item error
    //status 0x13 in the notification (subscription created fine, but no item ever
    //produced a value) - the PLC's subscription layout check apparently does NOT match
    //this the way EXPLORE walks report it.
    AddVal(0);
    AddVal(AccessSubArea);
    for j:=0 to High(Items[i].Lids) do
      AddVal(Items[i].Lids[j]);
  end;

  n := Length(Values);
  Result := EncodeValuePUDIntArray(Values, $20);
  if n=0 then; //silence unused-var warning on some FPC versions
end;

function TS7PlusConnection.SubscriptionCreate(const Items:TS7PlusMultiReadItemArray; CycleTimeMs:Word;
                                               RouteMode:Byte; UseFixedRelationId:Boolean;
                                               IncludeAttr1055:Boolean; CreditLimitOverride:SmallInt):Boolean;
var
  Attrs:TS7PlusPObjectAttributeArray;
  ObjBytes, Payload, Resp:TBytes;
  BodyOffset, IntegrityTail, c:Integer;
  RetVal:QWord;
  ObjectId:Cardinal;
  ErrText:String;

  procedure AddAttr(AttrId:Cardinal; const Value:TBytes);
  var n:Integer;
  begin
    n := Length(Attrs);
    SetLength(Attrs, n+1);
    Attrs[n].AttrId := AttrId;
    Attrs[n].Value := Value;
  end;

begin
  Result := false;

  //Both a fixed RelationId (0x7FFFC001, what the reference driver hardcodes) and
  //GetNewRIDOnServer (letting the PLC assign one) are confirmed working live against
  //.210 (2026-08-31) - the earlier "Download error" this comment used to blame on
  //RelationId was actually caused by three unrelated wire-encoding bugs elsewhere in
  //this function and in EncodeValuePWString/EncodeValuePUInt/EncodeValuePInt (see their
  //comments) that desynchronized the whole attribute list; GetNewRIDOnServer stays the
  //default since it avoids any chance of RelationId collision across sessions.
  if UseFixedRelationId then
    FSubscriptionRelationId := $7FFFC001
  else
    FSubscriptionRelationId := S7PlusObjId_GetNewRIDOnServer;
  Inc(FSubscriptionChangeCounter);
  if FSubscriptionChangeCounter=0 then FSubscriptionChangeCounter := 1; //keep it non-zero

  SetLength(Attrs, 0);
  AddAttr(S7PlusIds_ObjectVariableTypeName, EncodeValuePWString('Subscription_'+IntToStr(FSubscriptionChangeCounter)));
  AddAttr(S7PlusObjId_SubscriptionFunctionClassId, EncodeValuePUSInt(0));
  AddAttr(S7PlusObjId_SubscriptionMissedSendings, EncodeValuePUInt(0));
  AddAttr(S7PlusObjId_SubscriptionSubsystemError, EncodeValuePLInt(0));
  AddAttr(S7PlusObjId_SubscriptionRouteMode, EncodeValuePUSInt(RouteMode));
  AddAttr(S7PlusObjId_SubscriptionActive, EncodeValuePBool(true));
  AddAttr(S7PlusObjId_SubscriptionReferenceList, BuildSubscriptionReferenceList(Items));
  AddAttr(S7PlusObjId_SubscriptionCycleTime, EncodeValuePUDInt(CycleTimeMs));
  AddAttr(S7PlusObjId_SubscriptionDisabled, EncodeValuePUSInt(0));
  AddAttr(S7PlusObjId_SubscriptionCount, EncodeValuePUSInt(0));
  FSubscriptionCreditLimit := CreditLimitOverride;
  AddAttr(S7PlusObjId_SubscriptionCreditLimit, EncodeValuePInt(FSubscriptionCreditLimit));
  AddAttr(S7PlusObjId_SubscriptionTicks, EncodeValuePUInt(65535));
  if IncludeAttr1055 then
    AddAttr(1055, EncodeValuePUSInt(0)); //unknown - reference notes it works without setting it too

  ObjBytes := EncodePObject(FSubscriptionRelationId, S7PlusObjId_ClassSubscription, 0, 0, Attrs);

  //InObjectId/second-field order fixed 2026-08-31 by comparing byte-for-byte against
  //python-snap7's build_subscription_request (upstream branches feat/710-v1-subscription-
  //data + fix-v1-sessionkey-challenge-layout merged locally), confirmed live to actually
  //create a working subscription (real notifications received) against .210: InObjectId is
  //the ClassSubscriptions container (FSubscriptionsContainerObjectId, the parent object
  //CreateSession creates alongside the session - see that field's comment), and the second
  //4-byte field is plain zero padding, NOT the container id as this previously had it
  //(swapped) - that earlier version was the actual cause of "download: no parent object!",
  //not a wrong RelationId as originally suspected.
  Payload := EncodeUInt32(FSubscriptionsContainerObjectId); //InObjectId
  Payload := BytesConcat(Payload, EncodeValuePUDInt(0)); //RequestValue = ValueUDInt(0)
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //padding
  Payload := BytesConcat(Payload, ObjBytes);
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //trailing padding

  IntegrityTail := Length(ObjBytes)+4; //IntegrityId splices right before [Object][padding]
  if not SendRequest(S7PlusFunc_CreateObject, Payload, Resp, IntegrityTail) then exit;

  //Decode the ReturnValue ourselves first (same convention as every other response - see
  //ParseSingleReadResponse) so a nonzero value can be paired with ExtractErrorText: on
  //failure the PLC's CreateObject response isn't shaped like the success case
  //ParseCreateObjectSessionId expects (ReturnValue+ObjectCount+ObjectIds) - it's
  //ReturnValue followed by ResponseExtension PObjects carrying the human-readable error
  //text (e.g. "Download error (IDs & states [main, sub, TI, next])!"), same shape the
  //read/write error paths already handle.
  RetVal := DecodeUInt64VLQ(Resp, 0, c);
  FLastReturnValue := RetVal;
  if RetVal=0 then begin
    Result := ParseCreateObjectSessionId(Resp, ObjectId, BodyOffset, RetVal) and (RetVal=0);
    if Result then begin
      FSubscriptionObjectId := ObjectId;
      Debug(Format('SubscriptionCreate: sucesso, ObjectId=%d, %d itens',[ObjectId,Length(Items)]));
    end else
      Debug('SubscriptionCreate: falha ao interpretar resposta de sucesso (returnValue=0)');
  end else begin
    Result := false;
    ErrText := ExtractErrorText(BytesCopy(Resp, c, Length(Resp)-c));
    if ErrText<>'' then
      Debug(Format('SubscriptionCreate: falha (returnValue=%d): %s',[RetVal, ErrText]))
    else
      Debug(Format('SubscriptionCreate: falha (returnValue=%d)',[RetVal]));
  end;
end;

function TS7PlusConnection.SubscriptionSetCreditLimit(Limit:SmallInt):Boolean;
begin
  Result := SubscriptionSetCreditLimitFor(FSubscriptionObjectId, Limit);
end;

function TS7PlusConnection.SubscriptionSetCreditLimitFor(ObjectId:Cardinal; Limit:SmallInt):Boolean;
var
  Payload, Resp:TBytes;
begin
  Payload := EncodeUInt32(ObjectId); //InObjectId
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(1)); //count, always 1
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(S7PlusObjId_SubscriptionCreditLimit));
  Payload := BytesConcat(Payload, EncodeValuePInt(Limit));
  Payload := BytesConcat(Payload, EncodeObjectQualifier);
  Payload := BytesConcat(Payload, BytesOf([$00])); //1 byte unknown
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //trailing padding

  //Fire-and-forget: the reference sets TransportFlags=0x74 ("no response needed") for this
  //specific call - our SendRequest always uses the normal write flags ($36) and waits for a
  //reply, which the PLC still answers correctly, just with an extra (harmless) round-trip.
  Result := SendRequest(S7PlusFunc_SetVariable, Payload, Resp);
  if Result then
    FSubscriptionCreditLimit := Limit;
end;

function TS7PlusConnection.SubscriptionDelete:Boolean;
begin
  Result := SubscriptionDeleteById(FSubscriptionObjectId);
  if Result then
    FSubscriptionObjectId := 0;
end;

function TS7PlusConnection.SubscriptionDeleteById(ObjectId:Cardinal):Boolean;
var
  Payload, Resp:TBytes;
begin
  //The subscription's own object, never the ClassSubscriptions container
  //(FSubscriptionsContainerObjectId): the container is created once with the session and
  //every subscription lives in it, so deleting it made every later SubscriptionCreate of the
  //session fail with OBJECT_NOT_FOUND until a reconnect (gijzelaerr/s7commplus #239, checked
  //there on a 1211C V4.7, a 1511 V2.9 and a 1512SP F V4.1). An id of 0 is no subscription:
  //nothing is sent, so a stale id can never delete another object of the PLC.
  Result := false;
  if ObjectId=0 then exit;
  Payload := EncodeUInt32(ObjectId); //DeleteObjectId
  Payload := BytesConcat(Payload, BytesOf([$00]));
  Payload := BytesConcat(Payload, EncodeObjectQualifier);
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //trailing padding

  Result := SendRequest(S7PlusFunc_DeleteObject, Payload, Resp);
  if not Result then
    Debug(Format('SubscriptionDeleteById: falha ao remover a subscricao 0x%.8x', [ObjectId]));
end;

//: Mirrors Notification.Deserialize. Frame is the frame body starting at the Opcode byte
//: (the same slice SendRequest would otherwise treat as a response - callers must check the
//: Opcode themselves, e.g. via LogicalRecv, before assuming a received frame is a normal
//: reply). Only the common (non-alarm, non-legacy-8-byte-object) branches are implemented;
//: anything else aborts the parse and returns false rather than risk mis-parsing.
function TS7PlusConnection.ParseNotification(const Frame:TBytes; out CreditTick:Byte; out Values:TS7PlusNotificationValueArray):Boolean;
var
  Errors:TS7PlusNotificationErrorArray;
begin
  Result := ParseNotification(Frame, CreditTick, Values, Errors);
end;

class function TS7PlusConnection.StripV3FragmentHash(Version:Byte; const Fragment:TBytes):TBytes;
begin
  if (Version=S7PlusVersion_V3) and (Length(Fragment)>=33) and (Fragment[0]=$20) then
    Result := BytesCopy(Fragment, 33, Length(Fragment)-33)
  else
    Result := Fragment;
end;

class function TS7PlusConnection.StripV3HashPrefix(Version:Byte; const Body:TBytes):TBytes;
var
  HashLen:Integer;
begin
  Result := Body;
  if (Version=S7PlusVersion_V3) and (Length(Body)>0) and (Body[0]<>S7PlusOpcode_Notification) then begin
    HashLen := Body[0];
    if 1+HashLen<Length(Body) then
      Result := BytesCopy(Body, 1+HashLen, Length(Body)-(1+HashLen));
  end;
end;

function TS7PlusConnection.ParseNotification(const Frame:TBytes; out CreditTick:Byte; out Values:TS7PlusNotificationValueArray;
                                              out Errors:TS7PlusNotificationErrorArray):Boolean;
var
  Offset, c, n:Integer;
  ChangeCounter, ItemTag:Byte;
  RefId:Cardinal;
  Value:TBytes;
begin
  Result := false;
  SetLength(Values, 0);
  SetLength(Errors, 0);
  CreditTick := 0;

  Offset := 0;
  if Length(Frame)<1 then exit;
  if Frame[Offset]<>S7PlusOpcode_Notification then exit;
  Inc(Offset);

  if (Offset+10)>Length(Frame) then exit;
  FLastNotifSubscriptionId := DecodeUInt32(Frame, Offset);
  Offset := Offset+4;
  Offset := Offset+6; //3x UInt16 unknown

  if Offset>=Length(Frame) then exit;
  CreditTick := Frame[Offset];
  Inc(Offset);

  FLastNotifSequence := DecodeUInt32VLQ(Frame, Offset, c);
  Offset := Offset+c;

  if Offset>=Length(Frame) then exit;
  ChangeCounter := Frame[Offset];
  if ChangeCounter>0 then
    Inc(Offset)
  else begin
    //Newer S7-1500: an 8-byte UTC microsecond timestamp + change counter byte, instead.
    if (Offset+9)>Length(Frame) then exit;
    Offset := Offset+8+1;
  end;

  repeat
    if Offset>=Length(Frame) then exit;
    ItemTag := Frame[Offset];
    Inc(Offset);
    case ItemTag of
      $00: ; //list terminator
      $92: begin
        if (Offset+4)>Length(Frame) then exit;
        RefId := DecodeUInt32(Frame, Offset);
        Offset := Offset+4;
        Value := DecodePValueToBytes(Frame, Offset, c);
        Offset := Offset+c;
        n := Length(Values);
        SetLength(Values, n+1);
        Values[n].RefId := RefId;
        Values[n].Data := Value;
      end;
      $9B: begin
        RefId := DecodeUInt32VLQ(Frame, Offset, c);
        Offset := Offset+c;
        Value := DecodePValueToBytes(Frame, Offset, c);
        Offset := Offset+c;
        n := Length(Values);
        SetLength(Values, n+1);
        Values[n].RefId := RefId;
        Values[n].Data := Value;
      end;
      $9C: begin
        if (Offset+4)>Length(Frame) then exit;
        Offset := Offset+4; //dummy value, unused
      end;
      $13, $03: begin
        //Per-item error report: RefId, the tag itself being the error status.
        if (Offset+4)>Length(Frame) then exit;
        n := Length(Errors);
        SetLength(Errors, n+1);
        Errors[n].RefId := DecodeUInt32(Frame, Offset);
        Errors[n].Status := ItemTag;
        Offset := Offset+4;
      end;
    else
      Debug(Format('ParseNotification: item tag nao suportado ($%.2x) - abortando parse',[ItemTag]));
      exit;
    end;
  until ItemTag=$00;

  Result := true;
end;

function TS7PlusConnection.WaitForFrame(out FrameBody:TBytes):Boolean;
var
  ResponseFrame:TBytes;
  Version:Byte;
  DataLen:Word;
  Consumed:Integer;
begin
  Result := false;
  SetLength(FrameBody, 0);
  //Notifications that arrived during another request's round-trip are older than anything
  //still on the wire.
  if PopNotification(FrameBody) then begin
    Result := true;
    exit;
  end;
  if LogicalRecv(ResponseFrame)<>iorOK then exit;
  if Length(ResponseFrame)<4 then exit;
  if not CompleteFragments(ResponseFrame) then exit;
  Consumed := DecodeS7PlusHeader(ResponseFrame, 0, Version, DataLen);
  FrameBody := StripV3HashPrefix(Version, BytesCopy(ResponseFrame, Consumed, DataLen));
  Result := true;
end;

function TS7PlusConnection.PollNotification(WaitMs:LongInt; out Got:Boolean; out CreditTick:Byte;
                                             out Values:TS7PlusNotificationValueArray;
                                             out Errors:TS7PlusNotificationErrorArray):Boolean;
var
  Frame, Body:TBytes;
  Version:Byte;
  Attempt, Consumed:Integer;
  DataLen:Word;
begin
  Result := true;
  Got := false;
  CreditTick := 0;
  SetLength(Values, 0);
  SetLength(Errors, 0);
  if not FConnected then begin
    Result := false;
    exit;
  end;

  //Bounded: a burst of system events / strays must not hold the scan thread here.
  for Attempt:=1 to 16 do begin
    if not PopNotification(Body) then begin
      //Nothing queued. Look at the wire without consuming it, so that "nothing arrived"
      //is not a read timeout (which the port would count as a communication error).
      if not FCommPort.WaitForData(WaitMs) then exit;
      if LogicalRecv(Frame)<>iorOK then begin
        Debug('PollNotification: falha ao ler o frame');
        Result := false;
        exit;
      end;
      if Length(Frame)<4 then exit;
      if not CompleteFragments(Frame) then begin
        Result := false;
        exit;
      end;
      Consumed := DecodeS7PlusHeader(Frame, 0, Version, DataLen);
      if Version=S7PlusVersion_SystemEvent then begin
        if not IsNonFatalSystemEvent(BytesCopy(Frame, Consumed, DataLen)) then begin
          Debug('PollNotification: SystemEvent FATAL recebido');
          Result := false;
          exit;
        end;
        WaitMs := 0; //already know there was traffic: only drain what is already here
        continue;
      end;
      Body := FrameApplicationBody(Frame, Version);
    end;

    if (Length(Body)>0) and (Body[0]=S7PlusOpcode_Notification) then begin
      //with an alarm subscription the notification may be an alarm one: keep its alarms apart
      if (FAlarmSubObjectId<>0) and TakeAlarmNotification(Body) then begin
        WaitMs := 0;
        continue;
      end;
      Got := ParseNotification(Body, CreditTick, Values, Errors);
      if not Got then
        Debug('PollNotification: notificacao nao interpretada: '+S7PlusHexStr(Body));
      exit;
    end;
    Debug('PollNotification: frame que nao e notificacao descartado: '+S7PlusHexStr(Body));
    WaitMs := 0;
  end;
end;

function TS7PlusConnection.UploadBlock(BlockType, BlockNumber:Cardinal; out Data:TBytes):Boolean;
var
  Payload, Resp:TBytes;
  Offset, c:Integer;
  RetVal:QWord;
begin
  Result := false;
  SetLength(Data, 0);

  Payload := EncodeUInt32(FSessionId); //InObjectId
  Payload := BytesConcat(Payload, BytesOf([$20])); //Addressarray marker
  Payload := BytesConcat(Payload, BytesOf([S7PlusType_UDINT])); //datatype of the address array elements
  Payload := BytesConcat(Payload, BytesOf([2])); //array size = 2 (BlockType, BlockNumber)
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(BlockType));
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(BlockNumber));
  Payload := BytesConcat(Payload, EncodeObjectQualifier);
  Payload := BytesConcat(Payload, EncodeUInt16(1)); //2 bytes unknown = 0x0001
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //trailing padding

  if not SendRequest(S7PlusFunc_GetVarSubstreamed, Payload, Resp) then exit;

  Offset := 0;
  RetVal := DecodeUInt64VLQ(Resp, Offset, c);
  Offset := Offset+c;
  FLastReturnValue := RetVal;
  if RetVal<>0 then begin
    Debug(Format('UploadBlock: PLC retornou erro (returnValue=%d)',[RetVal]));
    exit;
  end;

  if Offset>=Length(Resp) then begin
    Debug('UploadBlock: resposta curta demais (sem byte desconhecido)');
    exit;
  end;
  Offset := Offset+1; //1 unknown byte before the PValue

  if (Offset+2)>Length(Resp) then begin
    Debug('UploadBlock: resposta curta demais (sem PValue)');
    exit;
  end;
  Data := DecodePValueToBytes(Resp, Offset, c);
  Result := true;
end;

function TS7PlusConnection.PlcSimSessionKey:Boolean;
begin
  Result := (Length(FHarpoSessionKey)>0) and (FHarpoAuthFamily=hkfPLCSIM);
end;

function TS7PlusConnection.CurrentObjectQualifier:TBytes;
begin
  //PLCSIM resets the connection on the V1 layout (gijzelaerr/s7commplus #66)
  if (Length(FHarpoSessionKey)>0) and not PlcSimSessionKey then
    Result := EncodeObjectQualifierV1(1)
  else
    Result := EncodeObjectQualifier;
end;

//===========================================================================
// Area / DB read-write (GetMultiVariables / SetMultiVariables, single item)
//===========================================================================

//TODO: numeric DB/area addressing (ReadDB/WriteDB/ReadArea/WriteArea and tags with
//MemFile_DB + MemAddress) is NOT served by the PLCSim, even logged in and on a non-optimized DB
//(checked 2026-10-27; python-snap7 builds the very same [Start+1, Size] address). The PLC takes
//the two LIDs as symbolic ids: LID 1 returns the type-info RID (ioOk with 4 wrong bytes at offset
//0), any other LID is an item error. Planned: emulate it through the browse (a member's classic
//ByteOffset is the true layout of a non-optimized DB; named I/Q/M tags only for areas; writes of
//whole members only), or at least fail the numeric read instead of returning the RID.
function TS7PlusConnection.BuildAreaPayload(AccessArea, AccessSubArea:Cardinal; Start:Integer; const WriteData:TBytes; IsWrite:Boolean; SizeIfRead:Integer):TBytes;
var
  Addr:TS7PlusItemAddress;
  Lids:array[0..1] of Cardinal;
begin
  if IsWrite then begin
    Lids[0] := Start+1;
    Lids[1] := Length(WriteData);
  end else begin
    Lids[0] := Start+1;
    Lids[1] := SizeIfRead;
  end;

  Addr := EncodeItemAddress(AccessArea, AccessSubArea, Lids);

  Result := EncodeUInt32(0); //InObjectId
  Result := BytesConcat(Result, EncodeUInt32VLQ(1)); //item count
  Result := BytesConcat(Result, EncodeUInt32VLQ(Addr.FieldCount));
  Result := BytesConcat(Result, Addr.Data);

  if IsWrite then begin
    Result := BytesConcat(Result, EncodeUInt32VLQ(1)); //item number 1
    Result := BytesConcat(Result, EncodePValueBlob(WriteData));
    Result := BytesConcat(Result, BytesOf([$00]));
  end;

  Result := BytesConcat(Result, CurrentObjectQualifier);
  //Stand-in IntegrityId only for sessions that do not count one (see BuildSymbolicPayload:
  //next to the real one SendRequest splices in, the PLC took this fixed 1 for the IntegrityId
  //and dropped the session on the second request). Not validated live: the PLCs available so
  //far do not serve numeric DB/area addressing at all.
  if not IntegrityIdIsSpliced then
    Result := BytesConcat(Result, EncodeUInt32VLQ(1));
  Result := BytesConcat(Result, EncodeUInt32(0)); //trailing padding
end;

function TS7PlusConnection.ParseSingleReadResponse(const Response:TBytes; out Data:TBytes):Boolean;
var
  Offset, c:Integer;
  RetVal:QWord;
  ItemNr:Cardinal;
  Body:TBytes;
  ErrText:String;
begin
  Result := false;
  SetLength(Data, 0);

  if EndsWithScalarSuffix(Response) then begin
    Body := BytesCopy(Response, 0, Length(Response)-Length(ScalarResponseSuffix));
    if (Length(Body)=2) and (Body[1]=0) then begin
      SetLength(Data,1);
      Data[0] := Body[0];
      Result := true;
      exit;
    end;
  end;

  Offset := 0;
  RetVal := DecodeUInt64VLQ(Response, Offset, c);
  Offset := Offset+c;
  FLastReturnValue := RetVal;
  if RetVal<>0 then begin
    ErrText := ExtractErrorText(BytesCopy(Response, Offset, Length(Response)-Offset));
    if ErrText<>'' then
      Debug(Format('ParseSingleReadResponse: PLC retornou erro (returnValue=%d): %s',[RetVal,ErrText]))
    else
      Debug(Format('ParseSingleReadResponse: PLC retornou erro (returnValue=%d), %d bytes: %s ... %s',
                   [RetVal, Length(Response)-Offset, S7PlusHexStr(BytesCopy(Response, Offset, 32)),
                    S7PlusHexStr(BytesCopy(Response, Length(Response)-16, 16))]));
    exit;
  end;

  if Offset>=Length(Response) then begin
    Debug('ParseSingleReadResponse: resposta sem itens apos o returnValue');
    exit;
  end;
  ItemNr := DecodeUInt32VLQ(Response, Offset, c);
  Offset := Offset+c;
  if ItemNr=0 then begin
    ErrText := ExtractErrorText(BytesCopy(Response, Offset, Length(Response)-Offset));
    if ErrText<>'' then
      Debug('ParseSingleReadResponse: itemNr=0 (nenhum valor retornado): '+ErrText)
    else
      Debug('ParseSingleReadResponse: itemNr=0 (nenhum valor retornado)');
    exit;
  end;

  //A value this decoder does not know (or a malformed one) raises in the VLQ decoders: the read
  //fails, it never takes the caller down with an exception.
  try
    Data := DecodePValueToBytes(Response, Offset, c);
    Result := true;
  except
    on E:Exception do begin
      SetLength(Data, 0);
      Debug(Format('ParseSingleReadResponse: valor nao decodificado (%s), %d bytes: %s ... %s',
            [E.Message, Length(Response)-Offset, S7PlusHexStr(BytesCopy(Response, Offset, 24)),
             S7PlusHexStr(BytesCopy(Response, Length(Response)-12, 12))]));
    end;
  end;
end;

function TS7PlusConnection.ParseSingleWriteResponse(const Response:TBytes):Boolean;
var
  RetVal:QWord;
  c:Integer;
  ErrText:String;
begin
  Result := false;
  if Length(Response)=0 then exit;
  RetVal := DecodeUInt64VLQ(Response, 0, c);
  FLastReturnValue := RetVal;
  Result := RetVal=0;
  if not Result then begin
    ErrText := ExtractErrorText(BytesCopy(Response, c, Length(Response)-c));
    if ErrText<>'' then
      Debug(Format('ParseSingleWriteResponse: PLC retornou erro (returnValue=%d): %s',[RetVal,ErrText]))
    else
      Debug(Format('ParseSingleWriteResponse: PLC retornou erro (returnValue=%d)',[RetVal]));
  end;
end;

function TS7PlusConnection.ReadArea(AreaRID:Cardinal; Start, Size:Integer; out Data:TBytes):Boolean;
var
  Payload, Resp:TBytes;
begin
  Result := false;
  SetLength(Data,0);
  Payload := BuildAreaPayload(AreaRID, S7PlusIds_ControllerAreaValueActual, Start, nil, false, Size);
  if not SendRequest(S7PlusFunc_GetMultiVariables, Payload, Resp) then exit;
  Result := ParseSingleReadResponse(Resp, Data);
end;

function TS7PlusConnection.WriteArea(AreaRID:Cardinal; Start:Integer; const Data:TBytes):Boolean;
var
  Payload, Resp:TBytes;
begin
  Payload := BuildAreaPayload(AreaRID, S7PlusIds_ControllerAreaValueActual, Start, Data, true, 0);
  Result := SendRequest(S7PlusFunc_SetMultiVariables, Payload, Resp) and ParseSingleWriteResponse(Resp);
end;

function TS7PlusConnection.DBRead(DBNumber, Start, Size:Integer; out Data:TBytes):Boolean;
var
  Payload, Resp:TBytes;
  AccessArea:Cardinal;
begin
  Result := false;
  SetLength(Data,0);
  AccessArea := S7PlusIds_DBAccessAreaBase + Cardinal(DBNumber and $FFFF);
  Payload := BuildAreaPayload(AccessArea, S7PlusIds_DBValueActual, Start, nil, false, Size);
  if not SendRequest(S7PlusFunc_GetMultiVariables, Payload, Resp) then exit;
  Result := ParseSingleReadResponse(Resp, Data);
end;

function TS7PlusConnection.DBWrite(DBNumber, Start:Integer; const Data:TBytes):Boolean;
var
  Payload, Resp:TBytes;
  AccessArea:Cardinal;
begin
  AccessArea := S7PlusIds_DBAccessAreaBase + Cardinal(DBNumber and $FFFF);
  Payload := BuildAreaPayload(AccessArea, S7PlusIds_DBValueActual, Start, Data, true, 0);
  Result := SendRequest(S7PlusFunc_SetMultiVariables, Payload, Resp) and ParseSingleWriteResponse(Resp);
end;

//===========================================================================
// Symbolic (LID-based) access - the only reliable way to read/write DB
// variables and native-area named tags on real S7-1200/1500 firmware.
//===========================================================================

function TS7PlusConnection.BuildSymbolicPayload(AccessArea:Cardinal; const Lids:TS7PlusLIDArray; const WriteData:TBytes; IsWrite:Boolean; SymbolCrc:Cardinal; WriteSoftDataType:Byte):TBytes;
var
  AccessSubArea:Cardinal;
  Addr:TS7PlusItemAddress;
begin
  if AccessArea>=S7PlusIds_DBAccessAreaBase then
    AccessSubArea := S7PlusIds_DBValueActual
  else
    AccessSubArea := S7PlusIds_ControllerAreaValueActual;

  Addr := EncodeItemAddress(AccessArea, AccessSubArea, Lids, SymbolCrc);

  Result := EncodeUInt32(0); //InObjectId
  Result := BytesConcat(Result, EncodeUInt32VLQ(1)); //item count
  Result := BytesConcat(Result, EncodeUInt32VLQ(Addr.FieldCount));
  Result := BytesConcat(Result, Addr.Data);

  if IsWrite then begin
    Result := BytesConcat(Result, EncodeUInt32VLQ(1)); //item number 1
    //Must be encoded as the target's own type-specific scalar PValue (ValueDInt, ValueReal,
    //...), not a generic byte array/blob - confirmed against real hardware: a byte-array
    //value gets rejected by the PLC regardless of session/legitimation state, while a
    //correctly-typed scalar is accepted. See EncodeTypedWriteValue.
    Result := BytesConcat(Result, EncodeTypedWriteValue(WriteSoftDataType, WriteData));
    Result := BytesConcat(Result, BytesOf([$00]));
  end;

  Result := BytesConcat(Result, CurrentObjectQualifier);
  //A write carries an IntegrityId after the qualifier (the reference's _build_symbolic_write_payload
  //wrote a fixed VLQ(1); reads omit it - including it unconditionally made every symbolic
  //GetMultiVariables request 1 byte longer than the PLC expects). On sessions where SendRequest
  //splices the REAL, counting IntegrityId in right here, this fixed one must go: the PLC read
  //it as the IntegrityId, so every write after the first one repeated "1" instead of counting
  //up and the PLC dropped the session (confirmed live: the second write of a session always
  //failed). Only a session without IntegrityId tracking still needs the stand-in.
  if IsWrite and (not IntegrityIdIsSpliced) then
    Result := BytesConcat(Result, EncodeUInt32VLQ(1));
  Result := BytesConcat(Result, EncodeUInt32(0)); //trailing padding
end;

//: Batched GetMultiVariables read payload, N symbolic (LID) items in one request. Ported
//: from the reference's _build_read_payload: unlike the single-item BuildSymbolicPayload,
//: the FieldCount here is the SUM across every item, followed by all items' address
//: encodings concatenated back-to-back (no per-item "item number" prefix on the read
//: side - that only exists in the write payload, one item value per write). Items may
//: carry different AccessAreas (different DBs), matching the reference's own db_number
//: parameter varying per item.
function TS7PlusConnection.BuildMultiSymbolicReadPayload(const Items:TS7PlusMultiReadItemArray):TBytes;
var
  i:Integer;
  AccessSubArea:Cardinal;
  Addr:TS7PlusItemAddress;
  AllAddrData:TBytes;
  TotalFieldCount:Cardinal;
begin
  TotalFieldCount := 0;
  SetLength(AllAddrData, 0);
  for i:=0 to High(Items) do begin
    if Items[i].AccessArea>=S7PlusIds_DBAccessAreaBase then
      AccessSubArea := S7PlusIds_DBValueActual
    else
      AccessSubArea := S7PlusIds_ControllerAreaValueActual;
    Addr := EncodeItemAddress(Items[i].AccessArea, AccessSubArea, Items[i].Lids, 0);
    inc(TotalFieldCount, Cardinal(Addr.FieldCount));
    AllAddrData := BytesConcat(AllAddrData, Addr.Data);
  end;

  Result := EncodeUInt32(0); //InObjectId
  Result := BytesConcat(Result, EncodeUInt32VLQ(Length(Items))); //item count
  Result := BytesConcat(Result, EncodeUInt32VLQ(TotalFieldCount));
  Result := BytesConcat(Result, AllAddrData);
  Result := BytesConcat(Result, CurrentObjectQualifier);
  Result := BytesConcat(Result, EncodeUInt32(0)); //trailing padding
end;

//: Generalizes ParseSingleReadResponse to N items: a values section (repeated [ItemNr
//: VLQ][PValue], ItemNr=0 terminates) followed by an errors section (repeated [ItemNr
//: VLQ][ErrValue VLQ64], ItemNr=0 terminates) - ported from the reference's
//: _parse_read_response. ItemNr is 1-based and indexes back into the Items array the
//: request was built from, in the same order. Result=false only for a whole-request
//: failure (nonzero returnValue); an individual item missing from the values section (PLC
//: reported it in the errors section instead) just leaves that Results[i].Ok=false.
function TS7PlusConnection.ParseMultiReadResponse(const Response:TBytes; ItemCount:Integer; out Results:TS7PlusMultiReadResultArray):Boolean;
var
  Offset, c:Integer;
  RetVal:QWord;
  ErrText:String;
  AnyError, Parsed:Boolean;

  procedure ResetResults;
  var k:Integer;
  begin
    SetLength(Results, ItemCount);
    for k:=0 to ItemCount-1 do begin
      SetLength(Results[k].Data, 0);
      Results[k].Ok := false;
    end;
  end;

  //Fills Results from the value list, then lets a per-item error override it: the error
  //wins even when a value is present, which is how a missing DB arrives (empty value +
  //an error-list entry for the same item - #133). Raises on a malformed/out-of-sync
  //list. HadError=true when at least one item was flagged failed by the error list.
  //Mirrors python-snap7/s7commplus client._parse_read_items.
  function ParseItems(StartOffset:Integer; out HadError:Boolean):Boolean;
  var o, cc:Integer; Nr:Cardinal;
  begin
    HadError := false;
    o := StartOffset;
    //Values section.
    while o<Length(Response) do begin
      Nr := DecodeUInt32VLQ(Response, o, cc); o := o+cc;
      if Nr=0 then break;
      if (Nr>=1) and (Nr<=Cardinal(ItemCount)) then begin
        Results[Nr-1].Data := DecodePValueToBytes(Response, o, cc);
        Results[Nr-1].Ok := true;
        o := o+cc;
      end else begin
        //Unexpected item index - still consume its PValue to keep the parse in sync.
        DecodePValueToBytes(Response, o, cc);
        o := o+cc;
      end;
    end;
    //Errors section: a per-item error wins over any (usually empty) value.
    while o<Length(Response) do begin
      Nr := DecodeUInt32VLQ(Response, o, cc); o := o+cc;
      if Nr=0 then break;
      DecodeUInt64VLQ(Response, o, cc); o := o+cc; //per-item error value
      if (Nr>=1) and (Nr<=Cardinal(ItemCount)) then begin
        Results[Nr-1].Ok := false;
        SetLength(Results[Nr-1].Data, 0);
        HadError := true;
      end;
    end;
    Result := true;
  end;

begin
  Result := false;
  ResetResults;

  Offset := 0;
  RetVal := DecodeUInt64VLQ(Response, Offset, c);
  Offset := Offset+c;
  FLastReturnValue := RetVal;

  if RetVal=0 then begin
    try
      Result := ParseItems(Offset, AnyError);
    except
      on E:Exception do begin
        Debug('ParseMultiReadResponse: resposta malformada: '+E.Message);
        ResetResults;
        Result := false;
      end;
    end;
    exit;
  end;

  //A non-zero ReturnValue is still usable when it is a PARTIAL error: the item lists
  //parse and at least one item is flagged failed (e.g. 0x20278000009A0013 =
  //SERVICE_EXECUTED_WITH_PARTIAL_ERROR on an S7-1500 CPU 1512SP-1). Keep the good values
  //and mark the failed items instead of refusing the whole batch (python-snap7 #145/#133).
  //A genuine or unparseable error still refuses the request, as before.
  Parsed := false;
  AnyError := false;
  try
    Parsed := ParseItems(Offset, AnyError);
  except
    on E:Exception do
      Parsed := false;
  end;

  if Parsed and AnyError then begin
    Debug('ParseMultiReadResponse: erro parcial ('+S7PlusDescribeReturnValue(RetVal)+'); itens falhos marcados, bons mantidos');
    Result := true;
  end else begin
    ErrText := ExtractErrorText(BytesCopy(Response, Offset, Length(Response)-Offset));
    if ErrText<>'' then
      Debug('ParseMultiReadResponse: PLC retornou erro ('+S7PlusDescribeReturnValue(RetVal)+'): '+ErrText)
    else
      Debug('ParseMultiReadResponse: PLC retornou erro ('+S7PlusDescribeReturnValue(RetVal)+')');
    ResetResults;
    Result := false;
  end;
end;

class function TS7PlusConnection.ReadItemReplyBytes(const Item:TS7PlusMultiReadItem):Integer;
begin
  Result := Item.ExpectedSize;
  if Result<=0 then Result := S7PlusUnknownItemBytes;
  Inc(Result, S7PlusReplyItemOverhead);
end;

function TS7PlusConnection.PackReadRequest(const Items:TS7PlusMultiReadItemArray; First:Integer; out Bytes:Integer):Integer;
var
  Budget, ItemBytes:Integer;
begin
  //As many items as the item limit and the reply allow: a reply that does not fit one PDU
  //(measured on a PLCSim: more than ~990 bytes) is answered with a fatal system event that
  //ends the session. One item alone goes out whatever its size.
  Budget := FTpduBytes-S7PlusFragmentOverhead-S7PlusReplyHeaderBytes;
  Result := 0;
  Bytes := 0;
  while (First+Result<Length(Items)) and (Result<FMaxItemsPerRequest) do begin
    ItemBytes := ReadItemReplyBytes(Items[First+Result]);
    if (Result>0) and (Bytes+ItemBytes>Budget) then break;
    Inc(Bytes, ItemBytes);
    Inc(Result);
  end;
end;

procedure TS7PlusConnection.ReadRoomLeft(const Items:TS7PlusMultiReadItemArray; out ItemsLeft, BytesLeft:Integer);
var
  First, N, Bytes:Integer;
begin
  First := 0;
  N := 0;
  Bytes := 0;
  while First<Length(Items) do begin
    N := PackReadRequest(Items, First, Bytes);
    Inc(First, N);
  end;
  if Length(Items)=0 then begin
    N := 0;
    Bytes := 0;
  end;
  ItemsLeft := FMaxItemsPerRequest-N;
  BytesLeft := FTpduBytes-S7PlusFragmentOverhead-S7PlusReplyHeaderBytes-Bytes;
  if ItemsLeft<0 then ItemsLeft := 0;
  if BytesLeft<0 then BytesLeft := 0;
end;

function TS7PlusConnection.ReadMultipleSymbolic(const Items:TS7PlusMultiReadItemArray; out Results:TS7PlusMultiReadResultArray):Boolean;
var
  Chunk:TS7PlusMultiReadItemArray;
  ChunkResults:TS7PlusMultiReadResultArray;
  Payload, Resp:TBytes;
  First, N, i, Bytes:Integer;
begin
  SetLength(Results, Length(Items));
  for i:=0 to High(Items) do begin
    SetLength(Results[i].Data, 0);
    Results[i].Ok := false;
  end;
  Result := true;

  First := 0;
  while First<Length(Items) do begin
    N := PackReadRequest(Items, First, Bytes);
    SetLength(Chunk, N);
    for i:=0 to N-1 do
      Chunk[i] := Items[First+i];

    Payload := BuildMultiSymbolicReadPayload(Chunk);
    if (not SendRequest(S7PlusFunc_GetMultiVariables, Payload, Resp)) or
       (not ParseMultiReadResponse(Resp, N, ChunkResults)) then begin
      Result := false;
      exit; //the items of this request and after it stay not Ok; earlier ones keep their data
    end;
    for i:=0 to N-1 do
      Results[First+i] := ChunkResults[i];
    Inc(First, N);
  end;
end;

function TS7PlusConnection.BuildMultiSymbolicWritePayload(const Items:TS7PlusMultiWriteItemArray):TBytes;
var
  i:Integer;
  AccessSubArea:Cardinal;
  Addr:TS7PlusItemAddress;
  AllAddrData, AllValues:TBytes;
  TotalFieldCount:Cardinal;
begin
  TotalFieldCount := 0;
  SetLength(AllAddrData, 0);
  SetLength(AllValues, 0);
  for i:=0 to High(Items) do begin
    if Items[i].AccessArea>=S7PlusIds_DBAccessAreaBase then
      AccessSubArea := S7PlusIds_DBValueActual
    else
      AccessSubArea := S7PlusIds_ControllerAreaValueActual;
    Addr := EncodeItemAddress(Items[i].AccessArea, AccessSubArea, Items[i].Lids, 0);
    Inc(TotalFieldCount, Cardinal(Addr.FieldCount));
    AllAddrData := BytesConcat(AllAddrData, Addr.Data);
    AllValues := BytesConcat(AllValues, EncodeUInt32VLQ(i+1)); //item number, 1-based
    AllValues := BytesConcat(AllValues, EncodeTypedWriteValue(Items[i].SoftDataType, Items[i].Data));
  end;

  Result := EncodeUInt32(0); //InObjectId
  Result := BytesConcat(Result, EncodeUInt32VLQ(Length(Items)));
  Result := BytesConcat(Result, EncodeUInt32VLQ(TotalFieldCount));
  Result := BytesConcat(Result, AllAddrData);
  Result := BytesConcat(Result, AllValues);
  Result := BytesConcat(Result, BytesOf([$00]));
  Result := BytesConcat(Result, CurrentObjectQualifier);
  if not IntegrityIdIsSpliced then //same closing as the single-item write (see BuildSymbolicPayload)
    Result := BytesConcat(Result, EncodeUInt32VLQ(1));
  Result := BytesConcat(Result, EncodeUInt32(0)); //trailing padding
end;

function TS7PlusConnection.ParseMultiWriteResponse(const Response:TBytes; ItemCount:Integer; out Results:TS7PlusMultiWriteResultArray):Boolean;
var
  Offset, c, i, Listed:Integer;
  RetVal, ErrVal:QWord;
  ItemNr:Cardinal;
  ErrText:String;
  Terminated:Boolean;
  AfterRetVal:Integer;
begin
  Result := false;
  SetLength(Results, ItemCount);
  for i:=0 to ItemCount-1 do begin
    Results[i].Ok := false;
    Results[i].ErrorValue := 0;
  end;
  if Length(Response)=0 then exit;

  Offset := 0;
  RetVal := DecodeUInt64VLQ(Response, Offset, c);
  Offset := Offset+c;
  AfterRetVal := Offset;
  FLastReturnValue := RetVal;
  Terminated := false;

  //Whole request accepted unless the ReturnValue says otherwise: every item is Ok except
  //the ones the error list names.
  for i:=0 to ItemCount-1 do
    Results[i].Ok := true;

  //The list is [ItemNr VLQ][ErrValue VLQ64] pairs ended by ItemNr=0, 1-based in request order.
  Listed := 0;
  while Offset<Length(Response) do begin
    ItemNr := DecodeUInt32VLQ(Response, Offset, c);
    Offset := Offset+c;
    if ItemNr=0 then begin
      Terminated := true;
      break;
    end;
    if (ItemNr>Cardinal(ItemCount)) or (Offset>=Length(Response)) then break; //not an error list
    ErrVal := DecodeUInt64VLQ(Response, Offset, c);
    Offset := Offset+c;
    Results[ItemNr-1].Ok := false;
    Results[ItemNr-1].ErrorValue := ErrVal;
    Inc(Listed);
  end;

  if RetVal=0 then begin
    Result := true;
    exit;
  end;

  //A nonzero ReturnValue with a well formed list that names items is "some items failed" -
  //confirmed against a PLC: with one bad LID in a batch it answered with an error ReturnValue
  //and listed exactly that item, and every other item HAD been written. Anything else (no
  //list, a malformed one, an error text object) is a failure of the whole request.
  if Terminated and (Listed>0) then begin
    Debug(Format('ParseMultiWriteResponse: ReturnValue=%d com %d item(ns) recusado(s) - sucesso parcial',[RetVal,Listed]));
    Result := true;
    exit;
  end;

  for i:=0 to ItemCount-1 do begin
    Results[i].Ok := false;
    Results[i].ErrorValue := 0;
  end;
  //The text is only for the log: a malformed tail must not turn into an exception here.
  try
    ErrText := ExtractErrorText(BytesCopy(Response, AfterRetVal, Length(Response)-AfterRetVal));
  except
    ErrText := '';
  end;
  if ErrText<>'' then
    Debug(Format('ParseMultiWriteResponse: PLC retornou erro (returnValue=%d): %s',[RetVal,ErrText]))
  else
    Debug(Format('ParseMultiWriteResponse: PLC retornou erro (returnValue=%d)',[RetVal]));
end;

function TS7PlusConnection.WriteMultipleSymbolic(const Items:TS7PlusMultiWriteItemArray; out Results:TS7PlusMultiWriteResultArray):Boolean;
var
  Chunk:TS7PlusMultiWriteItemArray;
  ChunkResults:TS7PlusMultiWriteResultArray;
  Payload, Resp:TBytes;
  First, N, i:Integer;
begin
  SetLength(Results, Length(Items));
  for i:=0 to High(Items) do begin
    Results[i].Ok := false;
    Results[i].ErrorValue := 0;
  end;
  Result := true;

  First := 0;
  while First<Length(Items) do begin
    N := Length(Items)-First;
    if N>FMaxItemsPerRequest then N := FMaxItemsPerRequest;
    SetLength(Chunk, N);
    for i:=0 to N-1 do
      Chunk[i] := Items[First+i];

    Payload := BuildMultiSymbolicWritePayload(Chunk);
    if (not SendRequest(S7PlusFunc_SetMultiVariables, Payload, Resp)) or
       (not ParseMultiWriteResponse(Resp, N, ChunkResults)) then begin
      Result := false;
      exit;
    end;
    for i:=0 to N-1 do
      Results[First+i] := ChunkResults[i];
    Inc(First, N);
  end;
end;

function TS7PlusConnection.ReadSymbolic(AccessArea:Cardinal; const Lids:TS7PlusLIDArray; out Data:TBytes; SymbolCrc:Cardinal):Boolean;
var
  Payload, Resp:TBytes;
begin
  Result := false;
  SetLength(Data, 0);
  Payload := BuildSymbolicPayload(AccessArea, Lids, nil, false, SymbolCrc);
  if not SendRequest(S7PlusFunc_GetMultiVariables, Payload, Resp) then exit;
  Result := ParseSingleReadResponse(Resp, Data);
end;

function TS7PlusConnection.WriteSymbolic(AccessArea:Cardinal; const Lids:TS7PlusLIDArray; const Data:TBytes; SymbolCrc:Cardinal; SoftDataType:Byte):Boolean;
var
  Payload, Resp:TBytes;
begin
  Payload := BuildSymbolicPayload(AccessArea, Lids, Data, true, SymbolCrc, SoftDataType);
  Result := SendRequest(S7PlusFunc_SetMultiVariables, Payload, Resp) and ParseSingleWriteResponse(Resp);
end;

function TS7PlusConnection.Explore(ExploreId:Cardinal; const AttributeIds:array of Cardinal; out RespPayload:TBytes):Boolean;
begin
  Result := ExploreRequest(ExploreId, 0, AttributeIds, RespPayload);
end;

function TS7PlusConnection.ExploreRequest(ExploreId, ExploreRequestId:Cardinal; const AttributeIds:array of Cardinal; out RespPayload:TBytes):Boolean;
var
  Payload:TBytes;
  i:Integer;
begin
  Payload := EncodeUInt32(ExploreId); //ExploreId (fixed UInt32, not VLQ)
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(ExploreRequestId)); //ExploreRequestId (0=none)
  Payload := BytesConcat(Payload, BytesOf([1])); //ExploreChildsRecursive
  Payload := BytesConcat(Payload, BytesOf([1])); //unknown flag - protocol always sends 1
  Payload := BytesConcat(Payload, BytesOf([0])); //ExploreParents
  Payload := BytesConcat(Payload, BytesOf([0])); //number of filter objects (none)
  Payload := BytesConcat(Payload, EncodeUInt32VLQ(Length(AttributeIds))); //AddressList count
  for i:=0 to High(AttributeIds) do
    Payload := BytesConcat(Payload, EncodeUInt32VLQ(AttributeIds[i]));
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //trailer: UInt32 fill
  Payload := BytesConcat(Payload, BytesOf([0])); //+ a single filler byte (integrity_tail=5)

  Result := SendRequest(S7PlusFunc_Explore, Payload, RespPayload, 5, true);
end;

function TS7PlusConnection.EnsureTypeInfoObjects:Boolean;
var
  RespPayload:TBytes;
  EmptyAttrs:array of Cardinal;
begin
  if FTypeInfoCached then begin
    Result := true;
    exit;
  end;
  SetLength(EmptyAttrs, 0);
  if FExploreDelayMs>0 then begin
    Debug(Format('EnsureTypeInfoObjects: aguardando %d ms antes do Explore (diagnostico)',[FExploreDelayMs]));
    Sleep(FExploreDelayMs);
  end;
  Result := Explore(S7PlusIds_ObjectOMSTypeInfoContainer, EmptyAttrs, RespPayload);
  if not Result then begin
    Debug('EnsureTypeInfoObjects: falha ao explorar o container de tipos (OMS)');
    exit;
  end;
  Result := ExtractS7PlusTypeInfoObjects(RespPayload, FTypeInfoObjects);
  //An answer with no type object is not an answer (a frame that was not the reply, a PLC busy
  //with something else): caching it would make every browse after it come out empty.
  if Result and (Length(FTypeInfoObjects)=0) then
    Result := false;
  FTypeInfoCached := Result;
  Debug(Format('EnsureTypeInfoObjects: %d objetos de tipo carregados',[Length(FTypeInfoObjects)]));
end;

function TS7PlusConnection.ReadDBTypeInfoRid(DBAccessArea:Cardinal; out TiRid:Cardinal):Boolean;
var
  Data:TBytes;
  Lids:TS7PlusLIDArray;
begin
  TiRid := 0;
  SetLength(Lids, 1);
  Lids[0] := 1;
  Result := ReadSymbolic(DBAccessArea, Lids, Data);
  if not Result then exit;
  if Length(Data)<4 then begin
    Result := false;
    exit;
  end;
  TiRid := DecodeUInt32(Data, 0);
end;

function TS7PlusConnection.BrowseDB(DBNumber:Cardinal; out Vars:TS7PlusVarInfoArray):Boolean;
var
  AccessArea, TiRid:Cardinal;
  RootNodes:TS7PlusNodeArray;
begin
  SetLength(Vars, 0);
  Result := false;
  AccessArea := S7PlusIds_DBAccessAreaBase + DBNumber;

  if not ReadDBTypeInfoRid(AccessArea, TiRid) then begin
    Debug(Format('BrowseDB: falha ao ler o RID de tipo da DB%d (LID=1)',[DBNumber]));
    exit;
  end;
  if TiRid=0 then begin
    Debug(Format('BrowseDB: DB%d sem valor legivel (provavelmente so de carga/load-memory)',[DBNumber]));
    exit;
  end;
  if not EnsureTypeInfoObjects then exit;
  FLastBrowseTiRid := TiRid;

  SetLength(RootNodes, 1);
  FillChar(RootNodes[0], SizeOf(RootNodes[0]), 0);
  RootNodes[0].NodeType := ntRoot;
  RootNodes[0].Name := 'DB'+IntToStr(DBNumber);
  RootNodes[0].AccessId := AccessArea;
  RootNodes[0].RelationId := TiRid;

  S7PlusBuildTree(RootNodes, FTypeInfoObjects);
  Vars := S7PlusBuildFlatList(RootNodes);
  ApplyTypeNames(Vars);
  Result := true;
  Debug(Format('BrowseDB: DB%d -> %d variaveis',[DBNumber, Length(Vars)]));
end;

function TS7PlusConnection.BrowseNativeArea(AreaRID, TiRid:Cardinal; const AreaName:String; out Vars:TS7PlusVarInfoArray):Boolean;
var
  RootNodes:TS7PlusNodeArray;
begin
  SetLength(Vars, 0);
  Result := EnsureTypeInfoObjects;
  if not Result then exit;

  SetLength(RootNodes, 1);
  FillChar(RootNodes[0], SizeOf(RootNodes[0]), 0);
  RootNodes[0].NodeType := ntRoot;
  RootNodes[0].Name := AreaName;
  RootNodes[0].AccessId := AreaRID;
  RootNodes[0].RelationId := TiRid;

  S7PlusBuildTree(RootNodes, FTypeInfoObjects);
  Vars := S7PlusBuildFlatList(RootNodes);
  ApplyTypeNames(Vars);
  Debug(Format('BrowseNativeArea: %s -> %d variaveis',[AreaName, Length(Vars)]));
end;

function TS7PlusConnection.ReadTypeInfoModTime(TiRid:Cardinal; out Value:TBytes):Boolean;
var
  Resp:TBytes;
  AttrIds:array[0..0] of Cardinal;
begin
  SetLength(Value, 0);
  AttrIds[0] := S7PlusExplore_TI_ModificationTime;
  Result := Explore(TiRid, AttrIds, Resp);
  if Result then begin
    S7PlusFindObjectAttr(Resp, TiRid, S7PlusExplore_TI_ModificationTime, Value);
    if Length(Value)=0 then
      Debug(Format('ReadTypeInfoModTime: $%.8x sem data na resposta (%d bytes): %s',
                   [TiRid, Length(Resp), Copy(S7PlusHexStr(Resp), 1, 160)]));
  end;
end;

procedure TS7PlusConnection.RefreshTypeInfo;
begin
  FTypeInfoCached := false;
  SetLength(FTypeInfoObjects, 0);
  FTypeNamesLoaded := false;
  SetLength(FTypeNames, 0);
end;

procedure TS7PlusConnection.KeepTypeNames(const Objects:TS7PlusProgramObjectArray);
begin
  FTypeNames := S7PlusBuildTypeNames(Objects);
  FTypeNamesLoaded := true;
end;

//The names come from the same EXPLORE of the program tree as the DB list: usually already read by
//ListDataBlocks; otherwise read once here. Without them the browse still works, with no names.
procedure TS7PlusConnection.ApplyTypeNames(var Vars:TS7PlusVarInfoArray);
var
  Objs:TS7PlusProgramObjectArray;
  i:Integer;
  Any:Boolean;
begin
  Any := false;
  for i:=0 to High(Vars) do
    if S7PlusTypeObjectRid(Vars[i].TypeRid)<>0 then begin
      Any := true;
      break;
    end;
  if not Any then exit;
  if not FTypeNamesLoaded then
    ListProgramObjects(Objs);
  S7PlusApplyTypeNames(Vars, FTypeNames);
end;

function TS7PlusConnection.ReadObjectAttributes(RelationId:Cardinal; const AttrIds:array of Cardinal;
  out Values:TS7PlusAttrValues):Boolean;
var
  Resp:TBytes;
begin
  SetLength(Values, 0);
  Result := Explore(RelationId, AttrIds, Resp);
  if not Result then exit;
  Result := S7PlusParseObjectAttrs(Resp, RelationId, AttrIds, Values);
  if not Result then
    Debug(Format('ReadObjectAttributes: $%.8x not found in the reply (%d bytes): %s',
                 [RelationId, Length(Resp), Copy(S7PlusHexStr(Resp), 1, 160)]));
end;

function TS7PlusConnection.ReadStationName(out Name:String):Boolean;
var
  Values:TS7PlusAttrValues;
begin
  Name := '';
  Result := ReadObjectAttributes(S7PlusStationRid, [S7PlusStationNameAttribute], Values);
  if Result then
    Name := S7PlusStationNameOf(Values[0]);
end;

function TS7PlusConnection.ReadNetworkParameters(out Params:TS7PlusNetworkParameters):Boolean;
var
  Values:TS7PlusAttrValues;
  Error:String;
begin
  Params := Default(TS7PlusNetworkParameters);
  Result := ReadObjectAttributes(S7PlusNetworkParametersRid, [S7PlusNetworkParametersAttribute], Values);
  if not Result then exit;
  Result := S7PlusDecodeNetworkParameters(Values[0], Params, Error);
  if not Result then
    Debug('ReadNetworkParameters: '+Error);
end;

function TS7PlusConnection.ReadObjectAllAttributes(RelationId:Cardinal; out Ids:TCardinalDynArray;
  out Values:TS7PlusAttrValues):Boolean;
var
  Resp:TBytes;
  NoAttrs:array of Cardinal;
begin
  SetLength(Ids, 0);
  SetLength(Values, 0);
  SetLength(NoAttrs, 0);
  Result := Explore(RelationId, NoAttrs, Resp);
  if not Result then exit;
  Result := S7PlusParseObjectAllAttrs(Resp, RelationId, Ids, Values);
  if not Result then
    Debug(Format('ReadObjectAllAttributes: $%.8x not found in the reply (%d bytes): %s',
                 [RelationId, Length(Resp), Copy(S7PlusHexStr(Resp), 1, 160)]));
end;

function TS7PlusConnection.ListDataBlocks(out Blocks:TS7PlusDataBlockInfoArray):Boolean;
var
  Objs:TS7PlusProgramObjectArray;
  RespPayload:TBytes;
  AttrIds:array[0..1] of Cardinal;
begin
  SetLength(Blocks, 0);
  AttrIds[0] := S7PlusIds_ObjectVariableTypeName;
  AttrIds[1] := S7PlusIds_BlockBlockNumber;
  Result := Explore(S7PlusIds_NativeThePLCProgramRID, AttrIds, RespPayload);
  if not Result then begin
    Debug('ListDataBlocks: falha ao explorar o programa do CLP');
    exit;
  end;
  Objs := S7PlusParseExploreProgramObjects(RespPayload);
  Blocks := S7PlusDataBlocksOf(Objs);
  KeepTypeNames(Objs);
  Debug(Format('ListDataBlocks: %d DBs encontradas, %d tipos com nome',[Length(Blocks), Length(FTypeNames)]));
end;

function TS7PlusConnection.ListProgramObjects(out Objects:TS7PlusProgramObjectArray):Boolean;
var
  RespPayload:TBytes;
  AttrIds:array[0..1] of Cardinal;
begin
  SetLength(Objects, 0);
  AttrIds[0] := S7PlusIds_ObjectVariableTypeName;
  AttrIds[1] := S7PlusIds_BlockBlockNumber;
  Result := Explore(S7PlusIds_NativeThePLCProgramRID, AttrIds, RespPayload);
  if not Result then begin
    Debug('ListProgramObjects: falha ao explorar o programa do CLP');
    exit;
  end;
  Objects := S7PlusParseExploreProgramObjects(RespPayload);
  KeepTypeNames(Objects);
  Debug(Format('ListProgramObjects: %d objetos',[Length(Objects)]));
end;

function TS7PlusConnection.ReadActiveAlarms(const Languages:array of Cardinal; out Alarms:TS7PlusAlarmArray):Boolean;
var
  RespPayload:TBytes;
  Attrs:TCardinalDynArray;
begin
  SetLength(Alarms, 0);
  Attrs := S7PlusAlarmExploreAttributes;
  Result := ExploreRequest(S7PlusIds_NativeTheAlarmSubsysRID, S7PlusIds_AlarmSubsystemItsUpdateRelevantDAI, Attrs, RespPayload);
  if not Result then begin
    Debug('ReadActiveAlarms: falha ao explorar o subsistema de alarmes');
    exit;
  end;
  Result := S7PlusParseAlarmExplore(RespPayload, Languages, Alarms);
  if Result then
    Debug(Format('ReadActiveAlarms: %d alarmes ativos',[Length(Alarms)]))
  else
    Debug('ReadActiveAlarms: resposta do subsistema de alarmes invalida ou com erro');
end;

function TS7PlusConnection.TakeAlarmNotification(const Body:TBytes):Boolean;
var
  SubId:Cardinal;
  Tick:Byte;
  Alarms:TS7PlusAlarmArray;
  n, i:Integer;
begin
  Result := S7PlusParseAlarmNotification(Body, FAlarmLanguages, SubId, Tick, Alarms);
  if not Result then exit;
  n := Length(FAlarmQueue);
  if n+Length(Alarms)>1024 then begin
    //nobody takes them: never grow without bound, drop the oldest
    Debug('TakeAlarmNotification: fila de alarmes cheia, descartando os mais antigos');
    for i:=Length(Alarms) to n-1 do
      FAlarmQueue[i-Length(Alarms)] := FAlarmQueue[i];
    n := n-Length(Alarms);
    if n<0 then n := 0;
  end;
  SetLength(FAlarmQueue, n+Length(Alarms));
  for i:=0 to High(Alarms) do
    FAlarmQueue[n+i] := Alarms[i];
  Debug(Format('Notificacao de alarme: %d alarme(s), CreditTick=%d',[Length(Alarms), Tick]));
  //renew the credit one tick before it runs out, to keep the flow constant (as the reference does)
  if (FAlarmNextCredit>0) and (Tick>=FAlarmNextCredit-1) then begin
    FAlarmNextCredit := (FAlarmNextCredit+5) mod 255;
    if FAlarmNextCredit=0 then FAlarmNextCredit := 5;
    Debug(Format('Alarmes: novo limite de credito %d',[FAlarmNextCredit]));
    SubscriptionSetCreditLimitFor(FAlarmSubObjectId, FAlarmNextCredit);
  end;
end;

function TS7PlusConnection.AlarmSubscriptionCreate(const Languages:array of Cardinal; SendTextsAndFilter:Boolean;
                                                   CreditLimit:SmallInt):Boolean;
var
  ObjBytes, Payload, Resp:TBytes;
  BodyOffset, c, i:Integer;
  RetVal:QWord;
  ObjectId:Cardinal;
  ErrText:String;
begin
  Result := false;
  if FAlarmSubObjectId<>0 then begin
    Result := true; //already there
    exit;
  end;
  if not HasSubscriptionContainer then begin
    Debug('AlarmSubscriptionCreate: sessao sem container de subscricoes');
    exit;
  end;

  //same envelope as SubscriptionCreate; the object is the alarm subscription with its reference child
  ObjBytes := S7PlusBuildAlarmSubscriptionObject($7FFFC001, CreditLimit, SendTextsAndFilter, Languages, []);
  Payload := EncodeUInt32(FSubscriptionsContainerObjectId); //InObjectId
  Payload := BytesConcat(Payload, EncodeValuePUDInt(0)); //RequestValue
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //padding
  Payload := BytesConcat(Payload, ObjBytes);
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //trailing padding

  if not SendRequest(S7PlusFunc_CreateObject, Payload, Resp, Length(ObjBytes)+4) then exit;

  RetVal := DecodeUInt64VLQ(Resp, 0, c);
  FLastReturnValue := RetVal;
  if RetVal=0 then begin
    Result := ParseCreateObjectSessionId(Resp, ObjectId, BodyOffset, RetVal) and (RetVal=0);
    if Result then begin
      FAlarmSubObjectId := ObjectId;
      FAlarmNextCredit := CreditLimit;
      SetLength(FAlarmLanguages, Length(Languages));
      for i:=0 to High(Languages) do
        FAlarmLanguages[i] := Languages[i];
      Debug(Format('AlarmSubscriptionCreate: sucesso, ObjectId=%d',[ObjectId]));
    end else
      Debug('AlarmSubscriptionCreate: falha ao interpretar resposta de sucesso (returnValue=0)');
  end else begin
    ErrText := ExtractErrorText(BytesCopy(Resp, c, Length(Resp)-c));
    if ErrText<>'' then
      Debug(Format('AlarmSubscriptionCreate: falha (returnValue=%d): %s',[RetVal, ErrText]))
    else
      Debug(Format('AlarmSubscriptionCreate: falha (returnValue=%d)',[RetVal]));
  end;
end;

function TS7PlusConnection.AlarmSubscriptionDelete:Boolean;
var
  Payload, Resp:TBytes;
begin
  Result := true;
  if FAlarmSubObjectId=0 then exit;
  Payload := EncodeUInt32(FAlarmSubObjectId); //DeleteObjectId
  Payload := BytesConcat(Payload, BytesOf([$00]));
  Payload := BytesConcat(Payload, EncodeObjectQualifier);
  Payload := BytesConcat(Payload, EncodeUInt32(0)); //trailing padding
  Result := SendRequest(S7PlusFunc_DeleteObject, Payload, Resp);
  if not Result then
    Debug('AlarmSubscriptionDelete: falha ao remover a subscricao de alarmes');
  FAlarmSubObjectId := 0;
  SetLength(FAlarmQueue, 0);
end;

function TS7PlusConnection.AlarmSubscriptionActive:Boolean;
begin
  Result := FAlarmSubObjectId<>0;
end;

procedure TS7PlusConnection.TakeQueuedAlarms(out Alarms:TS7PlusAlarmArray);
begin
  Alarms := FAlarmQueue;
  SetLength(FAlarmQueue, 0);
end;

function TS7PlusConnection.WaitAlarms(WaitMs:LongInt; out Alarms:TS7PlusAlarmArray):Boolean;
var
  Got:Boolean;
  Credit:Byte;
  Values:TS7PlusNotificationValueArray;
  Errors:TS7PlusNotificationErrorArray;
begin
  SetLength(Alarms, 0);
  Result := PollNotification(WaitMs, Got, Credit, Values, Errors);
  //what the poll took in (and what an earlier one left) is handed over once
  Alarms := FAlarmQueue;
  SetLength(FAlarmQueue, 0);
end;

end.
