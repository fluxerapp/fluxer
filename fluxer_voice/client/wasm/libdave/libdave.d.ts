// TypeScript bindings for emscripten-generated code.  Automatically generated at compile time.
declare namespace RuntimeExports {
    /**
     * @param {string|null=} returnType
     * @param {Array=} argTypes
     * @param {Array=} args
     * @param {Object=} opts
     */
    function ccall(ident: any, returnType?: (string | null) | undefined, argTypes?: any[] | undefined, args?: any[] | undefined, opts?: Object | undefined): any;
    let HEAPU8: Uint8Array;
    let HEAPU32: Uint32Array;
}
interface WasmModule {
  _malloc(_0: number): number;
  _free(_0: number): void;
}

type EmbindString = ArrayBuffer|Uint8Array|Uint8ClampedArray|Int8Array|string;
export interface ClassHandle {
  isAliasOf(other: ClassHandle): boolean;
  delete(): void;
  deleteLater(): this;
  isDeleted(): boolean;
  // @ts-ignore - If targeting lower than ESNext, this symbol might not exist.
  [Symbol.dispose](): void;
  clone(): this;
}
export interface MediaTypeValue<T extends number> {
  value: T;
}
export type MediaType = MediaTypeValue<0>|MediaTypeValue<1>;

export interface CodecValue<T extends number> {
  value: T;
}
export type Codec = CodecValue<0>|CodecValue<1>|CodecValue<2>|CodecValue<3>|CodecValue<4>|CodecValue<5>|CodecValue<6>;

export interface SignaturePrivateKey extends ClassHandle {
}

export interface TransientKeys extends ClassHandle {
  GetTransientPrivateKey(_0: number): SignaturePrivateKey | null;
  SetTransientPrivateKey(_0: number, _1: any): boolean;
  GetTransientPrivateKeyBytes(_0: number): any;
  GetTransientPublicKey(_0: number): any;
  GetTransientPersistentPublicKey(_0: number, _1: EmbindString): any;
  Clear(): void;
}

export interface Session extends ClassHandle {
  Init(_0: number, _1: bigint, _2: EmbindString, _3: SignaturePrivateKey | null): void;
  Reset(): void;
  SetProtocolVersion(_0: number): void;
  GetProtocolVersion(): number;
  GetLastEpochAuthenticator(): any;
  GetStreamPreviewSecret(): any;
  SetExternalSender(_0: any): void;
  ProcessProposals(_0: any, _1: any): any;
  ProcessCommit(_0: any): any;
  ProcessWelcome(_0: any, _1: any): any;
  GetMarshalledKeyPackage(): any;
  GetKeyRatchet(_0: EmbindString): any;
}

export interface ExternalSender extends ClassHandle {
  MarshalledPackage(): any;
  AddProposal(_0: bigint, _1: bigint, _2: any): any;
  RemoveProposal(_0: bigint, _1: bigint, _2: number): any;
}

export interface Encryptor extends ClassHandle {
  SetKeyRatchet(_0: any): void;
  AssignSsrcToCodec(_0: number, _1: Codec): void;
  GetProtocolVersion(): number;
  GetMaxCiphertextByteSize(_0: MediaType, _1: number): number;
  Encrypt(_0: MediaType, _1: number, _2: number, _3: number, _4: number): number;
  SetProtocolVersionChangedCallback(_0: any): void;
}

export interface Decryptor extends ClassHandle {
  TransitionToKeyRatchet(_0: any): void;
  GetMaxPlaintextByteSize(_0: MediaType, _1: number): number;
  Decrypt(_0: MediaType, _1: number, _2: number, _3: number): number;
}

export interface OutboundLaneValue<T extends number> {
  value: T;
}
export type OutboundLane = OutboundLaneValue<0>|OutboundLaneValue<1>|OutboundLaneValue<2>|OutboundLaneValue<3>;

export interface OutboundEncryptor extends ClassHandle {
  SetKeyRatchet(_0: any): boolean;
  GetMaxCiphertextByteSize(_0: MediaType, _1: number): number;
  Encrypt(_0: OutboundLane, _1: Codec, _2: number, _3: number, _4: number, _5: number): number;
}

interface EmbindModule {
  kInitTransitionId: number;
  MediaType: {Audio: MediaTypeValue<0>, Video: MediaTypeValue<1>};
  Codec: {Unknown: CodecValue<0>, Opus: CodecValue<1>, VP8: CodecValue<2>, VP9: CodecValue<3>, H264: CodecValue<4>, H265: CodecValue<5>, AV1: CodecValue<6>};
  MaxSupportedProtocolVersion(): number;
  SignaturePrivateKey: {};
  TransientKeys: {
    new(): TransientKeys;
  };
  Session: {
    new(_0: EmbindString, _1: EmbindString, _2: any): Session;
  };
  ExternalSender: {
    new(_0: number, _1: bigint): ExternalSender;
  };
  SplitCommitWelcome(_0: any): any;
  Encryptor: {
    new(): Encryptor;
  };
  Decryptor: {
    new(): Decryptor;
  };
  OutboundLane: {Microphone: OutboundLaneValue<0>, ScreenAudio: OutboundLaneValue<1>, CameraVideo: OutboundLaneValue<2>, ScreenVideo: OutboundLaneValue<3>};
  OutboundEncryptor: {
    new(): OutboundEncryptor;
  };
  CipherSuiteSupported(_0: number): boolean;
}

export type MainModule = WasmModule & typeof RuntimeExports & EmbindModule;
export default function MainModuleFactory (options?: unknown): Promise<MainModule>;
