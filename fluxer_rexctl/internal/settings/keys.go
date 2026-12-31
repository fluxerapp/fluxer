// SPDX-License-Identifier: AGPL-3.0-or-later

package settings

import (
	"errors"
	"fmt"
	"io/fs"
	"maps"
	"slices"
	"strconv"
	"strings"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/adminapi"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/secrets"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
)

type Kind int

const (
	Deployment Kind = iota
	Instance
	Raw
)

type Key struct {
	Name     string
	Kind     Kind
	Type     string
	Vars     []string
	Secret   bool
	Stateful bool
	Confirm  string
	Validate func(string) error
	Options  []string
	File     string
	Help     string
	Takes    string
	Hidden   bool
}

const (
	Domain          = "domain"
	EdgeMode        = "edge.mode"
	EdgeBind        = "edge.bind"
	EdgeListen      = "edge.listen_address"
	EdgeHTTPPort    = "edge.http_port"
	EdgeHTTPSPort   = "edge.https_port"
	EdgePublicPort  = "edge.public_port"
	EdgeTrusted     = "edge.trusted_proxies"
	EdgeProxyKind   = "edge.proxy_kind"
	edgeACMECA      = "edge.acme_directory"
	edgeACMERoot    = "edge.acme_ca_root"
	VoiceTCPPort    = "voice.tcp_port"
	VoiceUDPPort    = "voice.udp_port"
	VoicePublicIP   = "voice.public_ip"
	VoiceBundled    = "voice.bundled"
	StorageEndpoint = "storage.endpoint"
	StoragePublic   = "storage.public_endpoint"
	StorageRegion   = "storage.region"
	StoragePath     = "storage.path_style"
	StorageAccess   = "storage.access_key"
	StorageSecret   = "storage.secret_key"
	HTTPProxy       = "network.http_proxy"
	HTTPSProxy      = "network.https_proxy"
	NoProxy         = "network.no_proxy"
	IPv6            = "network.ipv6"
	NetworkAttach   = "network.attach"
	NetworkAddress  = "network.address"
	NetworkDefault  = "network.keep_default"
	NetworkAliases  = "network.aliases"
	ssoPrivate      = "sso.allow_private_addresses"
	SignedMedia     = "media.signed_attachments"
	MediaEndpoint   = "media.endpoint"
	GeoIPDatabase   = "geoip.database"
	ImagesRegistry  = "images.registry"
	MemoryProfile   = "memory.profile"
	DiskProfile     = "disk.profile"
	EngineHost      = "engine.host"
	ImagesPrefix    = "images."
	RustProcess     = "rust.process"
	StorageBackend  = "storage.backend"
	DataFolder      = "data.folder"
	TempMemory      = "temp.memory"
	ImageRepository = "image.repository"
	KVMode          = "kv.mode"
	LiveKitEnabled  = "FLUXER_LIVEKIT_ENABLED"
	UnfurlEnabled   = "FLUXER_UNFURL_ENABLED"
	backupsSchedule = "backups.schedule"
	BackupsBefore   = "backups.before_upgrade"
)

const (
	RustSingle        = "single"
	RustPerService    = "per-service"
	StorageS3         = "s3"
	StorageFilesystem = "filesystem"
	KVStandalone      = "standalone"
	KVCluster         = "cluster"
	KVPostgres        = "postgres"
)

const (
	rustServerOverlayFile       = "rust-server.compose.yml"
	filesystemObjectOverlayFile = "filesystem-object-store.compose.yml"
	kvPostgresOverlayFile       = "kv-postgres.compose.yml"
)

const (
	EdgeBundled = "bundled"
	EdgeProxy   = "proxy"
	EdgeTunnel  = "tunnel"
)

const (
	ProxyLocal    = "local"
	ProxyRemote   = "remote"
	ProxyTunnel   = "tunnel"
	ProxyOverlay  = "overlay"
	ProxyInstance = "instance"
)

const (
	scheduleOff    = "off"
	scheduleDaily  = "daily"
	scheduleWeekly = "weekly"
)

const (
	BackupFull           = "full"
	BackupWithoutUploads = "without-uploads"
	BackupOff            = "off"
)

func ImageRef(chosen, refs map[string]string, svc string) string {
	for _, v := range []string{chosen[ImagesPrefix+svc], chosen[ImageVars[svc]], refs[svc]} {
		if v != "" {
			return v
		}
	}
	return ""
}

var ImageVars = map[string]string{
	"postgres":    "FLUXER_POSTGRES_IMAGE",
	"valkey":      "FLUXER_VALKEY_IMAGE",
	"nats":        "FLUXER_NATS_IMAGE",
	"meilisearch": "FLUXER_MEILISEARCH_IMAGE",
	"seaweedfs":   "FLUXER_SEAWEEDFS_IMAGE",
	"livekit":     "FLUXER_LIVEKIT_IMAGE",
	"edge":        "FLUXER_CADDY_IMAGE",
}

const EdgeListenVar = "FLUXER_EDGE_LISTEN_ADDRESS"

const (
	acmeCAVar       = "FLUXER_EDGE_ACME_CA"
	acmeRootVar     = "FLUXER_EDGE_ACME_CA_ROOT"
	ACMERootFile    = "acme-ca-root.pem"
	GeoIPVar        = "FLUXER_GEOIP_DB_PATH"
	CertsMountPoint = "/certs/"
	GeoIPMountPoint = "/geoip/"
)

const (
	MediaEndpointVar    = "FLUXER_MEDIA_ENDPOINT"
	adminEndpointVar    = "FLUXER_ADMIN_ENDPOINT"
	SignatureModeVar    = "FLUXER_MEDIA_PROXY_ATTACHMENT_SIGNATURE_MODE"
	SignatureSecretsVar = "FLUXER_MEDIA_PROXY_ATTACHMENT_URL_SECRETS_BASE64"
)

func SignsAttachments(mode string) bool {
	m := strings.ToLower(strings.TrimSpace(mode))
	return m == "report" || m == "enforce"
}

const storageConfirm = "Files people already uploaded stay where they are. rexctl doesn't move them."

const migrateConfirm = "Data already stored stays where it is. Run rexctl migrate to move it over instead."

var named = buildNamed()

func buildNamed() []Key {
	keys := []Key{
		{Name: Domain, Type: "hostname", Vars: []string{"FLUXER_DOMAIN"}, Validate: validHostname, Takes: "a domain name or IP address, like chat.example.com",
			Help:    "The domain or IP address Fluxer runs on",
			Confirm: "Fluxer gets a new certificate for the new domain. Passkeys made for the old domain stop working unless FLUXER_PASSKEY_RP_ID is set to the old domain first, because an empty value follows the domain. To move people over, set FLUXER_LEGACY_WEB_ORIGINS and FLUXER_PASSKEY_MIGRATION_RP_ID and turn on domain_migration.enabled, as https://docs.fluxer.com/operator/configuration/#move-to-a-new-domain shows."},
		{Name: EdgeMode, Type: "choice", Options: []string{EdgeBundled, EdgeProxy, EdgeTunnel}, Validate: oneOf(EdgeBundled, EdgeProxy, EdgeTunnel),
			Help: "Whether Fluxer serves HTTPS itself or runs behind your reverse proxy or a tunnel"},
		{Name: EdgeBind, Type: "address", Vars: []string{"FLUXER_EDGE_BIND"}, Validate: validBind,
			Help: "The address your reverse proxy or tunnel connects to in proxy and tunnel mode"},
		{Name: EdgeProxyKind, Type: "choice", Options: []string{ProxyLocal, ProxyRemote, ProxyTunnel, ProxyOverlay, ProxyInstance}, Validate: oneOf(ProxyLocal, ProxyRemote, ProxyTunnel, ProxyOverlay, ProxyInstance),
			Help: "What is in front of Fluxer behind a proxy"},
		{Name: EdgeListen, Type: "ip", Vars: []string{EdgeListenVar}, Validate: validIP,
			Help: "The IP address on this machine that Fluxer listens on for HTTP and HTTPS, or empty for every address"},
		{Name: EdgeHTTPPort, Type: "port", Vars: []string{"FLUXER_HTTP_PORT"}, Validate: ValidPort,
			Help: "The port Fluxer listens on for HTTP"},
		{Name: EdgeHTTPSPort, Type: "port", Vars: []string{"FLUXER_HTTPS_PORT"}, Validate: ValidPort,
			Help: "The port Fluxer listens on for HTTPS"},
		{Name: EdgePublicPort, Type: "port", Vars: []string{"FLUXER_PUBLIC_PORT"}, Validate: ValidPort,
			Help: "The port people use in Fluxer's address, when it differs from the one Fluxer listens on"},
		{Name: EdgeTrusted, Type: "list", Vars: []string{"FLUXER_EDGE_TRUSTED_PROXIES"}, Validate: validTrustedProxies,
			Takes: "IP addresses or ranges such as 10.0.0.0/8, or private_ranges, separated by spaces or commas",
			Help:  "Proxies whose client address headers Fluxer trusts, by default only this machine, or private ranges in proxy and tunnel mode"},
		{Name: edgeACMECA, Type: "url", Vars: []string{acmeCAVar}, Validate: validURL, Hidden: true,
			Help: "The ACME directory the edge gets its certificate from"},
		{Name: edgeACMERoot, Type: "pem", Vars: []string{acmeRootVar}, Validate: validText, Hidden: true,
			Help: "A PEM file with the CA certificate the edge trusts for the ACME directory"},
		{Name: VoiceTCPPort, Type: "port", Vars: []string{"FLUXER_LIVEKIT_TCP_PORT"}, Validate: ValidPort,
			Help: "The TCP port for voice and video"},
		{Name: VoiceUDPPort, Type: "port", Vars: []string{"FLUXER_LIVEKIT_UDP_PORT"}, Validate: ValidPort,
			Help: "The UDP port for voice and video"},
		{Name: VoicePublicIP, Type: "ip", Vars: []string{"FLUXER_LIVEKIT_NODE_IP", "FLUXER_LIVEKIT_USE_EXTERNAL_IP"}, Validate: validIP,
			Help: "The public IP address voice and video use, when Fluxer can't find it by itself"},
		{Name: VoiceBundled, Type: "bool", Vars: []string{"FLUXER_LIVEKIT_BUNDLED"}, Validate: validBool,
			Confirm: "The bundled LiveKit starts or stops, and calls on it end.",
			Help:    "Whether Fluxer runs its own LiveKit voice server on this machine"},
		{Name: StorageEndpoint, Type: "url", Vars: []string{"FLUXER_S3_ENDPOINT"}, Validate: validURL, Confirm: storageConfirm,
			Help: "The address of the S3-compatible object store"},
		{Name: StoragePublic, Type: "url", Vars: []string{"FLUXER_S3_PUBLIC_ENDPOINT"}, Validate: validURL, Confirm: storageConfirm,
			Help: "The object store's own public address that browsers use for presigned links and direct uploads, when it differs from the one Fluxer uses. Uploads and media are served from media.endpoint"},
		{Name: StorageRegion, Type: "text", Vars: []string{"FLUXER_S3_REGION"}, Validate: validText, Confirm: storageConfirm,
			Help: "The object store region"},
		{Name: StoragePath, Type: "bool", Vars: []string{"FLUXER_S3_FORCE_PATH_STYLE"}, Validate: validBool, Confirm: storageConfirm,
			Help: "Whether the object store needs path-style addresses"},
		{Name: StorageAccess, Type: "text", Vars: []string{"FLUXER_S3_ACCESS_KEY"}, Validate: validText, Confirm: storageConfirm,
			Help: "The object store access key"},
		{Name: StorageSecret, Type: "secret", Vars: []string{"FLUXER_S3_SECRET_KEY"}, Validate: validText, Secret: true, Confirm: storageConfirm,
			Help: "The object store secret key"},
		{Name: HTTPProxy, Type: "url", Vars: []string{"HTTP_PROXY"}, Validate: validURL,
			Help: "The proxy the edge and the Rust services other than the app-proxy use for outgoing HTTP requests"},
		{Name: HTTPSProxy, Type: "url", Vars: []string{"HTTPS_PROXY"}, Validate: validURL,
			Help: "The proxy the edge and the Rust services other than the app-proxy use for outgoing HTTPS requests"},
		{Name: NoProxy, Type: "list", Vars: []string{"NO_PROXY"}, Validate: validText,
			Help: "Hosts the edge and the Rust services other than the app-proxy connect to without the proxy, separated by commas"},
		{Name: IPv6, Type: "bool", Validate: validBool,
			Help: "Whether Fluxer's network uses IPv6"},
		{Name: NetworkAttach, Type: "network", Validate: validNetwork, Takes: "the name of a Docker or Podman network that already exists, like br0, or empty for the engine's default network",
			Confirm: "rexctl creates Fluxer's container again on that network. Without network.keep_default, rexctl publishes no ports on this machine, and your proxy, voice and people connect to the container's own address on that network.",
			Help:    "An existing Docker or Podman network for Fluxer's container, like a macvlan or ipvlan network, or empty for the engine's default network. Without network.keep_default, rexctl publishes no ports on this machine, and the HTTP, HTTPS and voice ports and the port in edge.bind are on the container's own address"},
		{Name: NetworkAddress, Type: "ip", Validate: validIP, Takes: "an IP address in the subnet of network.attach, like 192.168.1.50, or empty to let the engine pick one",
			Help: "A fixed IP address for Fluxer's container on network.attach, or empty to let the engine pick one"},
		{Name: NetworkDefault, Type: "bool", Validate: validBool,
			Help: "Whether Fluxer's container also stays on the engine's default network with network.attach, which keeps its ports published on this machine"},
		{Name: NetworkAliases, Type: "list", Validate: validAliases, Takes: "host names separated by commas, like edge, or empty for none",
			Help: "Host names that containers on network.attach can also use for Fluxer's container, separated by commas, like edge for a proxy that sends requests to edge:8080"},
		{Name: ssoPrivate, Type: "bool", Vars: []string{"FLUXER_SSO_ALLOW_PRIVATE_ADDRESSES"}, Validate: validBool,
			Help: "Whether single sign-on can use a provider on a private or local network address"},
		{Name: SignedMedia, Type: "choice", Vars: []string{SignatureModeVar}, Options: []string{"off", "report", "enforce"}, Validate: oneOf("off", "report", "enforce"),
			Confirm: "With enforce, attachment links without a valid signature stop working. That includes links copied out of Fluxer more than a day ago, links a bot saved and data packages made before signing was on. Fluxer's apps get new links by themselves.",
			Help:    "Whether attachment downloads need a signed link"},
		{Name: MediaEndpoint, Type: "url", Vars: []string{MediaEndpointVar}, Validate: validMediaEndpoint,
			Takes:   "an https address with only a hostname, like https://media.example.com, or empty for your domain followed by /media",
			Confirm: "Links to your domain followed by /media keep working either way. A new hostname needs a DNS record that points at this machine first, so Fluxer can get a certificate for it.",
			Help:    "A separate hostname Fluxer serves uploads and media from, or empty to serve them from your domain followed by /media"},
		{Name: GeoIPDatabase, Type: "file", Vars: []string{GeoIPVar}, Validate: validText, Takes: "the path to a MaxMind .mmdb file on this machine",
			Help: "The MaxMind GeoLite2 or GeoIP2 database the api and worker use to look up where an IP address is"},
		{Name: ImagesRegistry, Type: "registry", Validate: validRegistry,
			Help: "A registry mirror for the database, cache, queue, search, storage, voice and edge images"},
		{Name: MemoryProfile, Type: "choice", Options: []string{"small", "medium", "large"}, Validate: oneOf("small", "medium", "large"),
			Help: "A fixed amount of memory for Fluxer's services, or empty to size them to this machine on every start"},
		{Name: DiskProfile, Type: "choice", Options: []string{stack.DiskProfileSmall}, Validate: oneOf(stack.DiskProfileSmall),
			Help: "small to keep logs, the database write-ahead log and the upload spool smaller on a small disk, or empty for the usual sizes"},
		{Name: EngineHost, Type: "endpoint", Validate: validEndpoint,
			Help: "The Docker or Podman engine that runs Fluxer"},
		{Name: RustProcess, Type: "choice", Vars: []string{"FLUXER_RUST_PROCESS"}, Options: []string{RustPerService, RustSingle}, Validate: oneOf(RustPerService, RustSingle), File: rustServerOverlayFile,
			Help: "single to run the Rust services in one container, or per-service for one container each"},
		{Name: StorageBackend, Type: "choice", Vars: []string{"FLUXER_STORAGE_BACKEND"}, Options: []string{StorageS3, StorageFilesystem}, Validate: oneOf(StorageS3, StorageFilesystem), File: filesystemObjectOverlayFile,
			Confirm: migrateConfirm,
			Help:    "filesystem to keep uploaded files as plain files in a volume, or s3 for SeaweedFS or the object store set in storage.endpoint"},
		{Name: DataFolder, Type: "folder", Validate: validFolder, Takes: "a full path to an empty folder on this machine, like /mnt/disk/fluxer, or empty for the container engine's volume",
			Confirm: "rexctl stops Fluxer, copies its data to the new place, checks the copy and starts Fluxer there. The old copy stays until you delete it.",
			Help:    "The folder on this machine that holds Fluxer's data in its container, or empty to keep it in a volume of the container engine"},
		{Name: TempMemory, Type: "size", Validate: validSize, Takes: "a size like 512m or 2g, or empty to keep temporary files in the data folder",
			Confirm: "rexctl creates Fluxer's container again with its temporary files in memory, up to this size. Uploads and tasks that need more temporary space than that fail.",
			Help:    "How much memory Fluxer's temporary files can use in its container, like 2g, or empty to keep them in the data folder"},
		{Name: ImageRepository, Type: "repository", Validate: validRepository, Takes: "an image repository without a tag, like localhost/fluxer or registry.example.com/me/fluxer, or empty for ghcr.io/fluxerapp/fluxer",
			Confirm: "rexctl creates Fluxer's container again from that image, with the same data. When Fluxer doesn't start from it, rexctl goes back to the image it ran before.",
			Help:    "The repository of the Fluxer image this instance runs, such as localhost/fluxer, without a tag. rexctl adds the release version as the tag. Empty for ghcr.io/fluxerapp/fluxer"},
		{Name: KVMode, Type: "choice", Vars: []string{"FLUXER_KV_MODE"}, Options: []string{KVStandalone, KVCluster, KVPostgres}, Validate: oneOf(KVStandalone, KVCluster, KVPostgres), File: kvPostgresOverlayFile,
			Confirm: migrateConfirm,
			Help:    "postgres to keep cache, rate limit and queue data in the database, standalone for one Valkey server, or cluster for a Redis-compatible cluster at FLUXER_KV_URL"},
		{Name: backupsSchedule, Type: "choice", Options: []string{scheduleOff, scheduleDaily, scheduleWeekly}, Validate: oneOf(scheduleOff, scheduleDaily, scheduleWeekly),
			Help: "How often rexctl backs up your instance by itself"},
		{Name: BackupsBefore, Type: "choice", Options: []string{BackupFull, BackupWithoutUploads, BackupOff}, Validate: oneOf(BackupFull, BackupWithoutUploads, BackupOff),
			Help: "What rexctl backs up before an upgrade"},
	}
	for _, svc := range slices.Sorted(maps.Keys(ImageVars)) {
		help := "The image the " + svc + " container runs"
		if svc == "seaweedfs" {
			help = "The image the seaweedfs and seaweedfs-init containers run"
		}
		keys = append(keys, Key{Name: ImagesPrefix + svc, Type: "image", Vars: []string{ImageVars[svc]}, Validate: validImage, Help: help})
	}
	for i := range keys {
		keys[i].Kind = Deployment
	}
	return keys
}

func Named() []Key {
	out := make([]Key, len(named))
	for i, k := range named {
		k.Vars = slices.Clone(k.Vars)
		k.Options = slices.Clone(k.Options)
		out[i] = k
	}
	return out
}

func namedKey(name string) (Key, bool) {
	for _, k := range named {
		if k.Name == name {
			return k, true
		}
	}
	return Key{}, false
}

func NamedByVar(v string) (Key, bool) { return namedByVar(v) }

func namedByVar(v string) (Key, bool) {
	for _, k := range named {
		if slices.Contains(k.Vars, v) {
			return k, true
		}
	}
	return Key{}, false
}

var (
	errUnknownKey   = errors.New("settings: unknown setting")
	errNeedsUpgrade = errors.New("settings: the release doesn't read this setting")
	errOtherName    = errors.New("settings: set under another name")
)

type Error struct {
	Key     string
	Use     string
	Problem string
	Fix     string
	Err     error
}

func (e *Error) Error() string { return e.Problem }

func (e *Error) Unwrap() error { return e.Err }

func Lookup(set *stack.Set, custom []string, name string, adminSchema []adminapi.ConfigKey) (Key, error) {
	if k, ok := namedKey(name); ok {
		if !releaseReads(set, custom, k) {
			return Key{}, &Error{Key: name, Err: errNeedsUpgrade,
				Problem: "This setting needs a newer Fluxer.", Fix: "Run rexctl upgrade first."}
		}
		return k, nil
	}
	for _, a := range adminSchema {
		if a.Key == name {
			return Key{Name: a.Key, Kind: Instance, Type: a.Type, Secret: a.SecretSet != "", Options: slices.Clone(a.Options), Help: a.Help}, nil
		}
	}
	if !isRawName(name) {
		return Key{}, unknown(name)
	}
	if k, ok := namedByVar(name); ok {
		if k.Vars[0] != name {
			return Key{}, otherName(name, k.Name)
		}
		return Lookup(set, custom, k.Name, adminSchema)
	}
	if admin, ok := Twins[name]; ok {
		if slices.Contains(legacyTwins, name) || !slices.ContainsFunc(adminSchema, func(a adminapi.ConfigKey) bool { return a.Key == admin }) {
			return Key{}, otherName(name, admin)
		}
		return Lookup(set, custom, admin, adminSchema)
	}
	base := name
	if _, key, ok := overrideName(set, name); ok {
		base = key
	} else if !slices.Contains(set.Vars, name) && !slices.Contains(custom, name) {
		if strings.HasPrefix(name, OverridePrefix) {
			return Key{}, unknownOverride(set, name)
		}
		return Key{}, unknown(name)
	}
	validate := validText
	switch base {
	case TurnServersVar:
		validate = validTurnServers
	case SignatureSecretsVar:
		validate = validSignatureSecrets
	}
	secret := SecretName(name) || SecretName(base)
	if s, ok := set.Setting(base); ok {
		secret = s.Secret || secret
	}
	return Key{Name: name, Kind: Raw, Type: "text", Vars: []string{name}, Secret: secret,
		Stateful: generatedStateful(name), Validate: validate}, nil
}

var legacyTwins = []string{"FLUXER_EMAIL_ENABLED", "FLUXER_EMAIL_PROVIDER", "FLUXER_EMAIL_SMTP_SECURE"}

func unknown(name string) error {
	return &Error{Key: name, Err: errUnknownKey,
		Problem: fmt.Sprintf("rexctl doesn't know a setting called %s.", name),
		Fix:     "Run rexctl config list --all to see every setting."}
}

func otherName(name, use string) error {
	return &Error{Key: name, Use: use, Err: errOtherName,
		Problem: fmt.Sprintf("%s is set through %s.", name, use),
		Fix:     fmt.Sprintf("Use rexctl config set %s instead.", use)}
}

func ReleaseReads(set *stack.Set, name string) bool {
	k, ok := namedKey(name)
	return ok && releaseReads(set, nil, k)
}

func releaseReads(set *stack.Set, custom []string, k Key) bool {
	if k.File != "" && set.Catalog == nil {
		if set.Files == nil {
			return false
		}
		if _, err := fs.Stat(set.Files, k.File); err != nil {
			return false
		}
	}
	if k.Name == MemoryProfile {
		return len(set.Profiles) > 0
	}
	if k.Name == DiskProfile {
		return slices.Contains(set.Vars, stack.SpoolTotalVar)
	}
	if k.Name == TempMemory {
		return slices.Contains(set.Vars, tempMountSince)
	}
	for _, v := range k.Vars {
		if !slices.Contains(set.Vars, v) && !slices.Contains(custom, v) {
			return false
		}
	}
	return true
}

func isRawName(name string) bool {
	if name == "" || strings.ToUpper(name) != name {
		return false
	}
	for i, r := range name {
		switch {
		case r >= 'A' && r <= 'Z', r == '_':
		case r >= '0' && r <= '9' && i > 0:
		default:
			return false
		}
	}
	return true
}

func generatedStateful(name string) bool {
	for _, s := range secrets.Required {
		if s.Key == name {
			return s.Stateful
		}
	}
	return false
}

func checkCombination(chosen map[string]string) error {
	if strings.TrimSpace(chosen[StorageBackend]) == StorageFilesystem && strings.TrimSpace(chosen[StorageEndpoint]) != "" {
		return &Error{Key: StorageBackend,
			Problem: "storage.backend filesystem keeps files on this machine, and storage.endpoint points at another object store.",
			Fix:     "Run rexctl config unset storage.endpoint, or rexctl config set storage.backend s3."}
	}
	if media := strings.TrimSpace(chosen[MediaEndpoint]); media != "" {
		if err := CheckMediaEndpoint(media, chosen[Domain], chosen[adminEndpointVar]); err != nil {
			return &Error{Key: MediaEndpoint,
				Problem: fmt.Sprintf("media.endpoint can't be %s. %s", media, err.Error()),
				Fix:     "Run rexctl config set media.endpoint with a hostname of its own, or rexctl config unset media.endpoint to serve media from your domain followed by /media."}
		}
	}
	return nil
}

const tempMountSince = "FLUXER_UNFURL_ALLOWED_HOSTS"

var dockerOnlyVars = []string{"FLUXER_IMAGE_TAG", "FLUXER_REGISTRY", "FLUXER_REGISTRY_OWNER", "FLUXER_POSTGRES_SHM_SIZE", "FLUXER_WORKER_REPLICAS"}

var dockerOnlySuffixes = []string{"_MEMORY_LIMIT", "_MEMORY_RESERVATION", "_HEALTHCHECK_INTERVAL", "_HEALTHCHECK_RETRIES", "_HEALTHCHECK_START_PERIOD"}

var ContainerNetworkKeys = []string{NetworkAttach, NetworkAddress, NetworkDefault, NetworkAliases}

func Aliases(s map[string]string) []string {
	var out []string
	for a := range strings.SplitSeq(s[NetworkAliases], ",") {
		if a = strings.TrimSpace(a); a != "" && !slices.Contains(out, a) {
			out = append(out, a)
		}
	}
	return out
}

func OwnNetwork(s map[string]string) bool {
	return strings.TrimSpace(s[NetworkAttach]) != "" && !KeepDefault(s)
}

func KeepDefault(s map[string]string) bool {
	on, _ := strconv.ParseBool(strings.TrimSpace(s[NetworkDefault]))
	return on
}

func DockerOnly(name string) bool {
	switch {
	case name == ImagesRegistry, name == IPv6, name == EngineHost, strings.HasPrefix(name, ImagesPrefix):
		return true
	case slices.Contains(dockerOnlyVars, name), slices.Contains(slices.Collect(maps.Values(ImageVars)), name):
		return true
	}
	return slices.ContainsFunc(dockerOnlySuffixes, func(s string) bool { return strings.HasSuffix(name, s) })
}

func ForNative(set *stack.Set, chosen map[string]string) (kept map[string]string, left, refused []string) {
	kept = map[string]string{}
	for _, name := range slices.Sorted(maps.Keys(chosen)) {
		value := chosen[name]
		k, named := namedKey(name)
		switch {
		case DockerOnly(name):
			if strings.TrimSpace(value) != "" {
				left = append(left, name)
			}
		case named && releaseReads(set, nil, k), !named && isRawName(name) && slices.Contains(set.Vars, name):
			kept[name] = value
		default:
			refused = append(refused, name)
		}
	}
	return kept, left, refused
}
