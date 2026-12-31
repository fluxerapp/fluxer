{{- define "fluxer.name" -}}
{{- default .Chart.Name .Values.nameOverride | trunc 63 | trimSuffix "-" }}
{{- end }}

{{- define "fluxer.fullname" -}}
{{- if .Values.fullnameOverride }}
{{- .Values.fullnameOverride | trunc 52 | trimSuffix "-" }}
{{- else }}
{{- $name := default .Chart.Name .Values.nameOverride }}
{{- if contains $name .Release.Name }}
{{- .Release.Name | trunc 52 | trimSuffix "-" }}
{{- else }}
{{- printf "%s-%s" .Release.Name $name | trunc 52 | trimSuffix "-" }}
{{- end }}
{{- end }}
{{- end }}

{{- define "fluxer.selectorLabels" -}}
app.kubernetes.io/name: {{ include "fluxer.name" . }}
app.kubernetes.io/instance: {{ .Release.Name }}
{{- end }}

{{- define "fluxer.labels" -}}
helm.sh/chart: {{ printf "%s-%s" .Chart.Name .Chart.Version | replace "+" "_" | trunc 63 | trimSuffix "-" }}
{{ include "fluxer.selectorLabels" . }}
app.kubernetes.io/version: {{ include "fluxer.tag" . | trunc 63 | trimSuffix "-" | quote }}
app.kubernetes.io/managed-by: {{ .Release.Service }}
{{- end }}

{{- define "fluxer.tag" -}}
{{- .Values.image.tag | default .Chart.AppVersion }}
{{- end }}

{{- define "fluxer.distributed" -}}
{{- eq .Values.architecture "distributed" -}}
{{- end }}

{{- define "fluxer.svcName" -}}
{{- printf "%s-%s" (include "fluxer.fullname" .root) .svc | trunc 63 | trimSuffix "-" -}}
{{- end }}

{{- define "fluxer.image" -}}
{{- if .Values.image.digest }}
{{- printf "%s@%s" .Values.image.repository .Values.image.digest }}
{{- else }}
{{- printf "%s:%s" .Values.image.repository (include "fluxer.tag" .) }}
{{- end }}
{{- end }}

{{- define "fluxer.upgradeCommand" -}}
{{- printf "helm upgrade %s oci://ghcr.io/fluxerapp/charts/fluxer -n %s --version {version} --reset-then-reuse-values" .Release.Name .Release.Namespace }}
{{- if .Values.image.tag }} --set image.tag={version}{{ end }}
{{- if .Values.image.digest }} --set image.digest={{ end }}
{{- end }}

{{- define "fluxer.voicePorts" -}}
{{- $v := .Values.voice }}
{{- $tcp := 7881 }}
{{- $udp := 7882 }}
{{- if eq $v.expose "nodePort" }}
{{- $tcp = int $v.nodePorts.tcp }}
{{- $udp = int $v.nodePorts.udp }}
{{- end }}
{{- dict "tcp" (int $v.advertisedPorts.tcp | default $tcp) "udp" (int $v.advertisedPorts.udp | default $udp) | toJson }}
{{- end }}

{{- define "fluxer.config" -}}
{{- $v := .Values }}
{{- $owned := dict
  "FLUXER_DOMAIN" "domain"
  "FLUXER_EDGE_MODE" "edge.mode"
  "FLUXER_EDGE_BIND" "edge.mode"
  "FLUXER_EDGE_PROTOCOLS" "edge.loadBalancer.http3"
  "FLUXER_EDGE_TRUSTED_PROXIES" "edge.trustedProxies"
  "FLUXER_HTTP_PORT" "edge.mode"
  "FLUXER_HTTPS_PORT" "edge.mode"
  "FLUXER_LIVEKIT_ENABLED" "voice.mode"
  "FLUXER_LIVEKIT_BUNDLED" "voice.mode"
  "FLUXER_LIVEKIT_NODE_IP" "voice.publicIP"
  "FLUXER_LIVEKIT_TCP_PORT" "voice.advertisedPorts"
  "FLUXER_LIVEKIT_UDP_PORT" "voice.advertisedPorts"
  "FLUXER_BACKUP_SCHEDULE" "backup.schedule"
  "FLUXER_BACKUP_KEEP" "backup.keep"
  "FLUXER_BACKUP_HOUR" "backup.hour"
  "FLUXER_POSTGRES_URL" "postgres.externalSecret"
  "FLUXER_DATA_DIR" "persistence"
  "FLUXER_CONTAINER" "image"
  "FLUXER_INSTALL_METHOD" "config.FLUXER_UPGRADE_COMMAND" }}
{{- if eq $v.architecture "distributed" }}
{{- $_ := set $owned "FLUXER_DISTRIBUTED" "architecture" }}
{{- $_ := set $owned "FLUXER_RUST_PROCESS" "architecture" }}
{{- $_ := set $owned "FLUXER_MEILISEARCH_BUNDLED" "config.FLUXER_SEARCH_URL" }}
{{- end }}
{{- range $k, $_ := $v.config }}
{{- with get $owned $k }}
{{- fail (printf "config.%s is set by the chart. Use %s instead." $k .) }}
{{- end }}
{{- if and (regexMatch "(PASSWORD|SECRET|TOKEN|COOKIE|_KEYS?|_BASE64|_KEY_BASE|TRUSTED_CALLERS)$" $k) (not (hasSuffix "PUBLIC_KEY" $k)) }}
{{- fail (printf "config.%s looks like a password or key, and config is stored in plain text. Put it in the Secret set in existingSecret." $k) }}
{{- end }}
{{- end }}
{{- $c := dict "FLUXER_DOMAIN" $v.domain "FLUXER_LIVEKIT_ENABLED" (toString (ne $v.voice.mode "off")) }}
{{- $_ := set $c "FLUXER_INSTALL_METHOD" "helm" }}
{{- $_ := set $c "FLUXER_UPGRADE_COMMAND" (include "fluxer.upgradeCommand" .) }}
{{- if eq $v.voice.mode "external" }}
{{- $_ := set $c "FLUXER_LIVEKIT_BUNDLED" "false" }}
{{- end }}
{{- if eq (include "fluxer.edgeMode" .) "proxy" }}
{{- $_ := set $c "FLUXER_EDGE_MODE" "proxy" }}
{{- $_ := set $c "FLUXER_EDGE_TRUSTED_PROXIES" $v.edge.trustedProxies }}
{{- else if not $v.edge.loadBalancer.http3 }}
{{- $_ := set $c "FLUXER_EDGE_PROTOCOLS" "h1 h2" }}
{{- end }}
{{- if eq $v.voice.mode "bundled" }}
{{- $nodeIP := $v.voice.publicIP | default (and (eq $v.voice.expose "loadBalancer") $v.voice.service.loadBalancerIP) }}
{{- with $nodeIP }}
{{- $_ := set $c "FLUXER_LIVEKIT_NODE_IP" . }}
{{- end }}
{{- $onNode := and (eq (include "fluxer.edgeMode" .) "bundled") (eq $v.edge.expose "hostPort") (eq $v.voice.expose "hostPort") }}
{{- if and (not $nodeIP) (include "fluxer.ipDomain" .) (not $onNode) }}
{{- $_ := set $c "FLUXER_LIVEKIT_USE_EXTERNAL_IP" "true" }}
{{- end }}
{{- $voice := include "fluxer.voicePorts" . | fromJson }}
{{- if ne (int $voice.tcp) 7881 }}
{{- $_ := set $c "FLUXER_LIVEKIT_TCP_PORT" (toString $voice.tcp) }}
{{- end }}
{{- if ne (int $voice.udp) 7882 }}
{{- $_ := set $c "FLUXER_LIVEKIT_UDP_PORT" (toString $voice.udp) }}
{{- end }}
{{- end }}
{{- with $v.backup.schedule }}
{{- $_ := set $c "FLUXER_BACKUP_SCHEDULE" . }}
{{- $_ := set $c "FLUXER_BACKUP_KEEP" (toString $v.backup.keep) }}
{{- $_ := set $c "FLUXER_BACKUP_HOUR" (toString $v.backup.hour) }}
{{- end }}
{{- range $k, $val := $v.config }}
{{- if and (kindIs "float64" $val) (eq (floor $val) $val) }}
{{- $_ := set $c $k ($val | int64 | toString) }}
{{- else }}
{{- $_ := set $c $k (toString $val) }}
{{- end }}
{{- end }}
{{- if eq $v.architecture "distributed" }}
{{- $_ := set $c "FLUXER_DISTRIBUTED" "true" }}
{{- $_ := set $c "FLUXER_RUST_PROCESS" "per-service" }}
{{- $_ := set $c "FLUXER_INTERNAL_API_ENDPOINT" (printf "http://%s:18080" (include "fluxer.svcName" (dict "root" . "svc" "api"))) }}
{{- $_ := set $c "FLUXER_INTERNAL_MEDIA_PROXY_ENDPOINT" (printf "http://%s:18082" (include "fluxer.svcName" (dict "root" . "svc" "media-proxy"))) }}
{{- $_ := set $c "FLUXER_MEILISEARCH_BUNDLED" "false" }}
{{- end }}
{{- toYaml $c }}
{{- end }}

{{- define "fluxer.edgeMode" -}}
{{- if .Values.edge.mode }}{{ .Values.edge.mode }}{{ else if and (include "fluxer.ipDomain" .) (or .Values.ingress.enabled .Values.httpRoute.enabled) }}bundled{{ else }}proxy{{ end }}
{{- end }}

{{- define "fluxer.bareIP" -}}
{{- if include "fluxer.ipDomain" . }}{{ trimSuffix "]" (trimPrefix "[" .Values.domain) }}{{ end }}
{{- end }}

{{- define "fluxer.ipDomain" -}}
{{- if or (regexMatch "^[0-9]+(\\.[0-9]+){3}$" .Values.domain) (contains ":" .Values.domain) }}true{{ end }}
{{- end }}

{{- define "fluxer.validIP" -}}
{{- $octet := "(25[0-5]|2[0-4][0-9]|1[0-9][0-9]|[1-9]?[0-9])" }}
{{- $v4 := printf "^%s(\\.%s){3}$" $octet $octet }}
{{- $d := trimSuffix "]" (trimPrefix "[" .Values.domain) | lower }}
{{- if not (contains ":" $d) }}
{{- if regexMatch $v4 $d }}true{{ end }}
{{- else }}
{{- $halves := splitList "::" $d }}
{{- $count := 0 }}
{{- $ok := le (len $halves) 2 }}
{{- range $i, $half := $halves }}
{{- if $half }}
{{- $groups := splitList ":" $half }}
{{- range $j, $g := $groups }}
{{- if and (eq $i (sub (len $halves) 1)) (eq $j (sub (len $groups) 1)) (regexMatch $v4 $g) }}
{{- $count = add $count 2 }}
{{- else if regexMatch "^[0-9a-f]{1,4}$" $g }}
{{- $count = add $count 1 }}
{{- else }}
{{- $ok = false }}
{{- end }}
{{- end }}
{{- end }}
{{- end }}
{{- if and $ok (or (and (eq (len $halves) 2) (le $count 7)) (eq $count 8)) }}true{{ end }}
{{- end }}
{{- end }}

{{- define "fluxer.host" -}}
{{- $d := .Values.domain | lower }}
{{- if and (contains ":" $d) (not (hasPrefix "[" $d)) }}[{{ $d }}]{{ else }}{{ $d }}{{ end }}
{{- end }}

{{- define "fluxer.validate" -}}
{{- if not .Values.domain }}
{{- fail "Set domain to the address people open, without https://." }}
{{- end }}
{{- if regexMatch "(^|\\.)example\\.(com|net|org)$" .Values.domain }}
{{- fail (printf "domain is %s, an example name. Set it to your own domain." .Values.domain) }}
{{- end }}
{{- if and (include "fluxer.ipDomain" .) (not (include "fluxer.validIP" .)) }}
{{- fail (printf "domain is %s, which is not a valid IPv4 or IPv6 address. Write an IPv4 address as four numbers from 0 to 255, such as 192.0.2.10, and an IPv6 address in hex groups with at most one ::, such as 2001:db8::10." .Values.domain) }}
{{- end }}
{{- $bare := include "fluxer.bareIP" . | lower }}
{{- if or (has $bare (list "0.0.0.0" "::" "255.255.255.255")) (regexMatch "^(22[4-9]|23[0-9])\\." $bare) (hasPrefix "ff" $bare) }}
{{- fail (printf "domain is %s, which no device can open. Use the address of this machine or its load balancer." .Values.domain) }}
{{- end }}
{{- if and (include "fluxer.ipDomain" .) (eq (include "fluxer.edgeMode" .) "proxy") (or .Values.ingress.enabled .Values.httpRoute.enabled) }}
{{- fail (printf "domain is the IP address %s, and an Ingress or HTTPRoute only routes domain names. Set edge.mode to bundled, or turn off ingress.enabled and httpRoute.enabled and send traffic to port 8080 of the Service yourself." .Values.domain) }}
{{- end }}
{{- if and (eq .Values.edge.expose "hostPort") (eq (include "fluxer.edgeMode" .) "proxy") }}
{{- fail "edge.expose is hostPort, which only opens ports 80 and 443 in bundled mode. Set edge.mode to bundled, or leave edge.expose at loadBalancer." }}
{{- end }}
{{- if eq .Values.voice.mode "bundled" }}
{{- $voice := include "fluxer.voicePorts" . | fromJson }}
{{- $taken := list 8080 }}
{{- if eq (include "fluxer.edgeMode" .) "bundled" }}
{{- $taken = list 80 443 }}
{{- end }}
{{- if has (int $voice.tcp) (concat $taken (list 14222 15432 16379 17700 17880 18080 18081 18082 18083 18084 18085 18090 18091 18092 18093 18094 19333 19334 19335)) }}
{{- fail (printf "voice.advertisedPorts.tcp is %d, which Fluxer already uses in the pod. Pick another TCP port." (int $voice.tcp)) }}
{{- end }}
{{- if and (eq (int $voice.udp) 443) (eq (include "fluxer.edgeMode" .) "bundled") .Values.edge.loadBalancer.http3 }}
{{- fail "voice.advertisedPorts.udp is 443, which HTTP/3 already uses in the pod. Pick another UDP port." }}
{{- end }}
{{- end }}
{{- $old := lookup "apps/v1" "Deployment" .Release.Namespace "edge" }}
{{- if and $old (eq (dig "metadata" "labels" "app.kubernetes.io/instance" "" $old) .Release.Name) (eq (dig "metadata" "labels" "app.kubernetes.io/part-of" "" $old) "fluxer") }}
{{- fail "This release runs the 0.x chart, and upgrading it would start an empty instance. Install this chart under a new release name and move the data with fluxerd import. See https://docs.fluxer.com/operator/moving/#moving-from-the-0x-chart" }}
{{- end }}
{{- $legacy := list }}
{{- range $k := list "admin" "adminBasePath" "api" "appProxy" "clusterChecks" "clusterDomain" "email" "env" "gateway" "initImage" "livekit" "mediaProxy" "meilisearch" "nats" "port" "publicOrigin" "push" "s3" "scheme" "seaweedfs" "secrets" "staticProxy" "svc" "valkey" "worker" }}
{{- if hasKey $.Values $k }}
{{- $legacy = append $legacy $k }}
{{- end }}
{{- end }}
{{- if $legacy }}
{{- fail (printf "%s are values of the 0.x chart, so this release or values file is from the 0.x chart. Install this chart under a new release name and move the data with fluxerd import. See https://docs.fluxer.com/operator/moving/#moving-from-the-0x-chart" (join ", " $legacy)) }}
{{- end }}
{{- if eq .Values.architecture "distributed" }}
{{- include "fluxer.validateDistributed" . }}
{{- end }}
{{- end }}

{{- define "fluxer.validateDistributed" -}}
{{- $v := .Values }}
{{- if not $v.existingSecret }}
{{- fail "architecture is distributed, and distributed pods mint no secrets, so set existingSecret to a Secret that holds every key listed under Settings and secrets in the README" }}
{{- end }}
{{- if and (not $v.postgres.externalSecret) (not (hasKey $v.config "FLUXER_POSTGRES_URL")) }}
{{- fail "architecture is distributed, so PostgreSQL must be external: set postgres.externalSecret or config.FLUXER_POSTGRES_URL" }}
{{- end }}
{{- if and (not (hasKey $v.config "FLUXER_KV_URL")) (ne (get $v.config "FLUXER_KV_MODE" | default "standalone" | toString) "postgres") }}
{{- fail "architecture is distributed, so set config.FLUXER_KV_URL to your Valkey or Redis, or config.FLUXER_KV_MODE to postgres" }}
{{- end }}
{{- if not (hasKey $v.config "FLUXER_NATS_URL") }}
{{- fail "architecture is distributed, so set config.FLUXER_NATS_URL to your NATS server with JetStream enabled" }}
{{- end }}
{{- if not (hasKey $v.config "FLUXER_S3_ENDPOINT") }}
{{- fail "architecture is distributed, so set config.FLUXER_S3_ENDPOINT to your S3 storage" }}
{{- end }}
{{- if and (not (hasKey $v.config "FLUXER_SEARCH_URL")) (ne (get $v.config "FLUXER_SEARCH_ENGINE" | default "meilisearch" | toString) "none") }}
{{- fail "architecture is distributed, so set config.FLUXER_SEARCH_URL to your search server, or config.FLUXER_SEARCH_ENGINE to none" }}
{{- end }}
{{- if eq $v.voice.mode "bundled" }}
{{- fail "architecture is distributed runs no LiveKit in a pod, so set voice.mode to external or off" }}
{{- end }}
{{- if and (eq $v.voice.mode "external") (not (hasKey $v.config "FLUXER_LIVEKIT_INTERNAL_URL")) }}
{{- fail "voice.mode is external, so set config.FLUXER_LIVEKIT_INTERNAL_URL to the http address of your LiveKit server" }}
{{- end }}
{{- if $v.backup.schedule }}
{{- fail "architecture is distributed keeps no data of its own, so backup.schedule does not apply. Back up the external PostgreSQL and S3 storage yourself" }}
{{- end }}
{{- if $v.maintenance }}
{{- fail "maintenance starts one pod without Fluxer, which distributed mode does not have. Restore into the external services instead" }}
{{- end }}
{{- if $v.persistence.existingClaim }}
{{- fail "architecture is distributed keeps no data claim, so persistence.existingClaim does not apply" }}
{{- end }}
{{- if $v.backup.persistence.enabled }}
{{- fail "architecture is distributed keeps no backup volume, so backup.persistence does not apply" }}
{{- end }}
{{- $storage := get $v.config "FLUXER_STORAGE_BACKEND" | default "s3" | toString }}
{{- if ne $storage "s3" }}
{{- fail (printf "architecture is distributed stores uploads in S3, so config.FLUXER_STORAGE_BACKEND must be s3, not %s" $storage) }}
{{- end }}
{{- range $k := list "FLUXER_INTERNAL_API_ENDPOINT" "FLUXER_INTERNAL_MEDIA_PROXY_ENDPOINT" }}
{{- if hasKey $v.config $k }}
{{- fail (printf "config.%s is derived from the release name in distributed mode, so the chart sets it" $k) }}
{{- end }}
{{- end }}
{{- end }}

{{- define "fluxer.annotations" -}}
{{- $out := dict }}
{{- range $k, $v := . }}
{{- if and (kindIs "float64" $v) (eq (floor $v) $v) }}
{{- $_ := set $out $k ($v | int64 | toString) }}
{{- else }}
{{- $_ := set $out $k (toString $v) }}
{{- end }}
{{- end }}
{{- toYaml $out }}
{{- end }}

{{- define "fluxer.appWorkload" -}}
{{- $root := .root }}
{{- $v := $root.Values }}
{{- $fullname := include "fluxer.fullname" $root }}
{{- $name := .name }}
{{- $svcName := include "fluxer.svcName" (dict "root" $root "svc" $name) }}
{{- $cfg := index $v.distributed.services $name | default dict }}
{{- $replicas := int ($cfg.replicas | default (.replicas | default 1)) }}
{{- $grace := int ($cfg.terminationGracePeriodSeconds | default (.grace | default $v.terminationGracePeriodSeconds)) }}
{{- $resources := $cfg.resources | default (.resources | default $v.resources) }}
{{- $pdb := $cfg.pdb | default dict }}
{{- if and (gt $replicas 1) (not $pdb) }}
{{- $pdb = dict "maxUnavailable" 1 }}
{{- end }}
apiVersion: apps/v1
kind: Deployment
metadata:
  name: {{ $svcName }}
  namespace: {{ $root.Release.Namespace }}
  labels:
    {{- include "fluxer.labels" $root | nindent 4 }}
    app.kubernetes.io/component: {{ $name }}
spec:
  replicas: {{ $replicas }}
  revisionHistoryLimit: 3
  {{- if .strategy }}
  strategy:
    {{- toYaml .strategy | nindent 4 }}
  {{- else }}
  strategy:
    type: RollingUpdate
    rollingUpdate:
      maxSurge: 1
      maxUnavailable: 0
  {{- end }}
  selector:
    matchLabels:
      {{- include "fluxer.selectorLabels" $root | nindent 6 }}
      app.kubernetes.io/component: {{ $name }}
  template:
    metadata:
      labels:
        {{- include "fluxer.selectorLabels" $root | nindent 8 }}
        app.kubernetes.io/component: {{ $name }}
        {{- with $v.podLabels }}
        {{- toYaml . | nindent 8 }}
        {{- end }}
      annotations:
        checksum/config: {{ include "fluxer.config" $root | sha256sum }}
        {{- with $v.podAnnotations }}
        {{- include "fluxer.annotations" . | nindent 8 }}
        {{- end }}
    spec:
      automountServiceAccountToken: false
      enableServiceLinks: false
      terminationGracePeriodSeconds: {{ $grace }}
      {{- with $v.imagePullSecrets }}
      imagePullSecrets:
        {{- toYaml . | nindent 8 }}
      {{- end }}
      {{- with $v.priorityClassName }}
      priorityClassName: {{ . | quote }}
      {{- end }}
      securityContext:
        runAsNonRoot: true
        {{- with $v.runAsUser }}
        runAsUser: {{ . }}
        {{- end }}
        {{- with $v.runAsGroup }}
        runAsGroup: {{ . }}
        {{- end }}
        {{- with $v.fsGroup }}
        fsGroup: {{ . }}
        {{- end }}
        fsGroupChangePolicy: OnRootMismatch
        seccompProfile:
          type: RuntimeDefault
      {{- with $v.nodeSelector }}
      nodeSelector:
        {{- toYaml . | nindent 8 }}
      {{- end }}
      {{- with $v.tolerations }}
      tolerations:
        {{- toYaml . | nindent 8 }}
      {{- end }}
      {{- with $v.affinity }}
      affinity:
        {{- toYaml . | nindent 8 }}
      {{- end }}
      {{- with $v.initContainers }}
      initContainers:
        {{- toYaml . | nindent 8 }}
      {{- end }}
      containers:
        - name: {{ $name }}
          image: {{ include "fluxer.image" $root }}
          imagePullPolicy: {{ $v.image.pullPolicy }}
          envFrom:
            - configMapRef:
                name: {{ $fullname }}
            {{- with $v.existingSecret }}
            - secretRef:
                name: {{ . }}
            {{- end }}
          env:
            - name: FLUXER_SERVICES
              value: {{ $name | quote }}
            {{- with $v.postgres.externalSecret }}
            - name: FLUXER_POSTGRES_URL
              valueFrom:
                secretKeyRef:
                  name: {{ . }}
                  key: {{ $v.postgres.externalSecretKey }}
            {{- end }}
            {{- with .env }}
            {{- toYaml . | nindent 12 }}
            {{- end }}
            {{- with $v.extraEnv }}
            {{- toYaml . | nindent 12 }}
            {{- end }}
          {{- if .port }}
          ports:
            - name: http
              containerPort: {{ .port }}
              protocol: TCP
          {{- end }}
          lifecycle:
            preStop:
              exec:
                command: ["/bin/sh", "-c", "sleep 5"]
          startupProbe:
            exec:
              command: ["/opt/fluxer/current/bin/fluxerd", "health", "--live"]
            periodSeconds: 5
            timeoutSeconds: 5
            failureThreshold: 24
          livenessProbe:
            exec:
              command: ["/opt/fluxer/current/bin/fluxerd", "health", "--live"]
            periodSeconds: 30
            timeoutSeconds: 10
            failureThreshold: 3
          readinessProbe:
            exec:
              command: ["/opt/fluxer/current/bin/fluxerd", "health"]
            periodSeconds: 10
            timeoutSeconds: 10
            failureThreshold: 3
          {{- with $resources }}
          resources:
            {{- toYaml . | nindent 12 }}
          {{- end }}
          securityContext:
            allowPrivilegeEscalation: false
            readOnlyRootFilesystem: true
            capabilities:
              drop: ["ALL"]
          volumeMounts:
            - name: data
              mountPath: /var/lib/fluxer
            - name: run
              mountPath: /run/fluxer
            - name: tmp
              mountPath: /tmp
            - name: shm
              mountPath: /dev/shm
            {{- with $v.extraVolumeMounts }}
            {{- toYaml . | nindent 12 }}
            {{- end }}
        {{- with $v.extraContainers }}
        {{- toYaml . | nindent 8 }}
        {{- end }}
      volumes:
        - name: data
          emptyDir: {}
        - name: run
          emptyDir: {}
        - name: tmp
          emptyDir: {}
        - name: shm
          emptyDir:
            medium: Memory
            sizeLimit: {{ $v.shmSize }}
        {{- with $v.extraVolumes }}
        {{- toYaml . | nindent 8 }}
        {{- end }}
{{- if .port }}
---
apiVersion: v1
kind: Service
metadata:
  name: {{ $svcName }}
  namespace: {{ $root.Release.Namespace }}
  labels:
    {{- include "fluxer.labels" $root | nindent 4 }}
    app.kubernetes.io/component: {{ $name }}
spec:
  type: ClusterIP
  selector:
    {{- include "fluxer.selectorLabels" $root | nindent 4 }}
    app.kubernetes.io/component: {{ $name }}
  ports:
    - name: http
      port: {{ .port }}
      targetPort: http
      protocol: TCP
{{- if .headless }}
---
apiVersion: v1
kind: Service
metadata:
  name: {{ $svcName }}-headless
  namespace: {{ $root.Release.Namespace }}
  labels:
    {{- include "fluxer.labels" $root | nindent 4 }}
    app.kubernetes.io/component: {{ $name }}
spec:
  type: ClusterIP
  clusterIP: None
  publishNotReadyAddresses: true
  selector:
    {{- include "fluxer.selectorLabels" $root | nindent 4 }}
    app.kubernetes.io/component: {{ $name }}
  ports:
    - name: http
      port: {{ .port }}
      targetPort: http
      protocol: TCP
{{- end }}
{{- end }}
{{- if $pdb }}
---
apiVersion: policy/v1
kind: PodDisruptionBudget
metadata:
  name: {{ $svcName }}
  namespace: {{ $root.Release.Namespace }}
  labels:
    {{- include "fluxer.labels" $root | nindent 4 }}
    app.kubernetes.io/component: {{ $name }}
spec:
  {{- if hasKey $pdb "minAvailable" }}
  minAvailable: {{ $pdb.minAvailable }}
  {{- end }}
  {{- if hasKey $pdb "maxUnavailable" }}
  maxUnavailable: {{ $pdb.maxUnavailable }}
  {{- end }}
  selector:
    matchLabels:
      {{- include "fluxer.selectorLabels" $root | nindent 6 }}
      app.kubernetes.io/component: {{ $name }}
{{- end }}
{{- end }}
