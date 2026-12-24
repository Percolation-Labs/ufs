{{- define "ufs.name" -}}
{{- default .Chart.Name .Values.nameOverride | trunc 63 | trimSuffix "-" }}
{{- end }}

{{- define "ufs.fullname" -}}
{{- if .Values.fullnameOverride }}
{{- .Values.fullnameOverride | trunc 63 | trimSuffix "-" }}
{{- else }}
{{- $name := default .Chart.Name .Values.nameOverride }}
{{- if contains $name .Release.Name }}
{{- .Release.Name | trunc 63 | trimSuffix "-" }}
{{- else }}
{{- printf "%s-%s" .Release.Name $name | trunc 63 | trimSuffix "-" }}
{{- end }}
{{- end }}
{{- end }}

{{- define "ufs.peersServiceName" -}}
{{- printf "%s-peers" (include "ufs.fullname" .) | trunc 63 | trimSuffix "-" }}
{{- end }}

{{- define "ufs.chart" -}}
{{- printf "%s-%s" .Chart.Name .Chart.Version | replace "+" "_" | trunc 63 | trimSuffix "-" }}
{{- end }}

{{- define "ufs.labels" -}}
helm.sh/chart: {{ include "ufs.chart" . }}
app.kubernetes.io/name: {{ include "ufs.name" . }}
app.kubernetes.io/instance: {{ .Release.Name }}
app.kubernetes.io/version: {{ .Chart.AppVersion | quote }}
app.kubernetes.io/managed-by: {{ .Release.Service }}
{{- end }}

{{- define "ufs.selectorLabels" -}}
app.kubernetes.io/name: {{ include "ufs.name" . }}
app.kubernetes.io/instance: {{ .Release.Name }}
app.kubernetes.io/component: store
{{- end }}

{{- define "ufs.raftPeers" -}}
{{- $fullname := include "ufs.fullname" . -}}
{{- $peersSvc := include "ufs.peersServiceName" . -}}
{{- $ns := .Release.Namespace -}}
{{- $port := .Values.raft.port -}}
{{- $n := int .Values.replicaCount -}}
{{- $list := list -}}
{{- range $i := until $n -}}
{{- $id := add $i 1 -}}
{{- $list = append $list (printf "%d@%s-%d.%s.%s.svc.cluster.local:%d" $id $fullname $i $peersSvc $ns (int $port)) -}}
{{- end -}}
{{- join "," $list -}}
{{- end }}
