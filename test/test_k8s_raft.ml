(* Fast, Docker-free early verification of Kubernetes packaging and 5-node Raft
   deployment contracts (UFS-K8S-1 / UFS-RAFT-1 .. UFS-RAFT-4 / UFS-PROV-1). *)

let errors = ref []

let fail fmt = Printf.ksprintf (fun s -> errors := s :: !errors) fmt

let check msg cond = if not cond then fail "%s" msg

let read_file path = In_channel.with_open_bin path In_channel.input_all

let contains haystack needle =
  let hlen = String.length haystack and nlen = String.length needle in
  if nlen = 0 then true
  else if nlen > hlen then false
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

let count_occurrences haystack needle =
  let hlen = String.length haystack and nlen = String.length needle in
  if nlen = 0 then 0
  else
    let rec loop i acc =
      if i + nlen > hlen then acc
      else if String.sub haystack i nlen = needle then loop (i + nlen) (acc + 1)
      else loop (i + 1) acc
    in
    loop 0 0

let resolve_root () =
  if Array.length Sys.argv > 1 then Sys.argv.(1)
  else if Sys.file_exists "deploy/kubernetes/raft-manifest.yaml" then "."
  else if Sys.file_exists "../deploy/kubernetes/raft-manifest.yaml" then ".."
  else failwith "cannot locate deploy/kubernetes from working directory"

let check_dockerfile path =
  let s = read_file path in
  check "dockerfile: uses rust builder or cargo"
    (contains s "rust:" || contains s "cargo");
  check "dockerfile: uses OCaml 5.4 builder"
    (contains s "ocaml/opam:debian-12-ocaml-5.4");
  check "dockerfile: uses debian:bookworm-slim runtime"
    (contains s "debian:bookworm-slim");
  List.iter
    (fun dir ->
      check ("dockerfile: copies " ^ dir) (contains s dir))
    [ "dune"; "dune-project"; "raft-rs-ffi"; "tools"; "lib"; "bin" ];
  check "dockerfile: builds release recollectd.exe"
    (contains s "dune build --profile release bin/recollectd.exe");
  check "dockerfile: runs as non-root 10001:10001"
    (contains s "USER 10001:10001");
  check "dockerfile: exposes HTTP port 7420" (contains s "7420");
  check "dockerfile: exposes Raft peer port 7520" (contains s "7520");
  check "dockerfile: EXPOSE includes both 7420 and 7520"
    (contains s "EXPOSE 7420 7520"
    || (contains s "EXPOSE 7420" && contains s "EXPOSE 7520"))

let check_raft_manifest path =
  let s = read_file path in
  let required =
    [
      "kind: Namespace";
      "name: recollect";
      "name: recollect-raft-peers";
      "clusterIP: None";
      "publishNotReadyAddresses: true";
      "name: recollect-raft";
      "type: ClusterIP";
      "kind: PodDisruptionBudget";
      "name: recollect-raft-pdb";
      "minAvailable: 3";
      "kind: StatefulSet";
      "serviceName: recollect-raft-peers";
      "replicas: 5";
      "podManagementPolicy: Parallel";
      "podAntiAffinity";
      "topology.kubernetes.io/zone";
      "kubernetes.io/hostname";
      "automountServiceAccountToken: false";
      "runAsNonRoot: true";
      "runAsUser: 10001";
      "readOnlyRootFilesystem: true";
      "allowPrivilegeEscalation: false";
      "RuntimeDefault";
      "drop: [\"ALL\"]";
      "--raft-id";
      "auto";
      "--raft-port";
      "7520";
      "--raft-lineage";
      "--raft-tick-ms";
      "--raft-election-ticks";
      "--raft-heartbeat-ticks";
      "--raft-peers";
      "startupProbe";
      "readinessProbe";
      "livenessProbe";
      "/health";
      "/ready";
      "volumeClaimTemplates";
    ]
  in
  List.iter
    (fun token ->
      check ("raft-manifest.yaml: missing " ^ token) (contains s token))
    required;
  for i = 0 to 4 do
    let fqdn =
      Printf.sprintf
        "%d@recollect-raft-%d.recollect-raft-peers.recollect.svc.cluster.local:7520"
        (i + 1) i
    in
    check ("raft-manifest.yaml: missing peer " ^ fqdn) (contains s fqdn)
  done;
  check "raft-manifest.yaml: must not enable --raft-fault-api by default"
    (not (contains s "--raft-fault-api"))

let check_raft_kind path =
  let s = read_file path in
  check "raft-kind.yaml: apiVersion kind.x-k8s.io/v1alpha4"
    (contains s "apiVersion: kind.x-k8s.io/v1alpha4");
  check "raft-kind.yaml: control-plane node" (contains s "role: control-plane");
  check "raft-kind.yaml: at least 3 worker nodes"
    (count_occurrences s "role: worker" >= 3);
  check "raft-kind.yaml: kubeadmConfigPatches"
    (contains s "kubeadmConfigPatches");
  List.iter
    (fun zone ->
      check ("raft-kind.yaml: zone label " ^ zone)
        (contains s ("topology.kubernetes.io/zone=" ^ zone)))
    [ "az-a"; "az-b"; "az-c" ]

let check_shell_script ~name path extra_tokens =
  let s = read_file path in
  check (name ^ ": POSIX sh shebang") (contains s "#!/bin/sh");
  check (name ^ ": strict mode set -eu") (contains s "set -eu");
  check (name ^ ": requires isolated KUBECONFIG") (contains s "KUBECONFIG");
  List.iter
    (fun tok -> check (name ^ ": provenance field " ^ tok) (contains s tok))
    [ "\"request_id\""; "\"schema\""; "\"author\"" ];
  List.iter
    (fun tok -> check (name ^ ": missing " ^ tok) (contains s tok))
    extra_tokens;
  let cmd = Printf.sprintf "sh -n %s" (Filename.quote path) in
  check (name ^ ": sh -n syntax check failed") (Sys.command cmd = 0)

let check_readme path =
  let s = read_file path in
  List.iter
    (fun tok -> check ("readme.md: missing " ^ tok) (contains s tok))
    [
      "manifest.yaml";
      "smoke.sh";
      "raft-kind.yaml";
      "raft-manifest.yaml";
      "raft-smoke.sh";
      "--raft-fault-api";
      "raft_adversary";
      "kind delete cluster";
    ]

let () =
  let root = resolve_root () in
  let k8s file = Filename.concat (Filename.concat root "deploy/kubernetes") file in
  check_dockerfile (k8s "dockerfile");
  check_raft_manifest (k8s "raft-manifest.yaml");
  check_raft_kind (k8s "raft-kind.yaml");
  check_shell_script ~name:"smoke.sh" (k8s "smoke.sh")
    [ "statefulset/recollect"; "/v1/append"; "/v1/reconstruct" ];
  check_shell_script ~name:"raft-smoke.sh" (k8s "raft-smoke.sh")
    [
      "statefulset/recollect-raft";
      "/v1/raft/status";
      "/v1/raft/transfer-leader";
      "/v1/verify";
      "/v1/reconstruct";
      "delete pod";
      "raft_adversary";
    ];
  check_readme (k8s "readme.md");
  match List.rev !errors with
  | [] -> Printf.printf "PASS: Kubernetes 5-node Raft packaging and scripts verified\n"
  | es ->
      List.iter prerr_endline es;
      exit 1
