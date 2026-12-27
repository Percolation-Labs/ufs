(* Terminal ANSI styling and structured trace rendering for the `ufs` CLI.
   Automatically disables color when stdout is not a TTY or NO_COLOR is set. *)

open Recollect

let color_enabled = ref (
  Unix.isatty Unix.stdout
  && Option.is_none (Sys.getenv_opt "NO_COLOR")
  && Sys.getenv_opt "TERM" <> Some "dumb")

let sgr code s = if !color_enabled then "\027[" ^ code ^ "m" ^ s ^ "\027[0m" else s
let bold = sgr "1"
let dim = sgr "2"
let cyan = sgr "36"
let bcyan = sgr "1;36"
let green = sgr "32"
let bgreen = sgr "1;32"
let yellow = sgr "33"
let byellow = sgr "1;33"
let red = sgr "31"
let bred = sgr "1;31"
let magenta = sgr "35"
let blue = sgr "34"

let status_badge = function
  | "SUFFICIENT" -> bgreen "● SUFFICIENT"
  | "EXPAND_FRONTIER" -> byellow "◐ EXPAND_FRONTIER"
  | "INCOMPLETE" -> bred "○ INCOMPLETE"
  | s -> dim ("◌ " ^ s)

let cert_bar pct =
  let filled = max 0 (min 10 (int_of_float (Float.round (pct *. 10.0)))) in
  let bar = String.concat "" (List.init 10 (fun i -> if i < filled then "█" else "░")) in
  let lbl = Printf.sprintf "%s %4.1f%%" bar (pct *. 100.0) in
  if pct >= 0.65 then green lbl else if pct >= 0.42 then yellow lbl else red lbl

let via_badge = function
  | "stored_edge" -> magenta "[stored_edge]"
  | "backtrack" -> magenta "[backtrack]  "
  | "hybrid" -> bcyan "[hybrid]     "
  | "vector" -> blue "[vector]     "
  | "bm25" -> cyan "[bm25]       "
  | v when String.starts_with ~prefix:"motif:" v -> byellow (Printf.sprintf "[%-11s]" v)
  | v -> dim (Printf.sprintf "[%-11s]" v)

let print_trace (r : Semantic_ask.ask_result) =
  Printf.printf "\n%s\n" (dim "┌─ Trace ───────────────────────────────────────────────────────────────────");
  let mode_s =
    if r.cold_started then byellow (Printf.sprintf "lazy-loaded (%.0f ms)" r.model_boot_ms)
    else green "warm daemon (0 ms)"
  in
  Printf.printf "%s %-9s %s %s %s\n" (dim "│") (dim "Model") (bold r.model) (dim "·") mode_s;
  Printf.printf "%s %-9s BM25 %s %s RaBitQ vectors: %s %s snapshot %s\n"
    (dim "│") (dim "Index")
    (cyan (Printf.sprintf "%.1f ms" r.vector_sync_ms)) (dim "·")
    (bold (string_of_int r.vectors_synced)) (dim "·")
    (dim (Printf.sprintf "lsn:%Ld / %s" r.known_at (if r.valid_at = Int64.max_int then "now" else Int64.to_string r.valid_at)));
  List.iter (fun (h : Semantic_ask.hop_trace) ->
    let origin = match h.from_key with Some k -> " from " ^ cyan k | None -> " (entry)" in
    Printf.printf "%s\n%s %s%s %s %s %s\n"
      (dim "│") (dim "├─")
      (bold (Printf.sprintf "Hop %d" h.hop)) origin
      (dim (Printf.sprintf "(%.1f ms)" h.elapsed_ms))
      (dim "→")
      (bgreen h.selected_key ^ dim (Printf.sprintf " (%.1f%%)" (h.selected_prob *. 100.0)));
    List.iteri (fun i (c : Semantic_ask.candidate_trace) ->
      if i < 5 then
        let is_sel = c.key = h.selected_key in
        let mark = if is_sel then bgreen "★" else dim (Printf.sprintf "%d" (i + 1)) in
        let key_s = Printf.sprintf "%-24s" (c.entity_type ^ ":" ^ c.key) in
        let key_c = if is_sel then bold key_s else key_s in
        let p_s = Printf.sprintf "%5.1f%%" (c.prob *. 100.0) in
        let p_c = if is_sel then bgreen p_s else dim p_s in
        let lg_s = dim (Printf.sprintf "z=%+5.2f" c.score) in
        let prev = if is_sel then c.preview else dim c.preview in
        Printf.printf "%s   %s %s %s %s %s %s %s\n"
          (dim "│") mark (via_badge c.via) key_c p_c lg_s (dim "│") prev) h.candidates) r.hops;
  if r.deferred_frontier <> [] then
    Printf.printf "%s %s %s\n" (dim "└─") (dim "Deferred:")
      (dim (String.concat ", " (List.map (fun (t, k) -> t ^ ":" ^ k) r.deferred_frontier)))
  else
    Printf.printf "%s\n" (dim "└───────────────────────────────────────────────────────────────────────────")

let print_result ~trace ~json (r : Semantic_ask.ask_result) =
  if json then Printf.printf "%s\n%!" (Http_json.json_to_string (Semantic_ask.to_json r))
  else begin
    Printf.printf "\n  %s %s\n" (dim "Question:") (bold r.question);
    if r.answer <> "<KEYS_ONLY>" then (
      let ans_s = if r.answer = "<ABSTAIN>" then bred "<ABSTAIN>" else bgreen r.answer in
      Printf.printf "  %s   %s\n" (bold "Answer:") ans_s);
    let bt_tag = if r.backtracked then " " ^ magenta "[backtracked]" else "" in
    Printf.printf "  %s   %s  %s  %s%s\n"
      (dim "Status:")
      (status_badge r.status)
      (cert_bar r.certainty)
      (dim (Printf.sprintf "ans %.0f%% · %.0f ms" (r.answerable_prob *. 100.0) r.elapsed_ms))
      bt_tag;
    let keys_s =
      String.concat (dim " → ")
        (List.map (fun (w : Semantic_ask.witness) ->
          bcyan (w.entity_type ^ ":" ^ w.key) ^ dim (Printf.sprintf " (r%Ld@%Ld)" w.rev w.lsn)) r.witnesses)
    in
    Printf.printf "  %s     %s\n" (dim "Keys:") keys_s;
    if r.answer <> "<KEYS_ONLY>" then
      List.iter (fun (w : Semantic_ask.witness) ->
        Printf.printf "  %s %s %s\n"
          (dim "│") (cyan (w.entity_type ^ ":" ^ w.key)) (dim w.text)) r.witnesses;
    if trace then print_trace r;
    flush stdout
  end

let print_status ~dir (st : Disk_store.stats) (spaces : Vector_index.space_stats list) orn_opt =
  Printf.printf "%s %s %s\n" (bold "UFS Store ") (cyan dir)
    (dim (Printf.sprintf "(stream=%s · lsn=%Ld · %d records)" st.stream st.committed_lsn st.record_count));
  Printf.printf "%s %s\n" (bold "Vectors   ")
    (if spaces = [] then dim "none (BM25 + stored refs active; POST /v1/vectors for RaBitQ)"
     else String.concat ", " (List.map (fun (s : Vector_index.space_stats) ->
       cyan s.model_id ^ dim (Printf.sprintf " (%dd · %d entries · lsn=%Ld)" s.dims s.entry_count s.indexed_up_to_lsn)) spaces));
  match orn_opt with
  | None -> Printf.printf "%s %s\n%!" (bold "ORN Model ") (dim "○ cold (lazy-loads on first `ufs ask`)")
  | Some (ep : Orn_client.endpoint) ->
      Printf.printf "%s %s %s\n%!" (bold "ORN Model ") (bgreen "● warm")
        (dim (Printf.sprintf "%s (%s · %dd)" ep.url ep.model ep.dims))

let print_repl_banner ~dir ~records ~lsn =
  Printf.printf "%s %s %s\n%!"
    (bcyan "ufs repl") (cyan dir)
    (dim (Printf.sprintf "(%d records · lsn=%Ld) — ask a question, or :quit" records lsn))

let print_repl_prompt () = Printf.printf "\n%s %!" (bcyan "ufs ›")

let print_usage () =
  Printf.printf "Usage:\n  ufs ask \"<question>\" [--trace] [--json] [--keys-only] [--hops N] [--dir <store> | --url <http://...>] [--as-of YYYY-MM-DD] [--known-at <lsn>] [--type <t>]\n  ufs repl [--dir <store>] [--trace] [--keys-only] [--hops N] [--type <t>]\n  ufs graph <map|find|show|walk|brief> [options]\n  ufs ingest <dir|file|nodes.tsv> [--repo | --bb [--branch botboard]] [--no-vectors] [--dir <store>] [--type <t>] [--max-records N]\n  ufs index-vectors [--dir <store>]\n  ufs model pull [--url <tar.gz>]\n  ufs status [--dir <store>]\n%!"
