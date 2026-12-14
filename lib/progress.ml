type status = Pending | Running | Complete | Failed | Reused

let status_id = function
  | Pending -> "pending"
  | Running -> "running"
  | Complete -> "complete"
  | Failed -> "failed"
  | Reused -> "reused"

type entry =
  { stage : Flow.stage
  ; mutable status : status
  ; mutable duration : int option
  ; mutable started : float option
  }

type t = { directory : string; entries : entry list; mutable event_count : int }

let elapsed start = max 0 (int_of_float ((Unix.gettimeofday () -. start) *. 1000.))

let write t =
  let json { stage; status; duration; _ } =
    `Assoc
      ([ "id", `String (Flow.stage_id stage); "status", `String (status_id status) ]
       @ match duration with None -> [] | Some ms -> [ "duration_ms", `Int ms ])
  in
  Files.atomic_json t.directory "progress.json"
    (`Assoc [ "schema_version", `Int 1; "stages", `List (List.map json t.entries) ])

let create directory endpoint =
  let entries =
    List.map
      (fun stage -> { stage; status = Pending; duration = None; started = None })
      (Flow.stages endpoint)
  in
  let t = { directory; entries; event_count = 0 } in
  write t;
  t

let set t stage status duration =
  let entry = List.find (fun entry -> entry.stage = stage) t.entries in
  entry.status <- status;
  entry.duration <- duration;
  entry.started <- (if status = Running then Some (Unix.gettimeofday ()) else None);
  write t

let fail t =
  let find status = List.find_opt (fun entry -> entry.status = status) t.entries in
  let entry =
    match find Running, find Pending with
    | Some entry, _ | None, Some entry -> entry
    | None, None -> List.find (fun entry -> entry.status <> Reused) (List.rev t.entries)
  in
  let duration =
    match entry.started with
    | Some start -> Some (elapsed start)
    | None -> entry.duration
  in
  set t entry.stage Failed duration

let events t =
  let path = Filename.concat t.directory "vivado-events.tsv" in
  let content =
    match Unix.lstat path with
    | { st_kind = S_REG; _ } -> Files.read path
    | _ -> Validation.fail "Vivado progress events are not a regular file: %s" path
    | exception Unix.Unix_error (ENOENT, _, _) -> ""
  in
  (* The last line may still be in flight. Only consume newline-terminated events. *)
  let lines = List.rev (String.split_on_char '\n' content) |> List.tl |> List.rev in
  List.iteri
    (fun i line ->
      if i >= t.event_count then (
        (match String.split_on_char '\t' line with
         | [ id; status; ms ] ->
           let expected =
             List.find_opt (fun entry -> entry.status = Pending || entry.status = Running)
               t.entries
           in
           (match expected, status, int_of_string_opt ms with
            | Some entry, "running", Some 0
              when Flow.stage_id entry.stage = id && entry.status = Pending ->
              set t entry.stage Running None
            | Some entry, "complete", Some duration
              when Flow.stage_id entry.stage = id && entry.status = Running && duration >= 0 ->
              set t entry.stage Complete (Some duration)
            | _ -> Validation.fail "unexpected Vivado progress event %S" line)
         | _ -> Validation.fail "malformed Vivado progress event %S" line);
        t.event_count <- i + 1))
    lines

let require_complete t =
  List.iter
    (fun entry ->
      if entry.status <> Complete && entry.status <> Reused then
        Validation.fail "Vivado did not complete stage %s" (Flow.stage_id entry.stage))
    t.entries
