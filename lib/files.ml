let write path content =
  Out_channel.with_open_bin path (fun channel -> output_string channel content)

let read_lines path =
  In_channel.with_open_bin path (fun channel -> In_channel.input_lines channel)

let read path = In_channel.with_open_bin path In_channel.input_all

let atomic_json directory name json =
  let path, channel = Filename.open_temp_file ~temp_dir:directory ~mode:[ Open_binary ] name ".tmp" in
  Fun.protect
    ~finally:(fun () -> close_out_noerr channel; if Sys.file_exists path then Unix.unlink path)
    (fun () ->
      output_string channel (Yojson.Safe.to_string json);
      output_char channel '\n';
      close_out channel;
      Unix.rename path (Filename.concat directory name))

let require_artifact ?(allow_empty = false) directory name =
  if Filename.basename name <> name then Validation.fail "invalid artifact name %S" name;
  Validation.path "artifact" name;
  let path = Filename.concat directory name in
  match Unix.lstat path with
  | { st_kind = S_REG; st_size; _ } when allow_empty || st_size > 0 -> ()
  | _ ->
    Validation.fail "expected a %sregular artifact: %s" (if allow_empty then "" else "nonempty ") path
  | exception Unix.Unix_error (ENOENT, _, _) ->
    Validation.fail "missing expected artifact: %s" path

let run_directory ~fresh root requested =
  let ensure_directory path =
    match Unix.lstat path with
    | { st_kind = S_DIR; _ } -> ()
    | _ -> Validation.fail "run path is not a real directory: %s" path
    | exception Unix.Unix_error (ENOENT, _, _) ->
      Validation.fail "run directory does not exist: %s" path
  in
  let rec walk parent = function
    | [] -> assert false
    | [ name ] when fresh ->
      let path = Filename.concat parent name in
      (match Unix.mkdir path 0o755 with
       | () -> path
       | exception Unix.Unix_error (EEXIST, _, _) ->
         Validation.fail "output already exists; choose a fresh directory: %s" path)
    | [ name ] ->
      let path = Filename.concat parent name in
      ensure_directory path;
      path
    | name :: remaining ->
      let path = Filename.concat parent name in
      if fresh then (
        try Unix.mkdir path 0o755 with
        | Unix.Unix_error (EEXIST, _, _) -> ());
      ensure_directory path;
      walk path remaining
  in
  match Validation.path_components "output directory" requested with
  | "_build" :: "silver-fpga" :: _ :: _ as components ->
    walk root components
  | _ -> Validation.fail "run directory must be under _build/silver-fpga/: %S" requested

let copy ~source destination =
  In_channel.with_open_bin source (fun input ->
    Out_channel.with_open_bin destination (fun output ->
      let buffer = Bytes.create 65536 in
      let rec transfer () =
        let count = In_channel.input input buffer 0 (Bytes.length buffer) in
        if count > 0 then (
          Out_channel.output output buffer 0 count;
          transfer ())
      in
      transfer ()))

let sha256 path =
  let digest =
    let channel = Unix.open_process_args_in "sha256sum" [| "sha256sum"; "--"; path |] in
    let output = In_channel.input_all channel in
    match Unix.close_process_in channel with
    | WEXITED 0 -> output
    | _ -> Validation.fail "sha256sum failed for %s" path
  in
  let offset = if String.starts_with ~prefix:"\\" digest then 1 else 0 in
  if String.length digest < offset + 65 || digest.[offset + 64] <> ' ' then
    Validation.fail "invalid sha256sum output for %s" path;
  let hash = String.sub digest offset 64 in
  if not (String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) hash) then
    Validation.fail "invalid SHA-256 digest for %s" path;
  hash

let project_file root path =
  let absolute = Filename.concat root path in
  let resolved = Unix.realpath absolute in
  let project_prefix = if root = "/" then root else root ^ "/" in
  if not (String.starts_with ~prefix:project_prefix resolved) then
    Validation.fail "constraint file resolves outside the project: %s" path;
  if (Unix.stat resolved).st_kind <> S_REG then
    Validation.fail "constraint file is not a regular file: %s" path;
  resolved
