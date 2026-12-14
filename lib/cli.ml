exception Usage of string

let usage =
  "Usage: fpga catalog\n\
   \       fpga run KIND ID STAGE --output DIR [--profile ID] [--resume DIR]\n\
   KIND: image | synthesis\n\
   STAGE: rtl | synth | implement (image only) | bitstream (image only)\n\
   DIR: a fresh project-relative directory under _build/silver-fpga/"

let kind = function
  | "image" -> Flow.Image
  | "synthesis" -> Flow.Synthesis
  | value -> raise (Usage (Printf.sprintf "unknown target kind %S" value))

let stage = function
  | "rtl" -> Flow.Rtl
  | "synth" -> Flow.Synth
  | "implement" -> Flow.Implement
  | "bitstream" -> Flow.Bitstream
  | value -> raise (Usage (Printf.sprintf "unknown stage %S" value))

let rec options profile resume = function
  | [] -> Option.value profile ~default:"default", resume
  | "--profile" :: id :: tail when profile = None -> options (Some id) resume tail
  | "--resume" :: path :: tail when resume = None -> options profile (Some path) tail
  | flag :: _ -> raise (Usage (Printf.sprintf "invalid or repeated option %S" flag))

let run ?(argv = Sys.argv) catalog =
  let error message = prerr_endline ("hardcaml_fpga: " ^ message) in
  try
    (match Array.to_list argv with
     | [ _; "catalog" ] ->
       (match Catalog.to_json catalog with
        | Ok json -> print_endline (Yojson.Safe.to_string json)
        | Error message -> Validation.fail "%s" message)
     | _ :: "run" :: target_kind :: id :: target_stage :: "--output" :: output :: tail ->
       let profile, resume = options None None tail in
       Runner.run catalog (kind target_kind) id (stage target_stage) ~profile ~resume output
     | [ _; ("--help" | "-h" | "help") ] -> print_endline usage
     | _ -> raise (Usage "invalid arguments"));
    0
  with
  | Usage message -> error message; prerr_endline usage; 2
  | Validation.Error message | Sys_error message -> error message; 1
  | Unix.Unix_error (code, operation, path) ->
    error (Printf.sprintf "%s %S: %s" operation path (Unix.error_message code));
    1
  | exn ->
    error (Printexc.to_string exn);
    1

let main catalog = exit (run catalog)
