open Declarations
open Flow

let target (catalog : Catalog.t) kind id =
  match kind with
  | Image ->
    (match List.find_opt (fun (image : Image.t) -> image.id = id) catalog.images with
     | None -> Validation.fail "unknown image %S" id
     | Some image ->
       let board = List.find (fun (board : Board.t) -> board.id = image.board) catalog.boards in
       board.device, image.design, image.constraints)
  | Synthesis ->
    (match List.find_opt (fun (target : Synthesis.t) -> target.id = id) catalog.synthesis with
     | None -> Validation.fail "unknown synthesis target %S" id
     | Some target -> target.device, target.design, target.constraints)

let elaborate directory ~(design : Design.t) ~clocks =
  let open Hardcaml in
  let scope = Scope.create ~flatten_design:false () in
  let circuit = design.create ~scope in
  if Circuit.name circuit <> design.top then
    Validation.fail "design callback returned circuit %S; expected %S"
      (Circuit.name circuit) design.top;
  List.iter
    (fun ({ port; _ } : Clock.t) ->
      let matching_inputs =
        List.filter (fun signal -> List.mem port (Signal.names signal)) (Circuit.inputs circuit)
      in
      match matching_inputs with
      | [ signal ] when Signal.width signal = 1 -> ()
      | _ -> Validation.fail "clock %S must name a scalar input of %S" port design.top)
    clocks;
  let hierarchy = Rtl.create ~database:(Scope.circuit_database scope) Verilog [ circuit ] in
  (match Rtl.Hierarchical_circuits.top hierarchy with
   | [ top ] when Rtl.Circuit_instance.module_name top = design.top -> ()
   | _ -> Validation.fail "RTL generation changed the declared top name %S" design.top);
  let rtl = Rtl.full_hierarchy hierarchy |> Rope.to_string in
  Files.write (Filename.concat directory "design.v") rtl;
  Files.require_artifact directory "design.v"

let emit_clocks directory clocks =
  match clocks with
  | [] -> []
  | _ ->
    let command ({ port; period_ns } : Clock.t) =
      Printf.sprintf "create_clock -name {%s} -period %.17g [get_ports {%s}]\n"
        port period_ns port
    in
    let name = "clocks.xdc" in
    Files.write (Filename.concat directory name) (String.concat "" (List.map command clocks));
    [ name ]

let input_snapshot directory root (constraints : Constraints.t) =
  let clocks = emit_clocks directory constraints.clocks in
  let sources = List.mapi
    (fun index path ->
      let name = Printf.sprintf "input-%02d.xdc" (index + 1) in
      Files.copy ~source:(Files.project_file root path) (Filename.concat directory name);
      Files.require_artifact ~allow_empty:true directory name;
      path, name)
    constraints.xdc
  in
  let inputs =
    List.map (fun name -> name, name) ("design.v" :: clocks) @ sources
    |> List.map (fun (source, artifact) ->
      `Assoc
        [ "source", `String source
        ; "artifact", `String artifact
        ; "sha256", `String (Files.sha256 (Filename.concat directory artifact))
        ])
  in
  Files.atomic_json directory "inputs.json" (`List inputs);
  let digest = Files.sha256 (Filename.concat directory "inputs.json") in
  clocks @ List.map snd sources, digest

let read_receipt directory =
  Files.require_artifact directory "result.json";
  let path = Filename.concat directory "result.json" in
  match Yojson.Safe.from_file path with
  | `Assoc fields ->
    Validation.unique "resume result fields" (List.map fst fields);
    fields
  | _ -> Validation.fail "invalid resume result: %s" path
  | exception Yojson.Json_error message ->
    Validation.fail "invalid resume result %s: %s" path message

let tool_provenance strategy tool =
  [ "tool_version", `String tool.Vivado.version
  ; "tool_identity", `String tool.identity
  ; "strategy", `List (List.map (fun value -> `String value) (Profile.strategy strategy))
  ]

let checkpoint_metadata checkpoint digest =
  [ "checkpoint", `String (Vivado.checkpoint_file checkpoint)
  ; "checkpoint_sha256", `String digest
  ; "checkpoint_recipe", `Int 1
  ]

let restore ~directory ~parent ~endpoint ~identity ~strategy ~tool =
  let fields = read_receipt parent in
  let checkpoint =
    match List.assoc_opt "stage" fields, endpoint with
    | Some (`String "synth"), (Implement | Bitstream) -> Vivado.Post_synth
    | Some (`String "implement"), Bitstream -> Vivado.Post_route
    | _ -> Validation.fail "resume requires a completed synth or implement image and a later endpoint"
  in
  let name = Vivado.checkpoint_file checkpoint in
  let digest =
    match List.assoc_opt "checkpoint_sha256" fields with
    | Some (`String digest) -> digest
    | _ -> Validation.fail "resume result has no checkpoint digest"
  in
  List.iter
    (fun (field, value) ->
      if List.assoc_opt field fields <> Some value then
        Validation.fail "resume result does not match current %s" field)
    (identity @ tool_provenance strategy tool @ checkpoint_metadata checkpoint digest);
  (match List.assoc_opt "artifacts" fields with
   | Some (`List artifacts) when List.mem (`String name) artifacts -> ()
   | _ -> Validation.fail "resume result does not list checkpoint %s" name);
  Files.require_artifact parent name;
  let destination = Filename.concat directory name in
  Files.copy ~source:(Filename.concat parent name) destination;
  if Files.sha256 destination <> digest then (
    Unix.unlink destination;
    Validation.fail "resume checkpoint digest mismatch: %s" name);
  checkpoint

let run catalog kind id endpoint ~profile ~resume requested_output =
  Catalog.validate_exn catalog;
  let strategy = Profile.find profile in
  let ooc = kind = Synthesis in
  (match kind, endpoint with
   | Synthesis, (Implement | Bitstream) ->
     Validation.fail "synthesis targets support only rtl and synth stages"
   | _ -> ());
  (match resume, kind, endpoint with
   | Some _, Image, (Implement | Bitstream) | None, _, _ -> ()
   | Some _, _, _ -> Validation.fail "resume is available for image implement and bitstream only");
  let device, design, constraints = target catalog kind id in
  let root = Unix.realpath (Sys.getcwd ()) in
  let parent = Option.map (Files.run_directory ~fresh:false root) resume in
  let directory = Files.run_directory ~fresh:true root requested_output in
  let progress = Progress.create directory endpoint in
  let attempt () =
    let start = Unix.gettimeofday () in
    Progress.set progress Emit Running None;
    elaborate directory ~design ~clocks:constraints.clocks;
    let xdc, input_digest = input_snapshot directory root constraints in
    Progress.set progress Emit Complete (Some (Progress.elapsed start));
    let identity =
      [ "schema_version", `Int 1
      ; "kind", `String (kind_id kind)
      ; "id", `String id
      ; "part", `String device.part
      ; "top", `String design.top
      ; "profile", `String profile
      ; "input_digest", `String input_digest
      ]
    in
    let backend_files, metrics, provenance =
      match endpoint with
      | Rtl -> [], [], []
      | Synth | Implement | Bitstream ->
        let tool = Vivado.identify directory in
        let reused =
          Option.map (fun parent -> restore ~directory ~parent ~endpoint ~identity ~strategy ~tool) parent
        in
        (match reused with
         | None -> ()
         | Some Post_synth -> Progress.set progress Synthesize Reused None
         | Some Post_route ->
           List.iter (fun step -> Progress.set progress step Reused None)
             [ Synthesize; Opt; Place; Route ]);
        let files, metrics =
          Vivado.run ~directory ~progress ~tool ~ooc ~part:device.part ~top:design.top
            ~xdc ~profile:strategy ~resume:reused endpoint
        in
        let checkpoint =
          match kind, endpoint with
          | Image, Synth -> Some Vivado.Post_synth
          | Image, Implement -> Some Vivado.Post_route
          | _ -> None
        in
        let metadata =
          match checkpoint with
          | None -> []
          | Some checkpoint ->
            let digest = Files.sha256 (Filename.concat directory (Vivado.checkpoint_file checkpoint)) in
            checkpoint_metadata checkpoint digest
        in
        files, metrics, tool_provenance strategy tool @ metadata
    in
    let run_files = [ "design.v"; "inputs.json"; "progress.json" ] in
    List.iter (Files.require_artifact directory) run_files;
    let artifacts = run_files @ xdc @ backend_files in
    let lineage = match resume with None -> [] | Some path -> [ "resumed_from", `String path ] in
    let result =
      `Assoc
        (identity
         @ [ "stage", `String (endpoint_id endpoint)
           ; "artifacts", `List (List.map (fun path -> `String path) artifacts)
           ]
         @ provenance @ lineage @ metrics)
    in
    Files.atomic_json directory "result.json" result
  in
  (match attempt () with
   | () -> ()
   | exception exn -> Progress.fail progress; raise exn);
  print_endline (Filename.concat requested_output "result.json")
