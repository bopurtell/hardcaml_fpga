open Hardcaml_fpga

let check condition message = if not condition then failwith message

let expect expected actual message =
  if expected <> actual then failwith message

let contains ~text needle =
  let length = String.length needle in
  let rec loop i =
    i + length <= String.length text && (String.sub text i length = needle || loop (i + 1))
  in
  loop 0

let read path = In_channel.with_open_bin path In_channel.input_all
let write path text = Out_channel.with_open_bin path (fun channel -> output_string channel text)

let rec remove path =
  match (Unix.lstat path).st_kind with
  | S_DIR ->
    Array.iter (fun child -> remove (Filename.concat path child)) (Sys.readdir path);
    Unix.rmdir path
  | _ -> Unix.unlink path

let run catalog arguments =
  Cli.run catalog ~argv:(Array.of_list ("fpga" :: arguments))

let run_dir name = "_build/silver-fpga/" ^ name
let run_stage ?(options = []) catalog kind id stage name =
  run catalog ([ "run"; kind; id; stage; "--output"; run_dir name ] @ options)

let output name file = Filename.concat (run_dir name) file
let result name = Yojson.Safe.from_file (output name "result.json")
let progress name = Yojson.Safe.from_file (output name "progress.json")

(* These tests run serially in an executable with no other domains. *)
let putenv = (Unix.putenv [@alert "-unsafe_multidomain"])

let expect_field json name value =
  let actual = Yojson.Safe.Util.member name json in
  if actual <> value then
    failwith (Printf.sprintf "unexpected %s: %s" name (Yojson.Safe.to_string actual))

let validate_catalog catalog =
  let json =
    match Catalog.to_json catalog with
    | Ok json -> json
    | Error message -> failwith message
  in
  expect 0 !Fixture.callback_count "catalog elaborated a circuit";
  expect_field json "schema_version" (`Int 1);
  expect_field json "executable" (`String "test/smoke.exe");
  let fields json key = Yojson.Safe.Util.(member key json |> to_list) in
  let strings rows key = List.map (fun row -> Yojson.Safe.Util.(member key row |> to_string)) rows in
  expect [ "default"; "area"; "performance" ] (strings (fields json "profiles") "id") "wrong profiles";
  let image_flow, synth_flow =
    match fields json "flows" with [ image; synth ] -> image, synth | _ -> failwith "wrong flows"
  in
  expect [ "rtl"; "synth"; "opt"; "place"; "route"; "checks"; "bitstream" ]
    (strings (fields image_flow "stages") "id") "wrong image stages";
  expect [ "rtl"; "synth" ] (strings (fields synth_flow "stages") "through") "wrong OOC endpoints";
  let single name =
    match Yojson.Safe.Util.member name json with
    | `List [ entry ] -> entry
    | _ -> failwith ("unexpected catalog entries: " ^ name)
  in
  expect_field (single "images") "constraints" (`List [ `String "pins [mock]$.xdc" ]);
  expect_field (single "boards") "part" (`String Fixture.device.part);
  expect_field (single "synthesis") "top" (`String "blink");
  let image = List.hd catalog.images in
  let invalid check_catalog message =
    match Catalog.validate check_catalog with
    | Error text -> check (contains ~text message) ("wrong diagnostic: " ^ text)
    | Ok () -> failwith ("accepted invalid " ^ message)
  in
  invalid { catalog with images = [ image; image ] } "duplicate";
  invalid { catalog with images = [ { image with board = "missing" } ] } "unknown board";
  invalid { catalog with images = [ { image with uses = [ "missing" ] } ] } "unknown IP";
  invalid { catalog with executable = "tools/../fpga.exe" } "project-relative";
  let bad_clocks : Constraints.t = { image.constraints with clocks = [ { port = "clk"; period_ns = nan } ] } in
  invalid { catalog with images = [ { image with constraints = bad_clocks } ] } "positive finite"

let test_runs catalog fake =
  putenv "HARDCAML_FPGA_VIVADO" "/missing-vivado";
  expect 0 (run_stage catalog "image" "blink" "rtl" "rtl") "RTL stage failed";
  expect 1 !Fixture.callback_count "RTL stage did not elaborate exactly once";
  let rtl = read (output "rtl" "design.v") in
  check (contains ~text:rtl "module blink") "missing top";
  check (contains ~text:rtl "module counter24") "missing hierarchical child";
  let rtl_result = result "rtl" in
  expect_field rtl_result "kind" (`String "image");
  expect_field rtl_result "top" (`String "blink");
  expect_field rtl_result "artifacts"
    (`List (List.map (fun value -> `String value)
      [ "design.v"; "inputs.json"; "progress.json"; "clocks.xdc"; "input-01.xdc" ]));
  expect 1 (run_stage catalog "image" "blink" "rtl" "rtl") "accepted an existing output";
  expect 1 (run_stage catalog "image" "blink" "rtl" "../elsewhere") "accepted traversal";
  expect 1 (run_stage catalog "synthesis" "counter" "bitstream" "unsupported") "accepted OOC bitstream";
  expect 1 (run_stage catalog "image" "unknown" "rtl" "unknown") "accepted an unknown target";
  Unix.symlink "." "_build/silver-fpga/link";
  expect 1 (run_stage catalog "image" "blink" "rtl" "link/child") "followed an output symlink";
  let image = List.hd catalog.Catalog.images in
  let bad_constraints : Constraints.t =
    { image.constraints with clocks = [ { port = "led"; period_ns = 10. } ] }
  in
  let bad_catalog = { catalog with images = [ { image with constraints = bad_constraints } ] } in
  expect 1 (run_stage bad_catalog "image" "blink" "rtl" "bad-clock") "accepted an output as a clock";
  check (not (Sys.file_exists (output "bad-clock" "result.json"))) "bad clock wrote success";
  putenv "HARDCAML_FPGA_VIVADO" fake;
  putenv "FAKE_VIVADO_MODE" "ooc";
  expect 0 (run_stage catalog "synthesis" "counter" "synth" "ooc") "OOC synthesis failed";
  let ooc = result "ooc" in
  expect_field ooc "kind" (`String "synthesis");
  expect_field ooc "part" (`String Fixture.device.part);
  expect_field ooc "lut" (`Int 24);
  expect_field ooc "ff" (`Int 31);
  expect_field ooc "bram" (`Float 0.5);
  expect_field ooc "dsp" (`Int 0);
  expect_field ooc "wns_ns" (`Float 9.25);
  let evidence name = Yojson.Safe.from_file (output name "evidence.json") in
  expect_field (evidence "ooc") "clocks"
    (`List [ `Assoc [ "name", `String "clk"; "period_ns", `Float 10. ] ]);
  expect_field (evidence "ooc") "paths"
    (`List [ `Assoc
      [ "from", `String "a/Q"; "to", `String "b/D"; "delay_type", `String "max"
      ; "slack_ns", `Float 9.25 ] ]);
  putenv "FAKE_VIVADO_MODE" "unconstrained";
  expect 0 (run_stage catalog "synthesis" "counter" "synth" "unconstrained") "unconstrained synthesis failed";
  expect_field (result "unconstrained") "wns_ns" `Null;
  expect_field (result "unconstrained") "whs_ns" `Null;
  putenv "FAKE_VIVADO_MODE" "image";
  expect 0 (run_stage catalog "image" "blink" "implement" "implement") "implementation failed";
  check (not (Sys.file_exists (output "implement" "design.bit"))) "implementation also wrote bitstream";
  expect 0 (run_stage catalog "image" "blink" "bitstream" "bitstream") "bitstream failed";
  let bitstream = result "bitstream" in
  expect_field bitstream "stage" (`String "bitstream");
  expect_field bitstream "wns_ns" (`Float (-0.125));
  expect_field bitstream "tns_ns" (`Float (-1.5));
  expect_field bitstream "whs_ns" (`Float (-0.10));
  expect_field bitstream "ths_ns" (`Float (-0.20));
  expect_field bitstream "drc_errors" (`Int 2);
  expect_field bitstream "drc_warnings" (`Int 3);
  let evidence = evidence "bitstream" in
  expect_field evidence "clocks"
    (`List
      [ `Assoc
          [ "name", `String "clk"; "period_ns", `Float 10.; "kind", `String "primary"
          ; "source", `String "clk"; "wns_ns", `Float 8.25; "whs_ns", `Float (-0.025) ]
      ; `Assoc
          [ "name", `String "generated"; "period_ns", `Float 5.; "kind", `String "generated"
          ; "source", `String "buf/O"; "master", `String "clk"
          ; "wns_ns", `Float (-0.375); "whs_ns", `Float 0.25 ]
      ; `Assoc [ "name", `String "pulse_only"; "period_ns", `Float 10.; "kind", `String "primary" ]
      ; `Assoc [ "name", `String "virtual_clk"; "period_ns", `Float 12.; "kind", `String "virtual" ]
      ; `Assoc
          [ "name", `String "partial"; "period_ns", `Float 11.; "kind", `String "unknown"
          ; "whs_ns", `Float (-0.010) ]
      ]);
  expect_field evidence "paths"
    (`List
      [ `Assoc
          [ "from", `String "a/Q"; "to", `String "b/D"; "delay_type", `String "max"
          ; "slack_ns", `Float (-0.125); "from_clock", `String "clk"; "to_clock", `String "generated" ]
      ; `Assoc
          [ "from", `String "c/Q"; "to", `String "d/D"; "delay_type", `String "min"
          ; "slack_ns", `Float (-0.10); "to_clock", `String "clk" ]
      ]);
  let hierarchy = Yojson.Safe.Util.(member "hierarchy" evidence |> to_list) in
  expect_field (List.hd hierarchy) "bram" (`Float 0.5);
  expect_field (List.nth hierarchy 1) "name" (`String "blink/counter");
  let artifacts = Yojson.Safe.Util.(member "artifacts" bitstream |> to_list |> List.map to_string) in
  check (List.mem "design.bit" artifacts) "bitstream missing from result";
  List.iter (fun name -> check (Sys.file_exists (output "bitstream" name)) ("missing " ^ name)) artifacts;
  let script = read (output "bitstream" "run.tcl") in
  check
    (contains ~text:script "read_xdc \"clocks.xdc\"\n    read_xdc \"input-01.xdc\"")
    "Tcl did not use local XDC snapshots or load primary clocks first";
  List.iter
    (fun name ->
      putenv "FAKE_VIVADO_MODE" name;
      expect 1 (run_stage catalog "synthesis" "counter" "synth" name) "accepted a failed tool run";
      check (not (Sys.file_exists (output name "result.json"))) "failed run wrote success";
      check (Sys.file_exists (output name "vivado.log")) "failed run lost log";
      check (contains ~text:(read (output name "progress.json")) {|"status":"failed"|})
        "failed run lost failure progress")
    [ "fail"; "missing"; "invalid" ]

let stage_status name id status =
  let stage =
    Yojson.Safe.Util.(member "stages" (progress name) |> to_list)
    |> List.find (fun json -> Yojson.Safe.Util.member "id" json = `String id)
  in
  expect_field stage "status" (`String status);
  stage

let test_resume catalog xdc =
  putenv "FAKE_VIVADO_MODE" "image";
  let launch ?(options = []) catalog stage name =
    run_stage ~options catalog "image" "blink" stage name
  in
  let area = [ "--profile"; "area" ] in
  let resume parent = area @ [ "--resume"; run_dir parent ] in
  expect 1 (launch ~options:[ "--profile"; "absent" ] catalog "synth" "unknown-profile")
    "accepted unknown profile";
  expect 0 (launch ~options:area catalog "synth" "parent-synth") "image synthesis failed";
  expect 0 (launch ~options:(resume "parent-synth") catalog "implement" "resumed-implement")
    "synth checkpoint continuation failed";
  expect_field (result "resumed-implement") "resumed_from" (`String (run_dir "parent-synth"));
  expect_field (result "resumed-implement") "profile" (`String "area");
  expect_field (result "resumed-implement") "input_digest"
    (Yojson.Safe.Util.member "input_digest" (result "parent-synth"));
  ignore (stage_status "resumed-implement" "synth" "reused");
  expect_field (stage_status "resumed-implement" "place" "complete") "duration_ms" (`Int 12);
  let script = read (output "resumed-implement" "run.tcl") in
  check (contains ~text:script "open_checkpoint post_synth.dcp") "did not open synthesis checkpoint";
  check (not (contains ~text:script "synth_design")) "continued attempt also reran synthesis";
  check (contains ~text:script "opt_design -directive ExploreArea") "area implementation directive missing";
  expect 0 (launch ~options:(resume "resumed-implement") catalog "bitstream" "resumed-bitstream")
    "routed checkpoint continuation failed";
  List.iter (fun stage -> ignore (stage_status "resumed-bitstream" stage "reused"))
    [ "synth"; "opt"; "place"; "route" ];
  ignore (stage_status "resumed-bitstream" "checks" "complete");
  check (Sys.file_exists (output "resumed-bitstream" "design.bit")) "continued bitstream missing";
  putenv "FAKE_VIVADO_MODE" "bitstream-fail";
  expect 1 (launch ~options:(resume "resumed-implement") catalog "bitstream" "bitstream-fail")
    "published success for a failed bitstream";
  ignore (stage_status "bitstream-fail" "route" "reused");
  ignore (stage_status "bitstream-fail" "checks" "complete");
  ignore (stage_status "bitstream-fail" "bitstream" "failed");
  check (not (Sys.file_exists (output "bitstream-fail" "result.json"))) "failed bitstream wrote result";
  putenv "FAKE_VIVADO_MODE" "image";
  let reject_with catalog options name =
    expect 1 (launch ~options catalog "bitstream" name) ("accepted " ^ name);
    check (not (Sys.file_exists (output name "result.json"))) ("published " ^ name);
    check (not (Sys.file_exists (output name "run.tcl"))) ("launched batch Vivado for " ^ name)
  in
  let reject parent = reject_with catalog (resume parent) in
  reject "rtl" "rtl-parent";
  reject "ooc" "ooc-parent";
  reject "resumed-bitstream" "terminal-parent";
  reject "fail" "failed-parent";
  reject_with catalog [ "--profile"; "performance"; "--resume"; run_dir "parent-synth" ] "wrong-profile";
  reject_with catalog (area @ [ "--resume"; run_dir "link/child" ]) "parent-symlink";
  reject_with catalog (area @ [ "--resume"; "_build/silver-fpga/../parent-synth" ]) "parent-traversal";
  let board = List.hd catalog.Catalog.boards in
  let other_part = { catalog with boards = [ { board with device = { part = "xc7a35tcsg324-1" } } ] } in
  reject_with other_part (resume "parent-synth") "wrong-part";
  putenv "FAKE_VIVADO_BUILD" "other";
  reject "parent-synth" "wrong-tool-build";
  putenv "FAKE_VIVADO_BUILD" "mock";
  let saved = read xdc in
  write xdc (saved ^ "# changed\n");
  reject "parent-synth" "changed-xdc";
  write xdc saved;
  Fixture.counter_width := 25;
  reject "parent-synth" "changed-rtl";
  Fixture.counter_width := 24;
  let checkpoint = output "parent-synth" "post_synth.dcp" in
  let saved = read checkpoint in
  write checkpoint "changed checkpoint\n";
  reject "parent-synth" "corrupt-checkpoint";
  Unix.unlink checkpoint;
  write (output "parent-synth" "replacement.dcp") saved;
  Unix.symlink "replacement.dcp" checkpoint;
  reject "parent-synth" "symlink-checkpoint"

let test_live catalog =
  let release = Filename.concat (Sys.getcwd ()) "release-vivado" in
  putenv "FAKE_VIVADO_RELEASE" release;
  putenv "FAKE_VIVADO_MODE" "ooc";
  match Unix.fork () with
  | 0 -> exit (run_stage catalog "synthesis" "counter" "synth" "live")
  | pid ->
    Fun.protect
      ~finally:(fun () ->
        write release "";
        expect (Unix.WEXITED 0) (snd (Unix.waitpid [] pid)) "live Vivado attempt failed")
      (fun () ->
        let rec observe elapsed =
          if elapsed > 100 then failwith "never observed running synthesis";
          if
            Sys.file_exists (output "live" "progress.json")
            && contains ~text:(read (output "live" "progress.json"))
                 {|{"id":"synth","status":"running"}|}
          then check (not (Sys.file_exists (output "live" "result.json"))) "running attempt claimed success"
          else (Unix.sleepf 0.04; observe (elapsed + 1))
        in
        observe 0);
    expect_field (stage_status "live" "synth" "complete") "duration_ms" (`Int 12)

let () =
  let original = Sys.getcwd () in
  let source = read "fake-vivado.sh" in
  let directory = Filename.temp_file "hardcaml-fpga-test-" "" in
  Unix.unlink directory;
  Unix.mkdir directory 0o700;
  Fun.protect
    ~finally:(fun () -> Sys.chdir original; remove directory)
    (fun () ->
      let directory = Unix.realpath directory in
      Sys.chdir directory;
      let fake = Filename.concat directory "fake vivado" in
      write fake source;
      Unix.chmod fake 0o700;
      let xdc = "pins [mock]$.xdc" in
      let catalog = Fixture.catalog xdc in
      validate_catalog catalog;
      write xdc "# test constraints\n";
      test_runs catalog fake;
      test_resume catalog xdc;
      test_live catalog)
