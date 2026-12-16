type checkpoint = Post_synth | Post_route

let prefix = function Post_synth -> "post_synth" | Post_route -> "post_route"
let checkpoint_file checkpoint = prefix checkpoint ^ ".dcp"
let utilization checkpoint = prefix checkpoint ^ "_utilization.rpt"
let timing checkpoint = prefix checkpoint ^ "_timing.rpt"
let hierarchy checkpoint = prefix checkpoint ^ "_hierarchy.rpt"
let samples checkpoint = prefix checkpoint ^ "_evidence.tsv"
let drc = "post_route_drc.rpt"

let reports checkpoint =
  [ utilization checkpoint; timing checkpoint; hierarchy checkpoint; samples checkpoint ]
  @ if checkpoint = Post_route then [ drc ] else []

let quote text =
  let buffer = Buffer.create (String.length text + 2) in
  Buffer.add_char buffer '"';
  String.iter
    (function
      | ('\\' | '"' | '$' | '[' | ']') as c ->
        Buffer.add_char buffer '\\';
        Buffer.add_char buffer c
      | c -> Buffer.add_char buffer c)
    text;
  Buffer.add_char buffer '"';
  Buffer.contents buffer

let tcl_helpers = {|
proc stage_event {id status duration} {
    set output [open vivado-events.tsv a]
    puts $output "$id\t$status\t$duration"
    close $output
    puts "hardcaml_fpga: $id $status"
    flush stdout
}

proc run_stage {id commands} {
    stage_event $id running 0
    set start [clock clicks -milliseconds]
    uplevel 1 $commands
    stage_event $id complete [expr {max(0, [clock clicks -milliseconds] - $start)}]
}

proc require_output {path} {
    if {[file type $path] ne "file" || [file size $path] == 0} {
        error "expected a nonempty regular artifact: $path"
    }
}

proc encode {value} {
    return [binary encode hex [encoding convertto utf-8 $value]]
}

proc clock_evidence {clock} {
    set kind unknown
    set source ""
    set master ""
    set generated [get_property -quiet IS_GENERATED $clock]
    set virtual [get_property -quiet IS_VIRTUAL $clock]
    if {$virtual eq "1"} {
        set kind virtual
    } elseif {$generated eq "1"} {
        set kind generated
        set source [get_property -quiet SOURCE $clock]
        set master [get_property -quiet MASTER_CLOCK $clock]
    } elseif {$generated eq "0" && $virtual eq "0"} {
        set kind primary
        set source [get_property -quiet SOURCE_PINS $clock]
    }
    return "clock\t[encode [get_property NAME $clock]]\t[get_property PERIOD $clock]\t$kind\t[encode $source]\t[encode $master]"
}

proc report_evidence {path with_drc} {
    set output [open $path w]
    try {
        puts $output "schema\t1"
        foreach clock [lrange [get_clocks -quiet] 0 99] {
            puts $output [clock_evidence $clock]
        }
        foreach delay_type {max min} {
            foreach timing_path [get_timing_paths -quiet -delay_type $delay_type -max_paths 20 -nworst 1] {
                set source [get_property STARTPOINT_PIN $timing_path]
                set destination [get_property ENDPOINT_PIN $timing_path]
                set slack [get_property SLACK $timing_path]
                set from_clock [get_property -quiet STARTPOINT_CLOCK $timing_path]
                set to_clock [get_property -quiet ENDPOINT_CLOCK $timing_path]
                puts $output "path\t$delay_type\t[encode $source]\t[encode $destination]\t$slack\t[encode $from_clock]\t[encode $to_clock]"
            }
        }
        if {$with_drc} {
            set errors 0
            set warnings 0
            foreach violation [get_drc_violations -quiet] {
                switch -nocase -- [get_property SEVERITY $violation] {
                    error {incr errors}
                    warning - {critical warning} {incr warnings}
                }
            }
            puts $output "drc\t$errors\t$warnings"
        }
    } finally {
        close $output
    }
}
|}

let script ~ooc ~part ~top ~xdc ~(profile : Profile.t) ~resume endpoint =
  let require files = List.map (fun name -> "require_output " ^ name) files in
  let write_checkpoint checkpoint =
    let path = checkpoint_file checkpoint in
    [ "write_checkpoint " ^ path ] @ require [ path ]
  in
  let report checkpoint =
    [ "report_utilization -file " ^ utilization checkpoint
    ; "report_timing_summary -file " ^ timing checkpoint
    ; "report_utilization -hierarchical -hierarchical_depth 4 -file " ^ hierarchy checkpoint
    ]
    @ (if checkpoint = Post_route then [ "report_drc -file " ^ drc ] else [])
    @ [ "report_evidence " ^ samples checkpoint ^ (if checkpoint = Post_route then " 1" else " 0") ]
    @ require (reports checkpoint)
  in
  let open_checkpoint checkpoint = [ "open_checkpoint " ^ checkpoint_file checkpoint ] in
  let stage step =
    let commands =
      match step with
      | Flow.Emit -> []
      | Synthesize when Option.is_some resume -> []
      | Synthesize ->
        let mode = if ooc then " -mode out_of_context" else "" in
        [ "read_verilog design.v" ]
        @ List.map (fun path -> "read_xdc " ^ quote path) xdc
        @ [ "synth_design -part " ^ quote part ^ " -top " ^ quote top ^ mode
            ^ " -directive " ^ profile.synth ]
        @ write_checkpoint Post_synth
        @ report Post_synth
      | (Opt | Place | Route) when resume = Some Post_route -> []
      | Opt ->
        (if resume = Some Post_synth then open_checkpoint Post_synth else [])
        @ [ "opt_design -directive " ^ profile.opt ]
      | Place -> [ "place_design -directive " ^ profile.place ]
      | Route -> [ "route_design -directive " ^ profile.route ] @ write_checkpoint Post_route
      | Checks ->
        (if resume = Some Post_route then open_checkpoint Post_route else []) @ report Post_route
      | Write_bitstream -> [ "write_bitstream design.bit" ] @ require [ "design.bit" ]
    in
    match commands with
    | [] -> []
    | _ -> ("  run_stage " ^ Flow.stage_id step ^ " {")
           :: List.map (fun command -> "    " ^ command) commands @ [ "  }" ]
  in
  String.concat "\n"
    ([ tcl_helpers; "if {[catch {" ]
     @ List.concat_map stage (Flow.stages endpoint)
     @ [ "} message]} {"
       ; "    puts stderr \"hardcaml_fpga: $message\""
       ; "    exit 1"
       ; "}"
       ; "exit 0"
       ; ""
       ])

let executable () =
  let configured =
    Option.value (Sys.getenv_opt "HARDCAML_FPGA_VIVADO") ~default:"vivado"
  in
  let candidates =
    if String.contains configured '/' then (
      if Filename.is_relative configured then
        Validation.fail "HARDCAML_FPGA_VIVADO must be a name on PATH or an absolute path";
      [ configured ])
    else if configured = "" then []
    else
      let path = Option.value (Sys.getenv_opt "PATH") ~default:"/usr/bin:/bin" in
      String.split_on_char ':' path |> List.map (fun directory -> Filename.concat directory configured)
  in
  let found =
    List.find_map
      (fun candidate ->
        let candidate =
          if Filename.is_relative candidate
          then Filename.concat (Sys.getcwd ()) candidate
          else candidate
        in
        match Unix.access candidate [ X_OK ]; Unix.stat candidate with
        | { st_kind = S_REG; _ } -> Some candidate
        | _ | exception Unix.Unix_error _ -> None)
      candidates
  in
  match found with
  | Some program -> program
  | None ->
    Validation.fail "Vivado executable %S not found; set HARDCAML_FPGA_VIVADO" configured

type tool = { program : string; version : string; identity : string }

let rec waitpid flags pid =
  match Unix.waitpid flags pid with
  | result -> result
  | exception Unix.Unix_error (EINTR, _, _) -> waitpid flags pid

let identify directory =
  let program = executable () in
  let name = "vivado-version.txt" in
  let path = Filename.concat directory name in
  let pid =
    Out_channel.with_open_bin path (fun channel ->
      let output = Unix.descr_of_out_channel channel in
      Spawn.spawn ~cwd:(Path directory) ~prog:program ~argv:[ program; "-version" ]
        ~stdout:output ())
  in
  (match snd (waitpid [] pid) with
   | WEXITED 0 -> ()
   | _ -> Validation.fail "Vivado version probe failed: %s" path);
  Files.require_artifact directory name;
  let version =
    match Files.read_lines path with
    | line :: _ when String.starts_with ~prefix:"vivado v" line -> String.trim line
    | _ -> Validation.fail "unrecognized Vivado version output: %s" path
  in
  { program; version; identity = Files.sha256 path }

let launch directory progress prog =
  let log = Filename.concat directory "vivado.log" in
  let pid =
    Out_channel.with_open_bin log (fun channel ->
      let output = Unix.descr_of_out_channel channel in
      Spawn.spawn ~cwd:(Path directory) ~prog
        ~argv:[ prog; "-mode"; "batch"; "-nojournal"; "-nolog"; "-source"; "run.tcl" ]
        ~stdout:output ~stderr:output ())
  in
  let rec wait () =
    Progress.events progress;
    match waitpid [ WNOHANG ] pid with
    | 0, _ -> Unix.sleepf 0.08; wait ()
    | _, status -> status
  in
  let status =
    match wait () with
    | status -> status
    | exception exn ->
      (try Unix.kill pid Sys.sigterm with Unix.Unix_error (ESRCH, _, _) -> ());
      ignore (waitpid [] pid);
      raise exn
  in
  Progress.events progress;
  match status with
  | WEXITED 0 -> Progress.require_complete progress
  | WEXITED code -> Validation.fail "Vivado exited with status %d; see %s" code log
  | WSIGNALED signal | WSTOPPED signal ->
    Validation.fail "Vivado was interrupted (OCaml signal %d); see %s" signal log

let run ~directory ~progress ~tool ~ooc ~part ~top ~xdc ~profile ~resume endpoint =
  Files.write (Filename.concat directory "run.tcl") (script ~ooc ~part ~top ~xdc ~profile ~resume endpoint);
  launch directory progress tool.program;
  let final, delivered =
    match endpoint, resume with
    | Flow.Rtl, _ -> assert false
    | Synth, _ -> Post_synth, checkpoint_file Post_synth :: reports Post_synth
    | (Implement | Bitstream), Some Post_route ->
      Post_route, checkpoint_file Post_route :: reports Post_route
    | (Implement | Bitstream), Some Post_synth ->
      Post_route, checkpoint_file Post_synth :: checkpoint_file Post_route :: reports Post_route
    | (Implement | Bitstream), None ->
      Post_route,
      [ checkpoint_file Post_synth; checkpoint_file Post_route ] @ reports Post_synth @ reports Post_route
  in
  let artifacts =
    [ "run.tcl"; "vivado.log"; "vivado-version.txt"; "vivado-events.tsv" ]
    @ delivered
    @ if endpoint = Flow.Bitstream then [ "design.bit" ] else []
  in
  List.iter (Files.require_artifact directory) artifacts;
  let evidence, drc_metrics =
    Reports.evidence directory ~hierarchy_report:(hierarchy final)
      ~timing_report:(timing final) ~samples:(samples final)
  in
  Files.atomic_json directory "evidence.json" evidence;
  let metrics =
    Reports.utilization directory (utilization final) @ Reports.timing directory (timing final)
    @ drc_metrics
  in
  "evidence.json" :: artifacts, metrics
