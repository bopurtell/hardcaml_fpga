open Hardcaml_fpga

let callback_count = ref 0
let counter_width = ref 24

let create ~scope =
  incr callback_count;
  let open Hardcaml in
  let open Signal in
  let child_clock = input "clock" 1 in
  let count = wire !counter_width in
  let next = count +:. 1 in
  assign count (reg (Reg_spec.create () ~clock:child_clock) next);
  let child = Circuit.create_exn ~name:"counter24" [ output "high" (msb count) ] in
  let child_name = Circuit_database.insert (Scope.circuit_database scope) child in
  let clk = input "clk" 1 in
  let instance =
    Instantiation.create () ~name:child_name ~inputs:[ "clock", clk ] ~outputs:[ "high", 1 ]
  in
  Circuit.create_exn ~name:"blink" [ output "led" (Instantiation.output instance "high") ]

let design : Design.t = { top = "blink"; create }
let device : Device.t = { part = "xc7a100tcsg324-1" }
let clocks : Clock.t list = [ { port = "clk"; period_ns = 10. } ]
let board : Board.t = { id = "arty-a7-100t"; device; directory = "." }
let ip : Ip.t = { id = "counter"; library = "fixture"; directory = "test" }

let image xdc : Image.t =
  { id = "blink"
  ; board = board.id
  ; design
  ; directory = "test"
  ; constraints = { clocks; xdc = [ xdc ] }
  ; uses = [ ip.id ]
  }

let synthesis : Synthesis.t =
  { id = "counter"
  ; device
  ; design
  ; directory = "test"
  ; constraints = { clocks; xdc = [] }
  ; uses = [ ip.id ]
  }

let catalog xdc : Catalog.t =
  { executable = "test/smoke.exe"
  ; ip = [ ip ]
  ; boards = [ board ]
  ; images = [ image xdc ]
  ; synthesis = [ synthesis ]
  }
