module Device : sig
  type t = { part : string }
end

module Clock : sig
  (** A primary clock on a scalar top-level input, with period in nanoseconds. *)
  type t = { port : string; period_ns : float }
end

module Constraints : sig
  (** Project-relative XDC files read in order, after declared primary clocks. *)
  type t = { xdc : string list; clocks : Clock.t list }

  val empty : t
end

module Design : sig
  (** The runner supplies a fresh hierarchical scope. Return a circuit named [top]
      and use that scope (or its descendants) to register hierarchical children. *)
  type t =
    { top : string
    ; create : scope:Hardcaml.Scope.t -> Hardcaml.Circuit.t
    }
end

module Ip : sig
  type t = { id : string; library : string; directory : string }
end

module Board : sig
  type t = { id : string; device : Device.t; directory : string }
end

module Image : sig
  type t =
    { id : string
    ; board : string
    ; design : Design.t
    ; directory : string
    ; constraints : Constraints.t
    ; uses : string list
    }
end

module Synthesis : sig
  type t =
    { id : string
    ; device : Device.t
    ; design : Design.t
    ; directory : string
    ; constraints : Constraints.t
    ; uses : string list
    }
end

module Catalog : sig
  type t =
    { executable : string
    ; ip : Ip.t list
    ; boards : Board.t list
    ; images : Image.t list
    ; synthesis : Synthesis.t list
    }

  (** Validate declaration syntax and references, without filesystem access or elaboration. *)
  val validate : t -> (unit, string) result

  (** Validate and encode the version-1 static catalog. *)
  val to_json : t -> (Yojson.Safe.t, string) result
end

module Cli : sig
  (** Run in the project root. [argv] includes the program name and defaults to
      [Sys.argv]. Returns a process exit status. *)
  val run : ?argv:string array -> Catalog.t -> int

  (** Run with [Sys.argv] and exit. *)
  val main : Catalog.t -> unit
end
