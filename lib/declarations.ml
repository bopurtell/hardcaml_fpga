module Device = struct
  type t = { part : string }
end

module Clock = struct
  type t = { port : string; period_ns : float }
end

module Constraints = struct
  type t = { xdc : string list; clocks : Clock.t list }

  let empty = { xdc = []; clocks = [] }
end

module Design = struct
  type t =
    { top : string
    ; create : scope:Hardcaml.Scope.t -> Hardcaml.Circuit.t
    }
end

module Ip = struct
  type t = { id : string; library : string; directory : string }
end

module Board = struct
  type t = { id : string; device : Device.t; directory : string }
end

module Image = struct
  type t =
    { id : string
    ; board : string
    ; design : Design.t
    ; directory : string
    ; constraints : Constraints.t
    ; uses : string list
    }
end

module Synthesis = struct
  type t =
    { id : string
    ; device : Device.t
    ; design : Design.t
    ; directory : string
    ; constraints : Constraints.t
    ; uses : string list
    }
end
