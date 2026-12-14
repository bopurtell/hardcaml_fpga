type t =
  { id : string
  ; label : string
  ; synth : string
  ; opt : string
  ; place : string
  ; route : string
  }

let all =
  [ { id = "default"; label = "Vivado defaults"
    ; synth = "Default"; opt = "Default"; place = "Default"; route = "Default" }
  ; { id = "area"; label = "Area optimized"
    ; synth = "AreaOptimized_high"; opt = "ExploreArea"
    ; place = "Default"; route = "Default" }
  ; { id = "performance"; label = "Timing performance"
    ; synth = "PerformanceOptimized"; opt = "Explore"
    ; place = "ExtraNetDelay_high"; route = "Explore" }
  ]

let find id =
  match List.find_opt (fun profile -> profile.id = id) all with
  | Some profile -> profile
  | None -> Validation.fail "unknown Vivado profile %S" id

let strategy { id; label = _; synth; opt; place; route } =
  [ id; synth; opt; place; route ]
