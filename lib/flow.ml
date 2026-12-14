type kind = Image | Synthesis
type endpoint = Rtl | Synth | Implement | Bitstream
type stage = Emit | Synthesize | Opt | Place | Route | Checks | Write_bitstream

let kind_id = function Image -> "image" | Synthesis -> "synthesis"

let endpoint_id = function
  | Rtl -> "rtl"
  | Synth -> "synth"
  | Implement -> "implement"
  | Bitstream -> "bitstream"

let stage_info = function
  | Emit -> "rtl", "Generate RTL", Rtl
  | Synthesize -> "synth", "Synthesis", Synth
  | Opt -> "opt", "Optimize", Implement
  | Place -> "place", "Place", Implement
  | Route -> "route", "Route", Implement
  | Checks -> "checks", "Implementation checks", Implement
  | Write_bitstream -> "bitstream", "Write bitstream", Bitstream

let stage_id stage = let id, _, _ = stage_info stage in id

let stages = function
  | Rtl -> [ Emit ]
  | Synth -> [ Emit; Synthesize ]
  | Implement -> [ Emit; Synthesize; Opt; Place; Route; Checks ]
  | Bitstream -> [ Emit; Synthesize; Opt; Place; Route; Checks; Write_bitstream ]

let terminal = function Image -> Bitstream | Synthesis -> Synth
