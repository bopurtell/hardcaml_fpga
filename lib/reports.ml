let finite_number text =
  match float_of_string_opt text with
  | Some value when Float.is_finite value -> Some value
  | _ -> None

let without_footnote text =
  let rec end_index i =
    if i > 0 && text.[i - 1] = '*' then end_index (i - 1) else i
  in
  String.sub text 0 (end_index (String.length text)) |> String.trim

let utilization directory name =
  let rows =
    Files.read_lines (Filename.concat directory name)
    |> List.filter_map (fun line ->
      match String.split_on_char '|' (String.trim line) with
      | "" :: label :: used :: _ ->
        Option.map (fun value -> without_footnote (String.trim label), value)
          (finite_number (String.trim used))
      | _ -> None)
  in
  let lookup key labels convert =
    let used = List.find_map (fun label -> List.assoc_opt label rows) labels in
    Option.bind used (fun value -> Option.map (fun metric -> key, metric) (convert value))
  in
  let count value =
    if value >= 0. && value < float_of_int max_int && Float.is_integer value
    then Some (`Int (int_of_float value))
    else None
  in
  let tiles value = if value >= 0. then Some (`Float value) else None in
  List.filter_map Fun.id
    [ lookup "lut" [ "Slice LUTs"; "CLB LUTs"; "LUTs" ] count
    ; lookup "ff"
        [ "Register as Flip Flop"; "CLB Flip Flops"; "Slice Registers"; "CLB Registers"; "Registers" ]
        count
    ; lookup "bram" [ "Block RAM Tile"; "Block RAM Tiles" ] tiles
    ; lookup "dsp" [ "DSPs"; "DSP Slices"; "DSP Blocks" ] count
    ]

let words line =
  String.map (function '\t' -> ' ' | c -> c) line
  |> String.split_on_char ' '
  |> List.filter (fun word -> word <> "")

let timing directory name =
  let lines = Files.read_lines (Filename.concat directory name) in
  let separator word = String.for_all (( = ) '-') word in
  let rec after_heading = function
    | [] -> []
    | line :: remaining ->
      if String.starts_with ~prefix:"| Design Timing Summary" (String.trim line)
      then remaining
      else after_heading remaining
  in
  let rec after_columns = function
    | [] -> []
    | line :: remaining ->
      (match words line with
       | "WNS(ns)" :: "TNS(ns)" :: _ -> remaining
       | [ "|"; word ] when separator word -> after_columns remaining
       | "|" :: _ -> []
       | _ -> after_columns remaining)
  in
  let rec values = function
    | [] -> []
    | line :: remaining ->
      (match words line with
       | [] -> values remaining
       | first :: _ when separator first -> values remaining
       | wns :: tns :: rest ->
         let hold =
           match rest with
           | _failing :: _total :: whs :: ths :: _ -> [ "whs_ns", whs; "ths_ns", ths ]
           | _ -> []
         in
         List.filter_map
           (fun (key, field) -> Option.map (fun value -> key, `Float value) (finite_number field))
           ([ "wns_ns", wns; "tns_ns", tns ] @ hold)
       | _ -> [])
  in
  after_heading lines |> after_columns |> values

let take count list = List.filteri (fun i _ -> i < count) list

let measured field text =
  Option.map (fun value -> field, `Float value) (finite_number text)

let nonnegative field text =
  match measured field text with
  | Some (_, `Float value) as metric when value >= 0. -> metric
  | _ -> None

let hierarchy directory name =
  let table_fields line =
    match String.split_on_char '|' line with
    | "" :: fields -> Some fields
    | _ -> None
  in
  let labels =
    [ "lut", [ "Total LUTs"; "Slice LUTs"; "CLB LUTs" ]
    ; "ff", [ "FFs"; "Flip Flops"; "Registers" ]
    ; "ramb36", [ "RAMB36"; "RAMB36/FIFO"; "RAMB36/FIFO*" ]
    ; "ramb18", [ "RAMB18"; "RAMB18*" ]
    ; "bram", [ "Block RAM Tile"; "Block RAM Tiles" ]
    ; "dsp", [ "DSP Blocks"; "DSPs"; "DSP Slices" ]
    ]
  in
  let rec rows budget parents indices lines =
    match budget, lines with
    | 0, _ | _, [] -> []
    | _, line :: rest ->
      (match table_fields line with
       | Some (instance :: fields) when String.trim instance = "Instance" ->
         let headers = List.map String.trim fields in
         let indices =
           List.filter_map
             (fun (key, names) ->
               List.find_index (fun header -> List.mem header names) headers
               |> Option.map (fun index -> key, index))
             labels
         in
         rows budget [] indices rest
       | Some (instance :: fields) when indices <> [] ->
         let rec leading_spaces i =
           if i < String.length instance && instance.[i] = ' ' then leading_spaces (i + 1) else i
         in
         let indent = leading_spaces 0 in
         let instance = String.trim instance in
         let parents = List.filter (fun (level, _) -> level < indent) parents in
         let name = String.concat "/" (List.map snd (List.rev parents) @ [ instance ]) in
         let values =
           List.filter_map
             (fun (field, index) ->
               Option.bind (List.nth_opt fields index)
                 (fun value -> nonnegative field (String.trim value)))
             indices
         in
         let bram =
           match List.assoc_opt "bram" values, List.assoc_opt "ramb36" values, List.assoc_opt "ramb18" values with
           | None, Some (`Float full), Some (`Float half) -> [ "bram", `Float (full +. (half /. 2.)) ]
           | _ -> []
         in
         let metrics = List.filter (fun (key, _) -> key <> "ramb36" && key <> "ramb18") values @ bram in
         if instance = "" || values = [] then rows budget parents indices rest
         else
           `Assoc (("name", `String name) :: metrics)
           :: rows (budget - 1) ((indent, instance) :: parents) indices rest
       | _ -> rows budget parents indices rest)
  in
  rows 100 [] [] (Files.read_lines (Filename.concat directory name))

let decode field =
  let length = String.length field in
  if length mod 2 <> 0 then Validation.fail "invalid Vivado evidence encoding";
  String.init (length / 2) (fun i ->
    match int_of_string_opt ("0x" ^ String.sub field (i * 2) 2) with
    | Some code -> Char.chr code
    | None -> Validation.fail "invalid Vivado evidence encoding")

let evidence directory ~hierarchy_report ~samples =
  let add fields entries = if fields = [] then entries else `Assoc fields :: entries in
  let lines = Files.read_lines (Filename.concat directory samples) in
  let clocks, paths, drc =
    List.fold_left
      (fun (clocks, paths, drc) line ->
        match String.split_on_char '\t' line with
        | [ "clock"; name; period ] ->
          let clock =
            match finite_number period with
            | Some period when period > 0. -> [ "name", `String (decode name); "period_ns", `Float period ]
            | _ -> []
          in
          add clock clocks, paths, drc
        | [ "path"; ("max" | "min" as delay_type); source; destination; slack ] ->
          let path =
            match measured "slack_ns" slack with
            | Some slack when source <> "" && destination <> "" ->
              [ "from", `String (decode source); "to", `String (decode destination)
              ; "delay_type", `String delay_type; slack ]
            | _ -> []
          in
          clocks, add path paths, drc
        | [ "drc"; errors; warnings ] ->
          let count field text =
            match int_of_string_opt text with
            | Some count when count >= 0 -> Some (field, `Int count)
            | _ -> None
          in
          clocks, paths, List.filter_map Fun.id
            [ count "drc_errors" errors; count "drc_warnings" warnings ]
        | [ "schema"; "1" ] -> clocks, paths, drc
        | _ -> Validation.fail "malformed Vivado evidence row %S" line)
      ([], [], []) lines
  in
  if List.nth_opt lines 0 <> Some "schema\t1" then Validation.fail "missing Vivado evidence header";
  `Assoc
    [ "clocks", `List (List.rev clocks |> take 100)
    ; "paths", `List (List.rev paths |> take 40)
    ; "hierarchy", `List (hierarchy directory hierarchy_report)
    ],
  drc
