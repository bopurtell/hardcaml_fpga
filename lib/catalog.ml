open Declarations

type t =
  { executable : string
  ; ip : Ip.t list
  ; boards : Board.t list
  ; images : Image.t list
  ; synthesis : Synthesis.t list
  }

let validate_constraints context ({ xdc; clocks } : Constraints.t) =
  Validation.unique (context ^ " XDC files") xdc;
  Validation.unique (context ^ " clock ports") (List.map (fun (clock : Clock.t) -> clock.port) clocks);
  List.iter (Validation.path (context ^ " XDC file")) xdc;
  List.iter
    (fun ({ port; period_ns } : Clock.t) ->
      Validation.verilog_identifier (context ^ " clock port") port;
      if not (Float.is_finite period_ns && period_ns > 0.) then
        Validation.fail "%s: clock %S must have a positive finite period" context port)
    clocks

let validate_exn { executable; ip; boards; images; synthesis } =
  Validation.path "catalog executable" executable;
  let ip_ids = List.map (fun (item : Ip.t) -> item.id) ip in
  let board_ids = List.map (fun (item : Board.t) -> item.id) boards in
  Validation.unique "IP ids" ip_ids;
  Validation.unique "board ids" board_ids;
  Validation.unique "image ids" (List.map (fun (item : Image.t) -> item.id) images);
  Validation.unique "synthesis ids" (List.map (fun (item : Synthesis.t) -> item.id) synthesis);
  let validate_design context (design : Design.t) directory constraints uses =
    Validation.verilog_identifier (context ^ " top") design.top;
    Validation.directory (context ^ " directory") directory;
    validate_constraints context constraints;
    Validation.unique (context ^ " uses") uses;
    List.iter (Validation.require_reference ~context ~kind:"IP" ip_ids) uses
  in
  List.iter
    (fun ({ id; library; directory } : Ip.t) ->
      Validation.token "IP id" id;
      Validation.token ("IP " ^ id ^ " library") library;
      Validation.directory ("IP " ^ id ^ " directory") directory)
    ip;
  List.iter
    (fun ({ id; device; directory } : Board.t) ->
      Validation.token "board id" id;
      Validation.token ("board " ^ id ^ " part") device.part;
      Validation.directory ("board " ^ id ^ " directory") directory)
    boards;
  List.iter
    (fun ({ id; board; design; directory; constraints; uses } : Image.t) ->
      let context = "image " ^ id in
      Validation.token "image id" id;
      Validation.require_reference ~context ~kind:"board" board_ids board;
      validate_design context design directory constraints uses)
    images;
  List.iter
    (fun ({ id; device; design; directory; constraints; uses } : Synthesis.t) ->
      let context = "synthesis " ^ id in
      Validation.token "synthesis id" id;
      Validation.token (context ^ " part") device.part;
      validate_design context design directory constraints uses)
    synthesis

let validate catalog =
  match validate_exn catalog with
  | () -> Ok ()
  | exception Validation.Error message -> Error message

let to_json ({ executable; ip; boards; images; synthesis } as catalog) =
  let string key value = key, `String value in
  let strings key values = key, `List (List.map (fun value -> `String value) values) in
  let objects key convert values =
    key, `List (List.map (fun value -> `Assoc (convert value)) values)
  in
  let ip_fields ({ id; library; directory } : Ip.t) =
    [ string "id" id; string "library" library; string "directory" directory ]
  in
  let board_fields ({ id; device; directory } : Board.t) =
    [ string "id" id; string "part" device.part; string "directory" directory ]
  in
  let image_fields ({ id; board; design; directory; constraints; uses } : Image.t) =
    [ string "id" id
    ; string "board" board
    ; string "top" design.top
    ; string "directory" directory
    ; strings "constraints" constraints.xdc
    ; strings "uses" uses
    ]
  in
  let synthesis_fields ({ id; device; design; directory; uses; _ } : Synthesis.t) =
    [ string "id" id
    ; string "part" device.part
    ; string "top" design.top
    ; string "directory" directory
    ; strings "uses" uses
    ]
  in
  match validate catalog with
  | Error _ as error -> error
  | Ok () ->
    Ok
      (`Assoc
         [ "schema_version", `Int 1
         ; string "executable" executable
         ; objects "profiles"
             (fun (profile : Profile.t) -> [ string "id" profile.id; string "label" profile.label ])
             Profile.all
         ; objects "flows"
             (fun kind ->
               [ string "kind" (Flow.kind_id kind)
               ; objects "stages"
                   (fun stage ->
                     let id, label, through = Flow.stage_info stage in
                     [ string "id" id; string "label" label
                     ; string "through" (Flow.endpoint_id through) ])
                   (Flow.stages (Flow.terminal kind))
               ])
             [ Flow.Image; Flow.Synthesis ]
         ; objects "ip" ip_fields ip
         ; objects "boards" board_fields boards
         ; objects "images" image_fields images
         ; objects "synthesis" synthesis_fields synthesis
         ]
       : Yojson.Safe.t)
