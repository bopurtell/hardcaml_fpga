exception Error of string

let fail format = Printf.ksprintf (fun message -> raise (Error message)) format

let letter = function
  | 'a' .. 'z' | 'A' .. 'Z' -> true
  | _ -> false

let digit = function
  | '0' .. '9' -> true
  | _ -> false

let alphanumeric c = letter c || digit c

let token context value =
  let valid c = alphanumeric c || c = '_' || c = '-' || c = '.' in
  if value = "" || not (alphanumeric value.[0] && String.for_all valid value) then
    fail "%s: invalid identifier %S" context value

let verilog_identifier context value =
  let first c = letter c || c = '_' in
  let valid c = first c || digit c || c = '$' in
  if
    value = ""
    || not (first value.[0] && String.for_all valid value)
    || List.mem value Hardcaml.Reserved_words.verilog
  then
    fail "%s: invalid Verilog identifier %S" context value

let path_components context path =
  let pieces = String.split_on_char '/' path in
  let forbidden c = c < ' ' || c = '\127' || c = '\\' in
  if
    String.exists forbidden path
    || List.exists (function "" | "." | ".." -> true | _ -> false) pieces
  then fail "%s: expected a project-relative path without traversal, got %S" context path;
  pieces

let path context value = ignore (path_components context value)

let directory context value = if value <> "." then path context value

let unique context keys =
  let seen = Hashtbl.create (List.length keys) in
  List.iter
    (fun key ->
      if Hashtbl.mem seen key then fail "%s: duplicate %S" context key;
      Hashtbl.add seen key ())
    keys

let require_reference ~context ~kind keys key =
  if not (List.mem key keys) then fail "%s: unknown %s %S" context kind key
