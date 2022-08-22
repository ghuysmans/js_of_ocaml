(* Js_of_ocaml
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2020 Hugo Heuzard
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

open Js_of_ocaml_compiler.Stdlib
open Js_of_ocaml_compiler.Source_map

let input_lines file =
  let rec loop acc ic =
    match input_line ic with
    | line -> loop (line :: acc) ic
    | exception End_of_file -> List.rev acc
  in
  let ic = open_in file in
  let lines = loop [] ic in
  close_in ic;
  lines

(* TODO move to compiler/lib/source_map.ml *)

module Mapping_index = Set.Make (struct
  type t = map
  let proj t = t.gen_line, t.gen_col
  let compare t t' = Stdlib.compare (proj t) (proj t')
end)

let index t =
  Mapping_index.of_list t.mappings

let lookup ~gen_line ~gen_col i =
  let dummy =
    {
      gen_line;
      gen_col;
      ori_source = 0;
      ori_line = 0;
      ori_col = 0;
      ori_name = None
    }
  in
  match Mapping_index.find_opt dummy i with
  | Some m -> Some (`At m)
  | None ->
    let before, _, after = Mapping_index.split dummy i in
    match Mapping_index.(max_elt_opt before, min_elt_opt after) with
    | None, None -> None
    | Some a, None -> Some (`After a)
    | None, Some b -> Some (`Before b)
    | Some a, Some b -> Some (`Between (a, b))

type ('l, 'c) loc =
  { source : string
  ; line : 'l
  ; col : 'c
  }

type single_loc = (int, int) loc

let show_single_loc {source; line; col} =
  Printf.sprintf "%s:%d:%d" source line col

type range =
  | At of single_loc
  | After of single_loc
  | Before of single_loc
  | At_line of (int, int * int) loc
  | Between of (int * int, int * int) loc
  | Either of single_loc * single_loc

let show_range = function
  | At p -> show_single_loc p
  | After p -> "after " ^ show_single_loc p
  | Before p -> "before " ^ show_single_loc p
  | Either (p, q) -> show_single_loc p ^ " || " ^ show_single_loc q
  | At_line p ->
    Printf.sprintf "%s:%d:%d-%d"
      p.source
      p.line
      (fst p.col) (snd p.col)
  | Between p ->
    (*
    Printf.sprintf "%s:%d:%d->%d:%d"
      p.source
      (fst p.line) (fst p.col)
      (snd p.line) (snd p.col)
    *)
    Printf.sprintf "%s:%d-%d:%d-%d"
      p.source
      (fst p.line) (snd p.line)
      (fst p.col) (snd p.col)

let summarize ?(prefix="") t o =
  Option.map ~f:(fun r ->
    let src i =
      let s = List.nth t.sources i in (* FIXME *)
      String.drop_prefix ~prefix s |>
      Option.value ~default:s
    in
    let f m = {source = src m.ori_source; line = m.ori_line; col = m.ori_col} in
    match r with
    | `At m -> At (f m)
    | `After a -> After (f a)
    | `Before b -> Before (f b)
    | `Between (a, b) ->
      if a.ori_source = b.ori_source then
        if a.ori_line = b.ori_line then
          At_line {
            source = src a.ori_source;
            line = a.ori_line;
            col = a.ori_col, b.ori_col
          }
        else
          Between {
            source = src a.ori_source;
            line = a.ori_line, b.ori_line;
            col = a.ori_col, b.ori_col;
          }
      else
        Either (f a, f b)
  ) o

let parse_loc line =
  let make source l c =
    match int_of_string_opt l, int_of_string_opt c with
    | None, _ -> Error "missing line"
    | _, None -> Error "missing column"
    | Some line, Some col -> Ok {source; line; col}
  in
  match%pcre line with
  | {|^(?<f>.*):(?<l>[0-9]+):(?<c>[0-9]+)$|} ->
    (* terse syntax *)
    make f l c
  | {|^ *at (?<name>[^(]+) \((?<f>[^:]+):(?<l>[0-9]+):(?<c>[0-9]+)\)$|} ->
    (* Chrome *)
    ignore name;
    make f l c
  | {|^(?<cur>>| )[	](?<name>[^[]+) \[(?<f>[^]]+)\] Line (?<l>[0-9]+)[	]Script$|} ->
    (* Visual Studio *)
    ignore (cur, name);
    make f l "1"
  | _ ->
    Error "unrecognized syntax"

let () =
  let file, op =
    match Sys.argv with
    | [| _; f |] -> f, `Translate
    | _ ->
      Printf.eprintf "usage: %s app.js\n" Sys.argv.(0);
      exit 1
  in
  let lines =
    input_lines file
    |> List.filter_map ~f:(String.drop_prefix ~prefix:"//# sourceMappingURL=")
  in
  let content =
    match lines with
    | [ line ] -> (
        match String.drop_prefix ~prefix:"data:application/json;base64," line with
        | None ->
          let map = Filename.(concat (dirname file) line) in
          String.concat ~sep:"\n" (input_lines map)
        | Some base64 -> Js_of_ocaml_compiler.Base64.decode_exn base64)
    | _ -> failwith "unable to find sourcemap"
  in
  let sm = Js_of_ocaml_compiler.Source_map_io.of_string content in
  let prefix =
    List.fold_left
      ~f:Filename.concat
      ~init:(Sys.getcwd ())
      ["_build"; "default"]
  in
  let rec translate i =
    match read_line () with
    | "" -> translate i
    | l ->
      match parse_loc l with
      | Error e -> Printf.eprintf "%s\n%!" e; translate i
      | Ok {source; line = gen_line; col = gen_col} ->
        ignore source; (* FIXME *)
        lookup ~gen_line ~gen_col i |>
          summarize ~prefix sm |>
          Option.map ~f:show_range |>
          Option.value ~default:"not found" |>
          Printf.printf "%s\n%!";
        translate i
  in
  match op with
  | `Translate ->
    try
      translate (index sm)
    with End_of_file ->
      ()
