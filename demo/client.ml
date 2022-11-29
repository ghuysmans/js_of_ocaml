open Js_of_ocaml
open Js_of_ocaml_tyxml.Tyxml_js
open ReactiveData
open Html

let l, h = RList.create []

let app =
  let out = l |> RList.map (fun x -> li [txt x]) |> R.Html.ul in
  let counter = ref 0 in
  div [
    button [txt "add"] ~a:[a_onclick (fun _ ->
      RList.cons (string_of_int !counter) h;
      incr counter;
      false
    )];
    out;
  ]


let _ =
  let open Dom_html in
  Dom_events.listen document Event.domContentLoaded (fun _ _ ->
    ignore @@ document##.body##appendChild (To_dom.of_node app);
    true
  )
