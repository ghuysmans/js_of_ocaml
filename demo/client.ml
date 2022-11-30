open Js_of_ocaml
open Js_of_ocaml_tyxml.Tyxml_js
open ReactiveData
open Html
open Dom_html

let l, h = RList.create []

let _ =
  Dom_events.listen document Event.domContentLoaded (fun _ _ ->
    let status = span [txt "please wait..."] in
    let show ~color html =
      let st_e = To_dom.of_span status in
      st_e##.innerHTML := Js.string html;
      st_e##.style##.color := Js.string color
    in
    let ul = R.Html.ul (RList.map (fun x -> li [txt x]) l) in
    let app = div [status; ul] in
    ignore @@ document##.body##appendChild (To_dom.of_node app);
    let counter = ref 1 in
    let f () =
      RList.cons (string_of_int !counter) h;
      let len = (To_dom.of_ul ul)##.childNodes##.length in
      if !counter <> len then
        show ~color:"red" (Printf.sprintf "fail: %d &ne; %d" !counter len)
      else if !counter > 3 then
        show ~color:"green" "pass";
      incr counter
    in
    ignore @@ Dom_html.window##setInterval (Js.wrap_callback f) 3000.;
    true
  )
