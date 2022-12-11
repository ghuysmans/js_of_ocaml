open Js_of_ocaml
open Js_of_ocaml_tyxml.Tyxml_js
open ReactiveData
open Html
open Dom_html
open Webtest.Suite

let retain wrapper =
  let l, h = RList.create [] in
  let ul = R.Html.ul (RList.map (fun x -> li [txt x]) l) in
  ignore @@ document##.body##appendChild (To_dom.of_node ul);
  let counter = ref 1 in
  let f () =
    RList.cons (string_of_int !counter) h;
    let len = (To_dom.of_ul ul)##.childNodes##.length in
    assert_equal ~label:"children" ~printer:string_of_int !counter len;
    if !counter > 3 then wrapper Async.noop;
    incr counter
  in
  ignore @@ Dom_html.window##setInterval (Js.wrap_callback f) 3000.

let suite =
  "browser_suite" >::: [
    "retain" >:~ retain;
  ]

let () = Webtest_js.Runner.setup suite
