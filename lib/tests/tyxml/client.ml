open Js_of_ocaml
open Js_of_ocaml_tyxml.Tyxml_js
open ReactiveData
open Html
open Webtest.Suite

let retain wrapper =
  let l, h = RList.create [] in
  let ul = R.Html.ul (RList.map (fun x -> li [txt x]) l) in
  let node = To_dom.of_node ul in
  let f () =
    RList.cons "x" h;
    let len = node##.childNodes##.length in
    wrapper (fun () ->
      assert_equal ~label:"children" ~printer:string_of_int 1 len
    )
  in
  ignore @@ Dom_html.window##setInterval (Js.wrap_callback f) 12000.

let suite =
  "browser_suite" >::: [
    "retain" >:~ retain;
  ]

let () = Webtest_js.Runner.setup suite
