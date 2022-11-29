open React
open ReactiveData

let () =
  let retain =
    match Sys.argv with
    | [|_|] -> false
    | [|_; "retain"|] -> true
    | _ -> Printf.eprintf "usage: %s [retain]\n" Sys.argv.(0); exit 1
  in
  let l, h = RList.create [] in
  let e, _ = E.create () in
  let _ =
    let s = RList.map print_endline l in
    if retain then ignore (E.retain e (fun () -> ignore s))
  in
  Gc.full_major ();
  ignore (E.equal e e); (* [ignore e], [ignore (e==e)] are optimized out. *)
  RList.cons "x" h
