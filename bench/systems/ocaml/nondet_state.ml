open Effect
open Effect.Deep

type _ Effect.t += Choose : unit -> bool t
type _ Effect.t += Get : unit -> int t
type _ Effect.t += Put : int -> unit t

let rec walk i =
  if i = 0 then perform (Get ())
  else begin
    let b = perform (Choose ()) in
    let s = perform (Get ()) in
    perform (Put (if b then s + i else s + i + i));
    walk (i - 1)
  end

(* The state is a function of the store, so each resumption of Choose sees the state at capture. *)
let with_state (init : int) (f : unit -> int) : int =
  (match f () with
   | x -> (fun _ -> x)
   | effect (Get ()), k -> (fun (s : int) -> continue k s s)
   | effect (Put s), k -> (fun (_ : int) -> continue k () s)) init

let run n =
  match with_state 0 (fun () -> walk n) with
  | x -> x
  | effect (Choose ()), k ->
    let l = continue (Multicont.Deep.clone_continuation k) true in
    l + continue k false

let main () =
  let n = try int_of_string (Sys.argv.(1)) with _ -> 4 in
  Printf.printf "%d\n" (run n)

let _ = main ()
