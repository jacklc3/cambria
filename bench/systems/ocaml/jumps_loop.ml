open Effect
open Effect.Deep

type res = Done of int | Jumped of int

type _ Effect.t += Label : unit -> int t
type _ Effect.t += Goto : int -> res t

let run n =
  let counter = ref 0 and i = ref n and acc = ref 0 in
  let body () =
    let top = perform (Label ()) in
    if !i = 0 then Done !acc
    else begin
      acc := !acc + !i;
      i := !i - 1;
      perform (Goto top)
    end in
  match body () with
  | r -> r
  | effect (Goto l), _ -> Jumped l
  | effect (Label ()), k ->
    incr counter;
    let c = !counter in
    let rec jump () =
      match continue (Multicont.Deep.clone_continuation k) c with
      | Jumped d when d = c -> jump ()
      | r -> r in
    jump ()

let main () =
  let n = try int_of_string (Sys.argv.(1)) with _ -> 5 in
  match run n with
  | Done x -> Printf.printf "%d\n" x
  | Jumped _ -> print_endline "unhandled jump"

let _ = main ()
