#19 "index.mld"
        
let counter = Lwd.var 0

#30 "index.mld"
        
open Lwd_infix
open Brr_lwd

let reactive_counter = Lwd.get counter

let counter_el =
  let txt : Brr.El.t Lwd.t =
    let$ current_value : int = reactive_counter in
    Brr.El.txt' (string_of_int current_value)
  in
  Elwd.div [`R txt]

#65 "index.mld"
        
let increment_button =
  let button = Brr.El.button [Brr.El.txt' "Plus"] in
  let _unlisten = Brr.Ev.(listen click) (fun _ev ->
    Lwd.update ((+) 1) counter) (Brr.El.as_target button)
  in
  button

let decrement_button =
  let button = Brr.El.button [Brr.El.txt' "-"] in
  let _unlisten = Brr.Ev.(listen click) (fun _ev ->
    Lwd.update (fun x -> x - 1) counter) (Brr.El.as_target button)
  in
  button

#85 "index.mld"
        
let main_element =
  Elwd.div [`P increment_button; `P decrement_button; `R counter_el]

#96 "index.mld"
        
let () =
  let body = Brr.G.document |> Brr.Document.body in
  let _root = Elwd.append_child body main_element in
  ()

#104 "index.mld"
        
(* module State : sig
  type t

  val v : int -> t
  val increment : t -> unit
  val decrement : t -> unit
  val r : t -> int Lwd.t
end = struct
  type t = int Lwd.var

  let v i = Lwd.var i
  let increment i = Lwd.update ((+) 1)
  let decrement i = Lwd.update ((-) 1)
  let r v = Lwd.get v
end *)

