#19 "docs/brr-lwd/index.mld"
                     
let counter = Lwd.var 0

#30 "docs/brr-lwd/index.mld"
                        
open Lwd_infix
open Brr_lwd

let reactive_counter = Lwd.get counter

let counter_el =
  let txt : Brr.El.t Lwd.t =
    let$ current_value : int = reactive_counter in
    Brr.El.txt' (string_of_int current_value)
  in
  Elwd.div [`R txt]

#65 "docs/brr-lwd/index.mld"
                             
let increment_button =
  let button = Brr.El.button [Brr.El.txt' "+"] in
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

#85 "docs/brr-lwd/index.mld"
                          
let main_element =
  Elwd.div [`P increment_button; `P decrement_button; `R counter_el]

#96 "docs/brr-lwd/index.mld"
                       
let () =
  let body = Brr.G.document |> Brr.Document.body in
  let _root = Elwd.append_child body main_element in
  ()

