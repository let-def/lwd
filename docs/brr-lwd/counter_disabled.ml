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

#114 "docs/brr-lwd/index.mld"
                              
let increment_button =
  let handler =
    Elwd.handler Brr.Ev.click (fun _ev -> Lwd.update ((+) 1) counter)
  in
  Elwd.button ~ev:[ `P handler ] [ `P (Brr.El.txt' "+") ]


let decrement_button =
  let handler =
    Elwd.handler Brr.Ev.click (fun _ev -> Lwd.update (fun x -> x - 1) counter)
  in
  let disabled =
    let$ value = reactive_counter in
    Lwd_seq.element (Elwd.P (Brr.El.Prop.bool (Jstr.v "disabled"), value = 0))
  in
  Elwd.button ~pr:[ `S disabled ] ~ev:[ `P handler ] [ `P (Brr.El.txt' "-") ]

#140 "docs/brr-lwd/index.mld"
                             
let main_element =
  Elwd.div [`R increment_button; `R decrement_button; `R counter_el]

#96 "docs/brr-lwd/index.mld"
                       
let () =
  let body = Brr.G.document |> Brr.Document.body in
  let _root = Elwd.append_child body main_element in
  ()

