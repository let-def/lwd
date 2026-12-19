#178 "docs/brr-lwd/index.mld"
                     
open Lwd_infix
open Brr_lwd

type task = { name : string ; done_ : bool Lwd.var}

type tasks = task Lwd_seq.t Lwd.var

#197 "docs/brr-lwd/index.mld"
                          
let button task =
  let el =
    Brr.El.input
      ~at:[Brr.At.value (Jstr.v "Mark done") ; Brr.At.type' (Jstr.v "button")]
      ()
  in
  let _ : Brr.Ev.listener =
    Brr.Ev.listen Brr.Ev.click  (fun _ -> Lwd.set task.done_ true) (Brr.El.as_target el)
  in
  el

#214 "docs/brr-lwd/index.mld"
                          
let task_el task =
  let name_el = Brr.El.txt' task.name in
  let button =
    let$ disabled =Lwd.get task.done_ in
    if disabled then Lwd_seq.empty
    else Lwd_seq.element (button task)
  in
  let class' =
    let$ disabled =Lwd.get task.done_ in
    if disabled then
      Lwd_seq.element (Brr.At.class' (Jstr.v "done"))
    else Lwd_seq.empty
  in
  Elwd.li ~at:[`S class'] [`P name_el ; `S button]

#237 "docs/brr-lwd/index.mld"
                     
let tasks_el (tasks : tasks) =
  let tasks = Lwd.get tasks in
  let tasks_el = Lwd_seq.map task_el tasks in
  let tasks_el = Lwd_seq.lift tasks_el in
  Elwd.ul [ `S tasks_el ]

#250 "docs/brr-lwd/index.mld"
                     
let adder tasks =
  let el = Brr.El.input ~at:[Brr.At.type' (Jstr.v "text")] () in
  let submit = Brr.El.input ~at:[Brr.At.type' (Jstr.v "button") ; Brr.At.value (Jstr.v "Submit")] () in
  let _ : Brr.Ev.listener =
    Brr.Ev.listen Brr.Ev.click (fun _ev ->
      let new_task =
        let name = Jstr.to_string (Brr.El.prop Brr.El.Prop.value el) in
        { name; done_ = Lwd.var false }
      in
      Lwd.update
        (fun tasks -> Lwd_seq.concat tasks (Lwd_seq.element new_task))
        tasks
      ) (Brr.El.as_target submit)
  in
  Brr.El.div [el; submit]

#270 "docs/brr-lwd/index.mld"
                     
let tasks : tasks = Lwd.var Lwd_seq.empty

let () =
  let tasks_el = tasks_el tasks in
  let adder = adder tasks in
  let main_element = Elwd.div [`R tasks_el; `P adder] in
  let body = Brr.G.document |> Brr.Document.body in
  let _root = Elwd.append_child body main_element in
  ()

