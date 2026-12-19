#298 "docs/brr-lwd/index.mld"
                                 
open Lwd_infix
open Brr_lwd

type task = { name : string ; done_ : bool Lwd.var}

type tasks = task Lwd_table.t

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

#310 "docs/brr-lwd/index.mld"
                           
let tasks_el (tasks : tasks) =
  let tasks_el =
    Lwd_table.map_reduce
      (fun _row task -> Lwd_seq.element (task_el task))
      Lwd_seq.monoid tasks
  in
  Elwd.ul [ `S (Lwd_seq.lift tasks_el) ]

#325 "docs/brr-lwd/index.mld"
                           
let adder tasks =
  let el = Brr.El.input ~at:[Brr.At.type' (Jstr.v "text")] () in
  let submit =
    Brr.El.input
      ~at:[Brr.At.type' (Jstr.v "button") ; Brr.At.value (Jstr.v "Submit")] ()
  in
  let _ : Brr.Ev.listener =
    Brr.Ev.listen Brr.Ev.click (fun _ev ->
      let name = Jstr.to_string (Brr.El.prop Brr.El.Prop.value el) in
      Lwd_table.append' tasks { name; done_ = Lwd.var false })
      (Brr.El.as_target submit)
  in
  Brr.El.div [el; submit]

#345 "docs/brr-lwd/index.mld"
                           
let cleaner tasks =
  let button = Brr.El.button [Brr.El.txt' "Garbage-collect tasks"] in
  let rec clean = function
    | None -> ()
    | Some row ->
        let next = Lwd_table.next row in
        (match Lwd_table.get row with
         | Some task when Lwd.peek task.done_ -> Lwd_table.remove row
         | _ -> ());
        clean next
  in
  let _ : Brr.Ev.listener =
    Brr.Ev.listen Brr.Ev.click
      (fun _ev -> clean (Lwd_table.first tasks))
      (Brr.El.as_target button)
  in
  button

#367 "docs/brr-lwd/index.mld"
                           
let tasks : tasks = Lwd_table.make ()

let () =
  let tasks_el = tasks_el tasks in
  let adder = adder tasks in
  let cleaner = cleaner tasks in
  let main_element = Elwd.div [`R tasks_el; `P adder; `P cleaner] in
  let body = Brr.G.document |> Brr.Document.body in
  let _root = Elwd.append_child body main_element in
  ()

