open Geo

(* Code de la Section 4 du projet. *)

type instruction =
  Move of transformation
| Repeat of int * program
| Either of program * program 
and program = instruction list

let is_deterministic (prog : program) : bool =
  List.for_all (fun
    |Either _ -> false
    | _ -> true
  ) prog

let unfold_repeat (prog : program) : program =
  List.flatten (List.map (fun
  | Repeat (n, sub_prog) -> List.init n (fun _ -> unfold_repeat sub_prog)
  | other -> [other]
  ) prog)

  let rundet (prog : program) (p : point) : point list =
    let rec aux (pos : point) (prog : program) : point list =
      match prog with
      | [] -> [pos]
      | Move t :: rest -> let new_pos = transform t pos in new_pos :: aux new_pos rest
      | Repeat (n, sub_prog) :: rest -> 
          let repeated_points = List.flatten (List.init n (fun  -> aux pos subprog)) in
          let last_pos = List.hd (List.rev repeated_points) in
          repeated_points @ aux last_pos rest
      | Either  :: _ -> failwith "run_det ne devrait pas rencontrer Either"
    in
    aux p prog

let target_reached_det (prog : program) (p : point) (target : rectangle) : bool =
  let final_pos = List.hd (List.rev (run_det prog p)) in
  in_rectangle target final_pos
  
let run (prog : program) (p : point) : point list =
  failwith "À compléter"

let all_choices (prog : program) : program list =
  failwith "À compléter"

let target_reached (prog : program) (p : point) (r : rectangle) : bool =
  failwith "À compléter"
