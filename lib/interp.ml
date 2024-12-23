open Geo

(* Code of the Section 4 of the project. *)

type instruction =
  Move of transformation
| Repeat of int * program
| Either of program * program
and program = instruction list

(* Determine if a program is deterministic: it has no 'Either' instructions. *)
let is_deterministic (prog : program) : bool =
  List.for_all (function
    | Either _ -> false
    | Move _ | Repeat _ -> true
  ) prog

(* Déplie récursivement les instructions 'Repeat' dans un programme *)
let rec unfold_repeat (prog : program) : program =
  let rec expand acc instructions =
    match instructions with
    | [] -> List.rev acc
    | Repeat (n, sub_prog) :: rest ->
        let expanded_sub_prog = List.flatten (List.init n (fun _ -> unfold_repeat sub_prog)) in
        expand (expanded_sub_prog @ acc) rest
    | Either (prog1, prog2) :: rest ->
        let unfolded_prog1 = unfold_repeat prog1 in
        let unfolded_prog2 = unfold_repeat prog2 in
        expand (Either (unfolded_prog1, unfolded_prog2) :: acc) rest
    | Move t :: rest ->
        expand (Move t :: acc) rest
  in
  expand [] prog

(* Simule un programme déterministe à partir d'un point donné *)
let rec run_det (prog : program) (start : point) : point list =
  let rec execute (prog : program) (current_point : point) (visited : point list) : point list =
    match prog with
    | [] -> List.rev visited
    | Move t :: rest ->
        let next_point = transform t current_point in
        execute rest next_point (next_point :: visited)
    | Repeat (n, sub_prog) :: rest ->
        let rec repeat_execution count sub_prog last_point accumulated_points =
          if count = 0 then (last_point, accumulated_points)
          else
            let new_visited = execute sub_prog last_point [] in
            let new_point = List.hd (List.rev new_visited) in
            repeat_execution (count - 1) sub_prog new_point (new_visited @ accumulated_points)
        in
        let (final_point, all_visited) = repeat_execution n sub_prog current_point [] in
        execute rest final_point (all_visited @ visited)
    | Either (prog1, prog2) :: rest ->
        failwith "run_det encountered an unsupported instruction"
  in
  execute prog start [start]

(* Vérifie si le robot atteint la cible à la fin de l'exécution du programme déterministe *)
let target_reached_det (prog : program) (p : point) (target : rectangle) : bool =
  let final_pos = List.hd (List.rev (run_det prog p)) in
  in_rectangle target final_pos

(* Simulation d'un programme non-déterministe *)
let run (prog : program) (start : point) : point list =
  let rec execute (prog : program) (current_point : point) (visited : point list) : point list =
    match prog with
    | [] -> List.rev visited
    | Move t :: rest ->
        let next_point = transform t current_point in
        execute rest next_point (next_point :: visited)
    | Repeat (n, sub_prog) :: rest ->
        let expanded_prog = List.flatten (List.init n (fun _ -> sub_prog)) in
        execute (expanded_prog @ rest) current_point visited
    | Either (prog1, prog2) :: rest ->
        let chosen_prog = if Random.bool () then prog1 else prog2 in
        execute (chosen_prog @ rest) current_point visited
  in
  execute prog start [start]  

(* Génère toutes les combinaisons possibles des choix 'Either' *)
let rec all_choices (prog : program) : program list =
  match prog with
  | [] -> [[]]
  | Move t :: rest ->
      List.map (fun choice -> Move t :: choice) (all_choices rest)
  | Either (prog1, prog2) :: rest ->
      let choices1 = all_choices prog1 in
      let choices2 = all_choices prog2 in
      let rest_choices = all_choices rest in
      List.concat_map (fun choice1 -> 
        List.map (fun choice_rest -> choice1 @ choice_rest) rest_choices
      ) (choices1 @ choices2)
  | Repeat (n, sub_prog) :: rest ->
      let repeated_prog = List.init n (fun _ -> sub_prog) |> List.flatten in
      all_choices (repeated_prog @ rest)
  
  (* Vérifie si le programme atteint la cible dans tous les cas possibles *)
let target_reached (prog : program) (p : point) (r : rectangle) : bool =
  let check_position pos = in_rectangle r pos in
  let all_executions = all_choices (unfold_repeat prog) in
  List.for_all (fun deterministic_prog ->
    let final_positions = run deterministic_prog p in
    check_position (List.hd (List.rev final_positions))
  ) all_executions
    