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
    | _ -> true  (* Handles Move and Repeat; assumes no other constructors are present. *)
  ) prog

(* Recursively unfold 'Repeat' instructions in a program *)
let rec unfold_repeat (prog : program) : program =
  let rec expand acc instructions =
    match instructions with
    | [] -> List.rev acc  (* Reverse pour restaurer l'ordre original après accumulation *)
    | Repeat (n, sub_prog) :: rest ->
        let expanded_sub_prog = List.flatten (List.init n (fun _ -> unfold_repeat sub_prog)) in
        expand (expanded_sub_prog @ acc) rest
    | Either _ :: _ -> raise (Failure "unfold_repeat encountered an Either instruction")
    | instruction :: rest -> expand (instruction :: acc) rest
  in
  expand [] prog

 
(* Simulate a deterministic program from a given point *)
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
    | _ -> failwith "run_det encountered an unsupported instruction"
  in
  execute prog start [start]


(* Check if the robot reaches the target at the end of the deterministic program execution *)
let target_reached_det (prog : program) (p : point) (target : rectangle) : bool =
  let final_pos = List.hd (List.rev (run_det prog p)) in
  in_rectangle target final_pos

let run (prog : program) (p : point) : point list =
  failwith "To be implemented"

let all_choices (prog : program) : program list =
  failwith "To be implemented"

let target_reached (prog : program) (p : point) (r : rectangle) : bool =
  failwith "To be implemented"
