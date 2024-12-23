open Geo
open Interp

(* Code de la Section 5 du projet. *)

(* Fonction pour échantillonner un point aléatoire dans un rectangle *)
let sample (rect : rectangle) : point =
  let x = rect.x_min +. (rect.x_max -. rect.x_min) *. Random.float 1.0 in
  let y = rect.y_min +. (rect.y_max -. rect.y_min) *. Random.float 1.0 in
  { x; y }

(* Applique une transformation à un rectangle *)
let transform_rect (t : transformation) (r : rectangle) : rectangle =
  match t with
  | Translate { x = dx; y = dy } ->
      { x_min = r.x_min +. dx;
        x_max = r.x_max +. dx;
        y_min = r.y_min +. dy;
        y_max = r.y_max +. dy }
  | Rotate (center, angle) ->
      let corners = [
        { x = r.x_min; y = r.y_min };  (* Bas gauche *)
        { x = r.x_min; y = r.y_max };  (* Haut gauche *)
        { x = r.x_max; y = r.y_min };  (* Bas droit *)
        { x = r.x_max; y = r.y_max }   (* Haut droit *)
      ] in
      let rotated_corners = List.map (fun corner -> rotate center angle corner) corners in
      let x_coords = List.map (fun p -> p.x) rotated_corners in
      let y_coords = List.map (fun p -> p.y) rotated_corners in
      { x_min = List.fold_left min infinity x_coords;
        x_max = List.fold_left max neg_infinity x_coords;
        y_min = List.fold_left min infinity y_coords;
        y_max = List.fold_left max neg_infinity y_coords }

(* Exécute le programme sur un rectangle et retourne la liste des rectangles visités *)
let run_rect (prog : program) (r : rectangle) : rectangle list =
  let rec execute (prog : program) (current_rect : rectangle) (visited : rectangle list) =
    match prog with
    | [] -> List.rev visited
    | Move t :: rest ->
        let next_rect = transform_rect t current_rect in
        execute rest next_rect (next_rect :: visited)
    | Repeat (n, sub_prog) :: rest ->
      let rec repeat_execution count last_rect acc =
        if count = 0 then acc
        else
          let new_rects = execute sub_prog last_rect [last_rect] in
          let computed_rects = List.tl new_rects in
          let reversed_computed = List.rev computed_rects in
          let acc = reversed_computed @ acc in
          let final_rect = List.hd (List.rev new_rects) in
          repeat_execution (count - 1) final_rect acc
      in
      let all_repeated = repeat_execution n current_rect [] in
      let final_after_repeat = List.hd (List.rev all_repeated) in
      execute rest final_after_repeat (all_repeated @ visited)

    | Either (prog1, prog2) :: rest ->
        let chosen_prog = if Random.bool () then prog1 else prog2 in
        execute (chosen_prog @ rest) current_rect visited
  in
  execute prog r [r]


(* Vérifie si un rectangle est inclus dans un autre *)
let inclusion (r : rectangle) (t : rectangle) : bool =
  r.x_min >= t.x_min &&
  r.x_max <= t.x_max &&
  r.y_min >= t.y_min &&
  r.y_max <= t.y_max

(* Vérifie si la cible est atteinte en fin d'exécution *)
let target_reached_rect (prog : program) (r : rectangle) (target : rectangle) : bool =
  let check_final_rect rects =
    let final_rect = List.hd (List.rev rects) in
    inclusion final_rect target
  in

  if is_deterministic prog then
    let final_rects = run_rect prog r in
    check_final_rect final_rects
  else
    let unfolded_prog = unfold_repeat prog in
    let all_programs = all_choices unfolded_prog in
    List.for_all (fun deterministic_prog ->
      let final_rects = run_rect deterministic_prog r in
      check_final_rect final_rects
    ) all_programs

(* Fonction polymorphe pour exécuter un programme sur un état quelconque *)
let run_polymorphe (transform : transformation -> 'a -> 'a) (prog : program) (i : 'a) : 'a list =
  let rec execute prog current_state visited =
    match prog with
    | [] -> List.rev visited
    | Move t :: rest ->
        let next_state = transform t current_state in
        execute rest next_state (next_state :: visited)
    | Repeat (n, sub_prog) :: rest ->
        let rec repeat_execution count last_state acc =
          if count = 0 then acc
          else
            let new_states = execute sub_prog last_state [] in
            let final_state = List.hd (List.rev new_states) in
            repeat_execution (count - 1) final_state (new_states @ acc)
        in
        let all_repeated = repeat_execution n current_state [] in
        execute rest (List.hd all_repeated) (all_repeated @ visited)
    | Either (prog1, prog2) :: rest ->
        let chosen_prog = if Random.bool () then prog1 else prog2 in
        execute (chosen_prog @ rest) current_state visited
  in
  execute prog i [i]  

(* Approxime l'exécution d'un programme sur un rectangle *)
let rec over_approximate (prog : program) (r : rectangle) : rectangle =
  let apply_transformation rect transform =
    match transform with
    | Translate { x; y } -> 
        { x_min = rect.x_min +. x; x_max = rect.x_max +. x; 
          y_min = rect.y_min +. y; y_max = rect.y_max +. y }
    | Rotate (center, angle) -> 
        let corners = [ 
          { x = rect.x_min; y = rect.y_min }; 
          { x = rect.x_min; y = rect.y_max }; 
          { x = rect.x_max; y = rect.y_min }; 
          { x = rect.x_max; y = rect.y_max } ] in
        let rotated_corners = List.map (rotate center angle) corners in
        let x_coords = List.map (fun p -> p.x) rotated_corners in
        let y_coords = List.map (fun p -> p.y) rotated_corners in
        { x_min = List.fold_left min infinity x_coords;
          x_max = List.fold_left max neg_infinity x_coords;
          y_min = List.fold_left min infinity y_coords;
          y_max = List.fold_left max neg_infinity y_coords }
  in

  let rec execute prog rect =
    match prog with
    | [] -> rect
    | Move t :: rest ->
        let next_rect = apply_transformation rect t in
        execute rest next_rect
    | Repeat (n, sub_prog) :: rest ->
        let rec repeat_execution count last_rect =
          if count = 0 then last_rect
          else
            let new_rect = execute sub_prog last_rect in
            repeat_execution (count - 1) new_rect
        in
        let repeated_rect = repeat_execution n rect in
        execute rest repeated_rect
    | Either (prog1, prog2) :: rest ->
        let rect1 = execute prog1 rect in
        let rect2 = execute prog2 rect in
        let min_x = min rect1.x_min rect2.x_min in
        let max_x = max rect1.x_max rect2.x_max in
        let min_y = min rect1.y_min rect2.y_min in
        let max_y = max rect1.y_max rect2.y_max in
        let result_rect = { x_min = min_x; x_max = max_x; y_min = min_y; y_max = max_y } in
        execute rest result_rect
  in
  execute prog r

(* Vérifie si la cible est atteinte de manière faisable *)
let feasible_target_reached (prog : program) (r : rectangle) (target : rectangle) : bool =
  let approx = over_approximate prog r in
  inclusion approx target