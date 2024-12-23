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

let run_rect (prog : program) (r : rectangle) : rectangle list =
  failwith "À compléter"

let inclusion (r : rectangle) (t : rectangle) : bool =
  failwith "À compléter"

let target_reached_rect (prog : program) (r : rectangle) (target : rectangle) : bool =
  failwith "À compléter"

let run_polymorphe (transform : transformation -> 'a -> 'a) (prog : program) (i : 'a) : 'a list =
  failwith "À compléter"

let rec over_approximate (prog : program) (r : rectangle) : rectangle =
  failwith "À compléter"

let feasible_target_reached (prog : program) (r : rectangle) (target : rectangle) : bool =
  failwith "À compléter"
