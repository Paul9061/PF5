(* Code de la Section 3 du projet. *)

type coord2D = {
  x : float;
  y : float
}

type point = coord2D
type vector = coord2D
type angle = float

let translate (v : vector) (p : point) : point = 
  { x = p.x +. v.x; y = p.y +. v.y }

let rad_of_deg (a : angle) : angle = 
  a *. Float.pi /. 180.0

let deg_of_rad (a : angle) : angle = 
  a *. 180.0 /. Float.pi

let rotate (c : point) (alpha : angle) (p : point) : point =
  let theta = rad_of_deg alpha in
  let dx = p.x -. c.x in
  let dy = p.y -. c.y in
  {
    x = c.x +. (dx *. cos theta) -. (dy *. sin theta);
    y = c.y +. (dx *. sin theta) +. (dy *. cos theta);
  }

type transformation =
  | Translate of vector
  | Rotate of point * angle

let transform (t : transformation) (p : point) : point =
  match t with
  | Translate v -> translate v p
  | Rotate (c, alpha) -> rotate c alpha p

type rectangle = {
  x_min : float;
  x_max : float;
  y_min : float;
  y_max : float
}

let in_rectangle (r : rectangle) (p : point) : bool =
  p.x >= r.x_min && p.x <= r.x_max && p.y >= r.y_min && p.y <= r.y_max

(* Obtenir les coins d'un rectangle *)
let corners (r : rectangle) : point list =
  [
    { x = r.x_min; y = r.y_min };
    { x = r.x_min; y = r.y_max };
    { x = r.x_max; y = r.y_min };
    { x = r.x_max; y = r.y_max };
  ]

let rectangle_of_list (pl : point list) : rectangle =
  let x_coords = List.map (fun p -> p.x) pl in
  let y_coords = List.map (fun p -> p.y) pl in
  {
    x_min = List.fold_left min (List.hd x_coords) x_coords;
    x_max = List.fold_left max (List.hd x_coords) x_coords;
    y_min = List.fold_left min (List.hd y_coords) y_coords;
    y_max = List.fold_left max (List.hd y_coords) y_coords;
  }
