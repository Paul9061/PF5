(* Code de la Section 3 du projet. *)

type coord2D = {
    x : float;
    y : float
}

type point = coord2D
type vector = coord2D
type angle = float

(* Question 3.0: Translation d'un point selon un vecteur *)
let translate (v : vector) (p : point) : point =
  { x = p.x +. v.x; y = p.y +. v.y }

(* Question 3.1: Conversion d'angle de degrés à radians *)
let rad_of_deg (a : angle) : angle =
  a *. Float.pi /. 180.0

(* Conversion inverse d'angle de radians à degrés *)
let deg_of_rad (a : angle) : angle =
  a *. 180.0 /. Float.pi

(* Question 3.2: Rotation d'un point autour d'un centre donné *)
let rotate (c : point) (alpha : angle) (p : point) : point =
  let theta = rad_of_deg alpha in
  let cos_theta = cos theta in
  let sin_theta = sin theta in
  let dx = p.x -. c.x in
  let dy = p.y -. c.y in
  {
    x = c.x +. dx *. cos_theta -. dy *. sin_theta;
    y = c.y +. dx *. sin_theta +. dy *. cos_theta;
  }

(* Translation ou Rotation *)
type transformation =
  | Translate of vector
  | Rotate of point * angle

(* Question 3.3: Transforme un point *)
let transform (t : transformation) (p : point) : point =
  match t with
  | Translate v -> translate v p
  | Rotate (c, alpha) -> rotate c alpha p

(* Définition du type rectangle *)
type rectangle = {
    x_min : float;
    x_max : float;
    y_min : float;
    y_max : float
}

(* Question 3.4: Vérification de si un point est dans un rectangle *)
let in_rectangle (r : rectangle) (p : point) : bool =
  p.x >= r.x_min && p.x <= r.x_max && p.y >= r.y_min && p.y <= r.y_max

(* Question 3.5: Retourne la liste des coins d'un rectangle *)
let corners (r : rectangle) : point list =
  [
    { x = r.x_min; y = r.y_min };
    { x = r.x_min; y = r.y_max };
    { x = r.x_max; y = r.y_min };
    { x = r.x_max; y = r.y_max };
  ]

(* Question 3.6: Plus petit rectangle contenant tous les points *)
let rectangle_of_list (pl : point list) : rectangle =
  match pl with
  | [] -> failwith "La liste de points ne doit pas être vide."
  | p :: ps ->
    List.fold_left (fun acc pt -> {
      x_min = min acc.x_min pt.x;
      x_max = max acc.x_max pt.x;
      y_min = min acc.y_min pt.y;
      y_max = max acc.y_max pt.y;
    }) { x_min = p.x; x_max = p.x; y_min = p.y; y_max = p.y } ps
