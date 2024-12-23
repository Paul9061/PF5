open Graphics
open Pf5.Geo
open Pf5.Interp
open Unix  (* pour sleepf si besoin *)

(* ==================== Paramètres par défaut ======================== *)

let window_width  = ref 800
let window_height = ref 600

let bg_color   = ref white
let fg_color   = ref black
let line_color = ref red     (* Couleur du trait *)
let point_color = ref blue   (* Couleur de la tortue *)

(* Rectangle défini par -abs, non affiché, éventuellement borne la tortue 
   si vous le souhaitez (à adapter) *)
let use_rectangle = ref false
let abs_rect = ref {
  x_min = 0.;
  y_min = 0.;
  x_max = 0.;
  y_max = 0.;
}

(* -cr => dessiner la tortue en tant que point *)
let draw_points = ref false

(* Choix du programme 1..3 *)
let program_id = ref 1

(* ===================== Options ligne de commande =================== *)

let options = [
  ("-size",
   Arg.Tuple [ Arg.Set_int window_width; Arg.Set_int window_height ],
   "Specify window size (width, height)");

  ("-bc",
   Arg.Tuple [Arg.Set_int bg_color; Arg.Set_int bg_color; Arg.Set_int bg_color],
   "Background color (RGB)");

  ("-fc",
   Arg.Tuple [Arg.Set_int fg_color; Arg.Set_int fg_color; Arg.Set_int fg_color],
   "Foreground color (RGB)");

  ("-rc",
   Arg.Tuple [Arg.Set_int line_color; Arg.Set_int line_color; Arg.Set_int line_color],
   "Line (trail) color (RGB)");

  ("-pc",
   Arg.Tuple [Arg.Set_int point_color; Arg.Set_int point_color; Arg.Set_int point_color],
   "Point (turtle) color (RGB)");

  ("-abs",
   Arg.Tuple [
     Arg.Float (fun x -> abs_rect := { !abs_rect with x_min = x });
     Arg.Float (fun y -> abs_rect := { !abs_rect with y_min = y });
     Arg.Float (fun x -> abs_rect := { !abs_rect with x_max = x });
     Arg.Float (fun y -> abs_rect := { !abs_rect with y_max = y });
   ],
   "Specify bounding rectangle (x_min,y_min,x_max,y_max) (not displayed)");

  ("-cr", Arg.Set draw_points, "Draw turtle as a point");

  ("-prog", Arg.Set_int program_id, "Program ID to execute (1,2,3)")
]

(* ===================== Ouverture de la fenêtre ===================== *)

let init_graphics () =
  open_graph (Printf.sprintf " %dx%d" !window_width !window_height);
  set_window_title "Turtle Simulation";
  auto_synchronize false;
  set_color !bg_color;
  fill_rect 0 0 !window_width !window_height

(* ===================== Dessin d'axes gradués ======================= *)

let draw_axes_graduated () =
  set_color !fg_color;
  set_line_width 1;
  let cx = !window_width / 2 in
  let cy = !window_height / 2 in

  (* Axe X *)
  moveto 0 cy;
  lineto !window_width cy;
  (* Axe Y *)
  moveto cx 0;
  lineto cx !window_height;

  (* Ticks et labels tous les 50 px, -10..+10 *)
  let step = 50 in
  let range = 10 in
  for i = -range to range do
    let x = cx + i * step in
    if x >= 0 && x <= !window_width then begin
      moveto x (cy - 3); lineto x (cy + 3);
      moveto x (cy + 10);
      draw_string (string_of_int i);
    end
  done;
  for j = -range to range do
    let y = cy + j * step in
    if y >= 0 && y <= !window_height then begin
      moveto (cx - 3) y; lineto (cx + 3) y;
      moveto (cx + 5) y;
      draw_string (string_of_int j);
    end
  done

(* ===================== Conversion monde->écran ===================== *)

let world_to_screen (wx : float) (wy : float) =
  let cx = float_of_int (!window_width / 2) in
  let cy = float_of_int (!window_height / 2) in
  ( int_of_float (cx +. wx),
    int_of_float (cy +. wy) )

(* ===================== Position tortue ============================= *)

let turtle_pos  = ref { x=0.; y=0. }
let turtle_path = ref [ { x=0.; y=0. } ]

(* ===================== Animation d'un Move(Translate) ============== *)

let animate_move (startp : point) (endp : point) (steps : int) =
  let dx = (endp.x -. startp.x) /. float steps in
  let dy = (endp.y -. startp.y) /. float steps in
  let current = ref startp in

  for _i = 1 to steps do
    let inter = { x = (!current).x +. dx;
                  y = (!current).y +. dy } in
    turtle_pos := inter;
    turtle_path := !turtle_path @ [ inter ];
    current := inter;

    (* Redessiner l'écran *)
    set_color !bg_color;
    fill_rect 0 0 !window_width !window_height;
    draw_axes_graduated ();
    set_line_width 3;
    (* tracer la tortue et son chemin *)
    set_color !line_color;
    let rec draw_segments = function
      | [] | [_] -> ()
      | p1 :: p2 :: rst ->
        let (x1,y1) = world_to_screen p1.x p1.y in
        let (x2,y2) = world_to_screen p2.x p2.y in
        moveto x1 y1; lineto x2 y2;
        draw_segments (p2::rst)
    in
    draw_segments !turtle_path;

    if !draw_points then begin
      set_color !point_color;
      let (tx,ty) = world_to_screen (!turtle_pos).x (!turtle_pos).y in
      fill_circle tx ty 5
    end;

    synchronize ();
    sleepf 0.02
  done