[%%client
open Lwt
open Js_of_ocaml_lwt
open Eliom_content.Html.D
open Js_of_ocaml

type creet_kind = Healthy | Sick | Berserk | Mean

type creet = {
  id : int;
  mutable kind : creet_kind;
  mutable pos_x : float;
  mutable pos_y : float;
  mutable dir_x : float;
  mutable dir_y : float;
  mutable speed : float;
  mutable is_expired : bool;
  mutable is_being_dragged : bool;
  mutable sick_since : int; (* Timestamp in ms *)
  mutable last_evolution_check_interval : int; (* Track 10s blocks *)
  (* dom_element : Dom_html.divElement Js.t; *)
}

type game_state_record = {
  mutable started_at : int;            (* Start timestamp *)
  mutable last_spawn_time : int;       (* Last time we birthed a creet *)
  mutable last_speed_up_time : int;    (* Last time difficulty increased *)
  mutable global_speed : float;        (* Multiplier for all creet movement *)
  mutable healthy_count : int;         (* Current count for win/loss check *)
  mutable creets : creet list;         (* Our source-of-truth list *)
  mutable is_game_over : bool;
  mutable fps: float;
  mutable frame_per_ms: float;
}

let game_state: game_state_record ref = ref {
  started_at = 0; (* to calculate delta *)
  last_spawn_time = 0; (* every time 3 second pass create another one *)
  last_speed_up_time = 0; (* every few seconds go faster *)
  global_speed = 1.0; (*aumgemts every few secs*)
  healthy_count = 0; (* if 0 then game over *)
  creets = []; (* if empty game over *)
  is_game_over = false; (* to stop game execution *)
  fps = 0.0;
  frame_per_ms = 0.0;
}

(* Helper to get the game container from the DOM *)
let get_game_container () =
  Dom_html.getElementById "game-container"

let spawn_cricket () =
  (* 1. Create the HTML element with the base CSS class *)
  let cricket_html = div ~a:[a_class ["cricket"]] [] in
  
  (* 2. Convert to a real DOM node so we can set style properties *)
  let node = Eliom_content.Html.To_dom.of_element cricket_html in
  
  (* 3. Pick random horizontal position (0-95 to stay on screen) *)
  let random_x = Random.self_init (); Random.float 95.0 in
  (* Start in the middle of the screen (50vh) *)
  let start_y = 50.0 in
  
  (* 4. Apply initial coordinates using CSS Units (vw/vh) *)
  node##.style##.left := Js.string (Printf.sprintf "%.2fvw" random_x);
  node##.style##.top := Js.string (Printf.sprintf "%.2fvh" start_y);
  
  (* 5. Inject it into the container *)
  let container = get_game_container () in
  Dom.appendChild container node;
  
  (* Return the node so your game loop can track it later *)
  node

let init_state () =
  Random.self_init ();
  let initial_time = int_of_float ((new%js Js.date_now)##getTime) in
  game_state := {
    started_at = initial_time; (* to calculate delta *)
    last_spawn_time = initial_time; (* every time 3 second pass create another one *)
    last_speed_up_time = initial_time; (* every few seconds go faster *)
    global_speed = 1.0; (*aumgemts evey few secs*)
    healthy_count = 0; (* if 0 then game over *)
    creets = []; (* if empty game over *)
    is_game_over = false; (* to stop game execution *)
    fps = 120.0; (*? try 60 *)
    frame_per_ms = 1000.0 /. 120.0;
  };
  ()

let rec start_engine last_time =
  (* calculate delta between now - last_ms *)
  let now = int_of_float ((new%js Js.date_now)##getTime) in
  let delta = now - last_time in
  if !game_state.is_game_over then begin
    ()
  end
  else if float_of_int (delta) >= !game_state.frame_per_ms then begin
    if !game_state.healthy_count = 0 then begin
      !game_state.is_game_over <- true;
      (* if game is over print you died *)
      Js_of_ocaml.Dom_html.window##alert (Js_of_ocaml.Js.string "You Died");
      ()
    end else begin
      ignore (Dom_html.window##requestAnimationFrame (Js.wrap_callback (fun _ -> start_engine now)));
      (* update game state *)
      (* 1. Move creets based on their speed and direction *)
      (* 2. Check for evolution every 10s *)
      (* 3. Spawn new creet every 3s *)
      (* 4. Increase global speed every 15s *)
      ()
    end
  end else begin
    (* call rAF to modify the screen if enough delta time passed *)
    ignore (Dom_html.window##requestAnimationFrame (Js.wrap_callback (fun _ -> start_engine last_time)))
  end;
  ()

let start_game () =
  init_state();
  start_engine !game_state.started_at;
  ()

(* Simple test: Spawn 5 crickets when the page loads *)
let _ =
  (* Changed '()' to '_' to accept the Event object *)
  let%lwt _ = Lwt_js_events.onload () in
    for _ = 1 to 5 do
      ignore (spawn_cricket ())
    done;
    Lwt.return_unit
]