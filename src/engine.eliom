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
  mutable size: float;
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
  mutable max_x : float;
  mutable max_y : float;
  mutable river_zone : (float * float);
  mutable hospital_zone : (float * float);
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
  max_x = 0.0;
  max_y = 0.0;
  river_zone = (0.0, 0.0);
  hospital_zone = (0.0, 0.0);
}

let get_game_container () =
  Dom_html.getElementById "game-container"

(* when calculating spawn we have code in common re factor *)
let movement_change creet =
  let change_probability = 0.01 in (* 1% chance per frame *)
  if Random.float 1.0 < change_probability then begin
    let new_dx = (Random.float 2.0) -. 1.0 in
    let new_dy = (Random.float 2.0) -. 1.0 in
    let magnitude = sqrt (new_dx *. new_dx +. new_dy *. new_dy) in
    if magnitude > 0.0 then begin
      creet.dir_x <- new_dx /. magnitude;
      creet.dir_y <- new_dy /. magnitude
    end
  end;
  ()

let check_collision_with_river creet =
  let (river_top, river_bottom) = !game_state.river_zone in
  if creet.pos_y >= river_top && creet.pos_y <= river_bottom then begin
    creet.sick_since <- int_of_float ((new%js Js.date_now)##getTime);
  !game_state.healthy_count <- !game_state.healthy_count - 1;
    creet.kind <- Sick;
    let div = Dom_html.getElementById ("creet-" ^ string_of_int creet.id) in
    div##.classList##add (Js.string "sick");
    Printf.printf "Checking river collision for Creet %d at y=%.1f (River: %.1f-%.1f)\n" 
    creet.id creet.pos_y river_top river_bottom;
  end;
  ()

let handle_bounds creet =
  let state = !game_state in (* Access the current state *)
  
  (* Bounce Right *)
  if creet.pos_x +. creet.size >= state.max_x then begin
    creet.pos_x <- state.max_x -. creet.size;
    creet.dir_x <- -.creet.dir_x;
  end
  (* Bounce Left *)
  else if creet.pos_x <= 0.0 then begin
    creet.pos_x <- 0.0;
    creet.dir_x <- -.creet.dir_x;
  end;

  (* Bounce Bottom *)
  if creet.pos_y +. creet.size >= state.max_y then begin
    creet.pos_y <- state.max_y -. creet.size;
    creet.dir_y <- -.creet.dir_y;
  end
  (* Bounce Top *)
  else if creet.pos_y <= 0.0 then begin
    creet.pos_y <- 0.0;
    creet.dir_y <- -.creet.dir_y;
  end;
  ()

let check_contamination creet =
  (* TODO check if the creet coallitioned to another sick creet and if so get sick *)

  ()

let spawn_cricket () =
  (* TODO separate this function to declare a creet and "draw" the creet ? *)
  Random.self_init (); 

  let start_x = Random.float (!game_state.max_x -. 20.0) in
  let start_y = Random.float (!game_state.max_y -. 20.0) in

  let raw_dx = (Random.float 2.0) -. 1.0 in
  let raw_dy = (Random.float 2.0) -. 1.0 in
  let length = sqrt (raw_dx *. raw_dx +. raw_dy *. raw_dy) in
  let (final_dx, final_dy) =
    if length > 0.0 then 
      (raw_dx /. length, raw_dy /. length) 
    else 
      (1.0, 0.0)
  in

  let creet = {
    id = List.length !game_state.creets + 1;
    kind = Healthy;
    pos_x = start_x;
    pos_y = start_y;
    dir_x = final_dx;
    dir_y = final_dy;
    speed = 3.0; (* base speed, will be multiplied by global_speed *)
    is_expired = false;
    is_being_dragged = false;
    sick_since = 0; (* timestamp when it got sick *)
    last_evolution_check_interval = 0; (* track 10s blocks for evolution *)
    size = 20.0; (* base size in pixels, can be used for CSS or collision *)
  } in

  !game_state.creets <- creet :: !game_state.creets;
  !game_state.healthy_count <- !game_state.healthy_count + 1;

  (* TODO separate this function to draw creet and "create" a creet ? -> receives a creet and modify its css *)
  (* ! add creet ids! *)
  let creet_html = div ~a:[a_class ["creet"]] [] in
  
  (* 2. Convert to a real DOM node so we can set style properties *)
  let node = Eliom_content.Html.To_dom.of_element creet_html in
  
  (* add id *)
  node##.id := Js.string (Printf.sprintf "creet-%d" creet.id);

  (* Change vw/vh to px *)
  node##.style##.left := Js.string (Printf.sprintf "%.1fpx" start_x);
  node##.style##.top := Js.string (Printf.sprintf "%.1fpx" start_y);

  (* 5. Inject it into the container *)
  let container = get_game_container () in
  Dom.appendChild container node;

  (* call here creet_thread func of creet movement *)
  (* TODO here:
    ? create behavior thread of each creet that will update its position every frame based on the speed and direction and global speed,
    ? check every few secs change direction randomly
    ? check for borders and change direction if they hit the borders
    ? check for collision with river to see if they get sick
    ? check if they got contaminated from another sick creet
    ? also get if they get dragged to the hospital to see if they get cured
    ? if the creet is being dragged then skip the movement
    ? check for evolution every 10s for sick creets into berserk - mean
    ? check for expiration
  *)
  ignore (Lwt.async (fun () ->
      let rec test_loop () =
        (* 1. Get current position (simple parsing or keep state) *)
        (* move creets function *)
        creet.pos_x <- creet.pos_x +. (creet.dir_x *. creet.speed *. !game_state.global_speed);
        creet.pos_y <- creet.pos_y +. (creet.dir_y *. creet.speed *. !game_state.global_speed);

        (* 3. Randomly change direction *)
        movement_change creet;
        handle_bounds creet;
        check_collision_with_river creet;

        (* Change vw/vh to px *)
        node##.style##.left := Js.string (Printf.sprintf "%.1fpx" creet.pos_x);
        node##.style##.top := Js.string (Printf.sprintf "%.1fpx" creet.pos_y);


        (* ? this shouldnt not be checked here! move its *)
        if !game_state.is_game_over then 
          Lwt.return_unit
        else
          (* 4. Sleep for ~60fps (1000/60 = 16.6ms) then repeat *)
          let%lwt () = Lwt_js.sleep (!game_state.frame_per_ms /. 1000.0) in
          test_loop ()
      in
      test_loop ()
  ));
  (* ! call out creet_thread func of creet behavior *)
  ()



let update_game_state () =
    (* TODO spawn_cricket will be called here when done *)
      (* update game engine *)
      (* ? do i need to save the duration or do i do the math using started_at? *)
      (* Check how much time passed and: *)
      (* 1. Move creets based on their speed and direction *)
      (* 2. Check for evolution every 10s for sick creets berserk mean *)
      (* 3. Spawn new creet every 3s *)
      (* 4. Increase global speed every 15s *)
      (* spawn 5 creets at the start! *)
  ()

(*? setup 5 creets at the start! *)
let init_game_state () =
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
    fps = 60.0; (*? try 60 *)
    frame_per_ms = 1000.0 /. 60.0; (*? try 60 fps, convert to ms and then to seconds for easier math later *)
    max_x = 0.0;
    max_y = 0.0;
    river_zone = (0.0, 0.0);
    hospital_zone = (0.0, 0.0);
  };
  ()

(* re work *)
let rec start_engine last_time =
  (* calculate delta between now - last_ms *)
  let now = int_of_float ((new%js Js.date_now)##getTime) in
  let delta = now - last_time in
  if !game_state.is_game_over then begin
    ()
    (* ? *)
  end
  else if float_of_int (delta) >= !game_state.frame_per_ms then begin
    (* ? should start with 5 so it shouldnt break *)
    if !game_state.healthy_count = 0 then begin
      !game_state.is_game_over <- true;
      (* if game is over print you died *)
      Js_of_ocaml.Dom_html.window##alert (Js_of_ocaml.Js.string "You Died");
      ()
    end else begin
      update_game_state();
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

let update_screen_size () =
  let container = Dom_html.getElementById "game-container" in
  let w = float_of_int container##.clientWidth in
  let h = float_of_int container##.clientHeight in
  
  !game_state.max_x <- w;
  !game_state.max_y <- h;

  !game_state.river_zone <- (0.0, h *. 0.05);
  !game_state.hospital_zone <- (h *. 0.95, h);
  ()

  (* TODO UPDATE BORDERS OF river and hospital every frame? *)
  (* TODO constraint the creets to the area that we see (check comment above) and make them bounce? *)
  (* TODO add you died div and message *)
let start_game () =
  init_game_state();
  update_screen_size();
  start_engine !game_state.started_at;
  ()

(* Simple test: Spawn 5 crickets when the page loads *)
let _ =
  let%lwt _ = Lwt_js_events.onload () in
    init_game_state(); (* remove this later just for testing *)
    update_screen_size();
    for _ = 1 to 5 do
      ignore (spawn_cricket ())
    done;
    Lwt.return_unit
]