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
  mutable evolution_since : int; (* Timestamp of last evolution *)
  mutable size: float;
  (* do i add the creet div to itself so no get creet-id? *)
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

(*? maybe add creet node to creet struct to not have to look for id *)
let set_creet_sick creet =
  if creet.kind = Healthy && not creet.is_being_dragged then begin
    creet.kind <- Sick;
    creet.sick_since <- int_of_float ((new%js Js.date_now)##getTime);
    creet.last_evolution_check_interval <- 0;
    creet.evolution_since <- 0;
    creet.speed <- creet.speed *. 0.85;
    !game_state.healthy_count <- !game_state.healthy_count - 1;
    let div = Dom_html.getElementById ("creet-" ^ string_of_int creet.id) in
    div##.classList##add (Js.string "sick");
  end;
  ()

let set_creet_cured creet =
  if creet.kind = Sick && creet.is_being_dragged then begin
    creet.kind <- Healthy;
    creet.sick_since <- 0;
    creet.last_evolution_check_interval <- 0;
    creet.evolution_since <- 0;
    creet.speed <- 2.0;
    !game_state.healthy_count <- !game_state.healthy_count + 1;
    let div = Dom_html.getElementById ("creet-" ^ string_of_int creet.id) in
    div##.classList##remove (Js.string "sick");
  end;
  ()

let check_collision_with_river creet =
  let (_, river_bottom) = !game_state.river_zone in
  if creet.pos_y <= river_bottom then begin
    set_creet_sick creet
  end;
  ()

let check_collision_with_hospital creet =
  let (hosp_start, _) = !game_state.hospital_zone in
  let cricket_bottom = creet.pos_y +. creet.size in
  if cricket_bottom >= hosp_start then begin
    set_creet_cured creet
  end;
  ()

let handle_bounds creet =
  let state = !game_state in
  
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

(* let check_contamination creet =
  (* TODO check if the creet coallitioned to another sick creet and if so get sick *)
  () *)

let update_screen_size () =
  let container = Dom_html.getElementById "game-container" in
  let w = float_of_int container##.clientWidth in
  let h = float_of_int container##.clientHeight in
  
  !game_state.max_x <- w;
  !game_state.max_y <- h;

  !game_state.river_zone <- (0.0, h *. 0.05);
  !game_state.hospital_zone <- (h *. 0.95, h);
  ()

let draw_creet creet =
  let div = Dom_html.getElementById ("creet-" ^ string_of_int creet.id) in
  div##.style##.left := Js.string (Printf.sprintf "%.1fpx" creet.pos_x);
  div##.style##.top := Js.string (Printf.sprintf "%.1fpx" creet.pos_y);
  div##.style##.width := Js.string (Printf.sprintf "%.1fpx" creet.size);
  div##.style##.height := Js.string (Printf.sprintf "%.1fpx" creet.size);
  ()

(* ! ERASE ME *)
(* ! ERASE ME *)
(* ! ERASE ME *)
let string_of_kind kind =
  match kind with
  | Healthy -> "Healthy"
  | Sick    -> "Sick"
  | Berserk -> "Berserk"
  | Mean    -> "Mean" 

let add_creet_click_events creet div =
  Lwt.async (fun () ->
    Lwt_js_events.mousedowns div (fun ev _ ->
      if creet.kind = Healthy || creet.kind = Sick then begin
        Dom.preventDefault ev;
        creet.size <- 30.0;
        creet.is_being_dragged <- true;
        div##.classList##add (Js.string "dragging");
        Lwt.pick [
          Lwt_js_events.mousemoves Dom_html.window (fun ev _ ->
            (* ! remove me *)
            (* Printf.printf "Dragging Creet %s to (%.1f, %.1f)\n" (string_of_kind creet.kind) creet.pos_x creet.pos_y; *)
            creet.pos_x <- float_of_int ev##.clientX -. (creet.size /. 2.0);
            creet.pos_y <- float_of_int ev##.clientY -. (creet.size /. 2.0);
            Lwt.return_unit
          );
          (let%lwt _ = Lwt_js_events.mouseup Dom_html.window in
            Lwt.return_unit);
          (let rec watch_evolution () =
            if creet.kind = Mean || creet.kind = Berserk then
              Lwt.return_unit
            else
              let%lwt () = Lwt_js.sleep 0.1 in watch_evolution ()
          in watch_evolution ())
        ] >>= fun () ->
        creet.is_being_dragged <- false;
        div##.classList##remove (Js.string "dragging");
        creet.size <- 20.0;
        Lwt.return_unit
      end
      else begin
        Lwt.return_unit
      end
    )
  );
  ()

let add_creet_div creet =
  let creet_html = div ~a:[
    a_id ("creet-" ^ string_of_int creet.id);
    a_class ["creet"]
  ] [] in
  let div = Eliom_content.Html.To_dom.of_element creet_html in
  let container = get_game_container () in
  Dom.appendChild container div;
  add_creet_click_events creet div;
  draw_creet creet;
  ()

let get_random_direction () =
  let new_dx = (Random.float 2.0) -. 1.0 in
  let new_dy = (Random.float 2.0) -. 1.0 in
  let length = sqrt (new_dx *. new_dx +. new_dy *. new_dy) in
  if length > 0.0 then 
    (new_dx /. length, new_dy /. length) 
  else 
    (1.0, 0.0)

let movement_change creet =
  if creet.is_being_dragged = false then begin
    creet.pos_x <- creet.pos_x +. (creet.dir_x *. creet.speed *. !game_state.global_speed);
    creet.pos_y <- creet.pos_y +. (creet.dir_y *. creet.speed *. !game_state.global_speed);
    let change_probability = 0.01 in (* 1% chance per frame *)
    if Random.float 1.0 < change_probability then begin
      let (new_dx, new_dy) = get_random_direction () in
      creet.dir_x <- new_dx;
      creet.dir_y <- new_dy;
    end;
  end;
  ()

(* TODO remove fast evolve! *)
(* ! fast evolution for testing change back! *)
let check_evolution creet =
  if creet.kind = Sick then begin
    let now = int_of_float ((new%js Js.date_now)##getTime) in
    let sick_duration = now - creet.sick_since in
    let evolution_interval = 1000 in
    if sick_duration >= creet.last_evolution_check_interval + evolution_interval then begin
      creet.last_evolution_check_interval <- creet.last_evolution_check_interval + evolution_interval;
      let evolution_chance = 0.5 in
      if Random.float 1.0 < evolution_chance then begin
        if Random.float 1.0 < 0.5 then begin
          creet.kind <- Berserk;
          creet.evolution_since <- int_of_float ((new%js Js.date_now)##getTime);
          let div = Dom_html.getElementById ("creet-" ^ string_of_int creet.id) in
          div##.classList##add (Js.string "berserk");
        end else begin
          creet.kind <- Mean;
          creet.evolution_since <- int_of_float ((new%js Js.date_now)##getTime);
          creet.size <- creet.size *. 0.85;
          let div = Dom_html.getElementById ("creet-" ^ string_of_int creet.id) in
          div##.classList##add (Js.string "mean");
        end;
      end;
    end;
  end;
  ()

let creet_sick_behavior creet =
  (* TODO add sick behavior here *)
  check_collision_with_hospital creet;
  check_evolution creet;
  ()

  let hunt_closest_healthy creet =
  (* We start with an 'infinite' distance so the first healthy creet found always becomes the target *)
  let closest_dist = ref 1000000.0 in
  let target_dir = ref None in

  List.iter (fun other ->
    if other.id <> creet.id && other.kind = Healthy then begin
      let dx = other.pos_x -. creet.pos_x in
      let dy = other.pos_y -. creet.pos_y in
      let distance = sqrt (dx *. dx +. dy *. dy) in

      (* If this one is closer than the closest one we've seen so far... *)
      if distance < !closest_dist then begin
        closest_dist := distance;
        (* Store the direction to this specific target *)
        target_dir := Some (dx /. distance, dy /. distance)
      end
    end
  ) !game_state.creets;

  (* Now, only steer if we actually found a target *)
  match !target_dir with
  | Some (tdx, tdy) ->
      (* Apply the smoothing (Average of current direction and target direction) *)
      creet.dir_x <- (creet.dir_x +. tdx) /. 2.0;
      creet.dir_y <- (creet.dir_y +. tdy) /. 2.0;
      
      (* Re-normalize to keep speed constant *)
      let length = sqrt (creet.dir_x *. creet.dir_x +. creet.dir_y *. creet.dir_y) in
      if length > 0.0 then begin
        creet.dir_x <- creet.dir_x /. length;
        creet.dir_y <- creet.dir_y /. length;
      end
  | None -> () (* No healthy creets left? Just keep moving straight *)

  (* ! add real times here *)
let creet_mean_behavior creet =
  (* TODO add mean behavior here *)
  (* dies after minute *)
  let now = int_of_float ((new%js Js.date_now)##getTime) in
  if now - creet.evolution_since >= 30000 then begin
    (* Printf.printf "We mean dead now\n"; *)
    creet.is_expired <- true;
  end;
  (* follow closer healthy creet *)
  hunt_closest_healthy creet;
  (* List.iter (fun other_creet ->
    if other_creet.id <> creet.id && other_creet.kind = Healthy then begin
      let dx = other_creet.pos_x -. creet.pos_x in
      let dy = other_creet.pos_y -. creet.pos_y in
      let distance = sqrt (dx *. dx +. dy *. dy) in
      if distance < 550.0 then begin
        let dir_x = dx /. distance in
        let dir_y = dy /. distance in
        creet.dir_x <- (creet.dir_x +. dir_x) /. 2.0;
        creet.dir_y <- (creet.dir_y +. dir_y) /. 2.0;
        let length = sqrt (creet.dir_x *. creet.dir_x +. creet.dir_y *. creet.dir_y) in
        if length > 0.0 then begin
          creet.dir_x <- creet.dir_x /. length;
          creet.dir_y <- creet.dir_y /. length;
        end;
      end;
    end
  ) !game_state.creets; *)
  ()

  (* Inside creet_mean_behavior *)
(* let hunt_healthy creet =
  let target_found = ref false in
  
  List.iter (fun other ->
    (* Only care about Healthy ones *)
    if other.id <> creet.id && other.kind = Healthy then begin
      let dx = other.pos_x -. creet.pos_x in
      let dy = other.pos_y -. creet.pos_y in
      let distance = sqrt (dx *. dx +. dy *. dy) in

      (* HUNTING: Only steer if within range *)
      if distance < 400.0 then begin 
        target_found := true;
        (* Weight the steering: 0.1 makes it a gradual turn, not a snap *)
        creet.dir_x <- creet.dir_x +. (dx /. distance *. 0.1);
        creet.dir_y <- creet.dir_y +. (dy /. distance *. 0.1);
      end
    end
  ) !game_state.creets;

  (* Normalize only if we moved/steered *)
  let length = sqrt (creet.dir_x *. creet.dir_x +. creet.dir_y *. creet.dir_y) in
  if length > 0.0 then begin
    creet.dir_x <- creet.dir_x /. length;
    creet.dir_y <- creet.dir_y /. length;
  end *)

(* The infection logic is now GONE from here—it's handled by the Healthy creet *)

  (* ! add real times here *)
let creet_berserk_behavior creet =
  (* TODO add berserk behavior here *)
  (* gets bigger X4 then dies*)
  let now = int_of_float ((new%js Js.date_now)##getTime) in
  if now - creet.evolution_since >= 2000 then begin
    creet.size <- creet.size *. 1.1;
    (* Printf.printf "We big now %f\n" creet.size; *)
    creet.evolution_since <- now;
  end;
  if creet.size >= 80.0 then begin
    creet.is_expired <- true;
  end;
  ()

let creet_healthy_behavior creet =
  (* TODO add healthy behavior here *)
  check_collision_with_river creet;
  (* add logic that checks if it got contaminated by other creet *)
  ()

let clean_expired_creet creet =
  if creet.is_expired then begin
     let div = Dom_html.getElementById ("creet-" ^ string_of_int creet.id) in
      Dom.removeChild (get_game_container ()) div;
  end;
  ()

let spawn_cricket () =
  let start_x = Random.float (!game_state.max_x -. 20.0) in
  let start_y = Random.float (!game_state.max_y -. 20.0) in
  let (final_dx, final_dy) = get_random_direction () in
  let creet = {
    id = List.length !game_state.creets + 1;
    kind = Healthy;
    pos_x = start_x;
    pos_y = start_y;
    dir_x = final_dx;
    dir_y = final_dy;
    speed = 2.0;
    is_expired = false;
    is_being_dragged = false;
    sick_since = 0;
    last_evolution_check_interval = 0;
    evolution_since = 0;
    size = 20.0;
  } in

  (*! remove meee print direction *)
  Printf.printf "direction for Creet %d at (River: %.1f.   %.1f)\n" creet.id creet.pos_x creet.pos_y;

  !game_state.creets <- creet :: !game_state.creets;
  !game_state.healthy_count <- !game_state.healthy_count + 1;

  add_creet_div creet;

  (* call here creet_thread func of creet movement *)
  (* TODO here:
    create behavior thread of each creet that will update its position every frame based on the speed and direction and global speed,
    check every few secs change direction randomly
    check for borders and change direction if they hit the borders
    check for collision with river to see if they get sick
    check get if they get dragged to the hospital to see if they get cured
    if the creet is being dragged then skip the movement
    ? check if they got contaminated from another sick creet
    check for evolution every 10s for sick creets into berserk - mean
    berserk behavior
    ? code mean behavior
    check for expiration
  *)
  (* ! creet_behavior loop *)
  ignore (Lwt.async (fun () ->
      let rec creet_loop () =
        if !game_state.is_game_over || creet.is_expired then begin
          clean_expired_creet creet;
          Lwt.return_unit
        end else begin
          let () = match creet.kind with
          | Sick -> creet_sick_behavior creet
          | Mean -> creet_mean_behavior creet
          | Berserk -> creet_berserk_behavior creet
          | Healthy -> creet_healthy_behavior creet
          in

          (*! if expired we dont do this add protection! *)
          (*? which order for these *)
          movement_change creet;
          handle_bounds creet;
          draw_creet creet;
          (* clean_expired_creet creet; *)

          let%lwt () = Lwt_js.sleep (!game_state.frame_per_ms /. 1000.0) in
          creet_loop ()
        end
      in
      creet_loop ()
  ));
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

  let setup_resize_listener () =
    Dom_html.window##.onresize := Dom_html.handler (fun _ev ->
      update_screen_size ();
      (* Optional: Print to console to verify it's working *)
      (* Firebug.console##log (Js.string "Window resized, bounds updated."); *)
      Js._true
    );
  ()

  (* TODO UPDATE BORDERS OF river and hospital every frame? *)
  (* TODO constraint the creets to the area that we see (check comment above) and make them bounce? *)
  (* TODO add you died div and message *)
  (* TODO remove fast mode of evolution!! *)
let start_game () =
  Random.self_init (); 
  init_game_state();
  update_screen_size();
  setup_resize_listener ();
  (* ! start game engine after for now not testing it *)
  (* start_engine !game_state.started_at; *)
  ()

(* Simple test: Spawn 5 crickets when the page loads *)
let _ =
  let%lwt _ = Lwt_js_events.onload () in
    start_game ();
    for _ = 1 to 20 do
      ignore (spawn_cricket ())
    done;
    Lwt.return_unit
]