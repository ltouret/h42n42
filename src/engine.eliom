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
  mutable sick_since : int;
  mutable last_evolution_check_interval : int;
  mutable evolution_since : int;
  mutable size: float;
}

type game_state_record = {
  mutable creet_id_counter : int;
  mutable started_at : int;
  mutable last_spawn_time : int;
  mutable last_speed_up_time : int;
  mutable global_speed : float;
  mutable healthy_count : int;
  mutable creets : creet list;
  mutable is_game_over : bool;
  mutable frame_per_ms: float;
  mutable max_x : float;
  mutable max_y : float;
  mutable river_zone : (float * float);
  mutable hospital_zone : (float * float);
}

let game_state: game_state_record = {
  creet_id_counter = 0;
  started_at = 0;
  last_spawn_time = 0;
  last_speed_up_time = 0;
  global_speed = 1.0;
  healthy_count = 0;
  creets = [];
  is_game_over = false;
  frame_per_ms = 0.0;
  max_x = 0.0;
  max_y = 0.0;
  river_zone = (0.0, 0.0);
  hospital_zone = (0.0, 0.0);
}

let get_game_container () =
  Dom_html.getElementById "game-container"

let set_creet_sick creet =
  if creet.kind = Healthy && not creet.is_being_dragged then begin
    creet.kind <- Sick;
    creet.sick_since <- int_of_float ((new%js Js.date_now)##getTime);
    creet.last_evolution_check_interval <- 0;
    creet.evolution_since <- 0;
    creet.speed <- creet.speed *. 0.85;
    game_state.healthy_count <- game_state.healthy_count - 1;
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
    creet.speed <- 1.2;
    game_state.healthy_count <- game_state.healthy_count + 1;
    let div = Dom_html.getElementById ("creet-" ^ string_of_int creet.id) in
    div##.classList##remove (Js.string "sick");
  end;
  ()

let check_collision_with_river creet =
  let (_, river_bottom) = game_state.river_zone in
  if creet.pos_y <= river_bottom then begin
    set_creet_sick creet
  end;
  ()

let check_collision_with_hospital creet =
  let (hosp_start, _) = game_state.hospital_zone in
  let cricket_bottom = creet.pos_y +. creet.size in
  if cricket_bottom >= hosp_start then begin
    set_creet_cured creet
  end;
  ()

let handle_bounds creet =
  if creet.pos_x +. creet.size >= game_state.max_x then begin
    creet.pos_x <- game_state.max_x -. creet.size;
    creet.dir_x <- -.creet.dir_x;
  end
  else if creet.pos_x <= 0.0 then begin
    creet.pos_x <- 0.0;
    creet.dir_x <- -.creet.dir_x;
  end;

  if creet.pos_y +. creet.size >= game_state.max_y then begin
    creet.pos_y <- game_state.max_y -. creet.size;
    creet.dir_y <- -.creet.dir_y;
  end
  else if creet.pos_y <= 0.0 then begin
    creet.pos_y <- 0.0;
    creet.dir_y <- -.creet.dir_y;
  end;
  ()

let update_screen_size () =
  let container = Dom_html.getElementById "game-container" in
  let w = float_of_int container##.clientWidth in
  let h = float_of_int container##.clientHeight in
  
  game_state.max_x <- w;
  game_state.max_y <- h;

  game_state.river_zone <- (0.0, h *. 0.05);
  game_state.hospital_zone <- (h *. 0.95, h);
  ()

let draw_creet creet =
  let div = Dom_html.getElementById ("creet-" ^ string_of_int creet.id) in
  div##.style##.left := Js.string (Printf.sprintf "%.1fpx" creet.pos_x);
  div##.style##.top := Js.string (Printf.sprintf "%.1fpx" creet.pos_y);
  div##.style##.width := Js.string (Printf.sprintf "%.1fpx" creet.size);
  div##.style##.height := Js.string (Printf.sprintf "%.1fpx" creet.size);
  ()

let add_creet_click_events creet div =
  Lwt.async (fun () ->
    Lwt_js_events.mousedowns div (fun ev _ ->
      if creet.kind = Healthy || creet.kind = Sick then begin
        Dom.preventDefault ev;
        creet.size <- 40.0;
        creet.is_being_dragged <- true;
        div##.classList##add (Js.string "dragging");
        Lwt.pick [
          Lwt_js_events.mousemoves Dom_html.window (fun ev _ ->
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
        if creet.kind = Mean then begin
          creet.size <- 30.0 *. 0.85;
        end else
          creet.size <- 30.0;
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
    creet.pos_x <- creet.pos_x +. (creet.dir_x *. creet.speed *. game_state.global_speed);
    creet.pos_y <- creet.pos_y +. (creet.dir_y *. creet.speed *. game_state.global_speed);
    let change_probability = 0.01 in
    if Random.float 1.0 < change_probability then begin
      let (new_dx, new_dy) = get_random_direction () in
      creet.dir_x <- new_dx;
      creet.dir_y <- new_dy;
    end;
  end;
  ()

let check_evolution creet =
  if creet.kind = Sick then begin
    let now = int_of_float ((new%js Js.date_now)##getTime) in
    let sick_duration = now - creet.sick_since in
    let evolution_interval = 10000 in
    if sick_duration >= creet.last_evolution_check_interval + evolution_interval then begin
      creet.last_evolution_check_interval <- creet.last_evolution_check_interval + evolution_interval;
      let evolution_chance = 0.10 in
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
  check_collision_with_hospital creet;
  check_evolution creet;
  ()

  let hunt_closest_healthy creet =
  let closest_dist = ref 1000000.0 in
  let target_dir = ref None in

  List.iter (fun other ->
    if other.id <> creet.id && other.kind = Healthy && not other.is_being_dragged then begin
      let dx = other.pos_x -. creet.pos_x in
      let dy = other.pos_y -. creet.pos_y in
      let distance = sqrt (dx *. dx +. dy *. dy) in

      if distance < !closest_dist then begin
        closest_dist := distance;
        target_dir := Some (dx /. distance, dy /. distance)
      end
    end
  ) game_state.creets;

  match !target_dir with
  | Some (tdx, tdy) ->
      creet.dir_x <- (creet.dir_x +. tdx) /. 2.0;
      creet.dir_y <- (creet.dir_y +. tdy) /. 2.0;
      
      let length = sqrt (creet.dir_x *. creet.dir_x +. creet.dir_y *. creet.dir_y) in
      if length > 0.0 then begin
        creet.dir_x <- creet.dir_x /. length;
        creet.dir_y <- creet.dir_y /. length;
      end
  | None -> ()

let creet_mean_behavior creet =
  let now = int_of_float ((new%js Js.date_now)##getTime) in
  if now - creet.evolution_since >= 60000 then begin
    creet.is_expired <- true;
  end;
  hunt_closest_healthy creet;
  ()

let creet_berserk_behavior creet =
  let now = int_of_float ((new%js Js.date_now)##getTime) in
  if now - creet.evolution_since >= 10000 then begin
    creet.size <- creet.size *. 1.1;
    creet.evolution_since <- now;
  end;
  if creet.size >= 120.0 then begin
    creet.is_expired <- true;
  end;
  ()

let creet_healthy_behavior creet =
  check_collision_with_river creet;
  List.iter (fun other ->
    if other.id <> creet.id && other.kind <> Healthy && not other.is_expired && not other.is_being_dragged then begin
      let dx = other.pos_x -. creet.pos_x in
      let dy = other.pos_y -. creet.pos_y in
      let dist_sq = (dx *. dx) +. (dy *. dy) in
      
      let r1 = creet.size /. 2.0 in
      let r2 = other.size /. 2.0 in
      let threshold = r1 +. r2 in
      
      if dist_sq <= (threshold *. threshold) then begin
        if Random.float 1.0 < 0.02 then
          set_creet_sick creet;
      end;
    end
  ) game_state.creets;
  ()

let clean_expired_creet creet =
  if creet.is_expired then begin
    let creet_id = "creet-" ^ string_of_int creet.id in
    (try
      let div = Dom_html.getElementById creet_id in
      Dom.removeChild (get_game_container ()) div
    with Not_found -> ());
    game_state.creets <- List.filter (fun c -> c.id <> creet.id) game_state.creets;
  end;
  ()

let creet_behavior_loop creet =
  Lwt.async (fun () -> 
    let rec creet_loop () =
      if game_state.is_game_over || creet.is_expired then begin
        clean_expired_creet creet;
        Lwt.return_unit
      end else begin
        let () = match creet.kind with
        | Sick -> creet_sick_behavior creet
        | Mean -> creet_mean_behavior creet
        | Berserk -> creet_berserk_behavior creet
        | Healthy -> creet_healthy_behavior creet
        in

        if not creet.is_expired then begin
          movement_change creet;
          handle_bounds creet;
          draw_creet creet;
        end;

        let%lwt () = Lwt_js.sleep (game_state.frame_per_ms /. 1000.0) in
        creet_loop ()
      end
    in
    creet_loop ()
  )

let spawn_creet () =
  let start_x = Random.float (game_state.max_x -. 20.0) in
  let start_y = Random.float (game_state.max_y -. 20.0) in
  let (final_dx, final_dy) = get_random_direction () in
  let creet = {
    id = game_state.creet_id_counter;
    kind = Healthy;
    pos_x = start_x;
    pos_y = start_y;
    dir_x = final_dx;
    dir_y = final_dy;
    speed = 1.2;
    is_expired = false;
    is_being_dragged = false;
    sick_since = 0;
    last_evolution_check_interval = 0;
    evolution_since = 0;
    size = 30.0;
  } in

  game_state.creets <- creet :: game_state.creets;
  game_state.healthy_count <- game_state.healthy_count + 1;
  game_state.creet_id_counter <- game_state.creet_id_counter + 1;

  add_creet_div creet;
  creet_behavior_loop creet;
  ()

let update_game_state () =
      let now = int_of_float ((new%js Js.date_now)##getTime) in
      if now - game_state.last_spawn_time >= 3000 && game_state.healthy_count > 0 then begin
        spawn_creet ();
        game_state.last_spawn_time <- now;
      end;
      if now - game_state.last_speed_up_time >= 10000 then begin
        game_state.global_speed <- game_state.global_speed *. 1.1;
        game_state.last_speed_up_time <- now;
      end;
  ()

let init_game_state () =
  Random.self_init ();
  let initial_time = int_of_float ((new%js Js.date_now)##getTime) in
  game_state.creet_id_counter <- 1;
  game_state.started_at <- initial_time;
  game_state.last_spawn_time <- initial_time;
  game_state.last_speed_up_time <- initial_time;
  game_state.global_speed <- 1.0;
  game_state.healthy_count <- 0;
  game_state.creets <- [];
  game_state.is_game_over <- false;
  game_state.frame_per_ms <- 1000.0 /. 60.0;
  game_state.max_x <- 0.0;
  game_state.max_y <- 0.0;
  game_state.river_zone <- (0.0, 0.0);
  game_state.hospital_zone <- (0.0, 0.0);
  ()

let rec start_engine last_time =
  let now = int_of_float ((new%js Js.date_now)##getTime) in
  let delta = now - last_time in
  if game_state.is_game_over then
    ()
  else if float_of_int (delta) >= game_state.frame_per_ms then begin
    if game_state.healthy_count <= 0 then begin
      game_state.is_game_over <- true;
      let death_div = Dom_html.getElementById "death-screen" in
        death_div##.classList##add (Js.string "active");
        let _ = Dom_html.addEventListener death_div Dom_html.Event.click 
          (Dom_html.handler (fun _ -> 
            Dom_html.window##.location##reload; 
            Js._true)) 
          Js._false 
        in
        ()
    end else begin
      update_game_state();
      ignore (Dom_html.window##requestAnimationFrame (Js.wrap_callback (fun _ -> start_engine now)));
      ()
    end
  end else begin
    ignore (Dom_html.window##requestAnimationFrame (Js.wrap_callback (fun _ -> start_engine last_time)))
  end;
  ()

  let setup_resize_listener () =
    Dom_html.window##.onresize := Dom_html.handler (fun _ev ->
      update_screen_size ();
      Js._true
    );
  ()

let start_game () =
  init_game_state();
  update_screen_size();
  setup_resize_listener ();
  let rec starting_creets n =
    if n > 0 then begin
      spawn_creet ();
      starting_creets (n - 1)
    end
  in starting_creets (Random.int 6 + 5);
  start_engine game_state.started_at;
  ()

let _ =
  let%lwt _ = Lwt_js_events.onload () in
    start_game ();
    Lwt.return_unit
]