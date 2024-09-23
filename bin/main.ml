open Base
open Riot

type Message.t += Tty_resize of Terminal.Size.dimensions option

type screen =
  | Main_menu
  | Active_game of Screen_active_game.model
  | Settings

type model =
  { curr_screen : screen;
    time_start : float;
    last_update : float
  }

let initial_model =
  { curr_screen = Active_game Screen_active_game.initial_model;
    time_start = Unix.time ();
    last_update = Unix.time ()
  }
;;

let _touch_unused =
  let _ = Main_menu in
  let _ = Settings in
  let _ = initial_model.time_start in
  let _ = initial_model.last_update in
  ()
;;

let init _model =
  let _ = Tty_resize (Terminal.Size.get_dimensions ()) in
  (* TODO: emit Tty_resize event *)
  (* let minttea_pid = self () in *)
  (* Terminal.Size.( *)
  (*   set_changed_callback (fun () -> *)
  (*     Tty_resize (get_dimensions ()) |> send minttea_pid)); *)
  Minttea.Command.Seq [ Enter_alt_screen; Hide_cursor ]
;;

(* TODO: This is only for debugging *)
let force_update model = { model with last_update = Unix.time () }

let update event model =
  let open Minttea in
  match event with
  | Event.KeyDown (Key "q") -> model, Command.Quit
  | Event.KeyDown (Key "u") -> force_update model, Command.Noop
  | Event.Custom (Tty_resize _) -> failwith "TODO: handle TTY resize"
  | _ ->
    (match model.curr_screen with
     | Active_game sub ->
       let sub, cmd = Screen_active_game.update event sub in
       { model with curr_screen = Active_game sub }, cmd
     | Main_menu -> failwith "Main Menu not yet implemented"
     | Settings -> failwith "Settiings not yet implemented")
;;

let view model =
  match model.curr_screen with
  | Active_game sub -> Screen_active_game.view sub
  | Main_menu -> failwith "Main Menu not yet implemented"
  | Settings -> failwith "Settiings not yet implemented"
;;

let app = Minttea.app ~init ~update ~view ()
let () = Minttea.start app ~initial_model
