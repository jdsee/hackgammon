open Base
open Riot

type Message.t += Tty_resize of Terminal.Size.dimensions option

type screen =
  | Main_menu
  | Active_game of Active_game_screen.model
  | Settings

type model =
  { curr_screen : screen;
    time_start : float;
    last_update : float
  }

let initial_model =
  { curr_screen = Active_game Active_game_screen.initial_model;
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
       let sub, cmd = Active_game_screen.update event sub in
       { model with curr_screen = Active_game sub }, cmd
     | Main_menu -> failwith "Main Menu not yet implemented"
     | Settings -> failwith "Settiings not yet implemented")
;;

let view model =
  match model.curr_screen with
  | Active_game sub -> Active_game_screen.view sub
  | Main_menu -> failwith "Main Menu not yet implemented"
  | Settings -> failwith "Settiings not yet implemented"
;;

let setup_file_logging ?(level = Logs.Info) filename =
  let out_channel =
    Stdlib.open_out_gen [ Open_creat; Open_append; Open_text ] 0o666 filename
  in
  let file_fmt = Stdlib.Format.formatter_of_out_channel out_channel in
  let reporter = Logs.format_reporter ~dst:file_fmt () in
  Logs.set_reporter reporter;
  Logs.set_level (Some level)
;;

let app = Minttea.app ~init ~update ~view ()

let () =
  setup_file_logging "hackgammon.log" ~level:Logs.Debug;
  Logs.info (fun m -> m "Welcome to Hackgammon");
  Minttea.start app ~initial_model
;;
