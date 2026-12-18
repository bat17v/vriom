open Tsdl

let rec app_loop (renderer: Sdl.renderer) =
    Sdl.render_present renderer;
    
    let e = Sdl.Event.create () in

    let rec event_loop () =
        if Sdl.poll_event (Some e)
        then match Sdl.Event.(enum (get e typ)) with
        | `Quit -> ()
        | `Drop_file -> Sdl.Event.drop_file_free e; event_loop ()
        | _ -> event_loop ()
        else (Sdl.delay 5l; event_loop ())
    in
    
    event_loop ()
