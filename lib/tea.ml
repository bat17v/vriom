open Tsdl

module type WIDGET = sig
    type msg
    val x : int
    val y : int
    val onclick : unit -> msg
    val draw : Sdl.renderer -> unit
end

type 'a widget = (module WIDGET with type msg = 'a)

type ('state, 'msg) app = {
    mutable state: 'state;
    mutable widgets: 'msg widget list;
    view: 'state -> 'msg widget list;
    update: 'state -> 'msg -> 'state;
}


let rec app_loop (a : ('state, 'msg) app) (renderer: Sdl.renderer) =
    Sdl.render_present renderer;
    
    let e = Sdl.Event.create () in

    let rec event_loop () =
        if Sdl.poll_event (Some e)
        then
            match Sdl.Event.(enum (get e typ)) with
            | `Quit -> ()
            | `Drop_file -> Sdl.Event.drop_file_free e; event_loop ()
            | e -> a.state <- (a.update a.state e); event_loop ()
        else begin
            a.widgets <- (a.view a.state);
            let _ = Sdl.set_render_draw_color renderer 255 255 255 255 in 
            let _ = Sdl.render_clear renderer in
            List.iter (fun e ->
                let module W = (val e: WIDGET with type msg = 'msg) in
                W.draw renderer
            ) a.widgets;
            Sdl.render_present renderer;
            Sdl.delay 5l;
            event_loop ();
        end
    in
    
    event_loop ()
