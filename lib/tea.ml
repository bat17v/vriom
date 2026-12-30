open Tsdl

class type ['a] widget = object
    method onclick : unit -> 'a option
    method draw : x:int -> y:int -> w:int -> h:int -> Sdl.renderer -> unit
end

class ['msg] basic : ['msg] widget = object
    method onclick () = None
    method draw ~x:_ ~y:_ ~w:_ ~h:_ _ = ()
end


type ('state, 'msg) app = {
    mutable state: 'state;
    mutable widgets: 'msg widget list;
    view: 'state -> 'msg widget list;
    update: 'state -> 'msg -> 'state;
}


let app_loop (a : ('state, 'msg) app) (renderer: Sdl.renderer) =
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
                e#draw ~x:5 ~y:5 ~w:1000 ~h:1000 renderer;
            ) a.widgets;
            Sdl.render_present renderer;
            Sdl.delay 5l;
            event_loop ();
        end
    in
    
    event_loop ()
