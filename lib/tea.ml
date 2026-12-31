open Tsdl

class virtual ['a] widget = object
    method virtual onclick : int * int -> 'a option
    method virtual onmotion : int * int -> 'a option
    method virtual oninput : string -> 'a option
    method virtual onkey : Sdl.keycode -> Sdl.keymod -> 'a option
    method virtual draw : x:int -> y:int -> w:int -> h:int -> Sdl.renderer -> unit
end

let to_widget x = (x :> _ widget)

class ['msg] basic ?(hotkeys: 'msg Hotkeys.t list = []) () = object
    inherit ['msg] widget

    val mutable children : 'msg widget list = []
    method set_children ch = children <- ch
    method get_children () = children

    method onclick pos =
        List.find_map (fun child -> child#onclick pos) children
    method onmotion pos =
        List.find_map (fun child -> child#onmotion pos) children
    method oninput text =
        List.find_map (fun child -> child#oninput text) children
    method onkey keycode keymod =
        match Hotkeys.solve_hotkey_list hotkeys keycode keymod with
        | None ->
            List.find_map (fun child -> child#onkey keycode keymod) children
        | Some msg -> Some msg

    method draw ~x:_ ~y:_ ~w:_ ~h:_ _ = ()
end


type ('state, 'msg) app = {
    mutable state: 'state;
    mutable root: 'msg widget;
    view: 'state -> 'msg widget;
    update: 'state -> 'msg -> 'state;
}


let app_loop (a : ('state, 'msg) app) (renderer: Sdl.renderer) =
    Sdl.render_present renderer;
    
    let e = Sdl.Event.create () in

    let send_message msg =
        match msg with
        | Some e -> a.state <- (a.update a.state e)
        | None -> ()
    in

    let rec event_loop () =
        if Sdl.poll_event (Some e)
        then
            match Sdl.Event.(enum (get e typ)) with
            | `Quit -> ()
            | `Drop_file -> Sdl.Event.drop_file_free e; event_loop ()
            | `Mouse_button_down ->
                let mx = Sdl.Event.(get e mouse_button_x) in
                let my = Sdl.Event.(get e mouse_button_y) in
                send_message (a.root#onclick (mx, my) ); event_loop ()
            | `Text_input ->
                send_message (a.root#oninput Sdl.Event.(get e text_input_text));
                event_loop ()
            | `Key_down ->
                let keycode = Sdl.Event.(get e keyboard_keycode) in
                let keymod = Sdl.Event.(get e keyboard_keymod) in
                send_message (a.root#onkey keycode keymod); event_loop ()
            | `Mouse_motion | `Finger_motion ->
                let mx = Sdl.Event.(get e mouse_motion_x) in
                let my = Sdl.Event.(get e mouse_motion_y) in
                send_message (a.root#onmotion (mx, my)); event_loop ()
            | _ -> event_loop ()
        else begin
            a.root <- (a.view a.state);
            let _ = Sdl.set_render_draw_color renderer 255 255 255 255 in 
            let _ = Sdl.render_clear renderer in
            let (w, h) = Result.get_ok (Sdl.get_renderer_output_size renderer) in
            a.root#draw ~x:0 ~y:0 ~w ~h renderer;
            Sdl.render_present renderer;
            Sdl.delay 5l;
            event_loop ();
        end
    in
    
    event_loop ()
