open Result.Syntax
open Tsdl

open Vriom.Tea

let make_square x y w h: Sdl.Event.enum widget =
    (module struct
        type msg = Sdl.Event.enum
        let x = x
        let y = y
        let draw renderer =
            let rect = Sdl.Rect.create ~x:x ~y:y ~w:w ~h:h in
            let _ = Sdl.set_render_draw_color renderer 0 0 0 255 in
            let _ = Sdl.render_draw_rect renderer (Some rect) in
            ()
        let onclick () = `Finger_down
    end)

let main () =
    let inits = Sdl.Init.(video + events) in
    let* () = Sdl.init inits in
    let flags = Sdl.Window.(shown + mouse_focus + resizable) in
    let* w = Sdl.create_window ~w:640 ~h:480 "My Vriom" flags in
    let+ r = Sdl.create_renderer ~index:(-1) ~flags:Sdl.Renderer.software w in
    let a: (int, Sdl.Event.enum) Vriom.Tea.app = {
        state = 0; widgets = [];
        update = (fun x e ->
            if e = `Mouse_button_down then x + 1 else x);
        view = (fun s -> [make_square 10 10 (50 * s) 50]);
    } in
    Vriom.Tea.app_loop a r;
    Sdl.destroy_window w;
    Sdl.destroy_renderer r;
    Sdl.quit ()

let _ = main ()
