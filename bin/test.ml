open Result.Syntax
open Tsdl

open Vriom
open Vriom.Tea

type msg =
    | Clicked

    | Enter
    | Backspace
    | Delete
    | Right
    | Left

    | RightShift
    | LeftShift

    | CtrlA

    | Esc

let hotkey_pad = Hotkeys.[
    create Enter ~code:Sdl.K.return ();
    create Enter ~code:Sdl.K.kp_enter ();
    create Backspace ~code:Sdl.K.backspace ();
    create Delete ~code:Sdl.K.delete ();
    create Right ~code:Sdl.K.right ();
    create Left ~code:Sdl.K.left ();

    create RightShift ~code:Sdl.K.right ~shift:true ();
    create LeftShift ~code:Sdl.K.left ~shift:true ();

    create CtrlA ~code:Sdl.K.a ~ctrl:true ();
]

class square (w: int) (h: int) = object
    inherit [msg] basic ()

    method! onclick (_, _) = Some Clicked

    method! oninput s = print_endline s; None

    method! draw ~x ~y ~w:(_:int) ~h:(_:int) renderer =
        let rect = Sdl.Rect.create ~x:x ~y:y ~w:w ~h:h in
        let _ = Sdl.set_render_draw_color renderer 0 0 0 255 in
        let _ = Sdl.render_draw_rect renderer (Some rect) in
        ()
end

type state = {
    x: int;
    y: int;
}

let update (s: state) (m: msg) =
    if m = Clicked then { s with x = s.x + 1 } else s

let view (s: state) =
    to_widget (new square (50 * s.x) 50)

let main () =
    let inits = Sdl.Init.(video + events) in
    let* () = Sdl.init inits in
    let flags = Sdl.Window.(shown + mouse_focus + resizable + allow_highdpi) in
    let* w = Sdl.create_window ~w:640 ~h:480 "My Vriom" flags in
    let+ r = Sdl.create_renderer ~index:(-1) ~flags:Sdl.Renderer.software w in
    let a = {
        state = {x = 0; y = 0;};
        root = to_widget (new square 0 0);
        update = update;
        view = view;
    } in
    Vriom.Tea.app_loop a r;
    Sdl.destroy_window w;
    Sdl.destroy_renderer r;
    Sdl.quit ()

let _ = main ()
