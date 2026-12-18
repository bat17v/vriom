open Result.Syntax
open Tsdl

let main () =
    let inits = Sdl.Init.(video + events) in
    let* () = Sdl.init inits in
    let flags = Sdl.Window.(shown + mouse_focus + resizable) in
    let* w = Sdl.create_window ~w:640 ~h:480 "My Vriom" flags in
    let+ r = Sdl.create_renderer ~index:(-1) ~flags:Sdl.Renderer.software w in
    Vriom.App.app_loop r;
    Sdl.destroy_window w;
    Sdl.quit ()

let _ = main ()
