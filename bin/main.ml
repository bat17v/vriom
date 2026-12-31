open Result.Syntax
open Tsdl
open Tsdl_ttf

open Vriom
open Vriom.Tea

type msg =
    | Clicked of int * int
    | Motion of int * int
    | Text of string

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

type state = {
    buffer: string;
    cursor_pos: int;

    select_s: int;
    select_e: int;
}

let get_sel_l s = min s.select_s s.select_e
let get_sel_r s = max s.select_s s.select_e
let is_select s = s.select_s <> s.select_e

let clear_select s = { s with select_e = s.select_s }

class textarea (font: Ttf.font) (s: state) = object
    inherit [msg] basic ~hotkeys:hotkey_pad ()

    method! oninput st = Some (Text st)
    method! onclick (x, y) = Some (Clicked (x, y))
    method! onmotion (x, y) = Some (Motion (x, y))

    method! draw ~x ~y ~w ~h:(_:int) renderer =
        let ls = Text.split_to_pars font s.buffer 360 in
        let color = Sdl.Color.create ~r:0 ~g:0 ~b:0 ~a:255 in
        let () = if is_select s
        then
            Text.draw_selection renderer font (get_sel_l s) (get_sel_r s) 20 20 ls
        else
            let (x, y) = Text.get_cursor_geometry font ls s.cursor_pos in
            let rect = Sdl.Rect.create ~x:(20 + x) ~y:(20 + y) ~w:2 ~h:(Ttf.font_line_skip font) in
            let _ = Sdl.set_render_draw_color renderer 0 0 255 255 in
            let _ = Sdl.render_draw_rect renderer (Some rect) in ()
        in

        let oy = Text.draw_pars renderer font color 20 20 ls in

        let rect = Sdl.Rect.create ~x:10 ~y:10 ~w:380 ~h:(oy+4) in
        let _ = Sdl.set_render_draw_color renderer 255 0 0 255 in
        let _ = Sdl.render_draw_rect renderer (Some rect) in
        ()
end

let _ = Ttf.init ()

let find_system_font (family : string) : string option =
    let cmd = Printf.sprintf "fc-match -f '%%{file}' %s" (Filename.quote family) in
    try
        let ic = Unix.open_process_in cmd in
        let path = In_channel.input_all ic in
        match Unix.close_process_in ic with
        | Unix.WEXITED 0 when path <> "" && Sys.file_exists path -> Some path
        | _ -> None
    with _ -> None

let font = Result.get_ok (Ttf.open_font (Option.get (find_system_font "Ubuntu")) 17)

let update (s: state) (m: msg) =
    match (m, is_select s) with
    | Clicked (x, y), _ ->
        let (mask, _) = Sdl.get_mouse_state () in
        let pressed = Int32.logand Sdl.Button.lmask mask <> 0l in
        let pressed_shift = (Sdl.get_mod_state () land Sdl.Kmod.shift) <> 0 in
        let ls = Text.split_to_pars font s.buffer 360 in
        if pressed
        then begin
            let new_pos = Text.find_cursor_pos font ls (x - 20) (y - 20) in
            if pressed_shift
            then begin
                { s with select_s = s.cursor_pos; select_e = new_pos }
            end else begin
                { s with cursor_pos = new_pos; select_s = new_pos; select_e = new_pos }
            end;
        end else s
    | Motion (x, y), _ ->
        let (mask, _) = Sdl.get_mouse_state () in
        let pressed = Int32.logand Sdl.Button.lmask mask <> 0l in
        let ls = Text.split_to_pars font s.buffer 360 in
        if pressed
        then { s with select_e = Text.find_cursor_pos ~allow_invisible:true font ls (x - 20) (y - 20) }
        else s

    | Text st, false ->
        { s with buffer = Text.insert_text s.buffer s.cursor_pos st; cursor_pos = s.cursor_pos + 1 }
    | Text st, true ->
        let l = get_sel_l s in
        let buf = Text.delete_symbols s.buffer l (get_sel_r s) in
        clear_select { s with buffer = Text.insert_text buf l st; cursor_pos = l + 1 }

    | Enter, false ->
        { s with buffer = Text.insert_text s.buffer s.cursor_pos "\n"; cursor_pos = s.cursor_pos + 1 }
    | Backspace, false ->
        if s.cursor_pos > 0 then
          { s with
            buffer = Text.delete_symbols s.buffer (s.cursor_pos - 1) s.cursor_pos;
            cursor_pos = s.cursor_pos - 1 }
        else s
    | Delete, false ->
        if s.cursor_pos < Text.grph_len s.buffer then
          { s with buffer = Text.delete_symbols s.buffer s.cursor_pos (s.cursor_pos + 1) }
        else s
    | Left, false ->
        { s with cursor_pos = max 0 (s.cursor_pos - 1) }
    | Right, false ->
        { s with cursor_pos = min (Text.grph_len s.buffer) (s.cursor_pos + 1) }
    | LeftShift, false ->
        { s with select_s = s.cursor_pos; select_e = max 0 (s.cursor_pos - 1) }
    | RightShift, false ->
        { s with select_s = s.cursor_pos; select_e = min (Text.grph_len s.buffer) (s.cursor_pos + 1) }
  
    | Enter, true ->
        let l = get_sel_l s in
        let buf = Text.delete_symbols s.buffer l (get_sel_r s) in
        clear_select { s with buffer = Text.insert_text buf l "\n"; cursor_pos = l + 1 }
  
    | Backspace, true | Delete, true ->
        let l = get_sel_l s in
        clear_select { s with buffer = Text.delete_symbols s.buffer l (get_sel_r s); cursor_pos = l }
    | Left, true ->
        clear_select { s with cursor_pos = get_sel_l s }
    | Right, true ->
        clear_select { s with cursor_pos = get_sel_r s }
    | LeftShift, true ->
        { s with select_e = max 0 (s.select_e - 1) }
    | RightShift, true ->
        { s with select_e = min (Text.grph_len s.buffer) (s.select_e + 1) }
  
    | CtrlA, _ ->
        { s with select_s = 0; select_e = Text.grph_len s.buffer }
  
    | _ -> s

let view (s: state) =
    to_widget (new textarea font s)

let main () =
    let inits = Sdl.Init.(video + events) in
    let* () = Sdl.init inits in
    let flags = Sdl.Window.(shown + mouse_focus + resizable + allow_highdpi) in
    let* w = Sdl.create_window ~w:640 ~h:480 "My Vriom" flags in
    let+ r = Sdl.create_renderer ~index:(-1) ~flags:Sdl.Renderer.software w in
    let a = {
        state = {buffer = ""; cursor_pos = 0; select_s = 0; select_e = 0;};
        root = to_widget (new basic ());
        update = update;
        view = view;
    } in
    Vriom.Tea.app_loop a r;
    Sdl.destroy_window w;
    Sdl.destroy_renderer r;
    Sdl.quit ()

let _ = main ()
