open Bogue
open Tsdl
open Tsdl_ttf

module W = Widget
module L = Layout

open Vriom

let _ = Ttf.init ()

let font = Result.get_ok (Ttf.open_font (Option.get (Theme.get_font_path_opt "Ubuntu-R.ttf")) 20)

type message =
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
    Hotkey.create Enter ~code:Sdl.K.return ();
    Hotkey.create Enter ~code:Sdl.K.kp_enter ();
    Hotkey.create Backspace ~code:Sdl.K.backspace ();
    Hotkey.create Delete ~code:Sdl.K.delete ();
    Hotkey.create Right ~code:Sdl.K.right ();
    Hotkey.create Left ~code:Sdl.K.left ();

    Hotkey.create RightShift ~code:Sdl.K.right ~shift:true ();
    Hotkey.create LeftShift ~code:Sdl.K.left ~shift:true ();

    Hotkey.create CtrlA ~code:Sdl.K.a ~ctrl:true ();
]

let create_widget () =
    let buffer = ref "" in
    let cursor_pos = ref 0 in

    let select_s = ref 0 in
    let select_e = ref 0 in
    let get_sel_l () = min !select_e !select_s in
    let get_sel_r () = max !select_e !select_s in
    let clear_select () = select_e := !select_s in
    let is_select () = !select_s <> !select_e in

    let area_widget = W.sdl_area ~w:400 ~h:200 () in

    let draw renderer =
        let () = Sdl.start_text_input () in
        let _ = Sdl.set_render_draw_color renderer 255 255 255 255 in 
        let _ = Sdl.render_clear renderer in

        let ls = Text.split_to_pars font !buffer 360 in
        let color = Sdl.Color.create ~r:0 ~g:0 ~b:0 ~a:255 in
        let () = if is_select ()
        then
            Text.draw_selection renderer font (get_sel_l ()) (get_sel_r ()) 20 20 ls
        else
            let (x, y) = Text.get_cursor_geometry font ls !cursor_pos in
            let rect = Sdl.Rect.create ~x:(20 + x) ~y:(20 + y) ~w:2 ~h:(Ttf.font_line_skip font) in
            let _ = Sdl.set_render_draw_color renderer 0 0 255 255 in
            let _ = Sdl.render_draw_rect renderer (Some rect) in ()
        in

        let oy = Text.draw_pars renderer font color 20 20 ls in

        let rect = Sdl.Rect.create ~x:10 ~y:10 ~w:380 ~h:(oy+4) in
        let _ = Sdl.set_render_draw_color renderer 255 0 0 255 in
        let _ = Sdl.render_draw_rect renderer (Some rect) in
        ()
    in

    let area = W.get_sdl_area area_widget in

    let on_text_input _ _ ev =
        if is_select ()
        then begin
            buffer := Text.delete_symbols !buffer (get_sel_l ()) (get_sel_r ());
            cursor_pos := (get_sel_l ());
            clear_select ();
        end else ();
        let text = Sdl.Event.(get ev text_input_text) in
        buffer := Text.insert_text !buffer !cursor_pos text;
        cursor_pos := !cursor_pos + 1;
        Sdl_area.update area;
        W.update area_widget
    in

    let on_hotkey msg =
        match (msg, is_select ()) with
        | Enter, false ->
            buffer := Text.insert_text !buffer !cursor_pos "\n";
            cursor_pos := !cursor_pos + 1;
        | Backspace, false ->
            if !cursor_pos > 0 then begin
            buffer := Text.delete_symbols !buffer (!cursor_pos - 1) !cursor_pos;
            cursor_pos := !cursor_pos - 1;
            end else ()
        | Delete, false ->
            if !cursor_pos < (Text.grph_len !buffer) then begin
            buffer := Text.delete_symbols !buffer !cursor_pos (!cursor_pos + 1);
            end else ()
        | Left, false ->
            cursor_pos := (max 0 (!cursor_pos - 1));
        | Right, false ->
            cursor_pos := (min (Text.grph_len !buffer) (!cursor_pos + 1));
        | LeftShift, false ->
            select_s := !cursor_pos;
            select_e := (max 0 (!cursor_pos - 1));
        | RightShift, false ->
            select_s := !cursor_pos;
            select_e := (min (Text.grph_len !buffer) (!cursor_pos + 1));
        
        | Enter, true ->
            buffer := Text.delete_symbols !buffer (get_sel_l ()) (get_sel_r ());
            buffer := Text.insert_text !buffer (get_sel_l ()) "\n";
            cursor_pos := (get_sel_l ()) + 1;
            clear_select ();
        | Backspace, true | Delete, true ->
            buffer := Text.delete_symbols !buffer (get_sel_l ()) (get_sel_r ());
            cursor_pos := (get_sel_l ());
            clear_select ();
        | Left, true ->
            cursor_pos := (get_sel_l ());
            clear_select ();
        | Right, true ->
            cursor_pos := (get_sel_r ());
            clear_select ();
        | LeftShift, true ->
            select_e := (max 0 (!select_e - 1));
        | RightShift, true ->
            select_e := (min (Text.grph_len !buffer) (!select_e + 1));

        | CtrlA, _ ->
            select_s := 0;
            select_e := Text.grph_len !buffer;

        | _ -> ();
        ;
        Sdl_area.update area;
        W.update area_widget
    in

    let on_mouse _ _ ev =
        let (x, y) = Sdl_area.pointer_pos area ev in
        let (mask, _) = Sdl.get_mouse_state () in
        let pressed = Int32.logand Sdl.Button.lmask mask <> 0l in
        let pressed_shift = (Sdl.get_mod_state () land Sdl.Kmod.shift) <> 0 in
        let ls = Text.split_to_pars font !buffer 360 in
        if pressed
        then begin
            let new_pos = Text.find_cursor_pos font ls (x - 20) (y - 20) in
            if pressed_shift
            then begin
                select_s := !cursor_pos;
                select_e := new_pos
            end else begin
                cursor_pos := new_pos;
                select_s := new_pos;
                select_e := new_pos;
            end;
            Sdl_area.update area;
            W.update area_widget
        end else ()
    in

    let on_motion _ _ ev =
        let (x, y) = Sdl_area.pointer_pos area ev in
        let (mask, _) = Sdl.get_mouse_state () in
        let pressed = Int32.logand Sdl.Button.lmask mask <> 0l in
        let ls = Text.split_to_pars font !buffer 360 in
        if pressed
            then select_e := Text.find_cursor_pos ~allow_invisible:true font ls (x - 20) (y - 20)
            else ();
        Sdl_area.update area;
        W.update area_widget
    in

    let () = Sdl_area.add area draw in

    let conn_input = W.connect_main area_widget area_widget on_text_input Trigger.[text_input] in
    let conn_hotkeys = W.connect_main area_widget area_widget (Hotkeys.get_solver hotkey_pad on_hotkey) Trigger.[key_down] in
    let conn_motion = W.connect_main area_widget area_widget on_motion Trigger.pointer_motion in
    let conn_down = W.connect_main area_widget area_widget on_mouse Trigger.buttons_down in

    area_widget, [conn_input; conn_hotkeys; conn_motion; conn_down]

let () =
    let (widget, connects) = create_widget () in
    let layout = L.resident ~keyboard_focus:true widget in
    let board = Bogue.of_layout ~connections:connects layout in
    Bogue.run ~after_display:(fun () -> L.claim_keyboard_focus layout) board
