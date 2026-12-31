type 'a t = {
    ctrl: bool;
    alt: bool;
    shift: bool;

    code: int;
    msg: 'a;
}

val create: 'a -> code: int -> ?shift: bool -> ?ctrl: bool -> ?alt: bool -> unit -> 'a t

val solve_hotkey_list: 'a t list -> int -> int -> 'a option

val get_solver: 'a t list -> ('a -> unit) -> 'b -> 'c -> Tsdl.Sdl.event -> unit
