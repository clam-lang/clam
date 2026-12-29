(** Finds headers that are fine alone, and not in one C file.

    Each import is read by itself, but a module becomes one C file that includes
    the headers of them all. There, a header can change the next:

    {v
    // seven.h            // room.h
    #define SIZE 7        #ifndef SIZE
                          #define SIZE 4
                          #endif
                          static int room(void) { return SIZE; }
    v}

    Alone, `room` returns 4. After `seven.h` it would return 7, and nothing in
    the C would tell. So the headers are read together, and what the module uses
    of them is compared with what it was. *)

val check :
  Header_parse.configuration ->
  root:Path.t ->
  C_include.entity list ->
  (unit, string list) result
(** As {!C_headers.check_compatible}. *)
