(** Finds out whether the alignment is why a pointer does not convert, to say so
    in the error. After

    {v
    typedef struct desc desc_t __attribute__((aligned(16)));    in a C header

    virtio::desc_t* first = &plain;                              in Clam
    v}

    a [struct desc] that is called `plain` can be at any multiple of 8, and
    `first` has to point to a multiple of 16. *)

type t = {
  asked : int;  (** what the address has to be a multiple of: 16 *)
  promised : int;  (** what it is known to be a multiple of: 8 *)
  typedef : string option;
      (** a name of a C header for the type with the alignment that is asked
          for, as `desc_t` *)
}

val between : State.t -> expected:Ty.t -> found:Ty.slot -> t option
(** [between st ~expected ~found] is for a value of the type [found] that does
    not convert to [expected], and is [None] if another alignment would not
    help. *)
