(** Finds out whether the alignment is why a pointer does not convert, to say so
    in the error. After

    {v
    typedef struct desc desc_t __attribute__((aligned(16)));    in a C header

    virtio::desc_t* first = &plain;                              in Clam
    v}

    a [struct desc] that is called `plain` can be at any multiple of 8, and
    `first` has to point to a multiple of 16. *)

(** What an address is a multiple of. *)
type alignment =
  | Bytes of int  (** 16, for a `virtio::desc_t` *)
  | Of_unread_struct
      (** That of a C struct or union with a member that is not implemented, as
          [struct signal { int n; _Complex double z; }]. Its members are not
          kept, so there is no number here. A typedef of it with an
          `aligned(16)` has [Bytes 16]. *)

type t = {
  asked : alignment;  (** what the address has to be a multiple of: 16 *)
  promised : alignment;  (** what it is known to be a multiple of: 8 *)
  typedef : string option;
      (** a name of a C header for the type with the alignment that is asked
          for, as `desc_t` *)
}

val between : State.t -> expected:Ty.t -> found:Ty.slot -> t option
(** [between st ~expected ~found] is for a value of the type [found] that does
    not convert to [expected], and is [None] if another alignment would not
    help. *)
