(** Finds the types in Core that are too large for C.

    `Interface` and `Check` report each type of the program that is too large,
    wherever they can see it. They cannot see all the types of an application of
    a functor:

    {v
    // many.clm
    module many(elem : Any) {
        int none() {
            elem::Key[2000000000]*? all = nullptr;
            return all == nullptr ? 0 : 1;
        }
    }

    // main.clm
    module large = many::many(bytes);         a bytes::Key has 1000000000 bytes
    v}

    `many.clm` is checked for any `Key`, so nothing is wrong there. For `main`
    there is only the `int()` of `none`, as the interface of a functor does not
    say what is in its functions. The array is there once [Mono.Instance] has
    made the code of `large`, and that is what the driver gives to {!too_large}.

    The interface does not say either what an abstract type of `large` is. The
    code need not use it, so the driver gives these types too. *)

type too_large = { ty : Core.ty; reason : Size_errors.reason }

val too_large : ?also:Core.ty list -> Core.t -> too_large list
(** [too_large ~also core] is each type in the module [core] or in [also] that
    is too large, once. [core] has the structs of [also] among its [adts]. A
    type that has another one of these in it by value is not among them. *)
