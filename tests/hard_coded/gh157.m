%---------------------------------------------------------------------------%
% vim: ts=4 sw=4 et ft=mercury
%---------------------------------------------------------------------------%

:- module gh157.
:- interface.
:- import_module io.

:- pred main(io::di, io::uo) is det.

:- implementation.

:- import_module list.
:- import_module ra_list.

main(!IO) :-
    % 1. Replace the second element of a two-element list.
    ra_list.cons(10, ra_list.singleton(20), RaListA),
    ( if ra_list.update(1, 99, RaListA, RaListB) then
        ra_list.ra_list_to_list(RaListB, ListB),
        io.write_line(ListB, !IO)
    else
        io.write_string("update failed\n", !IO)
    ),

    % 2. Convert a list to an ra_list and back.
    ra_list.list_to_ra_list([10, 20], RaListC),
    ra_list.ra_list_to_list(RaListC, ListC),
    io.write_line(ListC, !IO).
