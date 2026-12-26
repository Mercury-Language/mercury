:- module gh158.

:- interface.
:- import_module io.

:- pred main(io::di, io::uo) is det.

:- implementation.

:- import_module bt_array.
:- import_module list.

main(!IO) :-
    % 1. An array with bounds 1 to 3.
    bt_array.from_list(1, [10, 20, 30], ArrayA),
    bt_array.lookup(ArrayA, 1, ItemA),
    io.write_line(ItemA, !IO),

    % 2. fetch_items, on an array with bounds 0 to 3.
    bt_array.from_list(0, [10, 20, 30, 40], ArrayB),
    bt_array.fetch_items(ArrayB, 2, 3, ItemsB),
    io.write_line(ItemsB, !IO).
