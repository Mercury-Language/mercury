%---------------------------------------------------------------------------%
% vim: ts=4 sw=4 et ft=mercury
%---------------------------------------------------------------------------%
%
% Test string.check_well_formedness/2.
%
% Each ill-formed test string is constructed from a list of code units.
% Every test case has one list for targets whose strings are UTF-8 encoded
% (C) and one for targets whose strings are UTF-16 encoded (C#, Java).
% The two lists in each test case are chosen so that the expected offset
% is the same in both encodings, letting all backends share one .exp file.
%
% When this test was written, the C implementation of check_well_formedness
% (MR_utf8_find_ill_formed_char in runtime/mercury_string.c) returned
% the offset just *after* the first ill-formed code unit sequence,
% instead of the offset at which that sequence starts.
%
%---------------------------------------------------------------------------%

:- module check_well_formedness.
:- interface.

:- import_module io.

:- pred main(io::di, io::uo) is det.

%---------------------------------------------------------------------------%
%---------------------------------------------------------------------------%

:- implementation.

:- import_module list.
:- import_module string.

%---------------------------------------------------------------------------%

main(!IO) :-
    list.foldl(test_well_formed, well_formed_cases, !IO),
    list.foldl(test_ill_formed, ill_formed_cases, !IO).

%---------------------------------------------------------------------------%

:- type well_formed_case
    --->    well_formed_case(
                wfc_desc        :: string,
                wfc_string      :: string
            ).

:- func well_formed_cases = list(well_formed_case).

well_formed_cases = [
    well_formed_case("empty string", ""),
    well_formed_case("ASCII only", "abc"),
    % U+00E9 takes two UTF-8 code units; U+1F600 takes four UTF-8 code units
    % and two UTF-16 code units (a surrogate pair).
    well_formed_case("multi-unit code points", "a\u00e9\U0001f600z")
].

:- pred test_well_formed(well_formed_case::in, io::di, io::uo) is det.

test_well_formed(Case, !IO) :-
    Case = well_formed_case(Desc, Str),
    check_well_formedness(Str, Result),
    io.format("%46s: %s\n", [s(Desc), s(string.string(Result))], !IO).

%---------------------------------------------------------------------------%

:- type ill_formed_case
    --->    ill_formed_case(
                ifc_desc        :: string,
                ifc_utf8        :: list(int),
                ifc_utf16       :: list(int)
            ).

:- func ill_formed_cases = list(ill_formed_case).

ill_formed_cases = [
    % UTF-8: a continuation byte with no lead byte.
    % UTF-16: a low surrogate with no preceding high surrogate.
    ill_formed_case("lone trailing unit after \"ab\"",
        [0x61, 0x62, 0x80, 0x63, 0x64],
        [0x61, 0x62, 0xDC00, 0x63, 0x64]),

    % UTF-8: a lead byte followed by an ASCII byte.
    % UTF-16: a high surrogate followed by a non-surrogate.
    ill_formed_case("lone leading unit before \"b\"",
        [0x61, 0xC3, 0x62],
        [0x61, 0xD800, 0x62]),

    % UTF-8: the first two bytes of a three-byte sequence.
    % UTF-16: a high surrogate at the end of the string.
    ill_formed_case("truncated sequence at end",
        [0x61, 0x62, 0xE2, 0x82],
        [0x61, 0x62, 0xD83D]),

    % UTF-8: a byte that can never occur in UTF-8.
    % UTF-16: a lone low surrogate.
    ill_formed_case("ill-formed first unit",
        [0xFF, 0x61],
        [0xDC00, 0x61]),

    % The ill-formed unit follows a well-formed multi-unit code point:
    % U+00E9 in UTF-8, U+1F600 in UTF-16.
    ill_formed_case("lone trailing unit after multi-unit code point",
        [0xC3, 0xA9, 0x80],
        [0xD83D, 0xDE00, 0xDC00]),

    % UTF-8: an overlong encoding of U+0000.
    % UTF-16: a surrogate pair in the wrong order.
    ill_formed_case("invalid two-unit sequence after \"a\"",
        [0x61, 0xC0, 0x80],
        [0x61, 0xDE00, 0xD83D]),

    % UTF-8: the three-byte encoding of the surrogate code point U+D800.
    % UTF-16: a low surrogate followed by a high surrogate followed by
    % a non-surrogate.
    ill_formed_case("invalid sequence after \"x\"",
        [0x78, 0xED, 0xA0, 0x80],
        [0x78, 0xDC00, 0xD800, 0x79]),

    % Only the offset of the first ill-formed sequence should be reported.
    ill_formed_case("first of two errors",
        [0x61, 0x80, 0x62, 0x80],
        [0x61, 0xDC00, 0x62, 0xDC00])
].

:- pred test_ill_formed(ill_formed_case::in, io::di, io::uo) is det.

test_ill_formed(Case, !IO) :-
    Case = ill_formed_case(Desc, UTF8CodeUnits, UTF16CodeUnits),
    Encoding = string.internal_string_encoding,
    (
        Encoding = utf8,
        CodeUnits = UTF8CodeUnits
    ;
        Encoding = utf16,
        CodeUnits = UTF16CodeUnits
    ),
    ( if string.from_code_unit_list_allow_ill_formed(CodeUnits, Str) then
        check_well_formedness(Str, Result),
        io.format("%46s: %s\n", [s(Desc), s(string.string(Result))], !IO)
    else
        io.format("%46s: could not construct the test string\n",
            [s(Desc)], !IO)
    ).

%---------------------------------------------------------------------------%
:- end_module check_well_formedness.
%---------------------------------------------------------------------------%
