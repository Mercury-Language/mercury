%---------------------------------------------------------------------------%
% vim: ft=mercury ts=4 sw=4 et
%---------------------------------------------------------------------------%
% Copyright (C) 2006-2009 The University of Melbourne.
% Copyright (C) 2013-2016 Opturion Pty Ltd.
% Copyright (C) 2017-2019, 2022-2026 The Mercury team.
% This file is distributed under the terms specified in COPYING.LIB.
%---------------------------------------------------------------------------%
%
% File: ranges.m.
% Authors: Mark Brown.
% Stability: medium.
%
% This module provides sets of integers represented using a range list.
% Each contiguous block of integers in a set is stored as a range that
% specifies the bounds of the block, and these ranges are kept in a list-like
% structure. Elements of these sets must be in (min_int + 1) .. max_int
% (both inclusive). The value min_int cannot be included in any set.
% Predicates and functions in this module that attempt to construct sets
% containing min_int will throw an exception.
%
% This module provides predicates and functions that operate on either the
% individual elements in a set, or on the pairs of integers that define the
% bounds of the blocks used in the representation. Predicates and functions
% that do the latter have names containing "range" (e.g. range_foldr,
% nondet_range_member).
%
%---------------------------------------------------------------------------%

:- module ranges.
:- interface.

:- import_module list.
:- import_module set.

%---------------------------------------------------------------------------%

:- type ranges.

%---------------------------------------------------------------------------%
%
% Initial creation of sets.
%

    % empty returns the empty set.
    %
:- func empty = ranges.

    % universe returns the largest set that can be handled by this module.
    % This is the set of integers (min_int + 1) .. max_int (inclusive).
    %
:- func universe = ranges.

    % range(Lo, Hi) is the set of all integers from Lo to Hi both inclusive.
    %
:- func range(int, int) = ranges.

    % make_singleton_set(Elem) returns the set containing just the single
    % element Elem.
    %
:- func make_singleton_set(int) = ranges.

%---------------------------------------------------------------------------%
%
% Emptiness and other tests.
%

    % is_empty(Set) is true if-and-only-if Set is the empty set.
    %
:- pred is_empty(ranges::in) is semidet.

    % is_non_empty(Set) is true if-and-only-if Set is not the empty set.
    %
:- pred is_non_empty(ranges::in) is semidet.

    % is_contiguous(Set, Lo, Hi) is true if-and-only-if Set
    % is the set of all integers from Lo to Hi, both inclusive.
    %
:- pred is_contiguous(ranges::in, int::out, int::out) is semidet.

    % is_singleton(Set, Elem) is true if-and-only-if Set contains
    % the single element Elem.
    %
:- pred is_singleton(ranges::in, int::out) is semidet.

%---------------------------------------------------------------------------%
%
% Membership tests.
%

    % member(X, Set) is true if-and-only-if X is a member of Set.
    %
:- pred member(int::in, ranges::in) is semidet.

    % contains(Set, X) is true if-and-only-if X is a member of Set.
    %
:- pred contains(ranges::in, int::in) is semidet.

    % nondet_member(Set, X):
    %
    % Nondeterministically produce each element in Set.
    % Each time this call succeeds, X will be bound to an element in Set.
    %
:- pred nondet_member(ranges::in, int::out) is nondet.

    % nondet_range_member(Set, Lo, Hi):
    %
    % Nondeterministically produce each range in Set.
    % Each time this call succeeds, Lo and Hi will be bound to
    % the smallest and largest integers respectively in a range in Set.
    %
:- pred nondet_range_member(ranges::in, int::out, int::out) is nondet.

    % Obsolete synonym for nondet_range_member/3.
    %
:- pred range_member(int::out, int::out, ranges::in) is nondet.
:- pragma obsolete(pred(range_member/3), [nondet_range_member/3]).

%---------------------------------------------------------------------------%
%
% Insertions and deletions.
%

    % insert(X, Set0, Set) is true if-and-only-if Set is the union of Set0 and
    % the set containing only X.
    % Throws an exception if X = min_int.
    %
:- func insert(int, ranges) = ranges.
:- pred insert(int::in, ranges::in, ranges::out) is det.

    % insert_list(Xs, Set0, Set) is true if-and-only-if Set is
    % the union of Set0 and the set containing only the members of Xs.
    %
:- func insert_list(list(int), ranges) = ranges.
:- pred insert_list(list(int)::in, ranges::in, ranges::out) is det.

    % delete(X, Set0, Set) is true if-and-only-if Set is
    % the relative complement of Set0 and the set containing only X,
    % i.e. if Set is the set which contains all the elements of Set0 except X.
    % Throws an exception if X = min_int.
    %
:- func delete(int, ranges) = ranges.
:- pred delete(int::in, ranges::in, ranges::out) is det.
% NOTE_TO_IMPLEMENTORS XXX add semidet remove predicate,
% NOTE_TO_IMPLEMENTORS which fails if the item to delete is not in the set

    % delete_list(Xs, Set0, Set) is true if-and-only-if Set is
    % the relative complement of Set0 and the set containing
    % only the members of Xs.
    %
:- func delete_list(list(int), ranges) = ranges.
:- pred delete_list(list(int)::in, ranges::in, ranges::out) is det.

%---------------------------------------------------------------------------%
%
% Comparisons between sets.
%

    % subset(SetA, SetB) is true if-and-only-if every value in SetA is in SetB.
    %
:- pred subset(ranges::in, ranges::in) is semidet.

    % disjoint(SetA, SetB) is true if-and-only-if SetA and SetB
    % have no values in common.
    %
:- pred disjoint(ranges::in, ranges::in) is semidet.

    % Compare the sets of integers given by the two ranges using lexicographic
    % ordering on the sorted set form.
    %
:- pred compare_lex(comparison_result::uo, ranges::in, ranges::in) is det.

%---------------------------------------------------------------------------%
%
% Operations on two or more sets.
%

    % union(SetA, SetB): return the set that contains all the integers in SetA
    % and SetB.
    %
:- func union(ranges, ranges) = ranges.
:- pred union(ranges::in, ranges::in, ranges::out) is det.

    % intersect(SetA, SetB): return the set that contains all the integers
    % in both SetA and SetB.
    %
:- func intersect(ranges, ranges) = ranges.
:- pred intersect(ranges::in, ranges::in, ranges::out) is det.

    % An obsolete synonym for intersect/2.
    %
:- func intersection(ranges, ranges) = ranges.
:- pragma obsolete(func(intersection/2), [intersect/2]).

    % difference(SetA, SetB): return the set that contains all of the integers
    % that are in SetA but not in SetB.
    %
:- func difference(ranges, ranges) = ranges.
:- pred difference(ranges::in, ranges::in, ranges::out) is det.

%---------------------------------------------------------------------------%
%
% Operations that divide a set into two parts.
%

    % split(Set, Lo, Hi, Rest) is true if-and-only-if Lo..Hi is the first range
    % (i.e. the range containing the smallest integers) in Set, and
    % Rest is the set Set with this range removed.
    %
    % Fails if Set is empty.
    %
:- pred split(ranges::in, int::out, int::out, ranges::out) is semidet.

    % prune_to_next_non_member(Set0, Set, X0, X):
    %
    % Bind X to the smallest integer greater than or equal to X0
    % that is *not* in Set0, and bind Set to the set of integers in Set0
    % that are greater than X.
    % NOTE_TO_IMPLEMENTORS XXX This seems a strange predicate and name.
    %
:- pred prune_to_next_non_member(ranges::in, ranges::out,
    int::in, int::out) is det.

    % prune_to_prev_non_member(Set0, Set, X0, X):
    %
    % Bind X to the largest integer less than or equal to X0
    % that is *not* in Set0, and bind Set to the set of integers in Set0
    % that are less than X.
    % NOTE_TO_IMPLEMENTORS XXX This seems a strange predicate and name.
    %
:- pred prune_to_prev_non_member(ranges::in, ranges::out,
    int::in, int::out) is det.

%---------------------------------------------------------------------------%
%
% Converting lists and sets to ranges.
%

    % Convert from a list of integers.
    % NOTE_TO_IMPLEMENTORS XXX Should have sorted_list_to_ranges version.
    %
:- func list_to_ranges(list(int)) = ranges.
:- pred list_to_ranges(list(int)::in, ranges::out) is det.

    % Synonym for list_to_ranges/1.
    %
:- func from_list(list(int)) = ranges.

    % Convert from a set of integers.
    %
:- func set_to_ranges(set(int)) = ranges.
:- pred set_to_ranges(set(int)::in, ranges::out) is det.

    % Synonym for set_to_ranges/1.
    %
:- func from_set(set(int)) = ranges.

%---------------------------------------------------------------------------%
%
% Converting sets to lists.
%

    % Convert to a sorted list of integers.
    %
:- func to_sorted_list(ranges) = list(int).

%---------------------------------------------------------------------------%
%
% Counting.
%

    % Return the number of distinct integers that are in the set
    % (as opposed to the number of ranges).
    %
:- func count(ranges) = int.
:- func ucount(ranges) = uint.

    % A synonym for count/1.
    % NOTE_TO_IMPLEMENTORS XXX mark this obsolete and eventually remove it.
    %
:- func size(ranges) = int.

%---------------------------------------------------------------------------%
%
% Selecting individual elements from a set.
%

    % Returns the median value of the set. In the case of a tie,
    % returns the smaller of the two integers in the middle of the set.
    % Throws an exception if the set is empty.
    %
:- func median(ranges) = int.

    % least(Set, X) is true if-and-only-if X is the smallest element of Set.
    % Fails if the set is empty.
    %
:- pred least(ranges::in, int::out) is semidet.

    % greatest(Set, X) is true if-and-only-if X is the greatest element of Set.
    % Fails if the set is empty.
    %
:- pred greatest(ranges::in, int::out) is semidet.

    % next(Set, X0, X) is true if-and-only-if X is the least element of Set
    % greater than X0.
    %
:- pred next(ranges::in, int::in, int::out) is semidet.

    % search_range(X, Set, Lo, Hi):
    %
    % If X is in Set, then succeed, setting Lo and Hi to the endpoints
    % of the range in which it is contained. If X is not in Set, fail.
    %
:- pred search_range(int::in, ranges::in, int::out, int::out) is semidet.

%---------------------------------------------------------------------------%
%
% Filtering elements in a set.
%

    % restrict_min(Min, Set): return the set that contains
    % all the integers in Set that are greater than or equal to Min.
    %
:- func restrict_min(int, ranges) = ranges.
:- pred restrict_min(int::in, ranges::in, ranges::out) is det.

    % restrict_max(Max, Set): return the set that contains
    % all the integers in Set that are less than or equal to Max.
    %
:- func restrict_max(int, ranges) = ranges.
:- pred restrict_max(int::in, ranges::in, ranges::out) is det.

    % restrict_range(Min, Max, Set): return the set that contains
    % all the integers X in Set that satisfy Min =< X =< Max.
    %
:- func restrict_range(int, int, ranges) = ranges.
:- pred restrict_range(int::in, int::in, ranges::in, ranges::out) is det.

%---------------------------------------------------------------------------%
%
% Arithmetic transformations on elements in a set.
%

    % set_of_pairwise_sums(SetA, SetB) computes the Cartesian product of SetA
    % and SetB, adds the two integers in each of the resulting pairs, and
    % returns the set of those sums. This operation is also known as the
    % sumset or Minkowski sum of SetA and SetB.
    % The result is empty if either argument is empty.
    % For example, set_of_pairwise_sums(from_list([0, 10]), range(1, 2)) =
    % from_list([1, 2, 11, 12]).
    % Throws an exception if any of the additions overflows,
    % or if any of the sums is min_int, which a set cannot contain.
    %
:- func set_of_pairwise_sums(ranges, ranges) = ranges.

    % An obsolete synonym for set_of_pairwise_sums/2.
    %
:- func plus(ranges, ranges) = ranges.
:- pragma obsolete(func(plus/2), [set_of_pairwise_sums/2]).

    % add_to_elements(C, Set) returns the set that contains the result of
    % adding C to each element of Set.
    % This is equivalent to set_of_pairwise_sums(Set, make_singleton_set(C)),
    % but more efficient.
    % Throws an exception if adding C to any element of Set overflows,
    % or if any of the sums is min_int, which a set cannot contain.
    %
:- func add_to_elements(int, ranges) = ranges.

    % An obsolete synonym for add_to_elements/2, with the arguments swapped.
    %
:- func shift(ranges, int) = ranges.
:- pragma obsolete(func(shift/2), [add_to_elements/2]).

    % multiply_elements_by(C, Set) returns the set that contains the result
    % of multiplying each element of Set by C.
    % For example, multiply_elements_by(2, range(1, 3)) =
    % from_list([2, 4, 6]).
    % If Set is empty, the result is empty.
    % If Set is non-empty and C = 0, then the result contains only 0.
    % If abs(C) > 1, the result has one range for each element of Set,
    % so its size is proportional to count(Set).
    % Throws an exception if multiplying any element of Set by C overflows,
    % or if any of the products is min_int, which a set cannot contain.
    %
:- func multiply_elements_by(int, ranges) = ranges.

    % An obsolete synonym for multiply_elements_by/2, with the arguments
    % swapped.
    %
:- func dilation(ranges, int) = ranges.
:- pragma obsolete(func(dilation/2), [multiply_elements_by/2]).

    % negate_each_element(Set) returns the set that contains the negation of
    % every element of Set.
    % For example, negate_each_element(from_list([-1, 2, 3])) =
    % from_list([-3, -2, 1]).
    % This is equivalent to multiply_elements_by(-1, Set).
    %
:- func negate_each_element(ranges) = ranges.

    % An obsolete synonym for negate_each_element/1.
    %
:- func negate(ranges) = ranges.
:- pragma obsolete(func(negate/1), [negate_each_element/1]).

    % divide_elements_by(C, Set) returns the set that contains X / C for
    % every element X of Set that is a multiple of C. Elements of Set that
    % are not multiples of C are not included in the result.
    % For example, divide_elements_by(2, range(3, 10)) = range(2, 5), and
    % divide_elements_by(2, from_list([1, 3, 5])) = empty.
    % Throws an exception if C = 0.
    %
    % If C \= 0, then this undoes multiplication by C:
    % divide_elements_by(C, multiply_elements_by(C, Set)) = Set.
    % The reverse is not true in general, since any elements of Set that are
    % not multiples of C are lost by the division.
    %
:- func divide_elements_by(int, ranges) = ranges.

    % An obsolete synonym for divide_elements_by/2, with the arguments
    % swapped.
    %
:- func contraction(ranges, int) = ranges.
:- pragma obsolete(func(contraction/2), [divide_elements_by/2]).

%---------------------------------------------------------------------------%
%
% Standard higher-order functions on elements in a set.
%

:- pred foldl(pred(int, A, A), ranges, A, A).
:- mode foldl(in(pred(in, in, out) is det), in, in, out) is det.
:- mode foldl(in(pred(in, mdi, muo) is det), in, mdi, muo) is det.
:- mode foldl(in(pred(in, di, uo) is det), in, di, uo) is det.
:- mode foldl(in(pred(in, in, out) is semidet), in, in, out) is semidet.
:- mode foldl(in(pred(in, mdi, muo) is semidet), in, mdi, muo) is semidet.
:- mode foldl(in(pred(in, di, uo) is semidet), in, di, uo) is semidet.

:- pred foldl2(pred(int, A, A, B, B), ranges, A, A, B, B).
:- mode foldl2(in(pred(in, in, out, in, out) is det), in, in, out,
    in, out) is det.
:- mode foldl2(in(pred(in, in, out, mdi, muo) is det), in, in, out,
    mdi, muo) is det.
:- mode foldl2(in(pred(in, in, out, di, uo) is det), in, in, out,
    di, uo) is det.
:- mode foldl2(in(pred(in, in, out, in, out) is semidet), in, in, out,
    in, out) is semidet.
:- mode foldl2(in(pred(in, in, out, mdi, muo) is semidet), in, in, out,
    mdi, muo) is semidet.
:- mode foldl2(in(pred(in, in, out, di, uo) is semidet), in, in, out,
    di, uo) is semidet.

:- pred foldl3(pred(int, A, A, B, B, C, C), ranges, A, A, B, B, C, C).
:- mode foldl3(in(pred(in, in, out, in, out, in, out) is det), in,
    in, out, in, out, in, out) is det.
:- mode foldl3(in(pred(in, in, out, in, out, mdi, muo) is det), in,
    in, out, in, out, mdi, muo) is det.
:- mode foldl3(in(pred(in, in, out, in, out, di, uo) is det), in,
    in, out, in, out, di, uo) is det.
:- mode foldl3(in(pred(in, in, out, in, out, di, uo) is semidet), in,
    in, out, in, out, di, uo) is semidet.

:- pred foldr(pred(int, A, A), ranges, A, A).
:- mode foldr(in(pred(in, in, out) is det), in, in, out) is det.
:- mode foldr(in(pred(in, mdi, muo) is det), in, mdi, muo) is det.
:- mode foldr(in(pred(in, di, uo) is det), in, di, uo) is det.
:- mode foldr(in(pred(in, in, out) is semidet), in, in, out) is semidet.
:- mode foldr(in(pred(in, mdi, muo) is semidet), in, mdi, muo) is semidet.
:- mode foldr(in(pred(in, di, uo) is semidet), in, di, uo) is semidet.

%---------------------------------------------------------------------------%
%
% Standard higher-order functions on range endpoint pairs in a set.
%

    % For each range, call the predicate, passing it the lower and
    % upper bound and threading through an accumulator.
    %
:- pred range_foldl(pred(int, int, A, A), ranges, A, A).
:- mode range_foldl(in(pred(in, in, in, out) is det), in, in, out) is det.
:- mode range_foldl(in(pred(in, in, mdi, muo) is det), in, mdi, muo) is det.
:- mode range_foldl(in(pred(in, in, di, uo) is det), in, di, uo) is det.
:- mode range_foldl(in(pred(in, in, in, out) is semidet), in, in, out)
    is semidet.
:- mode range_foldl(in(pred(in, in, mdi, muo) is semidet), in, mdi, muo)
    is semidet.
:- mode range_foldl(in(pred(in, in, di, uo) is semidet), in, di, uo)
    is semidet.

    % As above, but with two accumulators.
    %
:- pred range_foldl2(pred(int, int, A, A, B, B), ranges, A, A, B, B).
:- mode range_foldl2(in(pred(in, in, in, out, in, out) is det),
    in, in, out, in, out) is det.
:- mode range_foldl2(in(pred(in, in, in, out, mdi, muo) is det),
    in, in, out, mdi, muo) is det.
:- mode range_foldl2(in(pred(in, in, in, out, di, uo) is det),
    in, in, out, di, uo) is det.
:- mode range_foldl2(in(pred(in, in, in, out, in, out) is semidet),
    in, in, out, in, out) is semidet.
:- mode range_foldl2(in(pred(in, in, in, out, mdi, muo) is semidet),
    in, in, out, mdi, muo) is semidet.
:- mode range_foldl2(in(pred(in, in, in, out, di, uo) is semidet),
    in, in, out, di, uo) is semidet.

:- pred range_foldr(pred(int, int, A, A), ranges, A, A).
:- mode range_foldr(in(pred(in, in, in, out) is det), in, in, out) is det.
:- mode range_foldr(in(pred(in, in, mdi, muo) is det), in, mdi, muo) is det.
:- mode range_foldr(in(pred(in, in, di, uo) is det), in, di, uo) is det.
:- mode range_foldr(in(pred(in, in, in, out) is semidet), in, in, out)
    is semidet.
:- mode range_foldr(in(pred(in, in, mdi, muo) is semidet), in, mdi, muo)
    is semidet.
:- mode range_foldr(in(pred(in, in, di, uo) is semidet), in, di, uo)
    is semidet.

%---------------------------------------------------------------------------%
%
% C interface to ranges.
%
% This section describes the C interface to the ranges/0 type
% that is exported by this module.
%
% In C the ranges/0 type is represented by the ML_Ranges type.
% The following operations are exported and may be called from C or C++ code.
%
% ML_Ranges ML_ranges_empty(void)
%   Return the empty set.
%
% ML_Ranges ML_ranges_universe(void)
%   Return the set of integers from (min_int+1)..max_int.
%
% ML_Ranges ML_ranges_range(MR_Integer l, MR_Integer h)
%   Return the set of integers from `l' to `h' inclusive.
%
% int ML_ranges_is_empty(ML_Ranges r)
%   Return true if-and-only-if `r` is the empty set.
%
% MR_Integer ML_ranges_count(ML_Ranges r)
%  Return the number of distinct integers in `r`.
%
% MR_Integer ML_ranges_size(ML_Ranges r)
%   Return the number of distinct integers in `r'.
%   (Synonym for ML_ranges_count).
%
% int ML_ranges_split(ML_Ranges d, MR_Integer *l, MR_Integer *h,
%       ML_Ranges *rest)
%   Return true if `d' is not the empty set, setting `l' and `h' to the
%   lower and upper bound of the first range in `d', and setting `rest'
%   to `d' with the first range removed.
%   Return false if `d' is the empty set.
%
% ML_Ranges ML_ranges_insert(MR_Integer i, ML_Ranges r)
%   Return the ranges value that is the result of inserting
%   the integer `i' into the ranges value `r'.
%
%---------------------------------------------------------------------------%
%
% Java interface to ranges.
%
% This section describes the Java interface to the ranges/0 type that is
% exported by this module.
%
% In Java the ranges/0 type is represented by the ranges.Ranges_0 class.
% The following operations are exported as public static methods of the ranges
% module and may be called from Java code.
%
% ranges.Ranges_0 empty()
%   Return the empty set.
%
% ranges.Ranges_0 universe()
%   Return the set of integers from (min_int+1)..max_int.
%
% ranges.Ranges_0 range(int l, int h)
%   Return the set of integers from `l' to `h' inclusive.
%
% boolean is_empty(ranges.Ranges_0 r)
%   Return true if-and-only-if `r' is the empty set.
%
% int count(ranges.Ranges_0 r)
%   Return the number of distinct integers in `r'.
%
% int size(ranges.Ranges_0 r)
%   Return the number of distinct integers in `r'.
%   (Synonym for count).
%
% boolean split(ranges.Ranges_0 d,
%     jmercury.runtime.Ref<Integer> l,
%     jmercury.runtime.Ref<Integer> h,
%     jmercury.runtime.Ref<ranges.Ranges_0> rest)
%   Return true if `d' is not the empty set, setting `l' and `h' to the
%   lower and upper bound of the first range in `d', and setting `rest'
%   to `d' with the first range removed.
%   Return false if `d' is the empty set.
%
% ranges.Ranges_0 insert(int i, ranges.Ranges_0 r)
%   Return the ranges value that is the result of inserting the integer
%   `i' into the ranges value `r'.
%
%---------------------------------------------------------------------------%
%---------------------------------------------------------------------------%

:- implementation.

:- import_module int.
:- import_module require.
:- import_module uint.

%---------------------------------------------------------------------------%

    % Values of this type represent finite sets of integers.
    % They are interpreted in the following way.
    %
    %     S[[ nil ]]                 = {}
    %     S[[ range(Lo, Hi, Rest) ]] = {N | Lo < N =< Hi} \/ S[[ Rest ]]
    %
    % For example, `range(1, 4, nil)' represents the set {2, 3, 4}.
    %
    % The invariants on this type are:
    %
    %   1) Each range must be non-empty, i.e. Lo must be strictly less than Hi.
    %   2) The ranges must not overlap or abut.
    %   3) The ranges must be in sorted order.
    %
    % The second and third invariants together require that for any value
    % `range(_, Hi1, range(Lo2, _, _)', we must have Hi1 < Lo2.
    %
    % These invariants ensure that the representation is canonical.
    %
    % Note that it is not possible to represent a set containing min_int.
    % Attempting to create such a set will result in an exception being thrown.
    %
:- type ranges
    --->    nil
    ;       range(int, int, ranges).

:- pragma foreign_decl("C",
"
typedef MR_Word ML_Ranges;
").

%---------------------------------------------------------------------------%

:- pragma foreign_export("C",    ranges.empty = out, "ML_ranges_empty").
:- pragma foreign_export("Java", ranges.empty = out, "empty").

empty = nil.

:- pragma foreign_export("C",    ranges.universe = out, "ML_ranges_universe").
:- pragma foreign_export("Java", ranges.universe = out, "universe").

universe = range(min_int, max_int, nil).

:- pragma foreign_export("C",
    ranges.range(in, in) = out, "ML_ranges_range").
:- pragma foreign_export("Java",
    ranges.range(in, in) = out, "range").

range(Lo, Hi) = Ranges :-
    ( if Lo = min_int then
        error($pred, "cannot represent min_int")
    else if Lo > Hi then
        Ranges = nil
    else
        Ranges = range(Lo - 1, Hi, nil)
    ).

make_singleton_set(Elem) = Ranges :-
    ( if Elem = min_int then
        error($pred, "cannot represent min_int")
    else
        Ranges = range(Elem - 1, Elem, nil)
    ).

%---------------------------------------------------------------------------%

:- pragma foreign_export("C",    ranges.is_empty(in), "ML_ranges_is_empty").
:- pragma foreign_export("Java", ranges.is_empty(in), "is_empty").

is_empty(nil).

is_non_empty(range(_, _, _)).

is_contiguous(Range, Lo + 1, Hi) :-
    Range = range(Lo, Hi, nil).

is_singleton(range(N - 1, N, nil), N).

%---------------------------------------------------------------------------%

member(N, range(Lo, Hi, Rest)) :-
    (
        N > Lo,
        N =< Hi
    ;
        ranges.member(N, Rest)
    ).

contains(Set, E) :-
    member(E, Set).

nondet_member(Set, N) :-
    nondet_range_member(Set, Lo, Hi),
    int.nondet_int_in_range(Lo, Hi, N).

nondet_range_member(range(Lo0, Hi0, Rest), Lo, Hi) :-
    (
        Lo = Lo0 + 1,
        Hi = Hi0
    ;
        nondet_range_member(Rest, Lo, Hi)
    ).

range_member(Lo, Hi, Ranges) :-
    nondet_range_member(Ranges, Lo, Hi).

%---------------------------------------------------------------------------%

:- pragma foreign_export("C",
    ranges.insert(in, in) = out, "ML_ranges_insert").
:- pragma foreign_export("Java",
    ranges.insert(in, in) = out, "insert").

insert(E, Set0) = Set :-
    insert(E, Set0, Set).

insert(E, Set0, Set) :-
    union(Set0, make_singleton_set(E), Set).

insert_list(Es, Set0) = Set :-
    insert_list(Es, Set0, Set).

insert_list([], !Set).
insert_list([E | Es], !Set) :-
    insert(E, !Set),
    insert_list(Es, !Set).

%---------------------%

delete(E, Set0) = Set :-
    delete(E, Set0, Set).

delete(E, Set0, Set) :-
    difference(Set0, make_singleton_set(E), Set).

delete_list(Es, Set0) = Set:-
    delete_list(Es, Set0, Set).

delete_list([], !Set).
delete_list([E | Es], !Set) :-
    delete(E, !Set),
    delete_list(Es, !Set).

%---------------------------------------------------------------------------%

subset(SetA, SetB) :-
    % XXX Should implement this more efficiently.
    ranges.difference(SetA, SetB) = nil.

disjoint(SetA, SetB) :-
    % XXX Should implement this more efficiently.
    ranges.intersect(SetA, SetB) = nil.

%---------------------------------------------------------------------------%

compare_lex(Result, A, B) :-
    (
        A = nil,
        B = nil,
        Result = (=)
    ;
        A = nil,
        B = range(_, _, _),
        Result = (<)
    ;
        A = range(_, _, _),
        B = nil,
        Result = (>)
    ;
        A = range(LBA, UBA, APrime),
        B = range(LBB, UBB, BPrime),
        % NOTE: when we unpack a range/3 constructor we must add one
        % to the first argument since that is the lowest value in that
        % subset.
        % XXX Why? Given that compare_lex is a symmetrical operation,
        % and the result of comparing X and Y is guaranteed to be the same
        % as comparing X+1 and Y+1, why bother?
        compare_lex_2(Result, LBA + 1, UBA, LBB + 1, UBB, APrime, BPrime)
    ).

:- pred compare_lex_2(comparison_result::uo, int::in, int::in,
    int::in, int::in, ranges::in, ranges::in) is det.

compare_lex_2(Result, !.LBA, !.UBA, !.LBB, !.UBB, !.NextA, !.NextB) :-
    compare(LBResult, !.LBA, !.LBB),
    (
        ( LBResult = (<)
        ; LBResult = (>)
        ),
        Result = LBResult
    ;
        LBResult = (=),
        compare(UBResult, !.UBA, !.UBB),
        (
            UBResult = (=),
            compare_lex(Result, !.NextA, !.NextB)
        ;
            ( UBResult = (<)
            ; UBResult = (>)
            ),
            ( if
                !.LBA = !.UBA,
                !.LBB = !.UBB
            then
                compare_lex(Result, !.NextA, !.NextB)
            else if
                !.LBA < !.UBA,
                !.LBB = !.UBB
            then
                !:LBA = !.LBA + 1,
                (
                    !.NextB = nil,
                    Result = (>)
                ;
                    !.NextB = range(!:LBB, !:UBB, !:NextB),
                    compare_lex_2(Result, !.LBA, !.UBA, !.LBB + 1, !.UBB,
                        !.NextA, !.NextB)
                )
            else if
                !.LBA = !.UBA,
                !.LBB < !.UBB
            then
                !:LBB = !.LBB + 1,
                (
                    !.NextA = nil,
                    Result = (<)
                ;
                    !.NextA = range(!:LBA, !:UBA, !:NextA),
                    compare_lex_2(Result, !.LBA + 1, !.UBA, !.LBB, !.UBB,
                        !.NextA, !.NextB)
                )
            else
                !:LBA = !.LBA + 1,
                !:LBB = !.LBB + 1,
                disable_warning [suspicious_recursion] (
                    compare_lex_2(Result, !.LBA, !.UBA, !.LBB, !.UBB,
                        !.NextA, !.NextB)
                )
            )
        )
    ).

%---------------------------------------------------------------------------%

    % union(A, B) = A \/ B
    %
union(nil, Bs) = Bs.
union(As @ range(_, _, _), nil) = As.
union(As @ range(LA, UA, As0), Bs @ range(LB, UB, Bs0)) = Result :-
    compare(R, LA, LB),
    (
        R = (<),
        Result = n_diff_na_b(LA, UA, As0, Bs)
    ;
        R = (=),
        Result = n_int_na_nb(LA, UA, As0, UB, Bs0)
    ;
        R = (>),
        Result = n_diff_na_b(LB, UB, Bs0, As)
    ).

union(Xs, Ys, Union) :-
    Union = union(Xs, Ys).

    % n_union_a_nb(L, A, U, B) =
    %   {X | X > L} \ (A \/ ({Y | Y > U} \ B))
    %
    % assuming L < min(A), L < U and U < min(B).
    %
:- func n_union_a_nb(int, ranges, int, ranges) = ranges.

n_union_a_nb(L, nil, U, Bs) = range(L, U, Bs).
n_union_a_nb(L, As @ range(LA, UA, As0), UB, Bs0) = Result :-
    compare(R, LA, UB),
    (
        R = (<),
        Result = range(L, LA, diff_na_nb(UA, As0, UB, Bs0))
    ;
        R = (=),
        Result = range(L, LA, int_na_b(UA, As0, Bs0))
    ;
        R = (>),
        Result = range(L, UB, ranges.difference(Bs0, As))
    ).

    % n_union_na_b(L, U, A, B) =
    %   {X | X > L} \ (({Y | Y > U} \ A) \/ B)
    %
    % assuming L < U, U < min(A) and L < min(B).
    %
:- func n_union_na_b(int, int, ranges, ranges) = ranges.

n_union_na_b(L, U, As, nil) = range(L, U, As).
n_union_na_b(L, UA, As0, Bs @ range(LB, UB, Bs0)) = Result :-
    compare(R, UA, LB),
    (
        R = (<),
        Result = range(L, UA, ranges.difference(As0, Bs))
    ;
        R = (=),
        Result = range(L, UA, int_a_nb(As0, UB, Bs0))
    ;
        R = (>),
        Result = range(L, LB, diff_na_nb(UB, Bs0, UA, As0))
    ).

    % n_union_na_nb(L, UA, A, UB, B) =
    %   {X | X > L} \ (({Y | Y > UA} \ A) \/ ({Z | Z > UB} \ B))
    %
    % assuming L < UA, UA < min(A), L < UB and UB < min(B).
    %
:- func n_union_na_nb(int, int, ranges, int, ranges) = ranges.

n_union_na_nb(L, UA, As0, UB, Bs0) = Result :-
    compare(R, UA, UB),
    (
        R = (<),
        Result = range(L, UA, diff_a_nb(As0, UB, Bs0))
    ;
        R = (=),
        Result = range(L, UA, ranges.intersect(As0, Bs0))
    ;
        R = (>),
        Result = range(L, UB, diff_a_nb(Bs0, UA, As0))
    ).

%---------------------------------------------------------------------------%

    % intersect(A, B) = A /\ B
    %
intersect(nil, _) = nil.
intersect(range(_, _, _), nil) = nil.
intersect(As @ range(LA, UA, As0), Bs @ range(LB, UB, Bs0)) = Result :-
    compare(R, LA, LB),
    (
        R = (<),
        Result = diff_a_nb(Bs, UA, As0)
    ;
        R = (=),
        Result = n_union_na_nb(LA, UA, As0, UB, Bs0)
    ;
        R = (>),
        Result = diff_a_nb(As, UB, Bs0)
    ).

intersect(Xs, Ys, Intersection) :-
    Intersection = intersect(Xs, Ys).

intersection(Xs, Ys) =
    intersect(Xs, Ys).

    % int_na_b(U, A, B) = ({X | X > U} \ A) /\ B
    %
    % assuming U < min(A).
    %
:- func int_na_b(int, ranges, ranges) = ranges.

int_na_b(_, _, nil) = nil.
int_na_b(UA, As0, Bs @ range(LB, UB, Bs0)) = Result :-
    compare(R, UA, LB),
    (
        R = (<),
        Result = ranges.difference(Bs, As0)
    ;
        R = (=),
        Result = n_union_a_nb(UA, As0, UB, Bs0)
    ;
        R = (>),
        Result = diff_na_nb(UA, As0, UB, Bs0)
    ).

    % n_int_na_nb(L, UA, A, UB, B) =
    %   {X | X > L} (({Y | Y > UA} \ A) /\ ({Z | Z > UB} \ B))
    %
    % assuming L < UA, UA < min(A), L < UB and UB < min(B).
    %
:- func n_int_na_nb(int, int, ranges, int, ranges) = ranges.

n_int_na_nb(L, UA, As0, UB, Bs0) = Result :-
    compare(R, UA, UB),
    (
        R = (<),
        Result = n_diff_na_b(L, UB, Bs0, As0)
    ;
        R = (=),
        Result = range(L, UA, ranges.union(As0, Bs0))
    ;
        R = (>),
        Result = n_diff_na_b(L, UA, As0, Bs0)
    ).

    % int_a_nb(A, U, B) = A /\ ({X | X > U} \ B)
    %
    % assuming U < min(B).
    %
:- func int_a_nb(ranges, int, ranges) = ranges.

int_a_nb(nil, _, _) = nil.
int_a_nb(As @ range(LA, UA, As0), UB, Bs0) = Result :-
    compare(R, LA, UB),
    (
        R = (<),
        Result = diff_na_nb(UB, Bs0, UA, As0)
    ;
        R = (=),
        Result = n_union_na_b(LA, UA, As0, Bs0)
    ;
        R = (>),
        Result = ranges.difference(As, Bs0)
    ).

%---------------------------------------------------------------------------%

    % difference(A, B) = A \ B
    %
difference(nil, _) = nil.
difference(As @ range(_, _, _), nil) = As.
difference(As @ range(LA, UA, As0), Bs @ range(LB, UB, Bs0)) = Result :-
    compare(R, LA, LB),
    (
        R = (<),
        Result = n_union_na_b(LA, UA, As0, Bs)
    ;
        R = (=),
        Result = diff_na_nb(UB, Bs0, UA, As0)
    ;
        R = (>),
        Result = int_a_nb(As, UB, Bs0)
    ).

difference(Xs, Ys, Difference) :-
    Difference = difference(Xs, Ys).

    % n_diff_na_b(L, U, A, B) = {X | X > L} \ (({Y | Y > U} \ A) \ B)
    %
    % assuming L < U, U < min(A) and L < min(B).
    %
:- func n_diff_na_b(int, int, ranges, ranges) = ranges.

n_diff_na_b(L, U, As, nil) = range(L, U, As).
n_diff_na_b(L, UA, As0, Bs @ range(LB, UB, Bs0)) = Result :-
    compare(R, UA, LB),
    (
        R = (<),
        Result = range(L, UA, ranges.union(As0, Bs))
    ;
        R = (=),
        Result = n_diff_na_b(L, UB, Bs0, As0)
    ;
        R = (>),
        Result = n_int_na_nb(L, UA, As0, UB, Bs0)
    ).

    % diff_a_nb(A, U, B) = A \ ({X | X > U} \ B)
    %
    % assuming U < min(B).
    %
:- func diff_a_nb(ranges, int, ranges) = ranges.

diff_a_nb(nil, _, _) = nil.
diff_a_nb(As @ range(LA, UA, As0), UB, Bs0) = Result :-
    compare(R, LA, UB),
    (
        R = (<),
        Result = n_union_na_nb(LA, UA, As0, UB, Bs0)
    ;
        R = (=),
        Result = diff_a_nb(Bs0, UA, As0)
    ;
        R = (>),
        Result = ranges.intersect(As, Bs0)
    ).

    % diff_na_nb(UA, A, UB, B) = ({X | X > UA} \ A) \ ({Y | Y > UB} \ B)
    %
    % assuming UA < min(A) and UB < min(B).
    %
:- func diff_na_nb(int, ranges, int, ranges) = ranges.

diff_na_nb(UA, As0, UB, Bs0) = Result :-
    compare(R, UA, UB),
    (
        R = (<),
        Result = n_union_a_nb(UA, As0, UB, Bs0)
    ;
        R = (=),
        Result = ranges.difference(Bs0, As0)
    ;
        R = (>),
        Result = int_na_b(UA, As0, Bs0)
    ).

%---------------------------------------------------------------------------%

:- pragma foreign_export("C",
    ranges.split(in, out, out, out), "ML_ranges_split").
:- pragma foreign_export("Java",
    ranges.split(in, out, out, out), "split").

split(range(Lo, Hi, Rest), Lo + 1, Hi, Rest).

%---------------------------------------------------------------------------%

prune_to_next_non_member(nil, nil, !N).
prune_to_next_non_member(As @ range(LA, UA, As0), Result, !N) :-
    ( if !.N =< LA then
        Result = As
    else if !.N =< UA then
        !:N = UA + 1,
        Result = As0
    else
        prune_to_next_non_member(As0, Result, !N)
    ).

prune_to_prev_non_member(nil, nil, !N).
prune_to_prev_non_member(range(LA, UA, As0), Result, !N) :-
    ( if !.N =< LA then
        Result = nil
    else if !.N =< UA then
        !:N = LA,
        Result = nil
    else
        prune_to_prev_non_member(As0, Result0, !N),
        Result = range(LA, UA, Result0)
    ).

%---------------------------------------------------------------------------%

list_to_ranges(List) = Set :-
    list_to_ranges(List, Set).

list_to_ranges(List, Set) :-
    list.foldl(ranges.insert, List, ranges.empty, Set).

from_list(List) = list_to_ranges(List).

set_to_ranges(Set) = Ranges :-
    set_to_ranges(Set, Ranges).

set_to_ranges(Set, Ranges) :-
    set.foldl(ranges.insert, Set, ranges.empty, Ranges).

from_set(Set) = set_to_ranges(Set).

%---------------------------------------------------------------------------%

to_sorted_list(nil) = [].
to_sorted_list(range(Lo, Hi, Rest)) =
    to_sorted_list_2(Lo, Hi, to_sorted_list(Rest)).

:- func to_sorted_list_2(int, int, list(int)) = list(int).

to_sorted_list_2(Lo, Hi, List) =
    ( if Hi = Lo then
        List
    else
        to_sorted_list_2(Lo, Hi - 1, [Hi | List])
    ).

%---------------------------------------------------------------------------%

:- pragma foreign_export("C",    ranges.count(in) = out, "ML_ranges_count").
:- pragma foreign_export("Java", ranges.count(in) = out, "count").

count(Set) = N :-
    ucount_acc(Set, 0u, UN),
    N = uint.cast_to_int(UN).

ucount(Set) = N :-
    ucount_acc(Set, 0u, N).

:- pred ucount_acc(ranges::in, uint::in, uint::out) is det.

ucount_acc(nil, !N).
ucount_acc(range(Lo, Hi, Rest), !N) :-
    !:N = !.N + uint.cast_from_int(Hi - Lo),
    ucount_acc(Rest, !N).

:- pragma foreign_export("C",    ranges.size(in) = out, "ML_ranges_size").
:- pragma foreign_export("Java", ranges.size(in) = out, "size").

size(Xs) = count(Xs).

%---------------------------------------------------------------------------%

median(Set) = Median :-
    Count = count(Set),
    ( if Count > 0 then
        MiddleIndex = (Count + 1) / 2
    else
        error($pred, "empty set")
    ),
    Median = element_index(Set, MiddleIndex).

    % element_index(Intervals, I) returns the I'th largest value in the set
    % represented by Intervals (the least item in the set having index 1).
    %
:- func element_index(ranges, int) = int.

element_index(nil, _) =
    func_error($pred, "index out of range").
element_index(range(L, U, Rest), I) = N :-
    N0 = L + I,
    ( if N0 =< U then
        N = N0
    else
        N = element_index(Rest, N0 - U)
    ).

%---------------------------------------------------------------------------%

least(range(L, _, _), L + 1).

greatest(range(_, U0, As), U) :-
    greatest_loop(U0, As, U).

:- pred greatest_loop(int::in, ranges::in, int::out) is det.

greatest_loop(U, nil, U).
greatest_loop(_, range(_, U0, As), U) :-
    greatest_loop(U0, As, U).

next(range(L, U, As), N0, N) :-
    ( if N0 < U then
        N = int.max(L, N0) + 1
    else
        ranges.next(As, N0, N)
    ).

search_range(N, range(Lo0, Hi0, Rest), Lo, Hi) :-
    ( if
        N > Lo0,
        N =< Hi0
    then
        Lo = Lo0 + 1,
        Hi = Hi0
    else
        search_range(N, Rest, Lo, Hi)
    ).

%---------------------------------------------------------------------------%

restrict_min(_, nil) = nil.
restrict_min(Min, As0 @ range(L, U, As1)) = As :-
    ( if Min =< L then
        As = As0
    else if Min =< U then
        As = range(Min - 1, U, As1)
    else
        As = restrict_min(Min, As1)
    ).

restrict_min(Min, !Set) :-
    !:Set = restrict_min(Min, !.Set).

%---------------------%

restrict_max(_, nil) = nil.
restrict_max(Max, range(L, U, As0)) = As :-
    ( if Max =< L then
        As = nil
    else if Max =< U then
        As = range(L, Max, nil)
    else
        As = range(L, U, restrict_max(Max, As0))
    ).

restrict_max(Max, !Set) :-
    !:Set = restrict_max(Max, !.Set).

%---------------------%

restrict_range(Min, Max, As) =
    ranges.intersect(range(Min - 1, Max, nil), As).

restrict_range(Min, Max, !Set) :-
    !:Set = restrict_range(Min, Max, !.Set).

%---------------------------------------------------------------------------%

set_of_pairwise_sums(SetA, SetB) = Sums :-
    ( if
        least(SetA, MinA),
        greatest(SetA, MaxA),
        least(SetB, MinB),
        greatest(SetB, MaxB)
    then
        % The smallest sum is MinA + MinB, and the largest is MaxA + MaxB.
        % If both of these can be represented, then so can all the others.
        ( if
            (
                % Test whether MinA + MinB < min_int + 1, but do so by
                % subtracting MinB from both sides, since the addition can
                % overflow. The subtraction cannot overflow: MinB is in
                % min_int + 1 .. -1, so its result is in min_int + 2 .. 0.
                MinB < 0,
                MinA < min_int + 1 - MinB
            ;
                % Test whether MaxA + MaxB > max_int, but do so by
                % subtracting MaxB from both sides, since the addition can
                % overflow. The subtraction cannot overflow: MaxB is in
                % 1 .. max_int, so its result is in 0 .. max_int - 1.
                % MaxA + MaxB > max_int
                MaxB > 0,
                MaxA > max_int - MaxB
            )
        then
            error($pred, "cannot represent the result")
        else
            set_of_pairwise_sums_loop(SetA, SetB, Sums)
        )
    else
        % At least one of the sets is empty.
        Sums = nil
    ).

    % Our caller must ensure that the sum of every element of SetA and
    % every element of SetB is in the range min_int + 1 .. max_int.
    %
:- pred set_of_pairwise_sums_loop(ranges::in, ranges::in, ranges::out) is det.

set_of_pairwise_sums_loop(_, nil, nil).
set_of_pairwise_sums_loop(SetA, range(LoB, HiB, RestB), Sums) :-
    pairwise_sums_with_range(LoB, HiB, SetA, FirstSums),
    set_of_pairwise_sums_loop(SetA, RestB, RestSums),
    union(FirstSums, RestSums, Sums).

    % pairwise_sums_with_range(LoB, HiB, SetA, Sums):
    %
    % Sums is the set of pairwise sums of SetA and range(LoB, HiB, nil).
    %
    % Our caller must ensure that every one of those sums is in the range
    % min_int + 1 .. max_int.
    %
:- pred pairwise_sums_with_range(int::in, int::in, ranges::in, ranges::out)
    is det.

pairwise_sums_with_range(LoB, HiB, SetA, Sums) :-
    (
        SetA = nil,
        Sums = nil
    ;
        SetA = range(LoA, HiA, RestA),

        % The sums of the integers in LoA + 1 .. HiA and the integers in
        % LoB + 1 .. HiB are the integers from (LoA + 1) + (LoB + 1) to
        % HiA + HiB. The lower bound of a range/3 term is one less than
        % its smallest element, which cancels one of the two "+ 1"s, so
        % we represent these sums as
        %
        %   range(LoA + 1 + LoB, HiA + HiB, nil)
        %
        % Our caller has checked that the smallest sum is at least min_int + 1,
        % so this lower bound is at least min_int. However, LoA + LoB can be
        % min_int - 1 (but no less), so we must add 1 to LoA before adding LoB.
        %
        HiSum = HiA + HiB,
        ( if
            RestA = range(NextLoA, NextHiA, NextRestA),
            % Do the sums for the next range in SetA, NextLoA + 1 .. NextHiA,
            % overlap or abut the sums for LoA + 1 .. HiA?
            NextLoA + 1 + LoB =< HiSum
        then
            % By the same reasoning as above, the sums for
            % NextLoA + 1 .. NextHiA are
            %
            %   range(NextLoA + 1 + LoB, NextHiA + HiB, nil)
            %
            % By the invariants on ranges/0, these can be a separate range
            % from the sums for LoA + 1 .. HiA only if
            %
            %   HiA + HiB < NextLoA + 1 + LoB
            %
            % Since that is not the case here, the two together form a single
            % range. Filling in the gap between HiA and NextLoA + 1 in SetA
            % therefore does not change the set of sums.
            %
            % Our test is equivalent to NextLoA - HiA < HiB - LoB, i.e. to
            % comparing the size of the gap with the size of LoB + 1 .. HiB,
            % but either of those subtractions can overflow. Neither side of
            % our test can overflow, since HiA + HiB is one of the sums, and
            % NextLoA + 1 + LoB is one less than one of the sums.
            pairwise_sums_with_range(LoB, HiB, range(LoA, NextHiA, NextRestA),
                Sums)
        else
            pairwise_sums_with_range(LoB, HiB, RestA, RestSums),
            Sums = range(LoA + 1 + LoB, HiSum, RestSums)
        )
    ).

plus(SetA, SetB) = set_of_pairwise_sums(SetA, SetB).

%---------------------%

add_to_elements(_, nil) = nil.
add_to_elements(C, Set @ range(Lo, Hi, Rest)) = Result :-
    ( if C = 0 then
        Result = Set
    else if
        % The smallest element of this range is Lo + 1, and its largest is Hi.
        % Neither subtraction in the condition of this if-then-else can
        % overflow, due to the sign of C.
        ( if C > 0 then
            % Hi + C > max_int
            Hi > max_int - C
        else
            % (Lo + 1) + C < min_int + 1
            Lo < min_int - C
        )
    then
        error($pred, "cannot represent the result")
    else
        Result = range(Lo + C, Hi + C, add_to_elements(C, Rest))
    ).

shift(Set, C) = add_to_elements(C, Set).

%---------------------%

multiply_elements_by(C, Set) = Result :-
    ( if Set = nil then
        Result = nil
    else if C = 0 then
        Result = range(-1, 0, nil)
    else if C = 1 then
        Result = Set
    else if C = -1 then
        Result = negate_each_element(Set)
    else
        % X * C is in the range min_int + 1 .. max_int if-and-only-if`
        % X is in the range -Limit .. Limit, where Limit is
        % max_int // abs(C). We compute this as abs(max_int // C),
        % since abs(min_int) overflows.
        % We check this before computing any products, since otherwise
        % we could construct a very large set before detecting an overflow.
        Limit = int.abs(max_int // C),
        ( if
            ( least(Set, Min), Min < -Limit
            ; greatest(Set, Max), Max > Limit
            )
        then
            error($pred, "cannot represent the result")
        else
            % The ranges in the result must be in ascending order.
            % Since multiply_element_by adds each product to the front of the
            % result, we must compute the products in descending order.
            ( if C > 0 then
                % C is positive, so multiplication by C preserves the order
                % of the elements. We must therefore visit the elements of Set
                % in descending order.
                foldr(multiply_element_by(C), Set, nil, Result)
            else
                % C is negative, so multiplication by C reverses the order
                % of the elements. We must therefore visit the elements of Set
                % in ascending order.
                foldl(multiply_element_by(C), Set, nil, Result)
            )
        )
    ).

    % Our caller must ensure that X * C is less than every element of
    % !.Products, and that it is in the range min_int + 1 .. max_int.
    %
:- pred multiply_element_by(int::in, int::in, ranges::in, ranges::out) is det.

multiply_element_by(C, X, !Products) :-
    Product = X * C,
    !:Products = range(Product - 1, Product, !.Products).

dilation(Set, C) = multiply_elements_by(C, Set).

%---------------------%

negate_each_element(Set) = Result :-
    negate_each_element_loop(Set, nil, Result).

:- pred negate_each_element_loop(ranges::in, ranges::in, ranges::out) is det.

negate_each_element_loop(nil, !NegatedSet).
negate_each_element_loop(range(Lo, Hi, Rest), !NegatedSet) :-
    !:NegatedSet = range(-Hi - 1, -Lo - 1, !.NegatedSet),
    negate_each_element_loop(Rest, !NegatedSet).

negate(Set) = negate_each_element(Set).

%---------------------%

divide_elements_by(C, Set) = Quotients :-
    ( if C = 0 then
        error($pred, "division by zero")
    else if C = min_int then
        % We cannot negate C, since -min_int overflows.
        % However, 0 is the only multiple of min_int that Set can contain.
        Quotients = restrict_range(0, 0, Set)
    else if C < 0 then
        Quotients = divide_elements_by(-C, negate_each_element(Set))
    else if C = 1 then
        Quotients = Set
    else
        % Initially, there are no pending quotients.
        divide_elements_by_loop(C, 0, 0, Set, Quotients)
    ).

    % divide_elements_by_loop(Divisor, PendingLo, PendingHi, Set, Quotients):
    %
    % Quotients is the set that contains the pending quotients, and the
    % quotients of the elements of Set that are multiples of Divisor.
    %
    % The pending quotients are the integers N such that
    % PendingLo < N =< PendingHi. If PendingLo = PendingHi, there are none.
    % We cannot add them to Quotients until we know whether the quotients from
    % the next part of Set are contiguous with them.
    %
    % Divisor must be positive.
    %
:- pred divide_elements_by_loop(int::in, int::in, int::in,
    ranges::in, ranges::out) is det.

divide_elements_by_loop(_, PendingLo, PendingHi, nil, Quotients) :-
    ( if PendingLo = PendingHi then
        Quotients = nil
    else
        Quotients = range(PendingLo, PendingHi, nil)
    ).
divide_elements_by_loop(Divisor, PendingLo, PendingHi, range(Lo, Hi, Rest),
        Quotients) :-
    % The quotients from range(Lo, Hi, nil) are the integers N such that
    % Lo < N * Divisor =< Hi. Since Divisor is positive, for any integer B,
    %
    %   N * Divisor =< B if-and-only-if N =< B / Divisor, rounded down
    %   N * Divisor >  B if-and-only-if N >  B / Divisor, rounded down
    %
    % We therefore need to round both bounds down, i.e. towards minus infinity.
    % The div function does this. We cannot use // here, since it rounds
    % towards zero, which would round negative bounds up.
    %
    NextLo = Lo div Divisor,
    NextHi = Hi div Divisor,
    ( if PendingLo = PendingHi then
        % There are no pending quotients.
        divide_elements_by_loop(Divisor, NextLo, NextHi, Rest, Quotients)
    else if PendingHi >= NextLo then
        divide_elements_by_loop(Divisor, PendingLo, NextHi, Rest, Quotients)
    else
        divide_elements_by_loop(Divisor, NextLo, NextHi, Rest, RestQuotients),
        Quotients = range(PendingLo, PendingHi, RestQuotients)
    ).

contraction(Set, C) = divide_elements_by(C, Set).

%---------------------------------------------------------------------------%

foldl(P, Ranges, !Acc) :-
    (
        Ranges = nil
    ;
        Ranges = range(L, U, Rest),
        int.fold_up(P, L + 1, U, !Acc),
        foldl(P, Rest, !Acc)
    ).

foldl2(P, Ranges, !Acc1, !Acc2) :-
    (
        Ranges = nil
    ;
        Ranges = range(L, U, Rest),
        int.fold_up2(P, L + 1, U, !Acc1, !Acc2),
        foldl2(P, Rest, !Acc1, !Acc2)
    ).

foldl3(P, Ranges, !Acc1, !Acc2, !Acc3) :-
    (
        Ranges = nil
    ;
        Ranges = range(L, U, Rest),
        int.fold_up3(P, L + 1, U, !Acc1, !Acc2, !Acc3),
        foldl3(P, Rest, !Acc1, !Acc2, !Acc3)
    ).

foldr(P, Ranges, !Acc) :-
    (
        Ranges = nil
    ;
        Ranges = range(L, H, Rest),
        foldr(P, Rest, !Acc),
        int.fold_down(P, L + 1, H, !Acc)
    ).

%---------------------------------------------------------------------------%

range_foldl(_, nil, !Acc).
range_foldl(P, range(L, U, Rest), !Acc) :-
    P(L + 1, U, !Acc),
    range_foldl(P, Rest, !Acc).

range_foldl2(_, nil, !Acc1, !Acc2).
range_foldl2(P, range(L, U, Rest), !Acc1, !Acc2) :-
    P(L + 1, U, !Acc1, !Acc2),
    range_foldl2(P, Rest, !Acc1, !Acc2).

range_foldr(_, nil, !Acc).
range_foldr(P, range(L, U, Rest), !Acc) :-
    range_foldr(P, Rest, !Acc),
    P(L + 1, U, !Acc).

%---------------------------------------------------------------------------%
:- end_module ranges.
%---------------------------------------------------------------------------%
