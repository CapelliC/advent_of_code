:- module(_, []).

solve(Kind, P1,P2) :-
    read_file_to_string(Kind,Map,[]),
    memo_map(Map,`#`),
    count_squares(P1),
    count_rotated_squares(P2).

% keep only coords with codes in CodesOk
:- dynamic map_xy/2.
memo_map(S,CodesOk) :-
    retractall(map_xy(_,_)),
    string_lines(S,Rows),
    forall(nth0(Y,Rows,R), (
      string_codes(R,Codes),
      forall(nth0(X,Codes,C),
        memberchk(C,CodesOk) -> assertz(map_xy(X,Y)) ; true)
    )).

count_squares(N) :-
    aggregate_all(count,square(_,_),N).

square(TLx-TLy,BRx-BRy) :-
    map_xy(TLx,TLy),
    map_xy(BRx,TLy), BRx > TLx,
    map_xy(TLx,BRy), BRy > TLy,
    map_xy(BRx,BRy), BRx - TLx =:= BRy - TLy.

%%  part 2

:- dynamic memo_rotated_square/1.

count_rotated_squares(N) :-
    retractall(memo_rotated_square(_)),
    aggregate_all(count,rotated_square(_),N).

rotated_square(Sorted) :-
    map_xy(Ax,Ay),
    map_xy(Bx,By),
    (Ax,Ay) \== (Bx,By),

    % rotation factors
    U is Bx-Ax,
    V is By-Ay,

    Cx is Bx-V,
    Cy is By+U,
    map_xy(Cx,Cy),

    Dx is Ax-V,
    Dy is Ay+U,
    map_xy(Dx,Dy),

    sort([(Ax,Ay),(Bx,By),(Cx,Cy),(Dx,Dy)],Sorted),
    \+ memo_rotated_square(Sorted),
    assertz(memo_rotated_square(Sorted)).

:- begin_tests(part1).

squares_map(S,M) :-
    day03:memo_map(M,`#`),
    day03:count_squares(S).

test(1) :- forall(member(M, ["
#...#
.....
.....
.....
#...#","
.#..#
.....
.....
.#..#
.....","
.....
.....
.##..
.##..
.....","
#.###
.##.#
##.##
.#...
.##.#"]), squares_map(1,M)).

test(5) :- squares_map(5,"
#.#.#
.....
#.#.#
.....
#.#.#").

test(2) :- forall(member(M, ["
#..#
.##.
.##.
#..#","
#...#
.....
..#.#
.....
#.#.#","
#...#..
.......
..#...#
.......
#...#..
.......
..#...#","
.##..
.##.#
.....
#.##.
..##."]), squares_map(2,M)).

test(30) :- squares_map(30,"
#####
#####
#####
#####
#####").

:- end_tests(part1).

:- begin_tests(part2).

rotated_map(S,M) :-
    % ease inspecting patterns: remove leading eol
    (  string_code(1, M, 0'\n)
    -> sub_string(M, 1, _, 0, Mc)
    ;  Mc = M
    ),
    day03:memo_map(Mc,`#`),
    day03:count_rotated_squares(T),
    T == S.

test(p2_1) :- rotated_map(1,"
#...#
.....
.....
.....
#...#").

test(p2_2) :- rotated_map(1,"
.#...
....#
.....
#....
...#.").

test(p2_3) :- rotated_map(1,"
..#..
.....
#...#
.....
..#..").

test(p2_4) :- rotated_map(1,"
....#..
.......
#......
.......
......#
.......
..#....").

test(p2_5) :- rotated_map(6,"
#..#..#
.......
.......
#..#..#
.......
.......
#..#..#").

test(p2_6) :- rotated_map(6,"
..#....
....#..
.#....#
...#...
#....#.
..#....
....#..").

test(p2_7) :- rotated_map(5,"
#.###
.##.#
##.##
.#.#.
.##.#").

test(p2_8) :- rotated_map(196,"
#######
#######
#######
#######
#######
#######
#######").

:- end_tests(part2).
