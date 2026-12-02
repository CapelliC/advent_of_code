:- module(_, []).

solve(Kind, P1,P2) :-
    read_file_to_codes(Kind,Cs, []),
    robot(Cs,next,P1),
    robot(Cs,furthest,P2).

:- meta_predicate robot(+,4,-).
robot(Cs,Peeker,Dist) :-
    no_eol(Cs,Clean),
    robot(0,0'r,Clean,Peeker,Dist).

no_eol(Cs,Clean) :-
    subtract(Cs,[0'\n,0'\r],Clean).

:- meta_predicate robot(+,+,+,4,-).
robot(P,C, Cs,Peeker, Q) :-
    call(Peeker,C,Cs,N,Rs),
    advance(P,C,R,N),
    !, robot(R,N, Rs,Peeker, Q).
robot(P,_C, [],_Peeker, P).

next(_C,[N|Rs],N,Rs).

furthest(C,Cs,N,Rs) :-
    member(D,[6,5,4,3,2,1]),
    select(N,Cs,Rs),
    distance(C,N,D),
    !.

advance(P,C,R,N) :-
    distance(C,N,D),
    R is P + D.

:- table distance/3.
distance(C,N,D) :-
    offset(C,Oc),
    offset(N,On),
    (   On > Oc
    ->  D is On - Oc
    ;   D is 6 + On - Oc
    ).

offset(C,O) :-
    string_code(P,"roygbv",C), O is P-1.

:- begin_tests(day02).

prog_dist(Program, Distance) :-
    day02:robot(Program,next,Distance).

test(1) :-
    prog_dist(`o`,1).
test(2) :-
    prog_dist(`ob`,4).
test(3) :-
    prog_dist(`ob\nb`,10).
test(4) :-
    prog_dist(`obbv\n`,11).

test(examples) :-
    maplist(prog_dist, [`ob\nbvb`,`roygbv`,`vbgyor`,`vvvvvv`], [16,11,30,35]).

test(d0) :-
    distance(0'r,0'r,6),
    distance(0'r,0'o,1),
    distance(0'o,0'r,5).

rearranged(Program, Distance) :-
    day02:robot(Program,furthest,Distance).

test(rearranged) :-
    maplist(rearranged, [`rybryb`,`vrvbvg`,`groovyyoyo`,`roygbvroygbvroygbv`], [32,33,55,103]).

/* before tabling
?- time(solve(input,P,Q)).
2,011,579 inferences, 0.828 CPU in 0.868 seconds (95% CPU, 2429077 Lips)
*/

/* after tabling (and restart prolog...)
?- time(solve(input,P,Q)).
% 400,690 inferences, 0.000 CPU in 0.023 seconds (0% CPU, Infinite Lips)
*/
