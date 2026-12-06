:- module(_, []).
:- use_module(library(dcg/basics)).

solve(Kind, P1,P2) :-
    read_file_to_codes(Kind,Codes,[]),
    parse(Codes,Buttons),
    part1(Buttons,P1),
    part2(Buttons,P2).

part1(Bs,P1) :-
    setof(V, Choices^(at_most_3(Bs,Choices),compute(Choices,V)), Vs),
    sum_list(Vs,P1).

part2(Bs,P2) :-
    P2=not_implemented(Bs).

parse(Codes,Buttons) :-
    phrase(buttons(Buttons),Codes,[]), !.

buttons([]) --> [].
buttons([B|Bs]) -->
    button(B), (" "|"\n"|""), buttons(Bs).

button(int(I)) --> "[",integer(I),"]".
button(mul(I)) --> "[*",integer(I),"]".
button(div(I)) --> "[/",integer(I),"]".
button(A->B) --> "[",integer(A),"->",integer(B),"]".
button(oct) --> "[oct]".
button(bksp) --> "[bksp]".

at_most_3(Bs,Choices) :- at_most_N(Bs,Choices,3).
at_most_N(Bs,Choices,N) :-
    length(Choices,L), L > 0,
    ( L > N -> !, fail ; true ),
    maplist({Bs}/[B]>>member(B,Bs), Choices).

compute(Choices,V) :-
    foldl([Btn,V0,V1]>>push_button(Btn,V0,V1), Choices, 0,V), !.

:- table push_button/3.

push_button(int(I),U,S) :-
    (   U == 0
    ->  V = I
    ;   V is U * 10 + I
    ), safety(U,V,S).
push_button(mul(I),U,S) :-
    V is U * I,
    safety(U,V,S).
push_button(div(I),U,V) :-
    V is U // I.
push_button(A->B,U,S) :-
    number_codes(U,Cs),
    maplist({A,B}/[N,M]>>(
      N - 0'0 =:= A -> M is B + 0'0 ; M = N
    ),Cs,Ds),
    number_codes(V,Ds),
    safety(U,V,S).
push_button(oct,U,S) :-
    format(codes(Cs),'~8r',[U]),
    number_codes(V,Cs),
    safety(U,V,S).
push_button(bksp,U,V) :-
    number_codes(U,Cs),
    append(L,[_],Cs),
    ( L == [] -> V = 0 ; number_codes(V,L) ).

safety(U,V,S) :-
    V > 9999 -> S=U ; S=V.

:- begin_tests(day05_part1).
:- set_test_options(output(always)).

small(Bs) :- day05:parse(`[9] [*9] [/2] [1->9] [oct] [bksp]`,Bs).
test(parse) :- small([int(9),mul(9),div(2),1->9,oct,bksp]).

test(1) :- day05:compute([int(9),oct,bksp],1).
test(2) :- day05:compute([int(9),div(2),div(2)],2).
test(4) :- day05:compute([int(9),div(2)],4).
test(5) :- day05:compute([int(9),oct,div(2)],5).
test(8) :- day05:compute([int(9),mul(9),bksp],8).
test(9) :- day05:compute([int(9)],9).
test(11) :- day05:compute([int(9),oct],11).

test(89) :- day05:compute([int(9),mul(9),1->9],89).

test(small) :- small(Bs),day05:part1(Bs,4268).







