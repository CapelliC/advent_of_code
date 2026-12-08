:- module(_, []).

:- use_module(library(dcg/basics)).

solve(Kind, P1,P2) :-
    read_file_to_codes(Kind,Codes,[]),
    parse(Codes),
    part1(P1),
    part2(P2).

part1((X,Y)) :-
    instruction(`SHOVEL`, Expr),
    compute(Expr,X,Y).

part2((X,Y)) :-
    instruction(`X`, Expr),
    compute(Expr,X,Y).

compute(at(X,Y), X,Y).
compute(between(A,B), Rx,Ry) :-
    instruction(A, ExprA),
    compute(ExprA, Ax,Ay),
    instruction(B, ExprB),
    compute(ExprB, Bx,By),
    Rx is (Ax + Bx) // 2,
    Ry is (Ay + By) // 2.
compute(from(Ox,Oy,C), Rx,Ry) :-
    instruction(C, Expr),
    compute(Expr, Cx,Cy),
    Rx is Cx + Ox,
    Ry is Cy + Oy.

/****/

:- dynamic instruction/2.

parse(Codes) :-
    retractall(instruction(_,_)),
    phrase(instructions,Codes).

instructions -->
    sym(Sym),
    " is ",
    expr(Expr),
    ("\n"|""),
    {assertz(instruction(Sym,Expr))},
    !, instructions.
instructions --> [].

expr(between(A,B)) -->
    "between ", sym(A), " and ", sym(B).
expr(at(A,B)) -->
    "at ", integer(A), ",", integer(B).
expr(from(A,B,C)) -->
    integer(A), ",", integer(B), " from ", sym(C).

sym([C|Cs]) -->
    [C], {code_type(C,csymf)},
    symrest(Cs),
    !.

symrest([C|Cs]) -->
    [C], {code_type(C,csym)},
    symrest(Cs).
symrest([]) --> [].

/****/

:- begin_tests(day07).
:- set_test_options(output(always)).

test(small) :- day07:parse(`A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B`),
    day07:part1(R),
    writeln(R).
