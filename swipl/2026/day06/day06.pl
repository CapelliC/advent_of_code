:- module(_, []).

:- use_module(library(dcg/basics)).
:- use_module(library(dcg/high_order)).
:- use_module(library(rbtrees)).

solve(Kind, P1,P2) :-
    read_file_to_codes(Kind,Codes,[]),

    parse(Codes,Grid,Size),
    part1(Grid,Size,P1),
    part2(Grid,Size,P2).

part1(Grid,Size, P1) :-
    borders_xy(Grid,[B1,_B2]),
    middle(B1,Size, M1),
    follow_line(Grid,M1, L1),
    %middle(B2,Size, M2),
    %follow_line(Grid,M2, L2),
    middle(L1,Size, P1).

part2(Grid,_,P2) :- P2=Grid.

parse(Codes,Links,Size) :-
    phrase(sequence(connection,Cs),Codes), !,
    list_to_rbtree(Cs,Parsed),
    foldl(make_undirected,Cs,Parsed,LinksUn),
    rb_map(LinksUn,sort,Links),
    %,rb_visit(Grid,Pairs),maplist(writeln,Pairs),
    rb_size(Links,RBs),
    Size is truncate(sqrt(RBs)),
    integer(Size).

make_undirected(I-Ns,G,Gc) :-
    foldl({I}/[N,Gt,Gu]>>(
      add_conn(I,N,Gt,Gin),
      add_conn(N,I,Gin,Gu)
    ),Ns,G,Gc).
    %,rb_visit(Gc,V),writeln([I-Ns,'\n',V])

add_conn(A,B,G,Gu) :-
    (   rb_lookup(A,CAs,G)
    ->  (   memberchk(B,CAs)
        ->  Gu=G
        ;   rb_update(G,A,[B|CAs],Gu)
        )
    ;   rb_insert_new(G,A,[B],Gu)
    ).

connection(N-Ns) -->
    integer(N),
    "-",
    integers(Ns),
    ("\n"|"").

integers([N|Ns]) -->
    integer(N),
    ( "," -> integers(Ns) ; {Ns=[]}).

/*
% https://gist.github.com/tmandry/7077493
% Breadth-first search with a list of
% possible destinations (picks the closest first.)
bfs(Dests, [[Target,Path,Cost]|_], Target, Path, Cost) :-
    member(Target, Dests).
bfs(Dests, [[N,P,C]|Queue], Target, Path, Cost):-
  setof([Child,Pp,Cp], child(N, P, C, Child, Pp, Cp), Children),
  append(Queue, Children, NextQueue),
  bfs(Dests, NextQueue, Target, Path, Cost).
child(N0, P0, C0, N, P, C):-
  arc(N0, N, Len),
  append(P0, [N], P),
  C is C0 + Len.

% Picks only the shortest path to the closest destination.
shortest(A,Dests, Target,Path,Cost) :-
    bfs(Dests, [[A,[A],0]], Target,Path,Cost), !.
*/

corners(G,Cs) :-
    rb_fold([N-Ns,L,R]>>(Ns=[_,_] -> R=[N|L] ; R=L),G,[],Cs).

borders_xy(G,[Bx,By]) :-
    corners(G,[C|_Cs]),
    rb_lookup(C,[Dx,Dy],G),
    follow_border(G, C,Dx, Bx),
    follow_border(G, C,Dy, By).

follow_border(G, P,N, [P|Rs]) :-
    rb_lookup(N,[A,B,C],G),
    member(Q,[A,B,C]), Q \== P,
    \+ loopback(G, Q,P,N),
    !, follow_border(G, N,Q, Rs).
follow_border(G, P,N, [P,N]) :-
    rb_lookup(N,[_,_],G).

loopback(G, Q, P,N) :-
    rb_lookup(Q,Qs,G),
    member(F,Qs), F \== N,
    rb_lookup(F,Ns,G),
    memberchk(P,Ns).

middle(Line,Size, Middle) :-
    H is Size // 2,
    nth0(H,Line,Middle).

follow_line(G,OnBorder,Line) :-
    rb_lookup(OnBorder,[A,B,C],G),
    member(N,[A,B,C]), rb_lookup(N,[_,_,_,_],G),
    follow_line(G, OnBorder,N, Line).

follow_line(G, P,N, [P|Rs]) :-
    rb_lookup(N,[A,B,C,D],G),
    member(Q,[A,B,C,D]), Q \== P,
    \+ loopback(G, Q,P,N),
    !, follow_line(G, N,Q, Rs).
follow_line(G, P,N, [P,N]) :-
    rb_lookup(N,[_,_,_],G).

/*
borders(G,S,Bs) :-
    corners(G,[C|_Cs]),
    findall(B, border(G,S,Cs,B), Bs).
border(Grid,Size,Corners,Border) :-
    append(_,[X|R],Corners),
    member(Y,R),
    dfsearch(Grid,Size, X,Y, [], Border).
*/

% depth first search
% way too slow for the grid 41 * 41
dfsearch(_Grid,Count, From,To, _Seen, Border) :-
    Count == 1,
    From == To,
    !, Border = [To].
dfsearch(Grid,Count, From,To, Seen, [From|Border]) :-
    Count > 1,
    C1 is Count-1,
    rb_lookup(From,Adjs,Grid),
    member(Adj,Adjs),
    \+ memberchk(Adj,Seen),
    dfsearch(Grid,C1, Adj,To, [From|Seen], Border).

:- begin_tests(day06).
:- set_test_options(output(always)).

test(small) :-
    day06:parse(`7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3`,G,_S),
    day06:borders_xy(G,Bs),
    maplist(writeln,Bs).

test(in) :-
    read_file_to_codes(input,Codes,[]),
    day06:parse(Codes,G,_S),
    day06:borders_xy(G,Bs),
    maplist(writeln,Bs).

/*
 1 - 2 - 3 - 4 - 5
 |   |   |   |   |
 6 - 7 - 8 - 9 -10
 |   |   |   |   |
11 -12 -13 -14 -15
 |   |   |   |   |
16 -17 -18 -19 -20
 |   |   |   |   |
21 -22 -23 -24 -25
 */
test(25) :-
    day06:parse(`1-2,6
2-3,7
3-4,8
4-5,9
5-10
6-7,11
7-8,12
8-9,13
9-10,14
10-15
11-12,16
12-13,17
13-14,18
14-15,19
15-20
16-17,21
17-18,22
18-19,23
19-20,24
20-25
21-22
22-23
23-24
24-25`,G,S),
    day06:borders_xy(G,[B1,B2]),
    day06:middle(B1,S, M1),
    day06:follow_line(G,M1, L1),
    day06:middle(B2,S, M2),
    day06:follow_line(G,M2, L2),
    day06:middle(L1,S, M),
    day06:middle(L2,S, M),
    maplist(writeln,[B1,B2,L1,L2,M]).



