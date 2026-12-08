:- module(_, []).
:- use_module(library(dcg/basics)).

solve(Kind, P1,P2) :-
    read_file_to_codes(Kind,Cs,[]),
    parse(Cs,Seed,Start,Length),
    part1(Seed,Start,Length,P1),
    part2(Seed,Start,Length,P2).

parse(Cs,Seed,Start,Length) :-
    phrase((
        "Seed: ", string(Seed), eol,
        "Password start: ", integer(Start), eol,
        "Password length: ", integer(Length), ("\n"|"")
    ),Cs), !.

part1(Seed,Start,Length,P1) :-
    string_codes(String,Seed),
    passphrase(1,String,Start,Length,P1),
    !.

rev_string(S,R) :-
    string_codes(S,Cs),
    reverse(Cs,Rs),
    string_codes(R,Rs).

substr(String,Start,Length,Substring) :-
    S is Start - 1,
    sub_string(String,S,Length,_,Substring).


passphrase(N,String,Start,Length,Passw) :-
    (   substr(String,Start,Length,Passw)
    ->  true
    ;   substr(String,N,N,ToRev),
        rev_string(ToRev,Rev),
        string_concat(String,Rev,Updated),
        M is N + 1,
        passphrase(M,Updated,Start,Length,Passw)
    ).

part2(_Seed,_Start,_Length,_P2) :- true.

:- begin_tests(day08).

test(small) :- M=day08,
    M:parse(`Seed: abcde
Password start: 60
Password length: 8`, Seed,Start,Length),
    M:part1(Seed,Start,Length,"dceacbed").
