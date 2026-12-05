:- module(_, []).

solve(Kind, P1,P2) :-
    read_file_to_string(Kind,String,[]),
    parse(String),
    part1(P1),
    part2(P2).

:- dynamic line/1.

parse(String) :-
    retractall(line(_)),
    string_lines(String,Barcodes),
    maplist([L]>>(
      string_codes(L,Cs),
      assertz(line(Cs))
    ),Barcodes).

part1(P1) :-
    aggregate_all(sum(L), (
      line(Barcode),
      recover(Barcode,Pattern),
      length(Pattern,L)
      %,format('~s ~s ~d\n',[Barcode,Pattern,L])
    ),N),
    P1=N.

recover(Barcode,Pattern) :-
    generate(Pattern),
    barcode_pattern(Barcode,Pattern),
    !.
barcode_pattern(BarcodeCodes,Pattern) :-
    pcp(BarcodeCodes,Pattern,Pattern),
    !.

pcp([],_,_).
pcp([B|Bs],[],Pattern) :-
    pcp([B|Bs],Pattern,Pattern).
pcp([B|Bs],[P|Ps],Pattern) :-
    (B == 0'? ; B == P),
    pcp(Bs,Ps,Pattern).

generate([P|Ps]) :-
    length([P|Ps],_),
    maplist([C]>>member(C,`roygbv`), [P|Ps]).

part2(P2) :-
    writeln(P2).

:- begin_tests(part1).

test(1) :- day04:barcode_pattern(`rgbrgbrgbr`,`rgb`).
test(2) :- day04:barcode_pattern(`?rv`,`vr`).
test(3) :- day04:barcode_pattern(`o??v???y`,`ovyvo`).

test(small) :- day04:parse("rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???"), day04:part1(16).

:- end_tests(part1).

:- begin_tests(part2).
:- end_tests(part2).

% before pattern discovery rewrite:
% ?- time(solve(input,A,B)).
% 214,965,122 inferences, 11.359 CPU in 11.398 seconds (100% CPU, 18924027 Lips
