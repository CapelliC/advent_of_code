:- module(_, []).

solve(Kind, P1,P2) :-
    read_file_to_string(Kind, String, []),
    re_foldl([_{0:_,i:I},Is,[I|Is]]>>true, '(?<i_I>\\d+)', String, [], Items, []),
    msort(Items, Sorted),
    clumped(Sorted, Counted),
    sort(2,@>=, Counted, CSort),
    append([[A-_,B-_,C-_],_,[U-_,V-_,Z-_]], CSort),
    P1 is A*B*C,
    P2 is U*V*Z.
