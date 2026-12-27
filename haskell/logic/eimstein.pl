% Empty input has exactly one permutation: the empty list.
permute_r([], []).
permute_r([H|T], [X|Xs]) :-
    select_r(X, [H|T], Rest),
    permute_r(Rest, Xs).

% Select one occurrence and return the input without it.
select_r(X, [X|Xs], Xs).
select_r(X, [Y|Ys], [Y|Zs]) :- select_r(X, Ys, Zs).

member_r(X, [X|_]).
member_r(X, [_|Xs]) :- member_r(X, Xs).
first_r(X, [X|_]).
third_r(X, [_,_,X|_]).

left_of(X, Y, [X,Y|_]).
left_of(X, Y, [_|Xs]) :- left_of(X, Y, Xs).
next_to(X, Y, [X,Y|_]).
next_to(X, Y, [Y,X|_]).
next_to(X, Y, [_|Xs]) :- next_to(X, Y, Xs).

zip2([], [], []).
zip2([C|Cs], [N|Ns], [house(C,N)|Rows]) :-
    zip2(Cs, Ns, Rows).

zip3([], [], [], []).
zip3([C|Cs], [N|Ns], [D|Ds], [house(C,N,D)|Rows]) :-
    zip3(Cs, Ns, Ds, Rows).

zip4([], [], [], [], []).
zip4([C|Cs], [N|Ns], [D|Ds], [S|Ss], [house(C,N,D,S)|Rows]) :-
    zip4(Cs, Ns, Ds, Ss, Rows).

zip5([], [], [], [], [], []).
zip5([C|Cs], [N|Ns], [D|Ds], [S|Ss], [P|Ps], [house(C,N,D,S,P)|Rows]) :-
    zip5(Cs, Ns, Ds, Ss, Ps, Rows).

solution(Houses) :-
    permute_r([red,green,white,yellow,blue], Colors),
    permute_r([brit,swede,dane,norwegian,german], Nations),
    zip2(Colors, Nations, R2),
    member_r(house(red,brit), R2),
    first_r(house(_,norwegian), R2),
    next_to(house(_,norwegian), house(blue,_), R2),
    left_of(house(green,_), house(white,_), R2),
    permute_r([tea,coffee,milk,beer,water], Drinks),
    zip3(Colors, Nations, Drinks, R3),
    member_r(house(green,_,coffee), R3),
    member_r(house(_,dane,tea), R3),
    third_r(house(_,_,milk), R3),
    permute_r([pall_mall,dunhill,blends,blue_master,prince], Smokes),
    zip4(Colors, Nations, Drinks, Smokes, R4),
    member_r(house(yellow,_,_,dunhill), R4),
    member_r(house(_,_,beer,blue_master), R4),
    member_r(house(_,german,_,prince), R4),
    permute_r([birds,cats,horses,dogs,zebra], Pets),
    zip5(Colors, Nations, Drinks, Smokes, Pets, Houses),
    member_r(house(_,_,_,pall_mall,birds), Houses),
    member_r(house(_,swede,_,_,dogs), Houses),
    next_to(house(_,_,_,blends,_), house(_,_,_,_,cats), Houses),
    next_to(house(_,_,_,_,horses), house(_,_,_,dunhill,_), Houses),
    next_to(house(_,_,water,_,_), house(_,_,_,blends,_), Houses).

?- solution(Houses).

?- solution(Houses),
   member_r(house(_, WaterDrinker, water, _, _), Houses),
   member_r(house(_, ZebraOwner, _, _, zebra), Houses).

Houses = 
    [ house(yellow,norwegian,water,dunhill,cats)
    , house(blue,dane,tea,blends,horses)
    , house(red,brit,milk,pall_mall,birds)
    , house(green,german,coffee,prince,zebra)
    , house(white,swede,beer,blue_master,dogs)
    ]
WaterDrinker = norwegian,
ZebraOwner = german
