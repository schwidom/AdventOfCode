
:- use_module( library( lists)). % reverse, append
:- use_module( library( aggregate)). % aggregate_all

:- use_module( library( dcg/basics)). % digit, blanks, blank, nonblanks
:- use_module( library( chr)).

integer_digits( I, Ds) :- integer(I), !
, atom_chars( I, Cs)
, maplist( atom_number, Cs, Ds)
.

integer_digits( I, Ds) :- ground( Ds)
, maplist( atom_number, Cs, Ds)
, atom_chars( A, Cs)
, atom_number( A, I)
.

concat_integers( INTEGERS, INTEGER) :- true
, maplist( integer_digits, INTEGERS, LDIGITS)
, flatten( LDIGITS, LDIGITSF)
, integer_digits( INTEGER, LDIGITSF)
.

to_oct_list_rev( I1, OL) :- true
, divmod( I1, 8, Q, R)
, ( Q == 0 -> OL = [R] ; true
 , to_oct_list_rev( Q, OL2)
 , OL = [R|OL2]
 )
.

to_oct( I1, I2) :- true
, to_oct_list_rev( I1, OL)
, reverse( OL, OLR)
, integer_digits( I2, OLR)
.

parse_keypresses( ACC1, ACC3) --> `[`, digit( D), `]`, { true
 , number_codes( I, [D])
 , ( ACC1 == 0 -> ACC2 = I ; concat_integers( [ACC1,I], ACC2))
}
, parse_keypresses( ACC2, ACC3)
, !
.

parse_keypresses( ACC1, ACC3) --> `[*`, digit( D), `]`, { true
 , number_codes( I, [D])
 , ACC2 is ACC1 * I
}
, parse_keypresses( ACC2, ACC3)
, !
.

parse_keypresses( ACC1, ACC3) --> `[/`, digit( D), `]`, { true
 , number_codes( I, [D])
 , ACC2 is ACC1 // I
}
, parse_keypresses( ACC2, ACC3)
, !
.

parse_keypresses( ACC1, ACC3) --> `[`, digit( D1), `->` , digit( D2), `]`, { true
 , number_codes( I1, [D1])
 , number_codes( I2, [D2])
 , integer_digits( ACC1, ACC1_D)
 , TERM = ( member( E1, ACC1_D), ( E1 == I1 -> E2 = I2; E2 = E1) )
 , findall( E2, TERM, ACC2_D)
 , integer_digits( ACC2, ACC2_D)
}
, parse_keypresses( ACC2, ACC3)
, !
.


parse_keypresses( ACC1, ACC3) --> `[oct]`, { true
 , to_oct( ACC1, ACC2)
}
, parse_keypresses( ACC2, ACC3)
, !
.

parse_keypresses( ACC1, ACC3) --> `[bksp]`, { true
 , ACC2 is ACC1 // 10
}
, parse_keypresses( ACC2, ACC3)
, !
.

parse_keypresses( ACC1, ACC2) --> { ACC2 = ACC1}.

parse_input( [H|T]) --> nonblanks( H), blank, blanks, parse_input( T), !.
parse_input( [H|T]) --> nonblanks( H), { T=[]}.

pp_buttonchain( TERM) :- TERM = buttonchain(L, ACC)
, reverse( L, R)
, forall( member( E, R), format( '~s ', [E]))
, writeln( ACC)
.

:- chr_type maxvalue ---> maxvalue( int).
:- chr_type maxbuttons ---> maxbuttons( int) ; nomaxbuttons.

:- chr_constraint config( +maxvalue, +maxbuttons).
:- chr_constraint button( +), buttonchain( +, +int), result(+int), result_sum(+).
:- chr_constraint output_sum(-).

% buttonchain(L, ACC) ==> pp_buttonchain( buttonchain(L, ACC)).

assertz_uniq( FACT) :- FACT -> true ; assertz( FACT).

:- dynamic foundnumbers/1.

button(X) ==> phrase( parse_keypresses( 0, ACC), X), assertz_uniq( foundnumbers( ACC))  | buttonchain( [X], ACC).
config( maxvalue(MV), MB), button(X), buttonchain(L, ACC1) ==> true
  , L2 = [X|L], length( L2, L2LEN)
  , phrase( parse_keypresses(ACC1, ACC2), X), ACC2 < MV
  , ( MB = maxbuttons(MBV) -> L2LEN =< MBV ; MB = nomaxbuttons -> \+ foundnumbers( ACC2) ; $(false))
  , assertz_uniq( foundnumbers( ACC2))
  | buttonchain(L2, ACC2).

buttonchain( _, V) ==> result( V).
result( V), result( V) <=> result( V).

result( V1), result_sum(V2) <=> V is V1 + V2 , result_sum(V).
output_sum( OUT), result_sum(V) <=> OUT = V.

solution_001_demo :- true
, retractall( foundnumbers( _))
, \+ \+ ( true
 , phrase( parse_input( L), `[9] [*9] [/2] [1->9] [oct] [bksp]`)
 , config( maxvalue( 1000), maxbuttons( 3))
 , foreach( member( E, L), button(E))
 , result_sum(0)
 , output_sum(SUM1)
 , writeln(sum1-SUM1)
)
, aggregate_all( sum( N), foundnumbers( N), SUM2)
, writeln( sum2-SUM2)
.

solution_001:- true
, retractall( foundnumbers( _))
, \+ \+ ( true
 , phrase_from_file( parse_input( L), './input.txt')
 , config( maxvalue( 1000), maxbuttons( 3))
 , foreach( member( E, L), button(E))
 , result_sum(0)
 , output_sum(SUM1)
 , writeln(sum1-SUM1)
)
, aggregate_all( sum( N), foundnumbers( N), SUM2)
, writeln( sum2-SUM2)
.

solution_002_demo :- true
, retractall( foundnumbers( _))
, \+ \+ ( true
 , phrase( parse_input( L), `[9] [*9] [/2] [1->9] [oct] [bksp]`)
 , config( maxvalue( 10000), nomaxbuttons)
 , foreach( member( E, L), button(E))
 , result_sum(0)
 , output_sum(SUM1)
 , writeln(sum1-SUM1)
)
, aggregate_all( sum( N), foundnumbers( N), SUM2)
, writeln( sum2-SUM2)
.

solution_002 :- true
, retractall( foundnumbers( _))
, \+ \+ ( true
 , phrase_from_file( parse_input( L), './input.txt')
 , config( maxvalue( 10000), nomaxbuttons)
 , foreach( member( E, L), button(E))
 , result_sum(0)
 , output_sum(SUM1)
 , writeln(sum1-SUM1)
)
, aggregate_all( sum( N), foundnumbers( N), SUM2)
, writeln( sum2-SUM2)
.
