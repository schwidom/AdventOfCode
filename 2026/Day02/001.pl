
:- use_module( library( aggregate)). % foreach
:- use_module( library( lists)). % append

:- use_module( library( pure_input)).% phrase_from_file
:- use_module( library( dcg/basics)). % string, eol
:- use_module( library( dcg/high_order)). % sequence

:- use_module( library( chr)). % find_chr_constraint

:- chr_option( check_guard_bindings, on).

:- chr_constraint stage(+).

:- chr_constraint tr( +, +, +, +int), tr_create. % COLOR A, COLOR B, COLOR MID, LENGTH % transition table

parse_input( I) --> string( S), eol, !, { maplist( char_code, I, S)}.

tr_create, tr( A, B, MID1, LEN1), tr( B, C, MID2, LEN2) 
  ==> append( [MID1,[B],MID2], MID), \+ memberchk(A, MID), \+ memberchk( C, MID) 
   | LEN is LEN1 + LEN2, tr( A, C, MID, LEN).

tr_create\ tr( A, B, MID, LEN), tr( A, B, MID, LEN) <=> tr( A, B, MID, LEN).

colorpattern_codes( L1) :- L1 = `roygbv`.
colorpattern_chars( L2) :- colorpattern_codes( L1), maplist( char_code, L2, L1).

init :- true
, colorpattern_codes( L1)
% , L1 = `roy`
, append( L1, L1, L11)
, maplist( char_code, L22, L11)
, length( L1, LEN)
, LTR1 = [A, B]
, length( LTR1, LEN2)
, foreach( ( append( [LMAX4, LTR1, _], L22), length( LMAX4, LENMAX4), LENMAX4 + LEN2 =< LEN + 1), tr( A, B, [], 1))
, tr_create
.


:- chr_constraint bot_on_color( +), color( +int, +), count( +int, +).

stage( 1), tr( C, D, _, LEN) \ bot_on_color( C), count( IDX, CNT), color( IDX, D) 
   <=> IDX2 is 1 + IDX, CNT2 is CNT + LEN, count( IDX2, CNT2), bot_on_color( D).

stage( 0) <=> stage( 1).

:- chr_constraint output_001_demo_001( -).

stage( 1) <=> \+ once( find_chr_constraint( color(_))) | stage( 2).

stage( 2), count( _, O2) \ output_001_demo_001( O1) <=> O1 = O2.


solution_001 :- true
, phrase_from_file( parse_input( I), 'input.txt')
, solution_001_input(I)
.

solution_001_demo_001 :- true
, phrase( parse_input( I), `roygbv`) % ( 11)
, solution_001_input(I)
.

solution_001_demo_002 :- true
, phrase( parse_input( I), `vbgyor`) % ( 30)
, solution_001_input(I)
.

solution_001_demo_003 :- true
, phrase( parse_input( I), `vvvvvv`) % ( 35)
, solution_001_input(I)
.


solution_001_input(I) :- true
, \+ \+ ( true
 % , writeln( i-I)
 , $( nonvar( I))
 , colorpattern_chars( CP)
 , [STARTCOLOR|_]=CP
 , init
 , bot_on_color(STARTCOLOR)
 , count( 0, 0)
 , foreach( nth0( IDX, I, E), color( IDX, E))
 , stage( 0)
 , output_001_demo_001( O)
 , writeln( output-O)
)
.

:- chr_constraint unique(+).

stage( a) \ unique(A), unique( A) <=> unique( A).

stage( a) \ unique(A), unique( A) <=> $(fail).

stage( a) <=> stage( b).

:- chr_constraint long_order(+), long_order_select( +, +, +).

stage( b), long_order( START)#passive, unique( STOP)#passive, tr( START, STOP, _, LEN)#passive ==> long_order_select( START, STOP, LEN).


stage( b) <=> stage( c).

stage( c) \ long_order_select( START, STOP1, LEN1), long_order_select( START, STOP2, LEN2) 
  <=> ( LEN1 > LEN2 -> long_order_select( START, STOP1, LEN1) ; long_order_select( START, STOP2, LEN2) ) . 

:- chr_constraint long_order_list(+).

stage( c) <=> stage( d).

stage( d), long_order( START), long_order_select( START, STOP, _LEN) , unique( STOP) , long_order_list(L)
   <=> long_order_list( [STOP|L]), long_order( STOP), stage( b).

stage( d), long_order(_)#passive <=> stage( e).

:- chr_constraint colors_to_reorder(+), long_ordered_list(+).

stage( e), long_order_list([C|_]) \ colors_to_reorder( C), long_ordered_list( L) <=> long_ordered_list( [C|L]).

stage( e) <=> stage( f).

stage( f), long_order_list([_|L]) <=> long_order_list(L), stage( e).

stage( f)\ long_ordered_list(I) <=> foreach( nth0( IDX, I, E), color( IDX, E)). 

stage( f) <=> stage( 0).

solution_002_input(I) :- true
, \+ \+ ( true
 % , writeln( i-I)
 , $( nonvar( I))
 , init
 , foreach( member( E, I), unique( E))
 , colorpattern_chars( CP)
 , [STARTCOLOR|_]=CP
 , long_order_list([])
 , long_order(STARTCOLOR)
 , foreach( member( E, I), colors_to_reorder( E))
 , long_ordered_list([])

 , bot_on_color(STARTCOLOR)
 , count( 0, 0)
 , stage( a)
 , output_001_demo_001( O)
 , writeln( output-O)
)
.

solution_002_demo_001 :- true
, phrase( parse_input( I), `rybryb`) % ( 32)
, solution_002_input(I)
.

solution_002_demo_002 :- true
, phrase( parse_input( I), `vrvbvg`) % ( 22)
, solution_002_input(I)
.

solution_002_demo_003 :- true
, phrase( parse_input( I), `groovyyoyo`) % ( 55)
, solution_002_input(I)
.

solution_002_demo_004 :- true
, phrase( parse_input( I), `roygbvroygbvroygbv`) % ( 103)
, solution_002_input(I)
.

solution_002 :- true
, phrase_from_file( parse_input( I), 'input.txt')
, solution_002_input(I)
.


