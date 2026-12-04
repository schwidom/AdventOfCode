
:- set_prolog_flag( stack_limit , 10 737 418 240).

:- use_module( library( lists)). % permutation

:- use_module( library( chr)).

:- use_module( library( pure_input)).% phrase_from_file
:- use_module( library( dcg/basics)). % eos, eol
:- use_module( library( dcg/high_order)). % sequence


parse_char( I) --> [I], { memberchk( I, `.#`)}, !.
parse_line( I) --> parse_char(I1), sequence( parse_char, I2), { I = [I1|I2]}, eol, !.
parse_maze( I) --> sequence( parse_line, I), eos, !.
parse_input( I) --> parse_maze( LOL), { findall( X-Y, ( nth0( X, LOL, L), nth0( Y, L, 0'#)), I)}.


:- chr_constraint pos( +, +), found, count(+).

pos( X1, Y1), pos( X2, Y2), pos( X1, Y2), pos( X2, Y1) ==> X1 < X2, Y1 < Y2, X2 - X1 =:= Y2 - Y1  | found.


:- chr_constraint pos2( +, +), maybesquare( +, +, +, +).

pos2( X1, Y1), pos2( X2, Y2) ==> X1 < X2, Y1 =< Y2 | true
        , DX is X2 - X1, DY is Y2 - Y1
        , X3 is X2 + DY, Y3 is Y2 - DX
        , X4 is X3 - DX, Y4 is Y3 - DY
        , $( X1 is X4 - DY), $( Y1 is Y4 + DX)
        , maybesquare( X1-Y1, X2-Y2, X3-Y3, X4-Y4)
 .

maybesquare( _A, _B, CX- CY, DX - DY), pos2( CX, CY), pos2( DX, DY) ==> found.

found , count(C) <=> D is C + 1, count(D).

:- chr_constraint count_out(-).

count( CI) \ count_out( CO) <=> CO = CI.

solution_001( I) :- true
, \+ \+ ( true
 , foreach( member( X-Y, I), pos( X, Y))
 , count( 0)
 , count_out( C)
 , writeln( count-C)
)
.

solution_001_demo_001 :- true
, BASIC = between( 0, 1)
, T1 = call( BASIC, B1)
, T2 = call( BASIC, B2)
, findall( B1-B2, (T1, T2), I)
, solution_001( I)
.

solution_001_demo_002 :- true
, BASIC = between( 0, 2)
, T1 = call( BASIC, B1)
, T2 = call( BASIC, B2)
, findall( B1-B2, (T1, T2), I)
, solution_001( I)
.

solution_001_demo_003 :- true
, BASIC = between( 0, 20)
, T1 = call( BASIC, B1)
, T2 = call( BASIC, B2)
, findall( B1-B2, (T1, T2), I)
, solution_001( I)
.

solution_001_demo_004 :- true
, [_|MAZE]= `
#...#
.....
.....
.....
#...#
`
, phrase( parse_input( I), MAZE)
% , writeln( I)
, solution_001( I)
.

solution_001_demo_005 :- true
, [_|MAZE]= `
.#..#
.....
.....
.#..#
.....
`
, phrase( parse_input( I), MAZE)
% , writeln( I)
, solution_001( I)
.

solution_001_demo_006 :- true
, [_|MAZE]= `
#.###
.##.#
##.##
.#.#.
.##.#
`
, phrase( parse_input( I), MAZE)
% , writeln( I)
, solution_001( I)
.

solution_001 :- true
, phrase_from_file( parse_input( I), './input.txt')
% , writeln( I)
, solution_001( I)
.

solution_002( I) :- true
, \+ \+ ( true
 , foreach( member( X-Y, I), pos2( X, Y))
 , count( 0)
 , count_out( C)
 , writeln( count-C)
)
.

solution_002_demo_001 :- true
, BASIC = between( 1, 7)
, T1 = call( BASIC, B1)
, T2 = call( BASIC, B2)
, findall( B1-B2, (T1, T2), I)
, solution_002( I)
.

solution_002_demo_002 :- true
, BASIC = between( 1, 2)
, T1 = call( BASIC, B1)
, T2 = call( BASIC, B2)
, findall( B1-B2, (T1, T2), I)
, solution_002( I)
.

solution_002 :- true
, phrase_from_file( parse_input( I), './input.txt')
% , writeln( I)
, solution_002( I)
.



