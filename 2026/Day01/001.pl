
:- use_module( library( pure_input)).% phrase_from_file
:- use_module( library( aggregate)). % foreach

:- use_module( library( dcg/basics)). % eol, number
:- use_module( library( dcg/high_order)). % sequence                                                                           
:- use_module( library( chr)).

:- chr_option( check_guard_bindings, on).

parse_line(L) --> number(L), eol.

parse_input(I) --> sequence( parse_line, I), !.

:- chr_constraint stage( +), num(+int), num_count(+int, +int). 



stage( 0)\ num(N) <=> num_count( N, 1).

stage( 0)\ num_count( N, A1), num_count( N, A2) <=> A is A1 + A2, num_count( N, A).

stage( 0) <=> stage( 1).

:- chr_constraint num_count_list( +).

stage( 1) ==> num_count_list( []).
stage( 1) \ num_count( N, A), num_count_list( L) <=> num_count_list( [(A,N)|L] ).

stage( 1) <=> stage( 2).


prod_list( L, N) :- L=[], N=1, !.
prod_list( L, N) :- L=[H|T], prod_list( T, NT), N is H * NT.

:- chr_constraint output_001(-).

stage( 2), output_001( N), num_count_list( L) ==> sort( 0, @>=, L, LS)
 , TERM = ( between( 1, 3, B), nth1( B, LS, ( _, E)))
 , findall( E, TERM, L2)
 , prod_list( L2, N)
.

:- chr_constraint output_002(-).

stage( 2), output_002( N), num_count_list( L) ==> sort( 0, @=<, L, LS)
 , TERM = ( between( 1, 3, B), nth1( B, LS, ( _, E)))
 , findall( E, TERM, L2)
 , prod_list( L2, N)
.


solution_001_demo :- true
, phrase_from_file( parse_input(I), './input_demo.txt')
, foreach( member( N, I), num(N))
, stage( 0)
, output_001( N)
, writeln( result_001 - N)
.

solution_001:- true
, \+ \+ ( true
 , phrase_from_file( parse_input(I), './input.txt')
 , foreach( member( N, I), num(N))
 , stage( 0)
 , output_001( N)
 , writeln( result_001 - N)
)
.

solution_002_demo :- true
, phrase_from_file( parse_input(I), './input_demo.txt')
, foreach( member( N, I), num(N))
, stage( 0)
, output_002( N)
, writeln( result_002 - N)
.

solution_002:- true
, \+ \+ ( true
 , phrase_from_file( parse_input(I), './input.txt')
 , foreach( member( N, I), num(N))
 , stage( 0)
 , output_002( N)
 , writeln( result_001 - N)
)
.

