
% :- set_prolog_flag( stack_limit , 10 737 418 240). % not enough for solution_002

:- use_module( library( apply)). % maplist

:- use_module( library( apply)). % same_length, append, flatten


:- use_module( library( pure_input)).% phrase_from_file
:- use_module( library( dcg/basics)). % eos, eol
:- use_module( library( dcg/high_order)). % sequence

:- use_module( library( chr)). 

chars_codes( L1, L2) :- maplist( char_code, L1, L2).

barcode_color_codes( Cs) :- Cs= `roygbv`.
barcode_color_chars( Cs) :- barcode_color_codes( Ds), chars_codes( Cs, Ds).

barcode_color_codes2( Cs) :- Cs = [0'?| CsT], barcode_color_codes( CsT).
barcode_color_chars2( Cs) :- barcode_color_codes2( Ds), chars_codes( Cs, Ds).

demo_data_001( DD) :- true
, [_|DD] =
`
rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???
`
.


demo_data_002( DD) :- true
, [_|DD] =
`
rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r
`
.


parse_char( I) --> [I] , { barcode_color_codes2( Cs),  memberchk( I, Cs) }.
parse_line( I2) --> parse_char( IH), sequence( parse_char, IT), { I = [IH|IT]}, eol, !, { chars_codes( I2, I) }.
parse_barcode( I) --> sequence( parse_line, I), eos, !.

:- chr_constraint stage(+).

:- chr_constraint c( +int, +), mod( +int, +int, +int, +).

% appendsort
as( L1, L2, LS) :- append( L1, L2, L3), sort( L3, LS).

stage( 0), c(IDX1, C1), c(IDX2, C2) ==> IDX1 < IDX2 | DIFF is IDX2 - IDX1 , as( [C1], [C2], C), mod( DIFF, IDX1, IDX2, C).
stage( 0)\ mod( DIFF, IDX1, IDX2, C12), mod( DIFF, IDX2, IDX3, C23) <=> as( C12, C23, C13), mod( DIFF, IDX1, IDX3, C13).

stage( 0) <=> stage( 1).

% mod4assessment
ma( L, VALUE) :- true
, L==true -> VALUE = true
; L==false -> VALUE = false
; length( L, 1) -> VALUE = true
; L=['?',_] -> VALUE = true % ? is after sort always on the left side
; VALUE=false
.

:- chr_constraint mod2( +int, +).

% ma translation
stage( 1)\ mod( DIFF, _, _, L) <=>  ma( L, MA), mod2( DIFF, MA).

% reduction
stage( 1)\ mod2( DIFF, V1), mod2( DIFF, V2) <=> true
 , ( V1==true, V2==true -> VALUE = true; VALUE = false)
 , mod2( DIFF, VALUE)
.

stage( 1) <=> stage( 2).

% find the positive minimum, delete the negatives
stage(2)\ mod2( _DIFF, false) <=> true.
stage(2)\ mod2( DIFF1, true), mod2( DIFF2, true) <=> ( DIFF1 < DIFF2 -> mod2( DIFF1, true) ; mod2( DIFF2, true)).
% stage( 2) <=> true.

:- chr_constraint stage2_out(-) .

stage( 2), stage2_out( OUT), mod2( DIFF, true) <=> OUT=DIFF.

register_c( C) :- append( C, ['?'], C2), foreach( nth0( IDX, C2, E), c( IDX, E)).

solution_001_demo_001 :- true

% , chars_codes( C, `rgbrgbrgbr`) % 3
% , chars_codes( C, `?rv`) % 2
, chars_codes( C, `o??v???y`) % 5
% , chars_codes( C, `??bg?v??`) % 4
% , chars_codes( C, `??b?????`) % 1
% , chars_codes( C, `???`) % 1
, $(ground(C))
, writeln( C)

, register_c(C)

, stage( 0)
.

:- chr_constraint list(+), list_res( +).

list( C), stage( a) <=> register_c(C), stage( 0), stage( b).
stage( b)\ c(_,_) <=> true.
stage(b) <=> stage2_out( OUT), list_res( OUT), stage( a).

:- chr_constraint list_sum(+int).

stage( a) <=> stage( c), list_sum( 0).

stage(c)\ list_res(A), list_sum(B) <=> C is A + B, list_sum( C).

:- chr_constraint list_sum_out(+int).

stage(c), list_sum_out(O), list_sum(B) <=> O=B.

solution_001_demo_002 :- true
, demo_data_001( DD)
, phrase( parse_barcode( BC), DD)
, foreach( member( E, BC), list( E))
, stage( a)
, list_sum_out(O)
, writeln( output-O) % 16
.

solution_001:- true
, phrase_from_file( parse_barcode( BC), './input.txt')
, foreach( member( E, BC), list( E))
, stage( a)
, list_sum_out(O)
, writeln( output-O) % 16
.

solution_002_demo_001 :- true

, demo_data_002( DD)
, phrase( parse_barcode( BC), DD)
, flatten( BC, BCF)
, list(BCF)
, stage( a)
, list_sum_out(O)
, writeln( output-O) % 16
.

% too slow, too big
solution_002 :- true

, phrase_from_file( parse_barcode( BC), './input.txt')
, flatten( BC, BCF)
, list(BCF)
, stage( a)
, list_sum_out(O)
, writeln( output-O) % 16
.



overlap_chk( LEN, L) :- true
, length( OVERLAP_SPACE, LEN)
, overlap_chk_( OVERLAP_SPACE, L)
.

overlap_cmp( OVERLAP_ELEMENT, L_ELEMENT, OVERLAP_ELEMENT_OUT) :- false
; L_ELEMENT=='?' -> OVERLAP_ELEMENT_OUT = OVERLAP_ELEMENT
; L_ELEMENT==OVERLAP_ELEMENT -> OVERLAP_ELEMENT_OUT = OVERLAP_ELEMENT
; var( OVERLAP_ELEMENT) -> OVERLAP_ELEMENT_OUT = L_ELEMENT
; false
.

zip_partial( L1, L2, L3) :- L1= [], L3=L2, ! ; L2= [], L3=L1, !.
zip_partial( L1, L2, L3) :- L1 = [H|T1], L2 = [H|T2], zip_partial( T1, T2, L3).

% overlap_chk_( OVERLAP_SPACE, L) :- writeln( overlap_chk_( OVERLAP_SPACE, L)), false.

overlap_chk_( OVERLAP_SPACE, L) :- length( OVERLAP_SPACE, LENO), length( L, LENL), LENL =< LENO, !
, length( OVERLAP_SPACE_L, LENL)
, zip_partial( OVERLAP_SPACE, OVERLAP_SPACE_L, _)
, maplist( overlap_cmp, OVERLAP_SPACE_L, L, _)
.

overlap_chk_( OVERLAP_SPACE, L) :- true
, same_length( OVERLAP_SPACE, L_PREFIX)
, zip_partial( L, L_PREFIX, L_REST)
, maplist( overlap_cmp, OVERLAP_SPACE, L_PREFIX, OVERLAP_SPACE_NEXT)
, overlap_chk_( OVERLAP_SPACE_NEXT, L_REST)
.

tests :- true
, overlap_chk( 2, [a,b,a,b,a])
, \+ overlap_chk( 2, [a,b,c,b,a])
, overlap_chk_( [_,_], [a,b])
, \+ overlap_chk_( [c,_], [a,b])
, \+ overlap_chk_( [_,c], [a,b])
, overlap_chk_( [_,c], [a,'?'])
, overlap_chk_( [_,_], [a,b,a,b,a])
, \+ overlap_chk_( [_,_], [a,b,c,b,a])
, overlap_chk_( [_,_], [a,b,'?',b,a])
, overlap_chk_( [_,_], ['?',b,a,b,a])
, \+ overlap_chk_( [_,_], [a,b,a,b,c])
.

solution_002_faster_demo_001 :- true
, demo_data_002( DD)
, phrase( parse_barcode( BC), DD)
, flatten( BC, BCF)
, length( BCF, LEN)
, ignore( forall( between( 1, LEN, B), ( overlap_chk( B, BCF) -> writeln( out-B), false ; true))) % 16
.

solution_002_faster :- true
, phrase_from_file( parse_barcode( BC), './input.txt')
, flatten( BC, BCF)
, length( BCF, LEN)
, ignore( forall( between( 1, LEN, B), ( overlap_chk( B, BCF) -> writeln( out-B), false ; true))) 
.


