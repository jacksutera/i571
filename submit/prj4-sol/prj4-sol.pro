%-*- mode: prolog -*-

:- module('prj4-tests', [
	      divisible_int1/3,
	      divisible_int2/3,
	      lt_pairs/2,
	      mid_element/2,
	      graph_path/4,
	      sub_list/3,
	      sub_seq/3
  ]).

/*********************** IMPORTANT RESTRICTIONS ************************/

/*

You may make use of the binary operators `=` (unify), `\=` (not
unify), is/2, arithmetic and relational operators, append/3, length/2,
member/2, reverse/2 but are *not* allowed to use any other features or
built-in Prolog procedures, unless expressly mentioned for that
exercise.  Violating this restriction in a significant way will result
in a zero on that exercise.

You may use `;` (or) and `->` (if-then).

You are not allowed to use any of Prolog's higher-order features or
extra-logical control features like cut, `call` or `setof`. Violating
this restriction will result in a *zero grade* for the *entire
project*.

Unless stated otherwise, you may introduce auxiliary helper
procedures.

*/


%%%%%%%%%%%%%%%%%%%%%%%%%%%%% divisible_int1 %%%%%%%%%%%%%%%%%%%%%%%%%%%%

% #1: "10-points"

% divisible_int1(Ints, Divisors, Int): Int is the first integer from integer
% list Ints which is divisible by an integer from integer list Divisors.
% Should return only the first such integer.
%
% *Restriction*: must be implements using recursion.  Cannot use any
% built-ins other than arithmetic primitives.
%
divisible_int1([X|Xs], Divisors, Int) :- 
	( divisible_by(X, Divisors) ->
		Int = X
		; divisible_int1(Xs, Divisors, Int) ).

divisible_by(X, [D|_]) :- X mod D =:= 0.
divisible_by(X, [_|Ds]) :- divisible_by(X, Ds).

%%%%%%%%%%%%%%%%%%%%%%%%%%%%% divisible_int2 %%%%%%%%%%%%%%%%%%%%%%%%%%%%

% #2: "10-points"

% divisible_int2(Ints, Divisors, Int): Int is an integer from integer
% list Ints which is divisible by an integer from integer list Divisors.
% Must return an Int as many times as it has divisors in Divisors.
%
% *Restriction*: cannot use recursion or any auxiliary procedures. 
%
% *Hint*: use Prolog builtins.
%
divisible_int2(Ints, Divisors, Int) :- 
	member(Int, Ints), member(D, Divisors), Int mod D =:= 0.


%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%% lt_pairs/2 %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

% #3: "10-points"

% lt_pairs(Ints, Pairs): Pairs matches a list of pairs (N1, N2) such that
% N1 and N2 are consecutive elements in integer list Ints and N1 < N2.
%
lt_pairs([], []).
lt_pairs([_], []).
lt_pairs([X, Y|Tail], [(X, Y)|Ptail]) :- 
	X < Y, lt_pairs([Y|Tail], Ptail).
lt_pairs([X, Y|Tail], Pairs) :-
	X >= Y, lt_pairs([Y|Tail], Pairs).


%%%%%%%%%%%%%%%%%%%%%%%%%%%%%% mid_element/2 %%%%%%%%%%%%%%%%%%%%%%%%%%%%

% #4: "10-points"

% mid_element(List, Mid): Mid is the middle element of list List
% having an odd number of elements.
%
% *Restriction*: cannot directly use recursion, must be implemented
%                using only built-in Prolog procedures.
%
mid_element(List, Mid) :- 
	append(L, [Mid|R], List), length(L, N), length(R, N).

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%% graph_path/1 %%%%%%%%%%%%%%%%%%%%%%%%%%%%%

% #5: "10-points"

% A directed graph G is represented as a list of pairs (X, Y), where
% each pair represents an edge from node X to node Y.

% graph_path(FromNode, ToNode, Graph, Path): succeeds if Path is
% a list of distinct nodes representing a path from FromNode to
% ToNode in graph Graph.  The first element of Path must be
% FromNode and the last element of Path must be ToNode.
%
graph_path(FromNode, ToNode, Graph, Path) :- 
	walk_graph(FromNode, ToNode, Graph, [FromNode], Path).

walk_graph(T, T, G, V, V).
walk_graph(C, T, G, V, P) :-
	C \= T,
	member((C, Next), G),
	not_member(Next, V),
	append(V, [Next], V2),
	walk_graph(Next, T, G, V2, P).

not_member(_, []).
not_member(X, [Y|Ys]) :-
	X \= Y,
	not_member(X, Ys).

				 
%%%%%%%%%%%%%%%%%%%%%%%%%%%%% sub_list/3 %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

% #6: "10-points"

% sub_list(List, N, SubList): SubList is a consecutive sub-list of
% List having length N.
%
% *Restriction*: Must be implemented using a single rule without any
% auxiliary procedures.
%
sub_list(List, N, SubList) :- length(SubList, N), append(Something, Match, List), append(SubList, Other, Match).

	   
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%% sub_seq/3 %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

% #7: "10-points"

% sub_seq(List, N, SubSeq): SubList is a sub-sequence (not necessarily
% consecutive) of List having length N.
%
sub_seq(_, 0, []).
sub_seq([X|Xs], N, [X|Ys]):-
	N>0, Nm1 is N-1, sub_seq(Xs, Nm1, Ys).
sub_seq([_|Xs], N, Ys) :-
	N>0,
	sub_seq(Xs, N, Ys).

  
% 'TODO':-fail.  %remove this when done
