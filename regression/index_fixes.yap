% Regression tests for clause indexing (C/index.c).
% Run with:  yap -l regression/index_fixes.yap
% Prints one line per test; exit status is the number of failures.

:- dynamic failures/1.
failures(0).

check(Name, Goal) :-
	( catch(Goal, E, true), var(E), ! -> R = ok ; R = 'FAILED', bump ),
	write(R), write(' '), write(Name), nl.

bump :- retract(failures(N)), M is N+1, assert(failures(M)).

% static predicate: clause with unbound first argument was returned twice
% after the index had been built by a call with a bound first argument.
sp(a,1,0). sp(b,2,1). sp(_,4,3).
sp4(a,1,0). sp4(b,2,1). sp4(_,4,3). sp4(c,5,4).
sq(L) :- findall(V, sp(_,_,V), L).
:- check(static_var_clause_once,
	 ( findall(V, sp(a,_,V), L1), L1 == [0,3],
	   sq(L2), L2 == [0,1,3],
	   sq(L3), L3 == [0,1,3],
	   findall(V, sp(c,_,V), L4), L4 == [3] )).
:- check(static_var_clause_once_4,
	 ( findall(V, sp4(a,_,V), _),
	   findall(V, sp4(_,_,V), L), L == [0,1,3,4] )).

% dynamic predicates: retracting one of two clauses sharing an index key
% made the other one unreachable through the index.
:- dynamic dp/2.
retract_same_key(K1, K2) :-
	retractall(dp(_,_)),
	assertz(dp(a,K1)), assertz(dp(b,x)), assertz(dp(c,y)),
	assertz(dp(d,K2)), assertz(dp(e,z)),
	findall(X, dp(X,K2), _),          % build index on 2nd argument
	retract(dp(d,_)),
	findall(X, dp(X,K1), L), L == [a],
	findall(X, dp(X,z), L2), L2 == [e].
:- check(retract_same_atom,   retract_same_key(k, k)).
:- check(retract_same_int,    retract_same_key(5, 5)).
:- check(retract_same_float,  retract_same_key(1.5, 1.5)).
:- check(retract_floats_close, retract_same_key(95.5, 110.5)).
:- check(retract_floats_low_bits, retract_same_key(0.1, 0.2)).
:- check(retract_big_ints,
	 ( A is 1<<60, B is 1<<61, retract_same_key(A, B) )).

% floats that only differ in the sign/exponent used to share an index key
:- dynamic fl/2.
:- check(float_keys_distinct,
	 ( retractall(fl(_,_)),
	   forall(member(F-N, [0.1-a,0.2-b,0.4-c,1.1-d,2.2-e,4.4-f]),
		  assertz(fl(N,F))),
	   findall(N, fl(N,0.2), [b]),
	   findall(N, fl(N,4.4), [f]),
	   retract(fl(c,_)),
	   findall(N, fl(N,0.4), []),
	   findall(N, fl(N,0.1), [a]) )).

:- dynamic bq/2.
bq(1180591620717411303424, a).
bq(1180591620717411303426, b).
% bigints were compared with themselves in unify.c: any two bigints unified
:- check(bigint_unify_distinct,
	 ( X = 1180591620717411303424, \+ X = 1180591620717411303426,
	   findall(Y, bq(1180591620717411303426, Y), [b]),
	   findall(Y, (bq(X1,Y), X1 = 1180591620717411303426), [b]) )).

% asserting/retracting around a built index must not crash
:- dynamic ar/3.
:- check(assert_retract_after_index,
	 ( forall(between(1,40,I), (J is I mod 7, assertz(ar(a(J), J, I)))),
	   findall(V, ar(a(3),_,V), L1), L1 == [3,10,17,24,31,38],
	   retract(ar(_,3,10)), retract(ar(_,3,17)),
	   findall(V, ar(a(3),_,V), L2), L2 == [3,24,31,38],
	   asserta(ar(a(3),3,0)),
	   findall(V, ar(a(3),_,V), L3), L3 == [0,3,24,31,38] )).

% long integers used to be converted through a double (lost low bits)
:- check(longint_precision,
	 ( X is (1<<60)+1, Y is 1<<60, X =\= Y, X \== Y, \+ X = Y,
	   Z is (1<<62)+1, W is (1<<62), Z =\= W, 1 =:= Z-W,
	   V is 9223372036854775807, V =:= 9223372036854775807,
	   \+ 4611686018427387904 = 4611686018427387905 )).

:- failures(N), write(failures(N)), nl, halt(N).
