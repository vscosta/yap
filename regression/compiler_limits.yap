% Regression tests for the clause compiler.
% Run with:  yap -l regression/compiler_limits.yap
% Prints one line per test; exit status is the number of failures.

:- dynamic failures/1.
failures(0).

check(Name, Goal) :-
	( catch(Goal, E, true), var(E) -> R = ok ; R = 'FAILED', bump ),
	write(R), write(' '), write(Name), nl.

bump :- retract(failures(N)), M is N+1, assert(failures(M)).

solutions(Goal, N) :- findall(x, Goal, L), length(L, N).

% generators
nest(0, x) :- !.
nest(N, f(T)) :- M is N-1, nest(M, T).
lnest(0, x) :- !.
lnest(N, f(T,a)) :- M is N-1, lnest(M, T).
conj(0, true) :- !.
conj(N, (cl_x,B)) :- M is N-1, conj(M, B).
trues(1, true) :- !.
trues(N, (true,B)) :- M is N-1, trues(M, B).
ite(0, _, true) :- !.
ite(N, X, (X > 0 -> G ; fail)) :- M is N-1, ite(M, X, G).
nots(0, true) :- !.
nots(N, \+ \+ G) :- M is N-1, nots(M, G).
cl_x.

% a trailing disjunction of trues must keep its choice-point
two_a :- true, (true ; true).
two_b(X) :- X = 1, (true ; true).
two_c(X) :- X = 1, (true | true).

% a bignum as last argument of a structure in the head
big(f(1237940039285380274899124224)).

:- check(trailing_or_fact, solutions(two_a, 2)).
:- check(trailing_or, solutions(two_b(_), 2)).
:- check(trailing_bar, solutions(two_c(_), 2)).
:- check(bignum_last_arg_write,
	 (big(X), X == f(1237940039285380274899124224))).
:- check(deep_right_term,
	 (nest(100000, T), assertz(dr(T)), dr(U), U == T)).
:- check(deep_left_term,
	 (lnest(100000, T), assertz(dl(T)), dl(U), U == T)).
:- check(long_true_body, (trues(100000, B), assertz((lt :- B)), lt)).
:- check(long_conj_in_branch,
	 (conj(100000, B), assertz((lc :- (B ; fail))), lc)).
:- check(long_conj_in_condition,
	 (conj(100000, B), assertz((li :- (B -> true ; fail))), li)).
:- check(nested_if_then_else,
	 (ite(1000, X, B), assertz((ni(X) :- B)), ni(1))).
:- check(nested_negation, (nots(600, B), assertz((nn :- B)), nn)).
:- check(too_deep_is_an_error,
	 (ite(5000, X, B),
	  catch((assertz((td(X) :- B)), fail), error(_,_), true))).
:- check(cyclic_head_is_an_error,
	 (X = f(X), catch((assertz(cy(X)), fail), error(_,_), true))).
:- check(cyclic_body_is_an_error,
	 (X = (true,X), catch((assertz((cb :- X)), fail), error(_,_), true))).
% heap reservation for large structures built by the head
wide_list(N, L) :- functor(S, f, 250), fill(250, S), copies(N, S, L).
fill(0, _) :- !.
fill(I, S) :- arg(I, S, a), J is I-1, fill(J, S).
copies(0, _, []) :- !.
copies(N, S, [S|L]) :- M is N-1, copies(M, S, L).
many(0, []) :- !.
many(N, [X|L]) :- wl(X), M is N-1, many(M, L).
all_equal([], _).
all_equal([X|L], Y) :- X == Y, all_equal(L, Y).
:- check(wide_structures_heap,
	 (wide_list(1000, W), assertz(wl(W)), many(100, L), all_equal(L, W))).

:- failures(N), write(failures(N)), nl, halt(N).
