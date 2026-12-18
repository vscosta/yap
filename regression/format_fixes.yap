% Regression tests for format/2,3 and with_output_to/2.
% Run with:  yap -l regression/format_fixes.yap
% Prints one line per test; exit status is the number of failures.

:- dynamic failures/1.
failures(0).

check(Name, Goal) :-
	( catch(Goal, E, true), var(E) -> R = ok ; R = 'FAILED', bump ),
	write(R), write(' '), write(Name), nl.

bump :- retract(failures(N)), M is N+1, assert(failures(M)).

fmt(F, Args, A) :- format(atom(A), F, Args).
iota(N, L) :- iota(N, [], L).
iota(0, L, L) :- !.
iota(N, A, L) :- M is N-1, iota(M, [N|A], L).
repeat_atom(0, _, []) :- !.
repeat_atom(N, A, [A|L]) :- M is N-1, repeat_atom(M, A, L).
errors(G) :- catch((G, fail), error(_,_), true).

:- check(d_small,    (fmt('~2d', [5], '0.05'), fmt('~2d', [15], '0.15'))).
:- check(d_normal,   (fmt('~2d', [1234], '12.34'), fmt('~d', [15000], '15000'))).
:- check(d_negative, (fmt('~2d', [-5], '-0.05'), fmt('~2d', [-1234], '-12.34'))).
:- check(d_zero,     (fmt('~2d', [0], '0.00'))).
:- check(d_groups_upper,   (fmt('~D', [1234567], '1,234,567'),
		      fmt('~2D', [123456789], '1,234,567.89'),
		      fmt('~2D', [5], '0.05'))).
:- check(f_large,    (fmt('~2f', [1.0e20], '100000000000000000000.00'))).
:- check(f_normal,   (fmt('~2f|~e', [3.14159, 1.0], '3.14|1.000000e+00'))).
:- check(f_wide,     (fmt('~0f', [1.0e300], A), atom_length(A, 301))).
:- check(s_limit,    (fmt('~2s|', [abcdef], 'ab|'))).
:- check(s_codes,    (fmt('~3s|', [[0'a,0'b,0'c,0'd]], 'abc|'))).
:- check(s_utf8,     (atom_codes(A, [233,233]), fmt('~s|', [A], R),
		      atom_codes(R, [233,233,0'|]))).
:- check(r_big,      (X is 1<<61, fmt('~16r', [X], '2000000000000000'))).
:- check(r_misc,     (fmt('~16r|~2r|~8r', [-255, 5, 0], '-ff|101|0'),
		      fmt('~16R', [255], 'FF'))).
:- check(unknown_directive, errors(format("~z", []))).
:- check(e_no_args,  errors(format("~e", []))).
:- check(i_no_args,  errors(format("~i", []))).
:- check(call_no_args, errors(format("~@", []))).
:- check(star_no_args, errors(format("~*c", []))).
:- check(star_too_few, errors(format("~a~*c", [x]))).
:- check(many_fill,  errors(format("~t~t~t~t~t~t~t~t~t~t~t~t~t~t~t~t~t~t~t~t~tx~60|~n", []))).
:- check(many_args,  (iota(100, L), repeat_atom(100, '~w ', Fs),
		      atomic_list_concat(Fs, F), format(atom(A), F, L),
		      atom_length(A, N), N > 250)).
:- check(columns,    (fmt('~w~t~6|~w', [ab, x], 'ab    x'),
		      fmt('~t~w~6|', [ab], '    ab'))).
:- check(sink_fails_when_format_fails, \+ format(atom(_), "x~@", [fail])).
:- check(wo_atom,    (with_output_to(atom(A), write(hello)), A == hello)).
:- check(wo_string,  (with_output_to(string(S), write(hello)), string(S), string_length(S, 5))).
:- check(wo_codes,   (with_output_to(codes(C), write(hi)), C == [0'h,0'i])).
:- check(wo_fails,   \+ with_output_to(atom(_), fail)).
:- check(wo_error,   catch(with_output_to(atom(_), throw(oops)), oops, true)).
:- check(wo_keeps_user_stream_open,
	 (File = '/tmp/yap_format_fixes_test.txt', open(File, write, St),
	  with_output_to(St, write(a)), write(St, b), close(St),
	  open(File, read, In), read_term(In, T, []), close(In), T == ab)).

:- failures(N), write(failures(N)), nl, halt(N).
