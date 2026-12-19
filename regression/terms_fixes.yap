% regression tests for C/terms.c and C/utilpreds.c fixes
t(1, (length([X,Y,Z],_), T=f(Z,Y,X), term_variables(T,L), L==[Z,Y,X])).
t(2, (term_variables(f(X,g(X),Y),L), L==[X,Y])).
t(3, (term_variables(f(X,Y),L,T), L==[X,Y|T], var(T))).
t(4, (term_variables(f(X,Y),L,[Y,a]), L==[X,Y,Y,a])).
t(5, (term_variables(X,L,[a]), L==[X,a])).
t(6, (term_variables(a,L,[b]), L==[b])).
t(7, (T=f(T), cyclic_term(T))).
t(8, \+ cyclic_term(f(a))).
t(9, (X=f(X), Y=f(Y), X=@=Y)).
t(10, (X=f(X,a), Y=f(Y,b), \+ X=@=Y)).
t(11, (X=[a|X], Y=[a,a|Y], X=@=Y)).
t(12, (bagof(X,member(X-Y,[1-a,2-b,3-a]),L), Y==a, L==[1,3])).
t(13, (setof(X-Y,member(X-Y,[2-b,1-a]),L), L==[1-a,2-b])).
t(14, (terms:variable_in_term(f(_,g(Y)),Y))).
t(15, (term_variables(f(X,Y,X),L), terms:variables_in_both_terms(f(X,Y),g(Y),I), L==[X,Y], I==[Y])).
t(16, (put_attr(X,m,1), copy_term(X,Y), Y\==X, get_attr(Y,m,1))).
t(17, (put_attr(X,m,f(Y)), copy_term(X-Y,A-B), get_attr(A,m,f(C)), C==B)).
t(18, (put_attr(X,m,1), copy_term(f(X,X),f(A,B)), A==B, get_attr(A,m,1))).
:- findall(N, (t(N,G), \+ catch(G,_,fail)), L), length(L,K), ( L=[] -> true ; format("failed: ~w~n",[L]) ), format("failures(~d)~n",[K]).
