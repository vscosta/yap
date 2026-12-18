% regression tests for os/ fixes
t(1, (char_code(é,X), X =:= 233)).
t(2, (char_code(C,0x20AC), atom_codes(C,[0x20AC]))).
t(3, (upcase_atom(é,U), atom_codes(U,[201]))).
t(4, catch(atom_codes(_,[0x110000]),error(representation_error(_),_),true)).
t(5, (open('os_fx_del.txt',write,S), close(S), delete_file('os_fx_del.txt'), \+ exists_file('os_fx_del.txt'))).
:- findall(N, (t(N,G), \+ catch(G,_,fail)), L), length(L,K), ( L=[] -> true ; format("failed: ~w~n",[L]) ), format("failures(~d)~n",[K]).
