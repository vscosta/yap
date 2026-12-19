% Regression for expand_clauses nodes with NULL holes (crashed before).
% Run with: yap -l regression/index_holes.yap  (prints mismatches, then 'finished')
chk(Id,Q,Exp) :- Q=p(A,B,V), findall(V,p(A,B,V),L), (L==Exp -> true ; write(mismatch(Id,Q,expected(Exp),got(L))), nl).
done :- write(finished), nl.
:- dynamic p/3.
:- assertz(p([],1180591620717411303441,4)).
:- assertz(p(12.5,[l2|[]],5)).
:- assertz(p(28.5,5.5,6)).
:- assertz(p(1180591620717411303445,[V2|[]],7)).
:- assertz(p(12.5,[V3|[]],8)).
:- assertz(p([V4|[]],1180591620717411303436,9)).
:- assertz(p(31.5,1180591620717411303444,10)).
:- assertz(p([l2|[]],1180591620717411303451,11)).
:- assertz(p([],1180591620717411303429,12)).
:- assertz(p([],1180591620717411303457,13)).
:- assertz(p(1180591620717411303427,[l0|[]],28)).
:- assertz(p(25.5,1180591620717411303436,29)).
:- assertz(p(39.5,1180591620717411303432,30)).
:- assertz(p([],4.5,31)).
:- assertz(p(26.5,[],32)).
:- assertz(p([],25.5,33)).
:- assertz(p(15.5,1180591620717411303436,34)).
:- assertz(p(25.5,[l2|[]],35)).
:- assertz(p(39.5,8.5,36)).
:- assertz(p([l3|[]],[l3|[]],37)).
:- assertz(p([V6|[]],1180591620717411303444,38)).
:- assertz(p([V7|[]],[l0|[]],39)).
:- assertz(p(1180591620717411303434,24.5,40)).
:- assertz(p([l0|[]],[],41)).
:- chk(del1-12, p(31.5,1180591620717411303459,V), []).
:- asserta(p(31.5,24.5,73)).
:- chk(add1-7, p(28.5,25.5,V), []).

:- done.
:- halt.
