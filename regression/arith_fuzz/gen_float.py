import random, sys, math
from fractions import Fraction
random.seed(int(sys.argv[1]))
ints=[0,1,-1,2,-2,3,5,-5,10,255,2**31,-2**31,2**53,2**53+1,-(2**53)-1,2**62,2**63-1,-2**63,2**63,-2**63-1,2**64,10**20,-10**20,2**100+7,3**50]
flts=[0.0,1.0,-1.0,0.5,-0.5,1.5,-1.5,2.5,-2.5,3.7,-3.7,1e10,-1e10,1e15,1.0e18,-1e18,9.3e18,-9.3e18,1e30,-1e30,123456789.987,1e-5,2.0**63,-2.0**63,2.0**62]
def fl(x):
    r=repr(float(x))
    return r if ('e' in r or '.' in r) and 'inf' not in r and 'nan' not in r else r
def num(x): return fl(x) if isinstance(x,float) else str(x)
def rnd(x): # round half away from zero, exact
    f=Fraction(x); n=math.floor(f+Fraction(1,2)) if f>=0 else -math.floor(-f+Fraction(1,2)); return n
print(":- style_check(all).")
n=0
for i in range(200):
    f=random.choice(flts)
    for name,fun in [('round',rnd),('truncate',lambda x:int(Fraction(x))),('floor',lambda x:math.floor(Fraction(x))),('ceiling',lambda x:math.ceil(Fraction(x)))]:
        n+=1; print(f"t({n},'{name}({num(f)})',{name}(({num(f)})),{fun(f)}).")
    a=random.choice(ints)
    n+=1; print(f"f({n},'float({a})',float(({a})),{fl(float(a))}).")
    for name,fun in [('truncate',lambda x:x),('floor',lambda x:x),('ceiling',lambda x:x),('round',lambda x:x)]:
        n+=1; print(f"t({n},'{name}({a})',{name}(({a})),{fun(a)}).")
    b=random.choice(flts+ints)
    # mixed compare, exact semantics (YAP/ISO compares as float when mixed; skip near-2^53 ints)
    if (not isinstance(a,float) and abs(a)<2**52) or True:
        pass
    # int ** int / ^
    e=random.randint(0,12)
    if abs(a)<10**30:
        n+=1; print(f"t({n},'{a}^{e}',({a})^{e},{a**e}).")
    # float + int
    x=random.choice(flts); y=random.choice(ints)
    n+=1; print(f"g({n},'{num(x)}+{y}',({num(x)})+({y}),{fl(x+y)}).")
    n+=1; print(f"g({n},'{num(x)}*{y}',({num(x)})*({y}),{fl(x*y)}).")
    n+=1; print(f"g({n},'{num(x)}-{y}',({num(x)})-({y}),{fl(x-y)}).")
    if y!=0:
        n+=1; print(f"g({n},'{num(x)}/{y}',({num(x)})/({y}),{fl(x/y)}).")
    n+=1; print(f"g({n},'max({num(x)},{y})',max(({num(x)}),({y})),{fl(max(x,y)) if float(max(x,y))!=float(y) or x>=y else fl(y)}).")
print("""
near(A,B) :- A =:= B, !.
near(A,B) :- X is abs(A-B), Y is max(abs(A),abs(B))*1.0e-12, X =< Y.
run :- forall(t(N,D,E,R), ( catch(V is E,Err,(format("EXC ~w: ~q~n",[D,Err]),fail)) -> ( V =:= R, integer(V) -> true ; format("BAD ~w => ~q expected ~q~n",[D,V,R]) ) ; format("NOFAIL ~w~n",[D]) )),
  forall(g(N,D,E,R), ( catch(V is E,Err,(format("EXC ~w: ~q~n",[D,Err]),fail)) -> ( float(V), near(V,R) -> true ; format("BADF ~w => ~q expected ~q~n",[D,V,R]) ) ; format("NOFAIL ~w~n",[D]) )),
  forall(f(N,D,E,R), ( catch(V is E,Err,(format("EXC ~w: ~q~n",[D,Err]),fail)) -> ( float(V), V =:= R -> true ; format("BADF ~w => ~q expected ~q~n",[D,V,R]) ) ; format("NOFAIL ~w~n",[D]) )).
:- run, write(finished), nl, halt.
""")
