import random, sys, math
random.seed(int(sys.argv[1]))
vals=[0,1,-1,2,-2,3,-3,7,-7,10,63,64,-64,255,2**31-1,2**31,-2**31,2**32,2**53,2**53+1,-(2**53)-1,2**62-1,2**62,-2**62,2**63-1,2**63,-2**63,-2**63-1,2**64,-2**64,10**20,-10**20,2**100+7,-(2**100)-7,3**50]
def cdiv(a,b): # truncating
    q=abs(a)//abs(b); return q if (a<0)==(b<0) else -q
def fdiv(a,b): return a//b
ops={
 '+':lambda a,b:a+b,'-':lambda a,b:a-b,'*':lambda a,b:a*b,
 '//':lambda a,b:cdiv(a,b) if b else None,
 'div':lambda a,b:a//b if b else None,
 'mod':lambda a,b:a%b if b else None,
 'rem':lambda a,b:a-b*cdiv(a,b) if b else None,
 'min':min,'max':max,'gcd':lambda a,b:math.gcd(a,b),
 '/\\':lambda a,b:a&b,'\\/':lambda a,b:a|b,'xor':lambda a,b:a^b,
}
un={'-':lambda a:-a,'abs':abs,'sign':lambda a:(a>0)-(a<0),'\\':lambda a:~a,
    'msb':lambda a:a.bit_length()-1 if a>0 else None}
print(":- style_check(all).")
n=0
for i in range(300):
    a=random.choice(vals); b=random.choice(vals)
    for o,f in ops.items():
        r=f(a,b)
        if r is None: continue
        n+=1
        print(f"t({n},'{a} {o.replace(chr(92),chr(92)*2)} {b}',{o}(({a}),({b})),{r})." if o in ('min','max','gcd') else f"t({n},'{a} {o.replace(chr(92),chr(92)*2)} {b}',({a}) {o} ({b}),{r}).")
    for o,f in un.items():
        r=f(a)
        if r is None: continue
        n+=1
        print(f"t({n},'{o.replace(chr(92),chr(92)*2)} {a}',{o}({a}),{r}).")
    sh=random.randint(0,70)
    n+=1; print(f"t({n},'{a}<<{sh}',({a})<<{sh},{a<<sh}).")
    n+=1; print(f"t({n},'{a}>>{sh}',({a})>>{sh},{a>>sh}).")
    # comparisons
    n+=1; print(f"c({n},'{a}<{b}',({a})<({b}),{str(a<b).lower()}).")
    n+=1; print(f"c({n},'{a}=:={b}',({a})=:=({b}),{str(a==b).lower()}).")
    n+=1; print(f"c({n},'{a}>={b}',({a})>=({b}),{str(a>=b).lower()}).")
    e=random.randint(0,40)
    if abs(a)<10**6:
        n+=1; print(f"t({n},'{a}^{e}',({a})^{e},{a**e}).")
        pass
print("""
run :- forall(t(N,D,E,R), ( format(user_error,"T ~w~n",[D]), catch(V is E,Err,(format("EXC ~w: ~q~n",[D,Err]),fail)) -> ( V =:= R, integer(V) -> true ; format("BAD ~w => ~q expected ~q~n",[D,V,R]) ) ; format("NOFAIL ~w~n",[D]) )),
  forall(c(N,D,G,R), (( catch(G,_,fail) -> X=true ; X=false ), (X==R -> true ; format("BADCMP ~w got ~w~n",[D,X])))).
:- run, write(finished), nl, halt.
""")
