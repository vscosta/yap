import random,sys
seed=int(sys.argv[1]); r=random.Random(seed)
dyn=(seed%2==0)
nvals=r.choice([3,6,12,40,150])      # distinct key values (hash thresholds)
nclauses=r.choice([2,5,9,20,70,300])
kinds=r.sample(['atom','int','big','float','st','lst','nil','var','long','neg','str'],r.randrange(1,12))
NP=3
class Var:
    n=0
    def __init__(s): Var.n+=1; s.id=Var.n
def key(kinds=kinds):
    k=r.choice(kinds); i=r.randrange(nvals)
    if k=='atom': return ('a','a%d'%i)
    if k=='int': return ('i',i-3)
    if k=='big': return ('i',2**70+i)
    if k=='float': return ('f',i+0.5)
    if k=='st': return ('s','f%d'%(i%4),(('a','x%d'%(i%3)),) if i%2 else (('a','x%d'%(i%3)),('i',i%5)))
    if k=='lst': return ('s','.',(('a','l%d'%(i%4)),('a','[]')))
    if k=='nil': return ('a','[]')
    if k=='long': return ('i',2**62+i)
    if k=='neg': return ('i',-(2**40)-i)
    if k=='str': return ('s','str',(('a','q%d'%(i%5)),))
    return Var()
def term_str(t,names):
    if isinstance(t,Var): return names.setdefault(t.id,'V%d'%t.id)
    if t[0]=='a': return t[1] if t[1]=='[]' else "'%s'"%t[1] if not t[1].isalnum() else t[1]
    if t[0]=='i': return '(%d)'%t[1] if t[1]<0 else str(t[1])
    if t[0]=='f': return repr(t[1])
    if t[2] and t[1]=='.': return '[%s|%s]'%(term_str(t[2][0],names),term_str(t[2][1],names))
    return '%s(%s)'%(t[1],','.join(term_str(a,names) for a in t[2]))
def vars_of(t,out):
    if isinstance(t,Var): out.append(t)
    elif t[0]=='s':
        for a in t[2]: vars_of(a,out)
# structures may carry an inner variable
def sub_var(t):
    if not isinstance(t,Var) and t[0]=='s' and r.random()<0.3:
        a=list(t[2]); a[0]=Var(); return ('s',t[1],tuple(a))
    return t
def mk_clause(i):
    return (sub_var(key()),sub_var(key()),sub_var(key()),i)
# python unification
def deref(t,b):
    while isinstance(t,Var) and t.id in b: t=b[t.id]
    return t
def unify(x,y,b):
    x=deref(x,b); y=deref(y,b)
    if isinstance(x,Var):
        if isinstance(y,Var) and y.id==x.id: return True
        b[x.id]=y; return True
    if isinstance(y,Var): b[y.id]=x; return True
    if x[0]!=y[0]: return False
    if x[0]=='s':
        return x[1]==y[1] and len(x[2])==len(y[2]) and all(unify(p,q,b) for p,q in zip(x[2],y[2]))
    return x==y
def rename(t,m):
    if isinstance(t,Var): return m.setdefault(t.id,Var())
    if t[0]=='s': return ('s',t[1],tuple(rename(a,m) for a in t[2]))
    return t
def clause_str(c):
    names={}
    return 'p(%s,%s,%s,%d)'%(term_str(c[0],names),term_str(c[1],names),term_str(c[2],names),c[3])
out=[":- style_check(-all).",
"chk(Id,Q,Exp) :- Q=p(A,B,C,V), findall(V,p(A,B,C,V),L), (L==Exp -> true ; write(mismatch(Id,Q,expected(Exp),got(L))), nl).",
"done :- write(finished), nl."]
if dyn: out.append(":- dynamic p/4."); out.append(":- dynamic refs/2.")
clauses=[mk_clause(i) for i in range(nclauses)]
nxt=nclauses
db=list(clauses)
refd=set()
if dyn:
    for c in clauses:
        if r.random()<0.15: refd.add(c[3]); out.append(':- assertz(%s,R), assertz(refs(%d,R)).'%(clause_str(c),c[3]))
        else: out.append(':- assertz(%s).'%clause_str(c))
else:
    for c in clauses: out.append(clause_str(c)+('.' if r.random()<0.8 else ' :- true.'))
def queries(tag,n=25):
    for q in range(n):
        qa=[]
        for pos in range(3):
            m=r.random()
            if m<0.25: qa.append(Var())
            elif m<0.8 and db: qa.append(rename(r.choice(db)[pos],{}) if not isinstance(db[0][pos],Var) else key())
            else: qa.append(key())
        # ensure query vars distinct from clause ones: fresh Vars already; but rename picked
        exp=[]
        for c in db:
            m={}
            h=[rename(c[0],m),rename(c[1],m),rename(c[2],m)]
            b={}
            if unify(qa[0],h[0],b) and unify(qa[1],h[1],b) and unify(qa[2],h[2],b): exp.append(c[3])
        names={}
        qs='p(%s,%s,%s,V)'%(term_str(qa[0],names),term_str(qa[1],names),term_str(qa[2],names))
        out.append(':- chk(%s-%d, %s, [%s]).'%(tag,q,qs,','.join(map(str,exp))))
queries('init')
if dyn:
    for rnd in range(3):
        for _ in range(r.randrange(1,max(2,len(db)//3+1))):
            if not db: break
            c=r.choice(db); db.remove(c)
            how=r.random()
            if c[3] in refd: out.append(':- refs(%d,R), erase(R), retract(refs(%d,_)).'%(c[3],c[3]))
            elif how<0.3: out.append(':- retract((p(_,_,_,%d):-_)).'%c[3])
            else: out.append(':- retract(p(_,_,_,%d)).'%c[3])
        queries('del%d'%rnd,15)
        for _ in range(r.randrange(1,6)):
            c=mk_clause(nxt); nxt+=1
            cs=clause_str(c)
            if r.random()<0.25: cs='(%s:-true)'%cs
            md=r.choice(['','','user:'])
            if r.random()<0.3:
                refd.add(c[3]); out.append(':- %sassertz(%s,R), assertz(refs(%d,R)).'%(md,cs,c[3])) if r.random()<0.5 else out.append(':- asserta(%s,R), assertz(refs(%d,R)).'%(cs,c[3]))
                if out[-1].startswith(':- asserta'): db.insert(0,c)
                else: db.append(c)
            elif r.random()<0.5: db.append(c); out.append(':- %sassertz(%s).'%(md,cs))
            else: db.insert(0,c); out.append(':- %sasserta(%s).'%(md,cs))
        queries('add%d'%rnd,15)
out.append(':- done.')
out.append(':- halt.')
print('\n'.join(out))
