"""Independent Python/SciPy reference, not an execution of R."""
from pathlib import Path
import itertools, calendar
import pandas as pd
import numpy as np
from scipy.optimize import linprog
from scipy.sparse import coo_matrix
ROOT=Path(__file__).resolve().parents[1]
def cb(S,L,A,C,B):
    cc=np.cumsum(C); ca=np.cumsum(np.array(A)+B)
    if np.any(cc>S+L+ca): return None
    l=max(0,max(cc-S-ca));s=max(0,max(cc-L-ca))
    return np.array([l/L,min(L,cc[-1])/L,l/L-min(S,cc[-1])/S,min(L,cc[-1])/L-s/S])
def solve(opening, completion, A, B, months, k, age=True):
    dates=pd.to_datetime([m+'-01' for m in months])+pd.offsets.MonthEnd(0)
    S=sum(opening[:k]);L=sum(opening[k:]);n=len(A)
    src=[('opening',b,0,v) for b,v in enumerate(opening) if v>0]+[(g,None,t+1,v) for g,seq in [('new',A),('extra',B)] for t,v in enumerate(seq) if v>0]
    dem=[(t+1,b,v) for t,row in enumerate(completion) for b,v in enumerate(row) if v>0]
    if not dem:return np.zeros(4)
    pairs=[]
    for j,(t,b,v) in enumerate(dem):
        for i,(g,a,p,cap) in enumerate(src):
            if p>t:continue
            if age and b!=105:
                dl=7*b;du=np.inf if b==104 else 7*(b+1)
                if g=='opening':
                    sl=7*a+(dates[t-1]-dates[0]).days
                    su=(np.inf if a==104 else 7*(a+1))+(dates[t]-dates[0]).days
                    if sl>du or su<dl:continue
                if g=='new' and (dates[t]-dates[p-1]).days<dl:continue
            pairs.append((i,j))
    if not pairs:return None
    ix,jx=np.array(pairs).T; ne=len(ix)
    if len(set(jx))!=len(dem):return None
    U=coo_matrix((np.ones(ne),(ix,np.arange(ne))),shape=(len(src),ne)).tocsr()
    E=coo_matrix((np.ones(ne),(jx,np.arange(ne))),shape=(len(dem),ne)).tocsr()
    l=np.array([src[i][0]=='opening' and src[i][1]>=k for i in ix],float)
    s=np.array([src[i][0]=='opening' and src[i][1]<k for i in ix],float)
    out=[]
    for c in [l/L,l/L-s/S]:
        for sign in [1,-1]:
            fit=linprog(sign*c,A_ub=U,b_ub=[x[3] for x in src],A_eq=E,b_eq=[x[2] for x in dem],bounds=(0,None),method='highs')
            if not fit.success:return None
            assert np.max(np.abs(fit.x-np.round(fit.x)))<1e-5
            out.append(sign*fit.fun)
    return np.array(out)
# A constructed case: old completion cannot come from a genuinely new start.
op=np.zeros(105,dtype=int);op[1]=4;op[20]=6
cm=np.zeros((1,106),dtype=int);cm[0,21]=3;cm[0,2]=2
m=['2026-08','2026-09']
lo=cb(4,6,[10],[5],[0]);ag=solve(op,cm,[10],[0],m,18)
assert np.allclose(ag,[.5,.5,0,.5]),ag
assert np.allclose(solve(op,cm,[10],[0],m,18,False),lo)
assert solve(op,cm,[0],[0],m,18) is not None
cm[0,90]=1
assert solve(op,cm,[10],[0],m,18) is None
# Real provider examples with selected varying caps, compare relaxation nesting.
df=pd.read_csv(ROOT/'data/provider_bands.csv')
bands=[f'band_{i}' for i in range(105)]
cases=[];n=0
for provider in ['R1H','R1F','R0A','RTH','A0C5S','RRK','RHM','RWA','RWE']:
    x=df[df.provider==provider]
    months=['2026-08','2026-09','2026-10']
    opening=x[(x.month==months[0])&(x.part=='incomplete')]
    if len(opening)!=1 or opening.unknown.iloc[0]!=0:continue
    op=opening[bands].iloc[0].to_numpy(dtype=int)
    S=sum(op[:18]);L=sum(op[18:])
    if min(S,L)==0:continue
    A=[];cm=[]
    for month in months[1:]:
        y=x[x.month==month];a=y[y.part=='new'];c=y[y.part.isin(['admitted','nonadmitted'])]
        if len(a)!=1 or len(c)!=2:break
        A.append(int(a.total.iloc[0]));cm.append(np.r_[c[bands].sum().to_numpy(dtype=int),int(c.unknown.sum())])
    if len(A)!=2:continue
    cm=np.array(cm);A=np.array(A);C=cm.sum(axis=1);prev=None
    for cap in [0,5,10,30,100]:
        B=np.repeat(int(sum(op)*cap/100),2)
        count=cb(S,L,A,C,B);ref=solve(op,cm,A,B,months,18,False)
        assert (count is None)==(ref is None)
        if count is not None:assert np.allclose(count,ref,atol=1e-7),(provider,count,ref)
        age=solve(op,cm,A,B,months,18)
        if age is not None:
            assert count is not None
            assert np.all(age[[0,2]]>=count[[0,2]]-1e-7) and np.all(age[[1,3]]<=count[[1,3]]+1e-7)
            if prev is not None:assert np.all(age[[0,2]]<=prev[[0,2]]+1e-7) and np.all(age[[1,3]]>=prev[[1,3]]-1e-7)
            prev=age
        elif prev is not None:raise AssertionError('larger cap became infeasible')
        cases.append(dict(provider=provider,cap=cap,age_feasible=age is not None,count_lo=None if count is None else count[0],count_hi=None if count is None else count[1],age_lo=None if age is None else age[0],age_hi=None if age is None else age[1],age_diff_lo=None if age is None else age[2],age_diff_hi=None if age is None else age[3]))
        n+=1
pd.DataFrame(cases).to_csv(ROOT/'tests'/'network_results.csv',index=False)
print(f'PASS: constructed age constraints, infeasibility, integer optimum, count-LP equivalence and nesting on {n} real provider/cap scenarios.')
# Exhaustively test full-horizon additional query by enumerating integer allocations.
def enum(s,l,a,c):
    feasible=set()
    for os1 in range(s+1):
      for ol1 in range(l+1):
        n1=c[0]-os1-ol1
        if not 0<=n1<=a[0]:continue
        for os2 in range(s-os1+1):
          for ol2 in range(l-ol1+1):
            n2=c[1]-os2-ol2
            if 0<=n2<=a[0]+a[1]-n1:feasible.add((os1+os2,ol1+ol2))
    return feasible
n=0
for s,l,a1,a2,c1,c2 in itertools.product(range(1,4),range(1,4),range(3),range(3),range(5),range(5)):
    es=enum(s,l,[a1,a2],[c1,c2])
    if not es:continue
    os={x+y for x,y in es}
    expected=set(range(max(0,c1-a1,c1+c2-a1-a2),min(s+l,c1+c2)+1))
    assert os==expected
    for o in os:
        ls=[y for x,y in es if x+y==o]
        assert min(ls)==max(0,o-s) and max(ls)==min(l,o)
    n+=1
print(f'PASS: full-horizon hypothetical query extrema on {n} feasible enumerated scenarios.')
