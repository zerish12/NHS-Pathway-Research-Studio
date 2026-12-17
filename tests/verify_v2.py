"""Independent SciPy reference for V2 terminal-stock extension and LP query."""
import numpy as np,pandas as pd
from scipy.optimize import linprog
from scipy.sparse import coo_matrix,vstack
from pathlib import Path
ROOT=Path(__file__).resolve().parents[1]
def solve(op,cm,A,B,months,k,closing=None,O=None):
    days=pd.to_datetime([x+'-01' for x in months])+pd.offsets.MonthEnd(0)
    src=[('opening',i,0,v) for i,v in enumerate(op) if v>0]+[(g,None,t+1,v) for g,a in [('new',A),('extra',B)] for t,v in enumerate(a) if v>0]
    dem=[(t+1,b,v,False) for t,row in enumerate(cm) for b,v in enumerate(row) if v>0]
    if closing is not None:dem += [(len(A),b,v,True) for b,v in enumerate(closing) if v>0]
    pairs=[]
    for j,(t,b,v,stock) in enumerate(dem):
        for i,(g,a,p,cap) in enumerate(src):
            if p>t:continue
            if b!=105:
                dl=7*b;du=np.inf if b==104 else 7*(b+1)
                if g=='opening':
                    delay=(days[t if stock else t-1]-days[0]).days
                    sl=7*a+delay;su=(np.inf if a==104 else 7*(a+1))+(days[t]-days[0]).days
                    if sl>du or su<dl:continue
                if g=='new' and (days[t]-days[p-1]).days<dl:continue
            pairs.append((i,j))
    if not pairs or len(set(j for i,j in pairs))!=len(dem):return None
    ix,jx=np.array(pairs).T;ne=len(ix)
    U=coo_matrix((np.ones(ne),(ix,np.arange(ne))),shape=(len(src),ne)).tocsr()
    E=coo_matrix((np.ones(ne),(jx,np.arange(ne))),shape=(len(dem),ne)).tocsr()
    L=sum(op[k:]);S=sum(op[:k])
    l=np.array([src[i][0]=='opening' and src[i][1]>=k and not dem[j][3] for i,j in pairs],float)
    s=np.array([src[i][0]=='opening' and src[i][1]<k and not dem[j][3] for i,j in pairs],float)
    rhs=[d[2] for d in dem]
    if O is not None:E=vstack([E,l+s]);rhs.append(O)
    result=[]
    for c in [l/L,l/L-s/S,l+s]:
        for sign in [1,-1]:
            fit=linprog(sign*c,A_ub=U,b_ub=[x[3] for x in src],A_eq=E,b_eq=rhs,bounds=(0,None),method='highs')
            if not fit.success:return None
            if O is None:assert np.max(np.abs(fit.x-np.round(fit.x)))<1e-5
            result.append(sign*fit.fun)
    return np.array(result)
op=np.zeros(105,dtype=int);op[1]=4;op[3]=6
cm=np.zeros((1,106),dtype=int);cm[0,3]=4
cl=np.zeros(106,dtype=int);cl[7]=6
m=['2026-08','2026-09']
a=solve(op,cm,[0],[0],m,2);b=solve(op,cm,[0],[0],m,2,cl)
assert np.allclose(a[:2],[0,4/6]);assert np.allclose(b[:2],[0,0]);assert np.allclose(b[4:],[4,4])
assert np.allclose(solve(op,cm,[0],[0],m,2,cl,4),b)
print('PASS constructed terminal-stock tightening and conditional query')
raw=pd.read_csv(ROOT/'data/provider_bands.csv');bands=[f'band_{i}' for i in range(105)]
rows=[]
for pr in ['R1H','R1F','R0A','RTH','RRK']:
    x=raw[raw.provider==pr];m=['2026-08','2026-09','2026-10']
    q=x[(x.month==m[0])&(x.part=='incomplete')]
    if len(q)!=1 or q.unknown.iloc[0]!=0:continue
    op=q[bands].iloc[0].to_numpy(dtype=int)
    if min(sum(op[:18]),sum(op[18:]))==0:continue
    q=x[(x.month==m[-1])&(x.part=='incomplete')]
    if len(q)!=1:continue
    cl=np.r_[q[bands].iloc[0].to_numpy(dtype=int),q.unknown.iloc[0]]
    A=[];cm=[]
    for month in m[1:]:
        z=x[x.month==month];a=z[z.part=='new'];c=z[z.part.isin(['admitted','nonadmitted'])]
        if len(a)!=1 or len(c)!=2:break
        A.append(int(a.total.iloc[0]));cm.append(np.r_[c[bands].sum().to_numpy(dtype=int),int(c.unknown.sum())])
    if len(A)!=2:continue
    for cap in [5,10,30]:
      B=np.repeat(int(sum(op)*cap/100),2)
      a=solve(op,cm,A,B,m,18);b=solve(op,cm,A,B,m,18,cl)
      for model,v,closing in [('age',a,None),('stock',b,cl)]:
        if v is None:
            rows.append(dict(provider=pr,cap=cap,model=model,feasible=False))
            continue
        if model=='stock':
            assert a is not None and np.all(v[[0,2,4]]>=a[[0,2,4]]-1e-6) and np.all(v[[1,3,5]]<=a[[1,3,5]]+1e-6)
        O=int(round((v[4]+v[5])/2));w=solve(op,cm,A,B,m,18,closing,O)
        assert w is not None and np.all(w[[0,2]]>=v[[0,2]]-1e-6) and np.all(w[[1,3]]<=v[[1,3]]+1e-6)
        rows.append(dict(provider=pr,cap=cap,model=model,feasible=True,lo=v[0],hi=v[1],dlo=v[2],dhi=v[3],Olo=v[4],Ohi=v[5],query=O,qlo=w[0],qhi=w[1],qdlo=w[2],qdhi=w[3]))
pd.DataFrame(rows).to_csv(ROOT/'tests'/'v2_reference.csv',index=False)
print(f'PASS {len(rows)} real provider/model/cap tests; feasible={sum(x["feasible"] for x in rows)}; query and stock nesting checked')
