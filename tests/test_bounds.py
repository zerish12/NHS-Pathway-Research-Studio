"""Independent exhaustive oracle for the proposed count-only model; not an R runtime test."""
from itertools import product
from fractions import Fraction
def oracle(S,L,A,C,B):
    states={(0,0,0)}
    for a,c,b in zip(A,C,B):
        nxt=set()
        for s,l,other in states:
            for i in range(min(S-s,c)+1):
                for j in range(min(L-l,c-i)+1):
                    k=c-i-j
                    if k<=other+a+b:nxt.add((s+i,l+j,other+a+b-k))
        states=nxt
    return states
def analytic(S,L,A,C,B):
    cs=ar=0; flo=sho=0
    for a,c,b in zip(A,C,B):
        cs+=c;ar+=a+b
        if cs>S+L+ar:return None
        flo=max(flo,cs-S-ar);sho=max(sho,cs-L-ar)
    fhi=min(L,cs);shi=min(S,cs)
    return flo,fhi,Fraction(flo,L)-Fraction(shi,S),Fraction(fhi,L)-Fraction(sho,S)
count=0
for S,L in product(range(1,4),repeat=2):
    for a1,a2,b1,b2,c1,c2 in product(range(3),range(3),range(2),range(2),range(5),range(5)):
        A=[a1,a2];B=[b1,b2];C=[c1,c2]; st=oracle(S,L,A,C,B);res=analytic(S,L,A,C,B)
        if not st: assert res is None
        else:
            ls=[l for s,l,o in st];ds=[Fraction(l,L)-Fraction(s,S) for s,l,o in st]
            assert res==(min(ls),max(ls),min(ds),max(ds)),(S,L,A,C,B,res,st)
        count+=1
print(f"PASS: {count} exhaustive two-period integer cases, including infeasible cases. Python oracle only.")
