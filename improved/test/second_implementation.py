# A second implementation, by the second checker: from the made-up survey files to the AI row and the first-stage F of the seven columns,
# with the default settings, set against out/fixture/fixture_table2.tsv. It tests the code; the numbers say nothing about firms.
# usage, from the folder that holds run_all.sh and after it has run: python3 test/second_implementation.py   (numpy, pandas, scipy)
import pandas as pd, numpy as np
from scipy.optimize import minimize
B="out/fixture/fixture_"
f=pd.read_csv(B+"firms.csv"); p=pd.read_csv(B+"panel.csv")
g=pd.read_csv("config/industry_groups.tsv",sep="\t"); m={int(k):r.group for r in g.itertuples() for k in str(r.divisions).split(",")}; m[18]=7
f["ind"]=f.nace2.map(m)
named=f[[f"ai_m{i}_a{a}" for i in range(1,5) for a in range(1,6)]].fillna(0).sum(axis=1); oth=f[[f"ai_m5_a{a}" for a in range(1,6)]].fillna(0).sum(axis=1)
f["AI"]=np.where(named>0,1.,np.where(oth>0,0.,np.where(f.ai_use==0,0.,np.nan)))
p["r"]=p.innovation_spending/1000/p.employees; p=p[p.year.between(2011,2017)]
f["PAST"]=f.id.map(p.groupby("id").r.mean()); avg=f.id.map(p.groupby("id").software_spending.mean())/1000; s17=f.id.map(p[p.year==2017].set_index("id").software_spending)/1000
start=(f.AI==1)&f.ai_first_year.between(2011,2017); f["AI_IND"]=start.groupby(f.nace2).transform("sum")
f["RES"]=f[["resist_notstarted","resist_stopped","resist_delayed"]].max(axis=1); f["TECH"]=f[["tech_improved","tech_new"]].max(axis=1)
L=lambda x: np.log(x.where(x>0))
f["y"]=L(f.sales_2018/1000); f["l"]=L(f.employees_2018); f["k"]=L(f.fixed_assets_start_2018/1000); f["mt"]=L(f.inputs_2018/1000); f["age"]=L(2018-f.year_founded)
for n,x in(("avg",avg),("p17",s17)):
    q=L(x); f["D"+n]=q.isna()*1.; f["s"+n]=q.fillna(0)
d=f.dropna(subset=["y","l","k","mt","age","AI","PAST","ind"]).reset_index(drop=True)
D=d.AI.values; y=d.y.values; n=len(d)
def col(iv,ctl,s,eb):
    C=d[["l","k","mt"]+(["age","rd_continuous","TECH","s"+s,"D"+s] if ctl else [])].values.astype(float)
    if ctl: C=np.c_[C,np.stack([(d.ind==j).values*1. for j in range(2,18)],1)]
    w=np.ones(n)
    if eb:
        c=(C-C[D==1].mean(0))/C[D==1].std(0); M=np.c_[c,c[:,:4]**2,c[:,:4]**3,c[:,[6]]**2,c[:,[6]]**3]; G=(M-M[D==1].mean(0))[D==0]
        def fo(l): v=G@l; a=v.max(); e=np.exp(v-a); return a+np.log(e.sum()), G.T@(e/e.sum())
        r=minimize(fo,np.zeros(G.shape[1]),jac=True,method="BFGS",options=dict(gtol=1e-9,maxiter=5000)); e=np.exp(G@r.x-(G@r.x).max()); w[D==0]=e/e.sum()*D.sum()
    X=np.c_[np.ones(n),D,C]; Z=np.c_[np.ones(n),C,d[["AI_IND","PAST","RES"]].values] if iv else X
    W=w[:,None]; Pi=np.linalg.lstsq(Z.T@(Z*W),Z.T@(X*W),rcond=None)[0]; Xh=Z@Pi
    A=np.linalg.inv(Xh.T@(X*W)); b=A@(Xh.T@(w*y)); e=y-X@b; V=A@((Xh*(w*e)[:,None]).T@(Xh*(w*e)[:,None]))@A.T*n/(n-X.shape[1])
    out=[b[1],V[1,1]**.5]
    if iv:
        fb=np.linalg.solve(Z.T@(Z*W),Z.T@(w*D)); u=D-Z@fb; q=np.linalg.inv(Z.T@(Z*W)); VF=q@((Z*(w*u)[:,None]).T@(Z*(w*u)[:,None]))@q*n/(n-Z.shape[1]); out.append(fb[-3:]@np.linalg.solve(VF[-3:,-3:],fb[-3:])/3)
    return out
R=pd.read_csv(B+"table2.tsv",sep="\t",dtype=str); num=lambda r,s,c: float(R[(R.row==r)&(R.stat==s)][c].iloc[0].strip("*")); worst=0
for i,a in enumerate([(0,0,"avg",0),(0,1,"avg",0),(0,1,"p17",0),(1,1,"avg",0),(1,1,"p17",0),(1,1,"avg",1),(1,1,"p17",1)],1):
    v=col(*a); w=[num("AI","b",f"c{i}"),num("AI","se",f"c{i}")]+([num("F_first","b",f"c{i}")] if a[0] else []); worst=max(worst,max(abs(x/z-1) for x,z in zip(v,w)))
print("firms:",n,"in both" if n==int(num("N","b","c1")) else "DIFFERS"); print("largest relative difference over seven columns: %.1e"%worst, "passed" if worst<1e-4 else "FAILED"); raise SystemExit(int(worst>=1e-4))
