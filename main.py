# alpha-beta checkers; fixed node budget, never a clock.
import json,os,urllib.request
U=os.environ["MAKEFUN_ENV_URL"]
def post(p,b):
 q=urllib.request.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 return json.load(urllib.request.urlopen(q))
ST=[];JP=[];JM=[]
for i in range(32):
 r,f=i//4,(i%4)*2+i//4%2;s=[];j=[];m={}
 for d in range(4):
  df,dr=2*(d&1)-1,2*(d//2)-1;f1,r1=f+df,r+dr;t=-1;l=-1
  if 0<=f1<8 and 0<=r1<8:
   t=r1*4+f1//2;f2,r2=f+2*df,r+2*dr
   if 0<=f2<8 and 0<=r2<8:l=r2*4+f2//2;m[l]=t
  s.append(t);j.append(l)
 ST.append(s);JP.append(j);JM.append(m)
NM=[chr(97+(i%4)*2+i//4%2)+str(i//4+1) for i in range(32)]
def ic(m):return abs(m[1]//4-m[0]//4)==2
TAB=[]
for p in (-2,-1,0,1,2):
 row=[]
 for i in range(32):
  r,f=i//4,(i%4)*2+i//4%2
  if abs(p)==1:
   rr=r if p>0 else 7-r
   v=100+7*rr+(12 if rr==6 else 0)+(6 if rr==0 else 0)+(4 if 2<=f<=5 else -3 if f==0 or f==7 else 0)
  elif p:v=272+2*(14-abs(2*f-7)-abs(2*r-7))
  else:v=0
  row.append(v if p>0 else -v)
 TAB.append(row)
EV=[0]
def caps(b,s,p,ds,path,out,j):
 e=0;c=0
 for d in ds:
  m=ST[s][d];l=JP[s][d]
  if m<0 or l<0:continue
  q=b[m]
  if q==0 or q*p>0 or b[l]:continue
  b[m]=0;b[s]=0;b[l]=p;path.append(l);e=1
  if abs(p)==1 and l//4==(7 if p>0 else 0):out.append(tuple(path));c+=1
  else:c+=caps(b,l,p,ds,path,out,j+1)
  path.pop();b[m]=q;b[s]=p;b[l]=0
 if not e and j>0:out.append(tuple(path));c+=1
 return c
def gen(b,side):
 cp=[];qt=[]
 for s in range(32):
  p=b[s]
  if p==0 or p*side<0:continue
  ds=(0,1,2,3) if abs(p)==2 else (2,3) if side>0 else (0,1)
  if caps(b,s,p,ds,[s],cp,0)==0:
   for d in ds:
    m=ST[s][d]
    if m>=0 and b[m]==0:qt.append((s,m))
 return cp or qt
def make(b,mv):
 p0=b[mv[0]];p=p0;tk=[]
 EV[0]-=TAB[p0+2][mv[0]]
 for k in range(len(mv)-1):
  m=JM[mv[k]].get(mv[k+1],-1)
  if m>=0:tk.append((m,b[m]));EV[0]-=TAB[b[m]+2][m];b[m]=0
 b[mv[0]]=0;e=mv[-1]
 if abs(p)==1 and e//4==(7 if p>0 else 0):p+=p
 b[e]=p;EV[0]+=TAB[p+2][e]
 return tk,p0
def unmake(b,mv,tk,p0):
 e=mv[-1];EV[0]-=TAB[b[e]+2][e];b[e]=0;b[mv[0]]=p0;EV[0]+=TAB[p0+2][mv[0]]
 for m,v in tk:b[m]=v;EV[0]+=TAB[v+2][m]
def vs(b,mv):
 s=0
 for k in range(len(mv)-1):
  m=JM[mv[k]].get(mv[k+1],-1)
  if m>=0:s+=abs(b[m])
 return s
TT={};ND=[0];BUD=16000
def sr(b,side,dep,a,be,hc,ply):
 ND[0]+=1
 if ND[0]>BUD:raise TimeoutError
 if hc>=40:return 0
 ms=gen(b,side)
 if not ms:return -100000+ply
 cap=ic(ms[0])
 if dep<=0 and not cap:return side*EV[0]
 tm=None
 if dep>0:
  key=(tuple(b),side);tt=TT.get(key)
  if tt:
   if tt[0]>=dep:
    v,fl,tm=tt[1],tt[2],tt[3]
    if fl==0:return v
    if fl==1:a=max(a,v)
    else:be=min(be,v)
    if a>=be:return v
   else:tm=tt[3]
 if cap:ms=sorted(ms,key=lambda m:-vs(b,m))
 elif tm:ms=sorted(ms,key=lambda m:m!=tm)
 a0,be0=a,be;best=-10**9;bm=None
 for mv in ms:
  tk,p0=make(b,mv)
  v=-sr(b,-side,dep-1 if dep>0 else 0,-be,-a,0 if tk else hc+1,ply+1)
  unmake(b,mv,tk,p0)
  if v>best:best,bm=v,mv
  if v>a:a=v
  if a>=be:break
 if dep>0:TT[key]=(dep,best,2 if best<=a0 else 1 if best>=be0 else 0,bm)
 return best
def choose(g):
 ps=g["position"].split();side=1 if ps[1]=="b" else -1;hc=int(ps[2])
 b=[{"b":1,"B":2,"w":-1,"W":-2,".":0}[c] for c in ps[0]]
 EV[0]=sum(TAB[x+2][i] for i,x in enumerate(b))
 ms=gen(b,side);legal=set(g["legal_moves"])
 def nm(mv):return "".join(NM[x] for x in mv)
 cand=[mv for mv in ms if nm(mv) in legal] or ms
 if len(cand)==1:return nm(cand[0])
 TT.clear();ND[0]=0;best=cand[0];dep=1;sv=list(b);se=EV[0]
 while dep<60:
  try:
   cb=None;cv=-10**9;a=-10**9
   for mv in sorted(cand,key=lambda m:m!=best):
    tk,p0=make(b,mv)
    v=-sr(b,-side,dep-1,-10**9,-a,0 if tk else hc+1,1)
    unmake(b,mv,tk,p0)
    if v>cv:cv,cb=v,mv
    if v>a:a=v
   best=cb
  except TimeoutError:
   b[:]=sv;EV[0]=se;break
  dep+=1
 return nm(best)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=post("/move",{"game":g["game"],"move":choose(g)})
