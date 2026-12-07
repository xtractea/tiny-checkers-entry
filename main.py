# Tiny checkers engine (MIT): negamax alpha-beta, transposition table,
# killer/history ordering, capture quiescence, iterative deepening under
# a fixed node budget per move (trials replay move for move; no clock,
# no randomness). Board: 32 dark squares. Pieces 1/-1 man, 2/-2 king.
import json,os,sys,urllib.request as u
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit(1)
F="abcdefgh"
A=[]
for i in range(32):
 r=i//4;f=(i%4)*2+r%2;x=[]
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  a=-1;l=-1
  if 0<=r+dr<8 and 0<=f+df<8:a=(r+dr)*4+(f+df-((r+dr)&1))//2
  if 0<=r+2*dr<8 and 0<=f+2*df<8:l=(r+2*dr)*4+(f+2*df-((r+2*dr)&1))//2
  x.append((a,l))
 A.append(x)
T={};N=[0];BUD=12000;K=[[0,0]for _ in range(64)];H=[0]*1024;V=lambda x:100 if abs(x)==1 else 160
class X(Exception):pass
def jp(b,s,i,p,pa,ca,c,d):
 f=False
 for t in d:
  a,l=A[i][t]
  if a>=0 and l>=0 and b[a]*s<0 and not b[l]:
   v=b[a];b[a]=0;b[i]=0;b[l]=p;f=True
   if abs(p)==1 and l//4==(7 if s>0 else 0):c.append((pa+[l],ca+[(a,v)]))
   else:jp(b,s,l,p,pa+[l],ca+[(a,v)],c,d)
   b[a]=v;b[i]=p;b[l]=0
 if not f and len(pa)>1:c.append((pa,ca))
def mv(b,s):
 c=[];q=[]
 for i,p in enumerate(b):
  if p*s<=0:continue
  d=range(4) if abs(p)==2 else (0,1) if s>0 else (2,3)
  jp(b,s,i,p,[i],[],c,d)
  if not c:
   for t in d:
    a=A[i][t][0]
    if a>=0 and not b[a]:q.append(([i,a],[]))
 return c or q
def ap(b,m,s):
 pa,ca=m;p=b[pa[0]];b[pa[0]]=0
 for a,v in ca:b[a]=0
 b[pa[-1]]=2*s if abs(p)==1 and pa[-1]//4==(7 if s>0 else 0) else p
 return p
def un(b,m,s,p):
 pa,ca=m;b[pa[-1]]=0;b[pa[0]]=p
 for a,v in ca:b[a]=v
def ev(b,s):
 t=0;n=0
 for i,p in enumerate(b):
  if p:
   n+=1;r=i//4;f=(i%4)*2+r%2;v=100 if abs(p)==1 else 160
   if abs(p)==1:v+=(r if p>0 else 7-r)*6+(4 if 2<=f<=5 else 0)+(6 if r==(0 if p>0 else 7) else 0)
   elif 2<=f<=5 and 2<=r<=5:v+=3
   t+=v if p>0 else -v
 if n<=8 and t:t+=(4 if t>0 else -4)*(8-n)
 return t*s+4
def qs(b,s,a,be,pl):
 N[0]+=1
 if N[0]>BUD:raise X
 if pl>16:return ev(b,s)
 ms=mv(b,s)
 if not ms:return -10000+pl
 st=ev(b,s)
 if st>=be:return be
 if st>a:a=st
 if not ms[0][1]:return a
 ms.sort(key=lambda m:-sum(V(v) for _,v in m[1]))
 for m in ms:
  p=ap(b,m,s);v=-qs(b,-s,-be,-a,pl+1);un(b,m,s,p)
  if v>=be:return be
  if v>a:a=v
 return a
def sr(b,s,d,a,be,pl):
 N[0]+=1
 if N[0]>BUD:raise X
 if d<=0:return qs(b,s,a,be,pl)
 ms=mv(b,s)
 if not ms:return -10000+pl
 if len(T)>60000:T.clear()
 k=(tuple(b),s,d);e=T.get(k);bm=None
 if e and e[0]>=d:
  sc,fl,bm=e[1],e[2],e[3]
  if fl==0:return sc
  if fl==1 and sc>=be:return sc
  if fl==2 and sc<=a:return sc
 def ok(m):
  c=m[0][0]*32+m[0][1];v=sum(V(x) for _,x in m[1])
  if abs(b[m[0][0]])==1 and m[0][-1]//4==(7 if s>0 else 0):v+=50
  if bm and m[0]==bm:v+=10000
  if c in K[pl]:v+=500
  return -(v+min(H[c],2000))
 ms.sort(key=ok)
 o=a;bb=ms[0]
 for m in ms:
  p=ap(b,m,s);v=-sr(b,-s,d-1,-be,-a,pl+1);un(b,m,s,p)
  if v>=be:
   if not m[1]:
    c=m[0][0]*32+m[0][1];K[pl][1]=K[pl][0];K[pl][0]=c;H[c]+=d*d
   T[k]=(d,v,1,m[0]);return be
  if v>a:a=v;bb=m
 T[k]=(d,a,0 if a>o else 2,bb[0])
 return a
def best(b,s):
 ms=mv(b,s)
 if len(ms)==1:return ms[0]
 N[0]=0;bm=ms[0]
 for d in range(1,13):
  try:
   a=-10**9;bb=None
   ms.sort(key=lambda m:m[0]!=bm[0])
   for m in ms:
    p=ap(b,m,s);v=-sr(b,-s,d-1,-10**9,-a,1);un(b,m,s,p)
    if v>a:a=v;bb=m
   bm=bb
  except X:break
 return bm
def post(p,y):
 q=u.Request(E+p,data=json.dumps(y).encode(),headers={"content-type":"application/json"})
 try:
  with u.urlopen(q) as r:return json.load(r)
 except Exception as e:sys.exit(e)
def parse(pos):
 f=pos.split();b=[0]*32
 for i,c in enumerate(f[0]):b[i]={"b":1,"B":2,"w":-1,"W":-2}.get(c,0)
 return b,1 if f[1]=="b" else -1
def nm(i):return F[(i%4)*2+(i//4)%2]+str(i//4+1)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  b,s=parse(g["position"])
  m=best(b,s)
  g=post("/move",{"game":g["game"],"move":"".join(nm(i) for i in m[0])})
 print(g['game'],g['outcome'],g['reason'],file=sys.stderr)
print('done',g.get('wins'),g.get('draws'),g.get('losses'),file=sys.stderr)
