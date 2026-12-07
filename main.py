import json,os,sys,urllib.request as q
U=os.environ["MAKEFUN_ENV_URL"]
B=16000
K=160
M=10**5
R=[(i//4,(i%4)*2+(i//4)%2) for i in range(32)]
N=["abcdefgh"[f]+str(r+1) for r,f in R]
G=[[] for _ in range(32)]
J=[[] for _ in range(32)]
S=[[[] for _ in range(5)] for _ in range(32)]
for i in range(32):
 r,f=R[i]
 for a,c in((1,-1),(1,1),(-1,-1),(-1,1)):
  x,y=r+a,f+c
  if 0<=x<8 and 0<=y<8:
   n=x*4+y//2;G[i].append((n,a));S[i][2].append(n);S[i][4].append(n)
   (S[i][1] if a==1 else S[i][3]).append(n)
  x,y=r+2*a,f+2*c
  if 0<=x<8 and 0<=y<8:J[i].append((x*4+y//2,(r+a)*4+(f+c)//2,a))
V=[(7-r)*4+f//2 for r,f in R]
A=[0,1,3,6,10,15,22,0]
P=[A[r]+(4 if 2<=r<=5 and 2<=f<=5 else 0)-(2 if f in(0,7) else 0)+(8 if r==0 and f in(2,6) else(4 if r==0 and f==4 else 0)) for r,f in R]
Q=[3*(min(f,7-f)+min(r,7-r))-6 for r,f in R]
T={}
D=[0]
O=[0]
L=[0]*256
def E(b):
 t=0
 for i,p in enumerate(b):
  if p==1:t+=100+P[i]
  elif p==2:t+=K+Q[i]
  elif p==3:t-=100+P[V[i]]
  elif p==4:t-=K+Q[V[i]]
 return t
def j(b,i,p,h,c,o,s):
 f=0
 for l,m,a in J[i]:
  if p&1 and a!=1-2*s:continue
  v=b[m]
  if v and(v-1)//2!=s and b[l]==0:
   f=1;b[i]=0;b[m]=0
   z=p&1 and l//4==7*(s==0)
   b[l]=p+1 if z else p
   if z:o.append((h+(l,),c+(m,)))
   else:j(b,l,b[l],h+(l,),c+(m,),o,s)
   b[l]=0;b[m]=v;b[i]=p
 if not f and c:o.append((h,c))
def G(b,s):
 o=[]
 for i,p in enumerate(b):
  if p and(p-1)//2==s:j(b,i,p,(i,),(),o,s)
 if o:return o,1
 o=[]
 for i,p in enumerate(b):
  if p and(p-1)//2==s:
   for t in S[i][p]:
    if b[t]==0:o.append(((i,t),()))
 return o,0
def Y(mv,b,s,t):
 h,c=mv
 p=b[h[0]]
 o=h[0]
 z=h[-1]
 return -((M if t and h==t[0] else 0)+len(c)*1000+(500 if p&1 and z//4==7*(s==0) else 0)+(P[z]-P[o] if p==1 else P[V[z]]-P[V[o]] if p==3 else 0))
def a(b,m):
 h,c=m
 p=b[h[0]]
 b[h[0]]=0
 for x in c:b[x]=0
 b[h[-1]]=p+1 if p&1 and h[-1]//4==7*(p<2) else p
 return p
def u(b,m,p,v):
 h,c=m;b[h[-1]]=0
 for x,y in zip(c,v):b[x]=y
 b[h[0]]=p
def F(b,s,d,al,be,pl,nc):
 D[0]+=1
 if D[0]>B:raise Z()
 if nc>=40:return 0
 k=(bytes(b),s)
 e=T.get(k) if nc<20 else None
 t=None
 if e and e[0]>=d:
  _,fl,v,bm=e
  t=bm
  if fl==0:return v
  if fl==1:al=max(al,v)
  else:be=min(be,v)
  if al>=be:return v
 if d<=0:return w(b,s,al,be,pl,nc)
 mv,cp=G(b,s)
 if not mv:return -M+pl
 mv.sort(key=lambda m:Y(m,b,s,t))
 if not cp:
  for k2 in(L[2*pl+1],L[2*pl]):
   if k2 and k2 in mv:mv.remove(k2);mv.insert(1 if t else 0,k2)
 bs=-M;bm=None;a0=al
 for m in mv:
  v=[b[x] for x in m[1]]
  p=a(b,m)
  x=-F(b,1-s,d-1,-be,-al,pl+1,0 if m[1] else nc+1)
  u(b,m,p,v)
  if x>bs:bs=x;bm=m
  if x>al:al=x
  if al>=be:
   if not m[1]:L[2*pl+1],L[2*pl]=L[2*pl],m
   break
 fl=2 if bs<=a0 else(1 if bs>=be else 0)
 if nc<20 and len(T)<400000:T[k]=(d,fl,bs,bm)
 return bs
def w(b,s,al,be,pl,nc):
 D[0]+=1
 if D[0]>B:raise Z()
 if nc>=40:return 0
 e=(E(b) if s==0 else -E(b))+4
 if e>=be:return be
 if e>al:al=e
 mv,cp=G(b,s)
 if cp:
  for m in sorted(mv,key=lambda m:Y(m,b,s,None)):
   v=[b[x] for x in m[1]]
   p=a(b,m)
   x=-w(b,1-s,-be,-al,pl+1,0)
   u(b,m,p,v)
   if x>=be:return be
   if x>al:al=x
  return al
 return al if mv else -M+pl
class Z(Exception):pass
def C(b,s,nc):
 global B
 B=(16000,8000,4000)[(O[0]>=1.5e7)+(O[0]>=1.65e7)]
 mv,cp=G(b,s)
 if len(mv)==1:return mv[0]
 mv.sort(key=lambda m:Y(m,b,s,None))
 bs=mv[0]
 D[0]=0
 d=1
 while 1:
  try:
   al=-M;be=M;cu=None;cb=-M
   for m in mv:
    v=[b[x] for x in m[1]]
    p=a(b,m)
    x=-F(b,1-s,d-1,-be,-al,1,0 if m[1] else nc+1)
    u(b,m,p,v)
    if x>cb:cb=x;cu=m
    if x>al:al=x
   if cu:
    bs=cu;mv.remove(cu);mv.insert(0,cu)
   d+=1
   if d>64:break
  except Z:break
 O[0]+=D[0]
 return bs
def H(p,bo):
 r=q.Request(U+p,data=json.dumps(bo).encode(),headers={"content-type":"application/json"})
 try:
  with q.urlopen(r) as x:return json.load(x)
 except:sys.exit(1)
while 1:
 y=H("/game",{})
 if y["status"]=="done":break
 while y["status"]=="your_move":
  z=y["position"].split()
  b=bytearray(map('.bBwW'.index,z[0]))
  s=z[1]!='b'
  y=H("/move",{"game":y["game"],"move":"".join(N[i] for i in C(b,s,int(z[2]))[0])})
