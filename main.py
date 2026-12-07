import json,os,urllib.request as R
def nm(p):return"".join(chr(97+(i%4)*2+(i//4)%2)+str(i//4+1)for i in p)
def S(r,f):
 return r*4+(f-r%2)//2 if-1<r<8 and-1<f<8 else-1
QB=[];QW=[];QK=[];JB=[];JW=[];JK=[];PM=[];PK=[]
for i in range(32):
 r=i//4;f=(i%4)*2+r%2;c=3-abs(2*f-7)//2
 B=[];W=[];K=[];a=[];b=[];d=[]
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  m=S(r+dr,f+df);e=S(r+2*dr,f+2*df)
  if m>=0:
   K.append(m);(B if dr>0 else W).append(m)
   if e>=0:d.append((m,e));(a if dr>0 else b).append((m,e))
 QB.append(B);QW.append(W);QK.append(K);JB.append(a);JW.append(b);JK.append(d)
 PM.append(r*3+c+4*(r==0));PK.append(c)
def gen(bm,bk,wm,wk,s):
 oc=bm|bk|wm|wk
 m0,m1,f0,f1=(bm,bk,wm,wk)if s==0 else(wm,wk,bm,bk)
 out=[]
 def rc(i,a0,a1,z0,z1,p,c,k,T):
  fo=z0|z1;oo=a0|a1|fo;f=0
  for m,d in T[i]:
   if fo>>m&1 and not oo>>d&1:
    f=1
    b0,b1=a0&~(1<<i),a1&~(1<<i)
    if k:b1|=1<<d
    else:b0|=1<<d
    w0,w1=z0&~(1<<m),z1&~(1<<m)
    if not k and d//4==7-s*7:out.append((p+(d,),c+(m,)))
    else:rc(d,b0,b1,w0,w1,p+(d,),c+(m,),k,T)
  if not f and len(p)>1:out.append((p,c))
 P=[];bb=m0|m1
 while bb:
  l=bb&-bb;bb^=l;P.append(l.bit_length()-1)
 for i in P:
  k=(m1>>i)&1
  rc(i,m0,m1,f0,f1,(i,),(),k,JK if k else JB if s==0 else JW)
 if out:return out
 q=[]
 for i in P:
  for d in(QK[i] if(m1>>i)&1 else QB[i] if s==0 else QW[i]):
   if not oc>>d&1:q.append(((i,d),()))
 return q
def ap(bm,bk,wm,wk,s,m):
 p,c=m;a=p[0];z=p[-1]
 if s:bm,bk,wm,wk=wm,wk,bm,bk
 k=bk>>a&1
 bm&=~(1<<a);bk&=~(1<<a)
 for x in c:wm&=~(1<<x);wk&=~(1<<x)
 if k or z//4==7-s*7:bk|=1<<z
 else:bm|=1<<z
 return(bm,bk,wm,wk)if s==0 else(wm,wk,bm,bk)
def ev(bm,bk,wm,wk,sd):
 v=(bm.bit_count()-wm.bit_count())*100+(bk.bit_count()-wk.bit_count())*140
 for b,P,t in((bm,PM,1),(wm,PM,-1),(bk,PK,1),(wk,PK,-1)):
  while b:
   l=b&-b;b^=l;i=l.bit_length()-1
   v+=t*P[i if t>0 else 31-i]
 return v if sd==0 else-v
X=Exception
N=[0,8000];TT={};K=lambda m:-len(m[1])
def sr(bm,bk,wm,wk,s,d,a,b,pl,q,nc):
 N[0]+=1
 if N[0]>N[1]:raise X
 if nc>=40:return 0
 ms=gen(bm,bk,wm,wk,s)
 if not ms:return-99990+pl
 if d<=0:
  v=ev(bm,bk,wm,wk,s)
  if q<=0 or not ms[0][1]:return v
  if v>a:a=v
  if a>=b:return a
 else:
  k=(bm,bk,wm,wk,s);e=TT.get(k)
  if e and e[0]>=d and(e[2]==0 or(e[2]==1 and e[1]>=b)or(e[2]==2 and e[1]<=a)):return e[1]
  ms.sort(key=lambda m:(m!=e[3]if e else 1,-len(m[1])))
 ao=a;bv=-1e9;mv=None
 for j,m in enumerate(ms):
  A=ap(bm,bk,wm,wk,s,m);nd=d-1 if d>0 else 0;nq=q if d>0 else q-1;nn=0 if m[1] else nc+1;w=(-b,-a)if j==0 else(-a-1,-a)
  v=-sr(*A,1-s,nd,w[0],w[1],pl+1,nq,nn)
  if j and a<v<b:v=-sr(*A,1-s,nd,-b,-a,pl+1,nq,nn)
  if v>bv:bv=v;mv=m
  if bv>a:a=bv
  if a>=b:break
 if d>0:TT[k]=(d,bv,2 if bv<=ao else 1 if bv>=b else 0,mv)
 return bv
def choose(bm,bk,wm,wk,s,nc,legal):
 ms=gen(bm,bk,wm,wk,s)
 cand=[m for m in ms if nm(m[0])in legal]
 cand.sort(key=K)
 if len(cand)==1:return[nm(cand[0][0])]
 n=(bm|bk|wm|wk).bit_count()
 N[1]=8000+(24-n)*1600
 N[0]=0;TT.clear()
 for d in range(1,13):
  try:
   sc=[];bv=-1e9
   for j,m in enumerate(cand):
    A=ap(bm,bk,wm,wk,s,m);nn=0 if m[1] else nc+1;w=(-1e9,1e9)if j==0 else(-bv-1,-bv)
    v=-sr(*A,1-s,d-1,w[0],w[1],1,6,nn)
    if j and v>bv:v=-sr(*A,1-s,d-1,-1e9,1e9,1,6,nn)
    sc.append((v,m))
    if v>bv:bv=v
   sc.sort(key=lambda x:-x[0]);cand=[m for v,m in sc]
  except X:break
 return[nm(m[0])for m in cand]
def parse(p):
 t,d,n=p.split();b=[0]*4
 for i,c in enumerate(t):
  if c in"bBwW":b["bBwW".index(c)]|=1<<i
 return *b,d=="w",int(n)
def post(p,body):
 try:
  with R.urlopen(R.Request(os.environ["MAKEFUN_ENV_URL"]+p,json.dumps(body).encode()))as r:return json.load(r)
 except Exception:return{"status":"bad"}
while 1:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  bm,bk,wm,wk,s,nc=parse(g["position"])
  legal=g["legal_moves"]
  order=legal if len(legal)==1 else choose(bm,bk,wm,wk,s,nc,legal)
  ok=0
  for mv in order+[legal[0]]:
   h=post("/move",{"game":g["game"],"move":mv})
   if h["status"]in("your_move","over"):g=h;ok=1;break
  if not ok:g=post("/resign",{"game":g["game"]})
