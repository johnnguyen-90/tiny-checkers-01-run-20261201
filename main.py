import json,os,sys,urllib.request
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
F="abcdefgh"
TT={};N=0;LIM=50000
class A(Exception):pass
def post(p,b):
 q=urllib.request.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with urllib.request.urlopen(q)as r:return json.load(r)
 except Exception as e:sys.exit("http "+str(e))
def ok(a,b):return 0<=b<64 and abs((b&7)-(a&7))==1
def ds(p):return(7,9)if p==1 else(-7,-9)if p==3 else(7,9,-7,-9)
def jp(b,st,i,p,j,q,k,c,C):
 b[i]=0;b[j]=0;b[k]=p;c=c+((j,q),)
 if p==1 and k>55 or p==3 and k<8:C.append((st,k,c))
 else:
  f=0
  for d in ds(p):
   j2=k+d
   if not ok(k,j2):continue
   q2=b[j2]
   if q2 and(q2<3)!=(p<3):
    k2=j2+d
    if ok(j2,k2) and not b[k2]:f=1;jp(b,st,k,p,j2,q2,k2,c,C)
  if not f:C.append((st,k,c))
 b[k]=0;b[j]=q;b[i]=p
def gen(b,s):
 C=[];Q=[]
 for i,p in enumerate(b):
  if not p or(p<3)!=(s>0):continue
  for d in ds(p):
   j=i+d
   if not ok(i,j):continue
   q=b[j]
   if not q:Q.append((i,j,()))
   elif(q<3)!=(p<3):
    k=j+d
    if ok(j,k) and not b[k]:jp(b,i,i,p,j,q,k,(),C)
 return C or Q
def ev(b,s):
 t=0;n=0
 for i,p in enumerate(b):
  if p:
   n+=1;c=(7-abs((i&7)*2-7))//2
   if p==1:t+=100+5*(i>>3)+c
   elif p==2:t+=175+c
   elif p==3:t-=100+5*(7-(i>>3))+c
   else:t-=175+c
 return(t+t*(24-n)//48)*s+2
def mk(b,m):
 f,t,c=m;g=b[f];b[f]=0
 for q,v in c:b[q]=0
 p=g
 if g==1 and t>55:p=2
 elif g==3 and t<8:p=4
 b[t]=p;return g
def um(b,m,g):
 f,t,c=m;b[f]=g;b[t]=0
 for q,v in c:b[q]=v
def od(b,ms,bm=None):
 def k(m):
  v=sum(100 if x[1]in(1,3)else 175 for x in m[2])
  p=b[m[0]]
  if p==1 and m[1]>55 or p==3 and m[1]<8:v+=25
  return-(v+(m==bm)*9999)
 return sorted(ms,key=k)
def qs(b,s,a,be,y):
 global N;N+=1
 if N>LIM:raise A
 v=ev(b,s)
 if v>=be:return v
 if v>a:a=v
 ms=gen(b,s)
 if not ms:return-100000+y
 if not ms[0][2]:return a
 for m in od(b,ms):
  g=mk(b,m);v=-qs(b,-s,-be,-a,y+1);um(b,m,g)
  if v>=be:return v
  if v>a:a=v
 return a
def sr(b,s,d,a,be,y):
 global N;N+=1
 if N>LIM:raise A
 k=(bytes(b),s);e=TT.get(k)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1:a=max(a,e[1])
  elif e[2]==2:be=min(be,e[1])
  if a>=be:return e[1]
 if d<=0:return qs(b,s,a,be,y)
 ms=gen(b,s)
 if not ms:return-100000+y
 bm=e[3]if e else None;a0=a;bv=-1000000
 for m in od(b,ms,bm):
  g=mk(b,m);v=-sr(b,-s,d-1,-be,-a,y+1);um(b,m,g)
  if v>bv:bv=v;bm=m
  if v>a:a=v
  if a>=be:
   if abs(bv)<90000:
    if len(TT)>150000:TT.clear()
    TT[k]=(d,bv,1,bm)
   return bv
 if abs(bv)<90000:
  if len(TT)>150000:TT.clear()
  TT[k]=(d,bv,0 if bv>a0 else 2,bm)
 return bv
def choose(b,s,ms):
 if len(ms)==1:return ms[0]
 global N;N=0;bm=ms[0];ms=od(b,ms);d=1
 while N<LIM:
  try:
   a=-1000000
   for m in ms:
    g=mk(b,m);v=-sr(b,-s,d-1,-1000000,-a,1);um(b,m,g)
    if v>a:a=v;bm=m
   ms.remove(bm);ms.insert(0,bm);d+=1
  except A:break
 return bm
def parse(p):
 b=bytearray(64)
 for i,ch in enumerate(p.split()[0]):
  r=i//4;b[r*8+(i%4)*2+(r&1)]=".bBwW".index(ch)
 return b
def mst(m):
 f,t,c=m;n=[F[f&7]+str(f//8+1)];u=f
 for q,v in c:u=2*q-u;n.append(F[u&7]+str(u//8+1))
 if u!=t:n.append(F[t&7]+str(t//8+1))
 return"".join(n)
def verify():
 b=bytearray(64)
 for i in(0,2,4,6,9,11,13,15,16,18,20,22):b[i]=1
 for i in(41,43,45,47,48,50,52,54,57,59,61,63):b[i]=3
 assert parse("bbbbbbbbbbbb........wwwwwwwwwwww b 0")==b
 assert len(gen(b,1))==7
 assert mst((18,36,((27,3),)))=="c3e5"
 b=bytearray(64);b[18]=1;b[27]=3
 assert gen(b,1)==[(18,36,((27,3),))]
verify()
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  s=1 if g["colour"]=="black" else-1
  b=parse(g["position"]);m=choose(b,s,gen(b,s))
  g=post("/move",{"game":g["game"],"move":mst(m)})
 print(f"game {g['game']}: {g['outcome']} by {g['reason']}",file=sys.stderr)
print(f"done: {g.get('wins')} won, {g.get('draws')} drawn, {g.get('losses')} lost",file=sys.stderr)
