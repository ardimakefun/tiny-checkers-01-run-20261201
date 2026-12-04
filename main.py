import json,os,sys
from urllib.request import urlopen
E=os.environ["MAKEFUN_ENV_URL"]
Q=[];J=[]
for i in range(32):
 r=i//4;c=(i%4)*2+r%2;q=[];j=[]
 for d,e in((1,-1),(1,1),(-1,-1),(-1,1)):
  a=r+d;b=c+e;v=a*4+(b-a%2)//2 if 0<=a<8 and 0<=b<8 else -1
  a2=r+2*d;b2=c+2*e;w=a2*4+(b2-a2%2)//2 if 0<=a2<8 and 0<=b2<8 else -1
  q.append(v);j.append((v,w) if w>=0 else None)
 Q.append(tuple(q));J.append(tuple(j))
C=(1<<13)|(1<<14)|(1<<17)|(1<<18)
N=[0];B=10000;T={}
M=100000
class AB(Exception):pass
def g(W,Bb,K,side):
 caps=[];qui=[]
 b=Bb if side==0 else W
 while b:
  t=b&-b;s=t.bit_length()-1;b^=t
  kg=(K>>s)&1
  ds=(0,1,2,3) if kg else ((0,1) if side==0 else (2,3))
  st=[(s,W,Bb,K,(s,),())]
  while st:
   s2,W2,B2,K2,path,caps2=st.pop()
   aj=0
   for d in ds:
    j=J[s2][d]
    if j is None:continue
    v,e=j
    o2=W2 if side==0 else B2
    if (o2>>v)&1 and not ((W2|B2)>>e)&1:
     aj=1
     x=1<<s2;y=1<<e;z=1<<v
     W3,B3=(W2&~z,B2^x^y) if side==0 else (W2^x^y,B2&~z)
     K3=K2&~((1<<s2)|(1<<v))
     cr=(not kg) and ((side==0 and e//4==7) or (side==1 and e//4==0))
     if kg or cr:K3|=1<<e
     if cr:caps.append((path+(e,),caps2+(v,)))
     else:st.append((e,W3,B3,K3,path+(e,),caps2+(v,)))
   if not aj and caps2:caps.append((path,caps2))
  for d in ds:
   e=Q[s][d]
   if e>=0 and not ((W|Bb)>>e)&1:qui.append(((s,e),()))
 return (caps,[]) if caps else ([],qui)
def a(W,Bb,K,side,mv):
 path,caps=mv;s=path[0];e=path[-1]
 kg=(K>>s)&1
 W2,B2=(W,Bb^(1<<s)^(1<<e)) if side==0 else (W^(1<<s)^(1<<e),Bb)
 K2=K&~(1<<s)
 v=sum(1<<c for c in caps)
 if side==0:W2&=~v
 else:B2&=~v
 K2&=~v
 if kg or (side==0 and e//4==7) or (side==1 and e//4==0):K2|=1<<e
 return W2,B2,K2
def e(W,Bb,K,side):
 wm=W&~K;wk=W&K;bm=Bb&~K;bk=Bb&K
 c=int.bit_count
 s=100*(c(bm)-c(wm))+160*(c(bk)-c(wk))
 for r in range(8):s+=3*r*c(bm&15<<(4*r))-3*(7-r)*c(wm&15<<(4*r))
 s+=4*(c(Bb&C)-c(W&C))+6*(c(bm&15)-c(wm&15<<28))
 return s if side==0 else -s
def sr(W,Bb,K,side,d,a2,be,pl,nc,tp):
 N[0]+=1
 if N[0]>B:raise AB
 if nc>=40:return 0
 caps,qui=g(W,Bb,K,side)
 if not caps and not qui:return -M+pl
 if tp>=400:return 0
 if d<=0:
  if not caps or d<-15:return e(W,Bb,K,side)
  ms=sorted(caps,key=lambda m:-len(m[1]))
 else:
  ky=(W,Bb,K,side);v=T.get(ky)
  if v and v[0]>=d and (v[1]==0 or (v[1]==1 and v[2]>=be) or (v[1]==2 and v[2]<=a2)):return v[2]
  ms=sorted(caps,key=lambda m:-len(m[1]))
  if v and v[3] in ms:ms.remove(v[3]);ms.insert(0,v[3])
  ms+=qui
 a0=a2;bs=-M;bm=None
 for mv in ms:
  W2,B2,K2=a(W,Bb,K,side,mv)
  s=-sr(W2,B2,K2,1-side,d-1,-be,-a2,pl+1,0 if mv[1] else nc+1,tp+1)
  if s>bs:bs=s;bm=mv
  if s>a2:a2=s
  if a2>=be:break
 if d>0:
  fl=2 if bs<=a0 else (1 if bs>=be else 0)
  T[ky]=(d,fl,bs,bm)
  if len(T)>300000:T.clear()
 return bs
def tomv(s):
 p=tuple((r:=int(b)-1)*4+(ord(a)-97-r%2)//2 for a,b in zip(s[::2],s[1::2]))
 cp=[]
 for x,y in zip(p,p[1:]):
  if abs(y//4-x//4)==2:
   for d in range(4):
    j=J[x][d]
    if j and j[1]==y:cp.append(j[0]);break
 return (p,tuple(cp))
def ch(W,Bb,K,side,nc,tp,envms):
 N[0]=0
 ms=[tomv(s) for s in envms]
 if len(ms)==1:return ms[0]
 best=ms[0]
 for d in range(1,25):
  try:
   a2=-10**9;cur=[]
   for mv in ms:
    W2,B2,K2=a(W,Bb,K,side,mv)
    s=-sr(W2,B2,K2,1-side,d-1,-10**9,-a2,1,0 if mv[1] else nc+1,tp+1)
    cur.append((s,mv))
    if s>a2:a2=s
   ms=[m for _,m in sorted(cur,key=lambda x:-x[0])]
   best=ms[0]
  except AB:break
 return best
def post(p,b):
 try:
  with urlopen(E+p,data=json.dumps(b).encode(),timeout=30) as r:return json.load(r)
 except Exception as x:
  sys.exit(f"{p}: {x}")
def parse(p):
 s=p.split();W=Bb=K=0
 for i,c in enumerate(s[0]):
  if c in 'bB':Bb|=1<<i
  elif c in 'wW':W|=1<<i
  if c in 'BW':K|=1<<i
 return W,Bb,K,0 if s[1]=='b' else 1,int(s[2])
if __name__=="__main__":
 while 1:
  G=post("/game",{})
  if G["status"]=="done":break
  while G["status"]=="your_move":
   W,Bb,K,side,nc=parse(G["position"])
   mv=ch(W,Bb,K,side,nc,G["plies"],G["legal_moves"])
   G=post("/move",{"game":G["game"],"move":"".join("abcdefgh"[(s%4)*2+(s//4)%2]+chr(49+s//4) for s in mv[0])})
