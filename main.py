import json,os,urllib.request as u
E=os.getenv("MAKEFUN_ENV_URL") or exit(1)
S=[[-1]*4 for _ in range(32)]
MP=[0]*32;KP=[0]*32
A=[0,0,2,5,8,12,16,0]
for q in range(32):
 r,f=q//4,(q%4)*2+(q//4&1);v=A[r]+4*(1<r<6 and 1<f<6)-(f in(0,7))+4*(r==0)*(2*(f in(2,6))+(f==4))
 for d in range(4):
  a=1 if d<2 else-1;b=1 if d%2==0 else-1
  if 0<=r+a<8 and 0<=f+b<8:S[q][d]=(r+a)*4+(f+b)//2
 MP[q]=v;KP[q]=4*(min(f,7-f)+min(r,7-r))-8
B=[0]*4;D=Q=Y=N=0;L=18000;M=-10**5
T={};K=[-1]*256;H=[0]*1024;ST=[]
DR=[(0,1),(2,3),(0,1,2,3)];CR=[4026531840,15]
def V():
 s=w=n=0
 for i in range(4):
  m=B[i];v=(100,130,-100,-130)[i];P=(MP,KP)[i%2]
  while m:
   b=m&-m;q=b.bit_length()-1;s+=v+P[q^31 if i>1 else q];w+=v;n+=1;m^=b
 s+=w*(24-n)//80
 return s*(1-2*D)
def j_(s,kg,oc,th,tk,f,out):
 a=False
 for d in DR[2 if kg else D]:
  mid=S[s][d];land=S[mid][d]if mid>=0 else-1
  if land<0 or(oc>>land)&1 or not(th>>mid)&1:continue
  a=True;t=tk|(1<<mid)
  if not kg and(1<<land)&CR[D]:out.append((f|land<<5|1024,t))
  else:j_(land,kg,oc&~(1<<mid),th&~(1<<mid),t,f,out)
 if not a and tk:out.append((f|s<<5,tk))
def G(c=0):
 u2=2*D;us=B[u2]|B[u2+1];th=B[2-u2]|B[3-u2];oc=B[0]|B[1]|B[2]|B[3];out=[];m=us
 while m:
  b=m&-m;s=b.bit_length()-1;m^=b;j_(s,(B[u2+1]>>s)&1,oc&~(1<<s),th,0,s,out)
 if out or c:return out
 m=us
 while m:
  b=m&-m;s=b.bit_length()-1;m^=b;kg=(B[u2+1]>>s)&1
  for d in DR[2 if kg else D]:
   t=S[s][d]
   if t>=0 and not(oc>>t)&1:out.append((s|t<<5|1024*((1<<t)&CR[D]and not kg),0))
 return out
def W():
 o=B[0]|B[1]|B[2]|B[3];u=2*D;v=B[u]|B[u+1]
 return any(S[s][d]+1 and not(o>>S[s][d])&1 for s in range(32)if(v>>s)&1 for d in DR[2 if(B[u+1]>>s)&1 else D])
def make(m,c):
 global D,Q,Y
 ST.append((tuple(B),D,Q,Y))
 f=m&31;t=(m>>5)&31;v=D^1
 B[2*v]&=~c;B[2*v+1]&=~c
 if B[2*D+1]>>f&1:B[2*D+1]^=(1<<f)|(1<<t)
 else:
  B[2*D]^=1<<f
  if m&1024:B[2*D+1]|=1<<t
  else:B[2*D]|=1<<t
 Q=0 if c else Q+1;D=v;Y+=1
def unmake():
 global D,Q,Y
 B[:],D,Q,Y=ST.pop()
def O(ms,p,tm):
 kg=B[1]|B[3]
 def k(mc):
  m,c=mc
  return 10**7 if m==tm else 10**6+c.bit_count()*100+(c&kg).bit_count()*500+(m&1024) if c else 10**5 if m&1024 else 90000 if m==K[p*2] else 80000 if m==K[p*2+1] else H[m&1023]
 ms.sort(key=k,reverse=True)
def R(a,b,d,p):
 global N
 N+=1
 if N>=L:return None
 if Q>=40 or Y>=400:return 0
 k=(*B,D,Q);e=T.get(k)
 if e and e[0]>=d and(e[1]==0 or(e[2]>=b if e[1]==1 else e[2]<=a)):return e[2]
 ms=G(d<1)
 if not ms:return V()if d<1 and W()else M+p
 O(ms,p,e[3]if e else -1)
 a0=a;best=M;bm=-1
 for j,(m,c) in enumerate(ms):
  make(m,c);s=R(-a-1,-a,d-1-(j>2 and not c and d>2),p+1)if j else R(-b,-a,d-1,p+1)
  if j and s!=None and a<-s<b:s=R(-b,-a,d-1,p+1)
  unmake()
  if s==None:return None
  s=-s
  if s>best:best=s;bm=m
  if s>a:a=s
  if a>=b:
   if not c:
    if m!=K[p*2]:K[p*2+1],K[p*2]=K[p*2],m
    H[m&1023]+=d**2
   break
 T[k]=(d,2 if best<=a0 else 1 if best>=b else 0,best,bm)
 return best
def setup(pos):
 global D,Q
 s,D,Q=pos.split()
 B[:]=[0]*4
 for i,ch in enumerate(s):
  if ch!='.':B["bBwW".index(ch)]|=1<<i
 D=D=='w';Q=int(Q)
def C(pos,legal,plies):
 global Y,N
 setup(pos);Y=plies;rt=[]
 for mv in legal:
  sqs=[(int(y)-1)*4+(ord(x)-97)//2 for x,y in zip(mv[::2],mv[1::2])]
  f,t=sqs[0],sqs[-1];c=0
  for x,y in zip(sqs,sqs[1:]):
   fx=x*2%8+(x//4&1);fy=y*2%8+(y//4&1)
   if abs(y-x)>5:c|=1<<S[x][(y<x)*2+(fy<fx)]
  cr=not(B[2*D+1]>>f&1)and(1<<t)&CR[D]!=0
  rt.append([mv,f|t<<5|1024*cr,c,0])
 if len(rt)==1:return rt[0][0]
 N=0;best=rt[0][0]
 for d in range(1,40):
  a=M;bb=ab=0
  rt.sort(key=lambda r:-r[3])
  for r in rt:
   make(r[1],r[2]);s=R(M,-a,d-1,1);unmake()
   if s==None:ab=True;break
   s=-s;r[3]=s
   if s>a:a=s;bb=r[0]
  if ab:break
  best=bb
 return best
def P(p,b):
 try:return json.load(u.urlopen(E+p,json.dumps(b).encode()))
 except:return None
while 1:
 g=P("/game",{})
 if not g or g["status"]=="done":break
 T.clear();K=[-1]*256;H=[0]*1024
 while g["status"]=="your_move":
  m=C(g["position"],g["legal_moves"],g["plies"])
  h=P("/move",{"game":g["game"],"move":m})or P("/move",{"game":g["game"],"move":g["legal_moves"][0]})
  if not h:exit(1)
  g=h
