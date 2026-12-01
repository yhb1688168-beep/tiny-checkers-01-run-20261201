import json,os,urllib.request as u
U=os.getenv("MAKEFUN_ENV_URL")or exit("no env")
A=0x0101010101010101;H=0x8080808080808080;B=A<<1;G=H>>1
M=(1<<64)-1;D=[0,3,7,12,18,25,33,0];C=[0,2,5,6,6,5,2,0]
I=10**9;W=22000;T={};Z=[0];K=[[None,None]for _ in range(64)]
class AB(Exception):pass
def P(p,b):
 r=u.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 with u.urlopen(r)as x:return json.load(x)
def q(l):return l.bit_length()-1
def F(p):
 b=w=k=0;x=p.split()
 for i,c in enumerate(x[0]):
  if c!='.':
   r=i//4;f=(i%4)*2+(r&1);v=1<<(r*8+f)
   if c in'bB':b|=v
   elif c in'wW':w|=v
   if c in'BW':k|=v
 return b,w,k,0 if x[1]=='b'else 1
def J(p,t,o,g,sd):
 r=[]
 for rd in((1,-1)if g else(1 if sd==0 else-1,)):
  for fd in(1,-1):
   a=rd*8+fd;e=G|H if fd>0 else A|B;c=0 if g else(0xFF00000000000000 if sd==0 else 255)
   if p&~e:
    m=(p<<a if a>0 else p>>-a)&M
    if m&t:
     l=(p<<2*a if a>0 else p>>-2*a)&M
     if l&~o:r.append((l,m,bool(l&c)))
 return r
def E(p,cur,b,w,k,sd,fr,out):
 gg=bool(p&k);js=J(p,w if sd==0 else b,b|w,gg,sd);fnd=0
 for l,m,cr in js:
  fnd=1;to=q(l)
  if sd==0:nw=w&~m;nb=(b&~p)|l
  else:nb=b&~m;nw=(w&~p)|l
  nk=(k&~p)|l if gg or cr else k
  if cr:out.append((nb,nw,nk,fr,to,1))
  else:E(l,to,nb,nw,nk,sd,fr,out)
 if not fnd and cur!=fr:out.append((b,w,k,fr,cur,1))
def V(b,w,k,sd):
 us=b if sd==0 else w;out=[];x=us
 while x:
  p=x&-x;x^=p;E(p,q(p),b,w,k,sd,q(p),out)
 if out:return out
 oo=b|w
 for bits,rds in((us&~k,(1 if sd==0 else-1,)),(us&k,(1,-1))):
  for rd in rds:
   for fd in(1,-1):
    a=rd*8+fd;e=H if fd>0 else A
    land=((bits&~e)<<a if a>0 else(bits&~e)>>-a)&~oo&M;y=land
    while y:
     l=y&-y;y^=l;t=q(l);f=q(l>>a)if a>0 else q(l<<-a);p=1<<f;gg=bool(p&k)
     if sd==0:nb=(b&~p)|l;nw=w
     else:nw=(w&~p)|l;nb=b
     cr=(not gg)and((sd==0 and t>=56)or(sd==1 and t<8));nk=(k&~p)|l if gg or cr else k;out.append((nb,nw,nk,f,t,0))
 return out
BM=tuple(100+D[v>>3]+C[v&7]for v in range(64));WM=tuple(BM[v^56]for v in range(64));BK=tuple(300+C[v&7]+C[v>>3]for v in range(64))
def m(us,kg,oo,sd):
 kn=us&kg
 if sd==0:v=((us&~A)<<7|(us&~H)<<9|(kn&~A)>>9|(kn&~H)>>7)&~oo&M
 else:v=((us&~A)>>9|(us&~H)>>7|(kn&~A)<<7|(kn&~H)<<9)&~oo&M
 return v.bit_count()
def e(b,w,k):
 s=0;n=0
 for bits,X,gg in((b&~k,BM,1),(b&k,BK,1),(w&~k,WM,-1),(w&k,BK,-1)):
  x=bits
  while x:
   l=x&-x;x^=l;s+=gg*X[q(l)];n+=1
 oo=b|w;s+=4*(m(b,k,oo,0)-m(w,k,oo,1))
 return s+s*(32-n)//128
def Q(b,w,k,sd,a,be):
 Z[0]+=1
 if Z[0]>W:raise AB
 cs=V(b,w,k,sd)
 if not cs:return -99999
 if cs[0][5]==0:
  v=e(b,w,k)
  return v if sd==0 else -v
 bs=-I
 for mm in cs:
  s=-Q(mm[0],mm[1],mm[2],1-sd,-be,-a)
  if s>bs:bs=s
  if bs>a:a=bs
  if a>=be:break
 return bs
def S(b,w,k,sd,d,a,be,pl):
 Z[0]+=1
 if Z[0]>W:raise AB
 key=(b,w,k,sd);ee=T.get(key)
 if ee and ee[0]>=d and(ee[1]==0 or ee[1]==1 and ee[2]>=be or ee[1]==2 and ee[2]<=a):return ee[2]
 if d==0:return Q(b,w,k,sd,a,be)
 ms=V(b,w,k,sd)
 if not ms:return -99999+pl
 ttm=ee[3]if ee else None;k1,k2=K[pl]
 ms.sort(key=lambda mm:0 if mm[3:5]==ttm else(1 if mm[3:5]==k1 else(2 if mm[3:5]==k2 else 3)))
 ao=a;bs=-I;bm=None
 for mm in ms:
  s=-S(mm[0],mm[1],mm[2],1-sd,d-1,-be,-a,pl+1)
  if s>bs:bs=s;bm=(mm[3],mm[4])
  if bs>a:a=bs
  if a>=be:
   if not mm[5]and d>0:K[pl][1]=K[pl][0];K[pl][0]=(mm[3],mm[4])
   break
 fl=1 if bs>=be else(2 if bs<=ao else 0);T[key]=(d,fl,bs,bm)
 return bs
def Y(pos):
 b,w,k,sd=F(pos);ms=V(b,w,k,sd)
 if len(ms)==1:return ms[0][3],ms[0][4]
 best=ms[0];Z[0]=0
 for d in range(1,13):
  try:
   cur=None;a=-I
   for mm in ms:
    s=-S(mm[0],mm[1],mm[2],1-sd,d-1,-I,-a,1)
    if s>a:a=s;cur=mm
   best=cur;ms.remove(cur);ms.insert(0,cur)
  except AB:break
 return best[3],best[4]
while True:
 g=P("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  try:
   f,t=Y(g["position"]);mv=next((s for s in g["legal_moves"] if (ord(s[1])-49)*8+ord(s[0])-97==f and (ord(s[-1])-49)*8+ord(s[-2])-97==t),g["legal_moves"][0])
   g=P("/move",{"game":g["game"],"move":mv})
  except Exception:g=P("/move",{"game":g["game"],"move":g["legal_moves"][0]})
