import json,os,sys
from http.client import HTTPConnection as H
S=[-1]*128;J=[-1]*128
for q in range(32):
 for d in range(4):
  r=q//4;f=(q&3)*2+(r&1);a=1-d//2*2;b=d%2*2-1
  if 0<=r+a<8 and 0<=f+b<8:S[q*4+d]=(r+a)*4+(f+b-((r+a)&1))//2
  if 0<=r+2*a<8 and 0<=f+2*b<8:J[q*4+d]=(r+2*a)*4+(f+2*b-((r+2*a)&1))//2
CR=(0xF0000000,15)
MP=(-2,11,7,8,1,4,4,-1,1,6,6,3,6,9,9,4,8,13,13,10,15,18,18,13,20,25,25,22,0,3,3,-2)
KP=(-6,0,3,-3,0,6,3,-3,0,6,9,3,6,12,9,3,3,9,12,6,3,9,6,0,-3,3,6,0,-3,3,0,-6)
TT={};N=[0];U=12000
class A(Exception):pass
def G(B,W,K,s):
 u=(B,W)[s];t=(W,B)[s];o=B|W;c=CR[s];f=2*s;m=[];n=[]
 x=u
 while x:
  b=x&-x;q=b.bit_length()-1;x^=b;g=(K>>q)&1;v=0 if g else f;w=3 if g else f+1
  for d in range(v,w+1):
   p=S[q*4+d];l=J[q*4+d]
   if not m and p>=0 and not(o>>p)&1:n.append(q|p<<5|(1024 if(not g and(c>>p)&1)else 0))
   if l<0 or(o>>l)&1 or not(t>>p)&1:continue
   k=1<<p
   if not g and(c>>l)&1:m.append(q|l<<5|1024|k<<11)
   else:_j(q,l,g,v,w,o&~b&~k,t&~k,k,c,m)
 return m if m else n
def _j(st,q,g,f,l,o,t,k,c,m):
 a=False
 for d in range(f,l+1):
  n=J[q*4+d]
  if n<0 or(o>>n)&1:continue
  p=S[q*4+d]
  if not(t>>p)&1:continue
  a=True;v=k|(1<<p)
  if not g and(c>>n)&1:m.append(st|n<<5|1024|v<<11)
  else:_j(st,n,g,f,l,o&~(1<<p),t&~(1<<p),v,c,m)
 if not a:m.append(st|q<<5|k<<11)
def D(B,W,K,s,v):
 f=v&31;t=(v>>5)&31;p=v>>11;a=1<<f;e=1<<t
 if s==0:B,W=(B&~a)|e,W&~p
 else:W,B=(W&~a)|e,B&~p
 if(v>>10)&1:K|=e
 elif(K>>f)&1:K=(K&~a)|e
 K&=~p
 return B,W,K
def E(B,W,K,s):
 m=0;p=0;x=B
 while x:
  b=x&-x;q=b.bit_length()-1;x^=b;k=(K>>q)&1;m+=175 if k else 100;p+=KP[q] if k else MP[q]
 x=W
 while x:
  b=x&-x;q=b.bit_length()-1;x^=b;k=(K>>q)&1;m-=175 if k else 100;p-=KP[q] if k else MP[31-q]
 n=(B|W).bit_count();v=m+p+int(m*(24-n)/96)
 return(v if s==0 else-v)+4
def Z(B,W,K,s,q,g,d,a,b,p):
 N[0]+=1
 if N[0]>U:raise A
 if q>=40 or g>=400:return 0
 k=(B,W,K,s,q,g//8);e=TT.get(k);t=0
 if e:
  if e[1]>=d:
   v=e[0]
   if e[2]==1:return v
   if e[2]==2 and v>=b:return v
   if e[2]==3 and v<=a:return v
  t=e[3]
 v=G(B,W,K,s)
 if not v:return-100000+p
 if d<=0 and not v[0]>>11:return E(B,W,K,s)
 def o(m):
  if m==t:return 1<<28
  c=m>>11
  if c:return(1<<20)+c.bit_count()*100+(50 if K&c else 0)
  return 0
 v.sort(key=o,reverse=True)
 bs=-100001;bm=0
 for m in v:
  sc=-Z(*D(B,W,K,s,m),1-s,0 if m>>11 else q+1,g+1,d-1,-b,-a,p+1)
  if sc>bs:
   bs=sc;bm=m
   if sc>a:
    a=sc
    if a>=b:break
 f=3 if bs<=a else(2 if bs>=b else 1)
 if len(TT)>300000:TT.clear()
 TT[k]=(bs,d,f,bm)
 return bs
def R(B,W,K,s,q,g):
 v=G(B,W,K,s)
 if len(v)==1:return v[0]
 bs=v[0];N[0]=0;d=1
 try:
  while d<=64:
   a=-100001;cb=bs
   for m in v:
    sc=-Z(*D(B,W,K,s,m),1-s,0 if m>>11 else q+1,g+1,d-1,-100001,-a,1)
    if sc>a:a=sc;cb=m
   bs=cb
   if a>=99800:break
   d+=1
 except A:pass
 return bs
def _f(u,to,rem,g,f,l,o,c,pa):
 if not rem:return pa
 for d in range(f,l+1):
  n=S[u*4+d];e=J[u*4+d]
  if n<0 or e<0 or not(rem>>n)&1:continue
  if(o>>e)&1:continue
  if not g and(c>>e)&1:
   if e==to and rem==(1<<n):return pa+[e]
   continue
  r=_f(e,to,rem&~(1<<n),g,f,l,o&~(1<<n),c,pa+[e])
  if r:return r
 return None
def M(v,B,W,K,s):
 f=v&31;t=(v>>5)&31;p=v>>11;g=(K>>f)&1
 if not p:pa=[f,t]
 else:
  c=CR[s];w=0 if g else(0 if s==0 else 2);l=3 if g else w+1;pa=_f(f,t,p,g,w,l,(B|W)&~(1<<f),c,[f])
 return "".join("abcdefgh"[((x&3)*2+((x//4)&1))]+str(x//4+1) for x in pa)
def Q(s):
 p=s.split();b=p[0];d=0 if p[1]=='b' else 1;u=int(p[2])
 B=W=K=0
 for i,ch in enumerate(b):
  if ch=='.':continue
  z=1<<i
  if ch in 'bB':B|=z
  elif ch in 'wW':W|=z
  if ch.isupper():K|=z
 return B,W,K,d,u
def play():
 h=os.environ["MAKEFUN_ENV_URL"].split("/")[2];a,b=h.split(":");n=H(a,int(b))
 def p(a,b):
  n.request("POST",a,body=json.dumps(b))
  r=n.getresponse();d=r.read()
  return r.status<400 and json.loads(d) or{"_e":1}
 while 1:
  g=p("/game",{})
  if g.get("status")=="done":break
  while g.get("status")=="your_move":
   B,W,K,s,q=Q(g["position"]);v=R(B,W,K,s,q,int(g.get("plies",0)))
   g=p("/move",{"game":g["game"],"move":M(v,B,W,K,s)})

if __name__=="__main__":play()
