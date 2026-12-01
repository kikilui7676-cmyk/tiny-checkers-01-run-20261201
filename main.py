import json
from os import environ
from http.client import HTTPConnection as H
R=[i//4 for i in range(32)]
F=[i%4*2+i//4%2 for i in range(32)]
def S(r,f):
 return r*4+(f-r%2)//2 if 0<=r<8 and 0<=f<8 and (r+f)%2==0 else -1
ST=[[S(R[i]+a,F[i]+b) for a,b in((-1,-1),(-1,1),(1,-1),(1,1))] for i in range(32)]
JM=[[0]*4 for _ in range(32)]
for i in range(32):
 for d,(a,b) in enumerate(((-1,-1),(-1,1),(1,-1),(1,1))):
  m=ST[i][d]
  if m>=0:
   l=S(R[i]+2*a,F[i]+2*b)
   if l>=0:JM[i][d]=(l,m)
PM=[5*R[i]+(3 if F[i] in(3,4) else 0)+(4 if R[i]==0 else 0) for i in range(32)]
PK=[4-max(abs(F[i]-3.5),abs(R[i]-3.5)) for i in range(32)]
N=[0];TT={};K=[[0,0] for _ in range(128)];B=35000;I=100000
class A(Exception):pass
def ev(b,s):
 t=0
 for i,p in enumerate(b):
  if p:t+=(100+PM[i]) if p==1 else (175+PK[i]) if p==2 else -(100+PM[31-i]) if p==-1 else -(175+PK[31-i])
 return (t+t//100*b.count(0)*2)*s
def dr(p,s):return (0,1,2,3) if abs(p)==2 else ((2,3) if s>0 else (0,1))
def cp(b,i,p,s,pa):
 o=[]
 for d in dr(p,s):
  j=JM[i][d]
  if j:
   l,m=j;q=b[m]
   if q*s<0 and b[l]==0:
    n=b[:];n[i]=0;n[m]=0
    c=abs(p)==1 and R[l]==(7 if s>0 else 0)
    n[l]=p*2 if c else p
    q=pa+(l,)
    if c:o.append(q)
    else:
     x=cp(n,l,n[l],s,q);o+=x if x else [q]
 return o
def gn(b,s):
 c=[]
 for i,p in enumerate(b):
  if p*s>0:c+=cp(b,i,p,s,(i,))
 if c:return c
 m=[]
 for i,p in enumerate(b):
  if p*s>0:
   for d in dr(p,s):
    j=ST[i][d]
    if j>=0 and b[j]==0:m.append((i,j))
 return m
def ap(b,w):
 n=b[:];p=n[w[0]];n[w[0]]=0
 for a,z in zip(w,w[1:]):
  if abs(R[a]-R[z])==2:n[S((R[a]+R[z])//2,(F[a]+F[z])//2)]=0
 s=1 if p>0 else -1
 if abs(p)==1 and R[w[-1]]==(7 if s>0 else 0):p*=2
 n[w[-1]]=p
 return n
def vl(b,w):
 v=0
 for a,z in zip(w,w[1:]):
  if abs(R[a]-R[z])==2:
   p=b[S((R[a]+R[z])//2,(F[a]+F[z])//2)];v+=100 if abs(p)==1 else 175
 s=1 if b[w[0]]>0 else -1
 if abs(b[w[0]])==1 and R[w[-1]]==(7 if s>0 else 0):v+=60
 return v
def qs(b,s,a,be,pl):
 N[0]+=1
 if N[0]>B:raise A
 m=gn(b,s)
 if not m:return -I+pl
 if abs(R[m[0][1]]-R[m[0][0]])<2:return ev(b,s)
 x=-I
 for w in sorted(m,key=lambda w:-vl(b,w)):
  v=-qs(ap(b,w),-s,-be,-a,pl+1)
  if v>x:x=v
  if x>a:a=x
  if a>=be:break
 return x
def ng(b,s,d,a,be,pl):
 N[0]+=1
 if N[0]>B:raise A
 k=(tuple(b),s);e=TT.get(k)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>=be:return e[1]
  if e[2]==2 and e[1]<=a:return e[1]
 if d<=0:return qs(b,s,a,be,pl)
 m=gn(b,s)
 if not m:return -I+pl
 bm=m[0];x=-I;o=a
 if e and e[3] in m:m=[e[3]]+[w for w in m if w!=e[3]]
 else:
  kl=[w for w in K[pl] if w in m]
  m=kl+[w for w in sorted(m,key=lambda w:-vl(b,w)) if w not in kl]
 for w in m:
  v=-ng(ap(b,w),-s,d-1,-be,-a,pl+1)
  if v>x:x=v;bm=w
  if x>a:a=x
  if a>=be:
   if abs(R[w[1]]-R[w[0]])<2:K[pl][1]=K[pl][0];K[pl][0]=w
   break
 TT[k]=(d,x,2 if x<=o else 1 if x>=be else 0,bm)
 return x
def bm(b,s,rm):
 if len(rm)==1:return rm[0]
 if len(TT)>200000:TT.clear()
 N[0]=0;bt=rm[0];o=sorted(rm,key=lambda w:-vl(b,w))
 try:
  for d in range(1,17):
   bv=-I;bw=bt;a=-I
   for w in o:
    v=-ng(ap(b,w),-s,d-1,-I,-a,1)
    if v>bv:bv=v;bw=w
    if v>a:a=v
   bt=bw;o=[bt]+[w for w in o if w!=bt]
 except A:pass
 return bt
def sq(n):
 f=ord(n[0])-97;r=int(n[1])-1
 return r*4+(f-r%2)//2
def nm(i):return chr(97+F[i])+str(R[i]+1)
def main():
 u=environ['MAKEFUN_ENV_URL'].split('//')[1].strip('/').split(':')
 c=H(u[0],int(u[1]),timeout=300)
 def rq(p,y):
  c.request('POST',p,json.dumps(y),{'Content-Type':'application/json'})
  r=c.getresponse();return json.loads(r.read())
 while 1:
  g=rq('/game',{})
  if g.get('status')=='done':return
  while g.get('status')=='your_move':
   b=[0]*32;t=g['position'].split()
   for i,ch in enumerate(t[0]):b[i]={'b':1,'B':2,'w':-1,'W':-2}.get(ch,0)
   s=1 if t[1]=='b' else -1
   mv=[tuple(sq(x[j:j+2]) for j in range(0,len(x),2)) for x in g['legal_moves']]
   try:ch=bm(b,s,mv)
   except Exception:ch=mv[0]
   try:g=rq('/move',{'game':g['game'],'move':''.join(nm(i) for i in ch)})
   except Exception:g=rq('/game',{})
if __name__=='__main__':main()
