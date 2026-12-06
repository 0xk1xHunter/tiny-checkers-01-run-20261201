import json,os,urllib.request as R
M=10000;N=16000
S=[[-1]*4 for _ in range(32)];J=[x[:] for x in S]
A=[0,0,2,4,7,11,16,0];B0=[0,0,8,0,4,0,8,0];P=[0]*32;K=[0]*32
V=lambda p,z:0<=p<8 and 0<=z<8
for q in range(32):
 a,b=q//4,(q%4)*2+(q//4)%2
 for d,(x,y) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  p,z=a+x,b+y
  if V(p,z):S[q][d]=p*4+z//2
  p,z=a+2*x,b+2*y
  if V(p,z):J[q][d]=p*4+z//2
 P[q]=A[a]+(3 if 2<=a<=5 and 2<=b<=5 else 0)-(b in(0,7))+(B0[b] if a==0 else 0)
 K[q]=3*(min(b,7-b)+min(a,7-a))-6
C=(0xF0000000,15)
def ps(t):
 p=t.split();B=W=G=0
 for i,c in enumerate(p[0]):
  B|=(1<<i) if c in 'bB' else 0
  W|=(1<<i) if c in 'wW' else 0
  G|=(1<<i) if c in 'BW' else 0
 return B,W,G,0 if p[1]=='b' else 1,int(p[2])
def jp(a,q,k,f,l,o,v,t,c,z):
 g=0
 for d in range(f,l+1):
  n=J[q][d]
  if n<0 or o>>n&1:continue
  m=S[q][d]
  if not v>>m&1:continue
  g=1;w=t|1<<m
  if not k and c>>n&1:z.append((a,n,w,1))
  else:jp(a,n,k,f,l,o&~(1<<m),v&~(1<<m),w,c,z)
 if not g and t:z.append((a,q,t,0))
def gn(B,W,G,s):
 u=B if s==0 else W;v=W if s==0 else B;o=B|W;z=[]
 for j in (0,1):
  m=u
  while m:
   l=m&-m;q=l.bit_length()-1;m^=l;k=G>>q&1
   a,b=(0,3) if k else (0,1) if s==0 else (2,3)
   if j:
    for d in range(a,b+1):
     t=S[q][d]
     if t>=0 and not o>>t&1:z.append((q,t,0,1 if not k and C[s]>>t&1 else 0))
   else:jp(q,q,k,a,b,o^1<<q,v,0,C[s],z)
  if z:return z
 return z
def ev(B,W,G,s):
 a=p=0
 for X,g in ((B,1),(W,-1)):
  m=X
  while m:
   l=m&-m;q=l.bit_length()-1;m^=l;v=q if g>0 else 31-q
   if G>>q&1:a+=130*g;p+=K[v]*g
   else:a+=100*g;p+=P[v]*g
 v=a+p+a*(24-bin(B|W).count('1'))//96
 return v if s==0 else -v
def ap(B,W,G,s,mv):
 f,t,c,w=mv;G2=G&~c&~(1<<f)|((1<<t) if (G>>f&1) or w else 0)
 if s==0:return (B&~(1<<f))|1<<t,W&~c,G2
 return B&~c,(W&~(1<<f))|1<<t,G2
class H:
 def __init__(s,p):
  s.p=p;s.n=0;s.l=0;s.a=0;s.t={};s.k=[[0]*2 for _ in range(128)];s.h={}
 def nx(s,B,W,G,d,q,D,A,b,y):
  s.n+=1
  if s.l and s.n>=s.l:s.a=1;return 0
  if q>=40:return 0
  vs=gn(B,W,G,d)
  if not vs:return -M+y
  if s.p+y>=400:return 0
  cp=vs[0][2]!=0
  if D<=0 and not cp:return ev(B,W,G,d)
  ky=(B,W,G,d,q);en=s.t.get(ky);tm=en[3]if en else None
  if en and en[0]>=D and (en[2]==0 or en[2]==1 and en[1]>=b or en[2]==2 and en[1]<=A):return en[1]
  kl=s.k[y];hh=s.h
  def ok(mv):
   if mv==tm:return 1<<30
   c=mv[2]
   if c:return (1<<28)+bin(c).count('1')*16+bin(c&G).count('1')*8+mv[3]*4
   if mv[3]:return 1<<26
   if mv in kl:return 1<<25
   return hh.get((d,mv[0],mv[1]),0)
  vs.sort(key=ok,reverse=True)
  bs=-M-1;bm=vs[0];a0=A
  for mv in vs:
   B2,W2,G2=ap(B,W,G,d,mv)
   sc=-s.nx(B2,W2,G2,d^1,0 if mv[2] else q+1,D-1,-b,-A,y+1)
   if s.a:return 0
   if sc>bs:bs=sc;bm=mv
   if sc>A:A=sc
   if A>=b:
    if not mv[2] and not mv[3]:
     kk=(d,mv[0],mv[1])
     if kl[0]!=mv:kl[1]=kl[0];kl[0]=mv
     hh[kk]=hh.get(kk,0)+D*D+1
    break
  fg=2 if bs<=a0 else 1 if bs>=b else 0
  s.t[ky]=(D,bs,fg,bm)
  return bs
 def rt(s,B,W,G,d,q,lg):
  rm=[]
  for t in lg:
   pa=[(ord(t[i+1])-49)*4+(ord(t[i])-97)//2 for i in range(0,len(t),2)]
   cp=0
   for a,b in zip(pa,pa[1:]):
    if b in J[a]:cp|=1<<S[a][J[a].index(b)]
   cr=1 if not G>>pa[0]&1 and C[d]>>pa[-1]&1 else 0
   rm.append(((pa[0],pa[-1],cp,cr),t))
  if len(rm)==1:return rm[0][1]
  od=[m for m,_ in rm];bm=dict(rm)
  for dep in range(1,33):
   s.l=0 if dep==1 else N;s.a=0;A=-M-1;sd=[]
   for mv in od:
    B2,W2,G2=ap(B,W,G,d,mv)
    sc=-s.nx(B2,W2,G2,d^1,0 if mv[2] else q+1,dep-1,-M-1,-A,1)
    if s.a:break
    sd.append((sc,mv))
    if sc>A:A=sc
   if s.a:break
   sd.sort(key=lambda x:-x[0])
   od=[mv for _,mv in sd];bv,bs=od[0],sd[0][0]
   if bs>=M-128:break
  return bm[bv]
def ch(po,lg,pl):
 return H(pl).rt(*ps(po),lg)
U=os.environ.get('MAKEFUN_ENV_URL')
def pt(pa,bd):
 with R.urlopen(R.Request(U+pa,data=json.dumps(bd).encode())) as z:return json.load(z)
def main():
 if not U:exit('no env')
 while True:
  g=pt('/game',{})
  if g['status']=='done':break
  while g['status']=='your_move':
   g=pt('/move',{'game':g['game'],'move':ch(g['position'],g['legal_moves'],g['plies'])})
main()
