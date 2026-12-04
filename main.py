import json,os,urllib.request as U
E=os.environ['MAKEFUN_ENV_URL']
B=28000
def P(p,b):return json.load(U.urlopen(U.Request(E+p,json.dumps(b).encode(),{'content-type':'application/json'})))
F='abcdefgh'
def sq(i):r=i//4;return F[i%4*2+r%2]+str(r+1)
def ix(r,f):return r*4+f//2 if 0<=r<8 and 0<=f<8 and (r+f)%2==0 else -1
N=[[-1]*4 for _ in range(32)];J=[[-1]*4 for _ in range(32)]
for i in range(32):
 r=i//4;f=i%4*2+r%2
 for d,(a,b) in enumerate(((1,1),(1,-1),(-1,1),(-1,-1))):N[i][d]=ix(r+a,f+b);J[i][d]=ix(r+2*a,f+2*b)
R=[i//4 for i in range(32)]
CT=[(3.5-abs(3.5-i//4))+(3.5-abs(3.5-(i%4*2+i//4%2))) for i in range(32)]
# side-relative: pieces as (men,kings) for mover m and opponent o; c=0 black(forward=+rank) c=1 white
def gen(mm,mk,om,ok,c):
 occ=mm|mk|om|ok;op=om|ok;fd=(0,1) if c==0 else (2,3);pr=7 if c==0 else 0;cap=[]
 def jump(s,k,path,taken,occ):
  ext=0
  for d in ((0,1,2,3) if k else fd):
   m=N[s][d];t=J[s][d]
   if t>=0 and op>>m&1 and not taken>>m&1 and not occ>>t&1:
    ext=1;tk=taken|1<<m;oc=occ&~(1<<m)|1<<t
    if not k and R[t]==pr:cap.append((path+[t],tk,1))
    else:jump(t,k,path+[t],tk,oc)
  if not ext and taken:cap.append((path,taken,0))
 for k,bb in ((0,mm),(1,mk)):
  x=bb
  while x:
   l=x&-x;s=l.bit_length()-1;x^=l;jump(s,k,[s],0,occ&~l)
 if cap:return cap
 mv=[]
 for k,bb in ((0,mm),(1,mk)):
  x=bb
  while x:
   l=x&-x;s=l.bit_length()-1;x^=l
   for d in ((0,1,2,3) if k else fd):
    t=N[s][d]
    if t>=0 and not occ>>t&1:mv.append(([s,t],0,not k and R[t]==pr))
 return mv
def mk_(mm,mk,om,ok,mv):
 p,tk,pro=mv;a=1<<p[0];b=1<<p[-1]
 if mk&a:mk=mk^a|b
 elif pro:mm^=a;mk|=b
 else:mm=mm^a|b
 return om&~tk,ok&~tk,mm,mk
def ev(mm,mk,om,ok,c):
 s=0
 for side,(m,k,cc) in enumerate(((mm,mk,c),(om,ok,1-c))):
  v=0;x=m
  while x:
   l=x&-x;i=l.bit_length()-1;x^=l;r=R[i] if cc==0 else 7-R[i]
   v+=100+(0,1,2,4,6,9,13,0)[r]+(5 if r==0 else 0)+CT[i]
  v+=bin(k).count('1')*140;x=k
  while x:l=x&-x;i=l.bit_length()-1;x^=l;v+=CT[i]*2
  s+=v if side==0 else -v
 n=bin(mm|mk|om|ok).count('1');a=bin(mm).count('1')+1.4*bin(mk).count('1');b=bin(om).count('1')+1.4*bin(ok).count('1')
 s+=(a-b)*(300//(n+2))
 return int(s)
T={}
def srch(mm,mk,om,ok,c,d,al,be,nc,ply):
 global nodes
 nodes+=1
 if nc>=40:return -15 if c==rc else 15
 if nodes>lim:raise KeyError
 ms=gen(mm,mk,om,ok,c)
 if not ms:return -30000+ply
 if d<=0 and not ms[0][1]:return ev(mm,mk,om,ok,c)
 key=(mm,mk,om,ok,c);e=T.get(key);bi=0
 if e:
  ed,ev_,fl,bi=e
  if ed>=d and nc<20:
   if fl==0 or fl==1 and ev_>=be or fl==2 and ev_<=al:return ev_
 if bi>=len(ms):bi=0
 od=sorted(range(len(ms)),key=lambda j:(j!=bi,-H.get((c,ms[j][0][0],ms[j][0][-1]),0)))
 nd=d if len(ms)==1 else d-1
 best=-99999;bj=0;a0=al
 for j in od:
  m=ms[j];x=mk_(mm,mk,om,ok,m)
  v=-srch(*x,1-c,nd,-be,-al,0 if m[1] else nc+1,ply+1)
  if v>best:best=v;bj=j
  if v>al:al=v
  if al>=be:
   if not m[1]:hk=(c,m[0][0],m[0][-1]);H[hk]=H.get(hk,0)+d*d
   break
 T[key]=(d,best,1 if best>=be else 2 if best<=a0 else 0,bj)
 return best
def think(pos,legal,cl):
 global nodes,lim,H,rc
 b,s,nc=pos.split();c=0 if s=='b' else 1;nc=int(nc);rc=c
 bm=bk=wm=wk=0
 for i,ch in enumerate(b):
  if ch=='b':bm|=1<<i
  if ch=='B':bk|=1<<i
  if ch=='w':wm|=1<<i
  if ch=='W':wk|=1<<i
 st=(bm,bk,wm,wk) if c==0 else (wm,wk,bm,bk)
 ms=gen(*st,c);nm=[''.join(sq(i) for i in m[0]) for m in ms]
 if len(ms)==1:return nm[0]
 T.clear();H={};nodes=0;lim=B if cl>90000 else B*cl//150000;best=0
 for d in range(1,60):
  try:
   bv=-99999
   for j in sorted(range(len(ms)),key=lambda j:j!=best):
    x=mk_(*st,ms[j]);v=-srch(*x,1-c,d-1,-99999,-bv,0 if ms[j][1] else nc+1,1)
    if v>bv:bv=v;bj=j
   best=bj
  except KeyError:break
  if abs(bv)>20000 or nodes>lim/2:break
 return nm[best]
while 1:
 g=P('/game',{})
 if g['status']=='done':break
 while g['status']=='your_move':g=P('/move',{'game':g['game'],'move':think(g['position'],g['legal_moves'],g['clock_left_ms'])})
