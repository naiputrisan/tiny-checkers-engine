import os,json,urllib.request as U
M=0xFFFFFFFF;EM=0xF0F0F0F;OM=0xF0F0F0F0;LM=0x11111111;RM=0x88888888
def UL(x):return((x&EM&~LM)<<3|(x&OM)<<4)&M
def UR(x):return((x&EM)<<4|(x&OM&~RM)<<5)&M
def DL(x):return((x&EM&~LM)>>5)|((x&OM)>>4)
def DR(x):return((x&EM)>>4)|((x&OM&~RM)>>3)
AD=(UL,UR,DL,DR);PR=((UL,DR),(UR,DL),(DL,UR),(DR,UL));CR=(0xF0000000,15)
KV=152;A=[];B=[]
for i in range(32):
 r,f=i>>2,i&3;c=(0,1,2,3,3,2,1,0)[2*f+(r&1)];v=(0,2,5,9,14,20,28,0)[r]+2*c+(4 if r==0 else 0)
 A.append(100+v);B.append(KV+v)
A2=A[::-1];B2=B[::-1]
def L(b):return b.bit_length()-1
def ps(x,t):
 s=0
 while x:b=x&-x;s+=t[L(b)];x&=x-1
 return s
def ev(om,ok,fm,fk,side):
 s=ps(om,A)+ps(ok,B)-ps(fm,A2)-ps(fk,B2);e=~(om|ok|fm|fk)&M
 fw,oe=(AD[:2],AD[2:])if side==0 else(AD[2:],AD[:2])
 return s+3*(((fw[0](om|ok)|fw[1](om|ok))&e).bit_count()-((oe[0](fm|fk)|oe[1](fm|fk))&e).bit_count())
def jc(om,ok,fm,fk,p,kg,ds,cr,pa,res):
 occ=om|ok|fm|fk
 for d in ds:
  mid=d(p)&(fm|fk)
  if mid:
   land=d(mid)&~occ&M
   if land:
    nfm,nfk=(fm^mid,fk)if mid&fm else(fm,fk^mid)
    nom,nok=(om,ok^p|land)if kg else(om^p|land,ok)
    np=pa+(L(land),)
    if not kg and land&cr:res.append((np,om^p,ok|land,nfm,nfk,len(np)-1,0))
    else:
     n0=len(res);jc(nom,nok,nfm,nfk,land,kg,ds,cr,np,res)
     if len(res)==n0:res.append((np,nom,nok,nfm,nfk,len(np)-1,0))
def gen(om,ok,fm,fk,side):
 cr=CR[side];fd=(UL,UR)if side==0 else(DL,DR);mp=PR[0:2]if side==0 else PR[2:4]
 em=~(om|ok|fm|fk)&M;res=[]
 def jmp(bb,pr):
  j=0
  for d,di in pr:
   mid=d(bb)&(fm|fk)
   if mid:
    land=d(mid)&em
    if land:j|=di(mid&di(land))
  return j
 jm=jmp(om,mp);jk=jmp(ok,PR)
 if jm|jk:
  for x,kg,ds in((jm,0,fd),(jk,1,AD)):
   while x:
    p=x&-x;x&=x-1;jc(om,ok,fm,fk,p,kg,ds,cr,(L(p),),res)
  return res
 out=[]
 for bb,kg,pr in((om,0,mp),(ok,1,PR)):
  for d,di in pr:
   D=d(bb)&em
   while D:
    t=D&-D;D&=D-1;p=di(t)
    nom,nok,cw=(om,ok^p|t,0)if kg else(om^p,ok|t,1)if t&cr else(om^p|t,ok,0)
    out.append(((L(p),L(t)),nom,nok,fm,fk,0,cw))
 return out
TT={};INF=10**7;MATE=10**6;BUD=24000;nd=0
TO=EOFError
def sr(om,ok,fm,fk,side,dep,al,be,ply,ncp):
 global nd;nd+=1
 if nd>BUD:raise TO
 if ncp>=40:return 0
 if dep<=0:
  mv=gen(om,ok,fm,fk,side)
  if not mv:return -MATE+ply
  if not mv[0][5]:return ev(om,ok,fm,fk,side)
  best=-INF
  for a,b,c,d,e,cp,cw in mv:
   sc=-sr(d,e,b,c,1-side,0,-be,-al,ply+1,0)
   if sc>best:best=sc
   if sc>al:al=sc
   if al>=be:break
  return best
 key=(om,ok,fm,fk,side);ent=TT.get(key);bmv=ent[3]if ent else None
 if ent:
  ed,evl,ef,_=ent
  if ed>=dep:
   if ef==0:return evl
   if ef==1:al=max(al,evl)
   else:be=min(be,evl)
   if al>=be:return evl
 mv=gen(om,ok,fm,fk,side)
 if not mv:return -MATE+ply
 mv.sort(key=lambda m:(m[0]==bmv,m[5],m[6]),reverse=True)
 best=-INF;bst=None;a0=al
 for i,m in enumerate(mv):
  a,b,c,d,e,cp,cw=m;nn=0 if cp else ncp+1
  if i==0:sc=-sr(d,e,b,c,1-side,dep-1,-be,-al,ply+1,nn)
  else:
   sc=-sr(d,e,b,c,1-side,dep-1,-al-1,-al,ply+1,nn)
   if al<sc<be:sc=-sr(d,e,b,c,1-side,dep-1,-be,-al,ply+1,nn)
  if sc>best:best=sc;bst=m
  if sc>al:al=sc
  if al>=be:break
 TT[key]=(dep,best,(best<=a0)*2+(best>=be),bst[0])
 return best
def choose(g):
 global nd
 bd,s2,n2=g['position'].split();side=0 if s2=='b' else 1;ncp=int(n2)
 q=[0,0,0,0]
 for i,ch in enumerate(bd):
  j='bBwW'.find(ch)
  if j+1:q[j]|=1<<i
 bm,bk,wm,wk=q;legal=g['legal_moves']
 if len(legal)==1:return legal[0]
 om,ok,fm,fk=(bm,bk,wm,wk)if side==0 else(wm,wk,bm,bk)
 nd=0;dep=2;bst=gen(om,ok,fm,fk,side)[0][0]
 try:
  while nd<BUD:
   v=sr(om,ok,fm,fk,side,dep,-INF,INF,0,ncp);dep+=1
   e=TT.get((om,ok,fm,fk,side))
   if e:bst=e[3]
   if v>MATE-1000 or nd>BUD//2:break
 except TO:pass
 s=''.join(chr(97+2*(i&3)+((i>>2)&1))+str((i>>2)+1)for i in bst)
 return s if s in legal else legal[0]
E=os.environ['MAKEFUN_ENV_URL']
def post(p,d):return json.load(U.urlopen(E+p,json.dumps(d).encode()))
g=post('/game',{});cur=None
while g['status']!='done':
 if g['status']=='your_move':
  if g['game']!=cur:cur=g['game'];TT.clear()
  g=post('/move',{'game':cur,'move':choose(g)})
 else:g=post('/game',{})
