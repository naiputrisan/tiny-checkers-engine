import json,os,sys,urllib.request
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
BUD=10000 # fixed nodes/move: deterministic, ~0.15s avg, well inside clock
D=((1,1),(1,-1),(-1,1),(-1,-1))
TT={}
NC=[0]
class AB(Exception): pass
def post(p,b):
    r=urllib.request.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
    with urllib.request.urlopen(r) as x: return json.load(x)
def cap(b,s,i,path,cp,out):
    r,f=i>>3,i&7; v=b[i]; fnd=False
    for dr,df in D:
        if abs(v)!=2 and dr!=s: continue
        r2,f2=r+dr,f+df; r3,f3=r+2*dr,f+2*df
        if 0<=r3<8 and 0<=f3<8:
            m=r2*8+f2; l=r3*8+f3
            if b[m]*s<0 and b[l]==0:
                fnd=True; q=b[m]; b[m]=0; b[i]=0; b[l]=v
                if (s>0 and r3==7) or (s<0 and r3==0):
                    out.append((tuple(path+[l]),tuple(cp+[m])))
                else:
                    cap(b,s,l,path+[l],cp+[m],out)
                b[l]=0; b[i]=v; b[m]=q
    if not fnd and len(path)>1:
        out.append((tuple(path),tuple(cp)))
def gen(b,s):
    c=[]
    for i,v in enumerate(b):
        if v*s>0: cap(b,s,i,[i],[],c)
    if c: return c
    o=[]
    for i,v in enumerate(b):
        if v*s>0:
            r,f=i>>3,i&7
            for dr,df in D:
                if abs(v)!=2 and dr!=s: continue
                r2,f2=r+dr,f+df
                if 0<=r2<8 and 0<=f2<8 and b[r2*8+f2]==0:
                    o.append(((i,r2*8+f2),()))
    return o
def do(b,mv):
    pth,cp=mv; i=pth[0]; v=b[i]; b[i]=0
    qs=[b[c] for c in cp]
    for c in cp: b[c]=0
    e=pth[-1]; r=e>>3; w=v
    if v==1 and r==7: w=2
    elif v==-1 and r==0: w=-2
    b[e]=w
    return (i,v,qs)
def undo(b,mv,u):
    i,v,qs=u; pth,cp=mv
    b[pth[-1]]=0; b[i]=v
    for c,q in zip(cp,qs): b[c]=q
def ev(b):
    t=0
    for i,v in enumerate(b):
        if v:
            r=i>>3; f=i&7; c=6-abs(2*f-7)
            if v==1: t+=100+r*7+c
            elif v==-1: t-=100+(7-r)*7+c
            elif v==2: t+=165+c+(6-abs(2*r-7))//2
            else: t-=165+c+(6-abs(2*r-7))//2
    return t
def srch(b,s,d,a,be,ply):
    NC[0]+=1
    if NC[0]>BUD: raise AB
    key=(tuple(b),s)
    e=TT.get(key)
    if e and e[0]>=d:
        v=e[1]
        if e[2]==0: return v
        if e[2]==1 and v>=be: return v
        if e[2]==2 and v<=a: return v
    ms=gen(b,s)
    if not ms: return -100000+ply
    caps=ms[0][1]
    if d<=0 and not caps: return ev(b)*s
    # order: captures by victim value then crowns
    def ok(m):
        sc=0
        for c in m[1]: sc+=abs(b[c])
        e2=m[0][-1]>>3
        if (s>0 and e2==7) or (s<0 and e2==0): sc+=3
        return -sc
    ms.sort(key=ok)
    best=-10**9; fl=2
    dd=d-1 if d>0 else 0
    for m in ms:
        u=do(b,m)
        v=-srch(b,-s,dd,-be,-a,ply+1)
        undo(b,m,u)
        if v>best: best=v
        if v>a: a=v; fl=0
        if a>=be: fl=1; break
    TT[key]=(d,best,fl)
    return best
def best(b,s):
    ms=gen(b,s)
    if len(ms)==1: return ms[0]
    NC[0]=0; bm=ms[0]
    try:
        for d in (2,4,6,8,10,12):
            a=-10**9; cur=bm
            for m in ms:
                u=do(b,m)
                v=-srch(b,-s,d-1,-10**9,-a,1)
                undo(b,m,u)
                if v>a: a=v; cur=m
            bm=cur
    except AB:
        pass
    return bm
def parse(pos):
    p=pos.split(); b=[0]*64
    for k,ch in enumerate(p[0]):
        r=k//4; f=(k%4)*2+(r&1); i=r*8+f
        b[i]={'b':1,'B':2,'w':-1,'W':-2}.get(ch,0)
    return b,1 if p[1]=='b' else -1
def sq(i): return chr(97+(i&7))+str((i>>3)+1)
def mstr(m): return ''.join(sq(i) for i in m[0])
while True:
    g=post("/game",{})
    if g["status"]=="done": break
    while g["status"]=="your_move":
        b,s=parse(g["position"])
        mv=mstr(best(b,s))
        if mv not in g["legal_moves"]:
            mv=g["legal_moves"][0]
        g=post("/move",{"game":g["game"],"move":mv})
    print(f"game {g['game']}: {g['outcome']} by {g['reason']}",file=sys.stderr)
print(f"done: {g.get('wins')} won, {g.get('draws')} drawn, {g.get('losses')} lost",file=sys.stderr)
