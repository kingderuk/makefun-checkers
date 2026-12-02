import json,os
from urllib.request import Request,urlopen
U=os.environ["MAKEFUN_ENV_URL"]
F="abcdefgh"
STEP,JUMP,OVER=[],[],{}
for i in range(32):
	r,f=i//4,(i%4)*2+(i//4)%2
	st,ju=[],[]
	for df,dr in((-1,-1),(1,-1),(-1,1),(1,1)):
		a1=(r+dr)*4+(f+df-(r+dr)%2)//2 if 0<=f+df<8 and 0<=r+dr<8 else -1
		a2=(r+2*dr)*4+(f+2*df-(r+2*dr)%2)//2 if 0<=f+2*df<8 and 0<=r+2*dr<8 else -1
		st.append(a1);ju.append((a1,a2) if a1>=0 and a2>=0 else None)
		if a1>=0 and a2>=0:OVER[(i,a2)]=a1
	STEP.append(st);JUMP.append(ju)
MP=[ord(c)-48 for c in "444467768::8<>><@DD@HLLHNRRN0000"]
KP=[ord(c)-48 for c in "0000066006:06:>::>:60:6006600000"]
dirs=lambda p:(2,3)if p==1 else(0,1)if p==-1 else(0,1,2,3)
def cf(B,s,side,path,out):
	p=B[s]
	for d in dirs(p):
		j=JUMP[s][d]
		if j:
			o,l=j
			if B[o]*side<0 and B[l]==0:
				v=B[o]
				B[l],B[o],B[s]=p,0,0
				if abs(p)==1 and l//4==(7 if side>0 else 0):out.append(path+[l])
				else:
					n=len(out)
					cf(B,l,side,path+[l],out)
					if len(out)==n:out.append(path+[l])
				B[s],B[o],B[l]=p,v,0
def gc(B,side):
	out=[]
	for s in range(32):
		if B[s]*side>0:cf(B,s,side,[s],out)
	return out
def gm(B,side):
	c=gc(B,side)
	if c:return c
	out=[]
	for s in range(32):
		p=B[s]
		if p*side>0:
			for d in dirs(p):
				t=STEP[s][d]
				if t>=0 and B[t]==0:out.append([s,t])
	return out
def ap(B,mv):
	B=B[:];p=B[mv[0]];B[mv[0]]=0
	for x,y in zip(mv,mv[1:]):
		if abs(x//4-y//4)==2:B[OVER[(x,y)]]=0
	l=mv[-1]
	if p==1 and l//4==7:p=2
	elif p==-1 and l//4==0:p=-2
	B[l]=p
	return B
def ev(B):
	s=0;tot=0
	for i,p in enumerate(B):
		if p:
			tot+=1
			s+=(100+MP[i])if p==1 else(168+KP[i])if p==2 else-(100+MP[31-i])if p==-1 else-(168+KP[31-i])
	if tot<=14:s+=s*(14-tot)//22
	return s
TT={}
nodes=0
CAP=9000
def ok(B,mv,tm):
	if mv==tm:return 1e7
	if abs(mv[0]//4-mv[-1]//4)==2:
		return 1e6+sum(100 if abs(B[OVER[(x,y)]])==1 else 168 for x,y in zip(mv,mv[1:]))
	if abs(B[mv[0]])==1 and mv[-1]//4 in(0,7):return 900000
	return 0
def qs(B,side,al,be):
	global nodes
	nodes+=1
	caps=gc(B,side)
	if not caps:return side*ev(B)
	best=-1e9
	for mv in caps:
		v=-qs(ap(B,mv),-side,-be,-al)
		if v>best:best=v
		if v>al:al=v
		if al>=be:break
	return best
def se(B,side,depth,al,be,ply):
	global nodes
	nodes+=1
	if nodes>CAP:return side*ev(B)
	key=(tuple(B),side)
	ent=TT.get(key)
	if ent and ent[0]>=depth:
		v,f=divmod(ent[1],4)
		if f==0:return v
		if f==1:al=max(al,v)
		else:be=min(be,v)
		if al>=be:return v
	if depth<=0:
		if gc(B,side):return qs(B,side,al,be)
		return side*ev(B)
	a0=al
	moves=gm(B,side)
	if not moves:return -100000+ply
	moves.sort(key=lambda mv:ok(B,mv,ent[2] if ent else None),reverse=True)
	best,bm=-1e9,moves[0]
	for mv in moves:
		v=-se(ap(B,mv),-side,depth-1,-be,-al,ply+1)
		if v>best:best,bm=v,mv
		if v>al:al=v
		if al>=be:break
	if len(TT)<5e5:TT[key]=(depth,best*4+(0 if a0<best<be else 1 if best>=be else 2),bm)
	return best
def ch(B,side,L):
	global nodes,CAP
	legal={s:[r*4+(f-r%2)//2 for a,b in zip(s[::2],s[1::2])for f,r in[(F.index(a),int(b)-1)]]for s in L}
	mine={tuple(mv) for mv in gm(B,side)}
	cand=[(s,p) for s,p in legal.items() if tuple(p) in mine] or list(legal.items())
	if len(cand)==1:return cand[0][0]
	n=ch.n
	CAP=13000 if n<220 else 9000 if n<480 else 5000
	if ch.t>8e6:CAP=CAP*3//10
	elif ch.t>65e5:CAP=CAP*11//20
	TT.clear()
	bs=cand[0][0];depth=2;tot=0
	while depth<=40:
		nodes=0
		cs,cv,al=bs,-1e18,-1e9
		for s,p in cand:
			v=-se(ap(B,p),-side,depth-1,-1e9,-al,1)
			if v>cv:cv,cs=v,s
			if v>al:al=v
		tot+=nodes
		if nodes<=CAP:bs=cs;depth+=1
		else:break
		if cv>90000:break
	ch.n+=1;ch.t+=tot
	return bs
ch.n=0
ch.t=0
def post(path,body):
	req=Request(U+path,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
	with urlopen(req) as res:return json.load(res)
CH={"b":1,"B":2,"w":-1,"W":-2}
while True:
	g=post("/game",{})
	if g["status"]=="done":break
	side=1 if g["colour"]=="black" else -1
	while g["status"]=="your_move":
		B=[CH.get(c,0) for c in g["position"].split()[0]]
		g=post("/move",{"game":g["game"],"move":ch(B,side,g["legal_moves"])})
