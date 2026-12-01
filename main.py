import json,os,urllib.request as R
S=[];J=[];Z=[0]*1024;Y=[(0,1),(0,1,2,3),(2,3),(0,1,2,3)]
for i in range(32):
 r=i//4;f=i%4*2+(r&1);s=[];j=[]
 for k,(d,e) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  a,b=r+d,f+e
  if 0<=a<8 and 0<=b<8:
   t=a*4+(b-(a&1))//2;s.append((t,k));c,g=r+2*d,f+2*e
   if 0<=c<8 and 0<=g<8:l=c*4+(g-(c&1))//2;j.append((t,l,k));Z[i*32+l]=t
 S.append(s);J.append(j)
def D(b,w,s,p,q,d,o):
 f=0;cr=7 if w==0 else 0
 for m,l,dr in J[s]:
  if dr in d:
   v=b[m]
   if v and (v<3)!=(w==0) and not b[l]:
    f=1;b[m]=0;b[l]=p;q.append(l)
    if p&1 and l//4==cr:o.append(tuple(q))
    else:D(b,w,l,p,q,d,o)
    q.pop();b[l]=0;b[m]=v
 if not f and len(q)>1:o.append(tuple(q))
def moves(b,w,q=0):
 c=[];o=[]
 for s in range(32):
  p=b[s]
  if p and (p<3)==(w==0):
   d=Y[p-1];b[s]=0;D(b,w,s,p,[s],d,c);b[s]=p
   if not q:
    for t,dr in S[s]:
     if dr in d and not b[t]:o.append((s,t))
 return c or o
def ap(b,w,m):
 p=b[m[0]];b[m[0]]=0;t=[]
 for a,c in zip(m,m[1:]):
  if abs(a//4-c//4)==2:q=Z[a*32+c];t.append((q,b[q]));b[q]=0
 b[m[-1]]=p+1 if p&1 and m[-1]//4==(7 if w==0 else 0) else p
 return t,p
def un(b,m,u):
 t,p=u;b[m[-1]]=0
 for q,v in t:b[q]=v
 b[m[0]]=p
MR=[0,4,8,12,18,26,36,0];FC=[0,2,3,3,3,3,2,0]
def ev(b):
 m=p=n=0
 for s in range(32):
  v=b[s]
  if v:
   n+=1;r=s//4;f=(s%4)*2+(r&1);a=(MR[r] if v<3 else MR[7-r])+FC[f];c=FC[f]+(4 if 2<=r<=5 else 0);g=1-2*(v>2);m+=g*(100 if v&1 else 140);p+=g*(a if v&1 else c)
 return m*(1+(24-n)/48)+p
M=10**5;T={};K={}
class A(Exception):pass
def rt(b,w,lg):
 global N
 if len(lg)==1:return lg[0]
 N=0;bv=lg[0];d=1
 try:
  while d<=20 and N<L:
   al=-M;bs=-M-1;bm=None
   for mv in O(b,w,lg,bv,0):
    u=ap(b,w,mv)
    try:sc=-nx(b,1-w,d-1,-M,-al,1)
    finally:un(b,mv,u)
    if sc>bs:bs,bm=sc,mv
    al=max(al,sc)
   if bm:bv=bm
   d+=1
 except A:pass
 return bv
def nx(b,w,d,al,be,pl):
 global N
 N+=1
 if N>L:raise A()
 if d<=0:return qs(b,w,al,be)
 ky=(bytes(b),w,d);e=T.get(ky)
 if e and (e[0]==0 or e[0]==1 and e[1]>=be or e[0]==-1 and e[1]<=al):return e[1]
 ms=moves(b,w)
 if not ms:return -M+pl
 tm=e[2] if e else None;oa=al;bs=-M-1;bm=None
 for ix,mv in enumerate(O(b,w,ms,tm,pl)):
  u=ap(b,w,mv)
  try:
   if ix==0:sc=-nx(b,1-w,d-1,-be,-al,pl+1)
   else:
    rd=d-2 if d>=3 and ix>=3 and len(mv)==2 and mv[0]//4-mv[1]//4 in(-1,1) else d-1
    sc=-nx(b,1-w,rd,-al-1,-al,pl+1)
    if sc>al:sc=-nx(b,1-w,d-1,-be,-al,pl+1)
  finally:un(b,mv,u)
  if sc>bs:bs,bm=sc,mv
  if sc>al:
   al=sc
   if al>=be:
    if len(mv)==2:k=K.setdefault(pl,[]);k.insert(0,mv);del k[2:]
    break
 if len(T)>200000:T.clear()
 T[ky]=(-1 if bs<=oa else 1 if bs>=be else 0,bs,bm)
 return bs
def qs(b,w,al,be):
 global N
 N+=1
 if N>L:raise A()
 st=ev(b) if w==0 else -ev(b)
 if st>=be:return be
 al=max(al,st)
 for mv in moves(b,w,1):
  u=ap(b,w,mv)
  try:sc=-qs(b,1-w,-be,-al)
  finally:un(b,mv,u)
  if sc>al:
   al=sc
   if al>=be:break
 return al
def O(b,w,ms,tm,pl):
 return sorted(ms,key=lambda mv:-(100000*(mv==tm)+(1000*(len(mv)-1) if len(mv)>2 or abs(mv[0]//4-mv[1]//4)==2 else 0)+(500 if b[mv[0]]&1 and mv[-1]//4==(7 if w==0 else 0) else 0)+(400 if len(mv)==2 and mv in K.get(pl,()) else 0)))
def parse(t):
 q,sd,_=t.split();return ['.bBwW'.index(c) for c in q],0 if sd=='b' else 1
def nm(i):return 'abcdefgh'[(i%4)*2+((i//4)&1)]+str(i//4+1)
NM={nm(i):i for i in range(32)}
def mt(mv):return ''.join(nm(x) for x in mv)
def post(u,p,y):
 with R.urlopen(u+p,json.dumps(y).encode(),timeout=30) as r:return json.load(r)
def bud(g):
 r=g.get('opponent_rating') or 0;return (6000,20000,40000)[(r>700)+(r>1100)]
def run():
 global L
 u=os.environ['MAKEFUN_ENV_URL']
 while True:
  g=post(u,'/game',{})
  if g.get('status')=='done':return
  n=g['game']
  if g.get('plies',0)==3:T.clear();K.clear()
  while g.get('status')=='your_move':
   b,w=parse(g['position'])
   lg=moves(b,w);el=g.get('legal_moves') or []
   if el and set(map(mt,lg))!=set(el):lg=[tuple(NM[t[i:i+2]] for i in range(0,len(t),2)) for t in el]
   L=bud(g)
   g=post(u,'/move',{'game':n,'move':mt(rt(b,w,lg))})
if __name__=='__main__':run()
