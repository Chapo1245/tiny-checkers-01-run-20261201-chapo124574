import os,json,urllib.request as u
R=[i>>2 for i in range(32)]
F=[(i&3)*2+((i>>2)&1) for i in range(32)]
def _ix(r,f): return r*4+(f>>1)
JN=[[] for _ in range(32)];JB=[[] for _ in range(32)];JW=[[] for _ in range(32)];SB=[[] for _ in range(32)];SW=[[] for _ in range(32)];SK=[[] for _ in range(32)]
VM=[];VW=[];VK=[]
for s in range(32):
 r,f=R[s],F[s]
 c=6 if 2<=f<=5 else 0
 VM.append(100+4*r+r*r//2+c+(8 if r==0 else 0))
 VW.append(100+4*(7-r)+(7-r)*(7-r)//2+c+(8 if r==7 else 0))
 VK.append(200+c)
 for dr,df in ((1,-1),(1,1),(-1,-1),(-1,1)):
  r2,f2=r+dr,f+df
  if 0<=r2<8 and 0<=f2<8:
   SK[s].append(_ix(r2,f2))
   (SB if dr==1 else SW)[s].append(_ix(r2,f2))
   r3,f3=r+2*dr,f+2*df
   if 0<=r3<8 and 0<=f3<8:
    JN[s].append((_ix(r2,f2),_ix(r3,f3)));(JB if dr==1 else JW)[s].append((_ix(r2,f2),_ix(r3,f3)))
def J(s,a,k,f,g,o,p,kg,t,out):
 z=False
 for m,l in (JN[s] if kg else (JB[s] if t==0 else JW[s])):
  if f>>m&1 and not o>>l&1:
   z=True;nm=a^(1<<s)^(1<<l);nk=k^(1<<s)^(1<<l) if kg else k;nf=f^(1<<m);ng=g^(1<<m) if g>>m&1 else g
   cr=(not kg) and ((t==0 and R[l]==7) or (t==1 and R[l]==0))
   if cr: out.append(p+(l,))
   else: J(l,nm,nk,nf,ng,nm|nf,p+(l,),kg,t,out)
 if not z and len(p)>1: out.append(p)
def G(b,B,w,W,t):
 if t==0: mm,kk,em,ek=b,B,w,W
 else: mm,kk,em,ek=w,W,b,B
 me=mm|kk;fo=em|ek;oc=me|fo;out=[]
 x=me
 while x:
  q=x&-x;s=q.bit_length()-1;x^=q;J(s,me,kk,fo,ek,oc,(s,),(kk>>s)&1,t,out)
 if out: return out
 x=me
 while x:
  q=x&-x;s=q.bit_length()-1;x^=q
  for l in (SK[s] if (kk>>s)&1 else (SB[s] if t==0 else SW[s])):
   if not oc>>l&1: out.append((s,l))
 return out
def A(b,B,w,W,t,p):
 if t==0: mm,kk,em,ek=b,B,w,W
 else: mm,kk,em,ek=w,W,b,B
 kg=(kk>>p[0])&1
 for a,c in zip(p,p[1:]):
  if abs(R[a]-R[c])==2:
   m=_ix((R[a]+R[c])//2,(F[a]+F[c])//2)
   em&=~(1<<m);ek&=~(1<<m)
 mm&=~(1<<p[0]);kk&=~(1<<p[0])
 cr=(not kg) and ((t==0 and R[p[-1]]==7) or (t==1 and R[p[-1]]==0))
 if kg or cr: kk|=1<<p[-1]
 else: mm|=1<<p[-1]
 return (mm,kk,em,ek) if t==0 else (em,ek,mm,kk)
def E(b,B,w,W,t):
 s=0
 for x,v,g in ((b,VM,1),(B,VK,1),(w,VW,-1),(W,VK,-1)):
  while x:
   q=x&-x;i=q.bit_length()-1;x^=q;s+=g*v[i]
 return s if t==0 else -s
TT={};ND=[0];BG=12000
class Out(Exception):pass
def S(b,B,w,W,t,d,al,be,pl):
 ND[0]+=1
 if ND[0]>BG: raise Out
 k=(b,B,w,W,t);e=TT.get(k)
 if e and e[0]>=d:
  if e[2]==0: return e[1]
  if e[2]==1 and e[1]>al: al=e[1]
  elif e[2]==2 and e[1]<be: be=e[1]
  if al>=be: return e[1]
 ms=G(b,B,w,W,t)
 if not ms: return -100000+pl
 if d<=0:
  cp=[m for m in ms if abs(R[m[0]]-R[m[1]])==2]
  if not cp: return E(b,B,w,W,t)
  ms=cp
 ms.sort(key=lambda m:abs(R[m[0]]-R[m[1]])!=2)
 if e and e[3] in ms: ms.remove(e[3]);ms.insert(0,e[3])
 a0=al;bv=-10**9;bm=ms[0]
 for m in ms:
  nb,nB,nw,nW=A(b,B,w,W,t,m)
  v=-S(nb,nB,nw,nW,1-t,d-1,-be,-al,pl+1)
  if v>bv: bv=v;bm=m
  if v>al: al=v
  if al>=be: break
 fl=0
 if bv<=a0: fl=2
 elif bv>=be: fl=1
 TT[k]=(d,bv,fl,bm)
 return bv
def P(b,B,w,W,t,d):
 ms=G(b,B,w,W,t)
 ms.sort(key=lambda m:abs(R[m[0]]-R[m[1]])!=2)
 e=TT.get((b,B,w,W,t))
 if e and e[3] in ms: ms.remove(e[3]);ms.insert(0,e[3])
 bv=-10**9;bm=ms[0];al=-10**9
 for m in ms:
  nb,nB,nw,nW=A(b,B,w,W,t,m)
  v=-S(nb,nB,nw,nW,1-t,d-1,-10**9,-al,1)
  if v>bv: bv=v;bm=m
  if v>al: al=v
 return bm
def C(pos):
 p=pos.split(' ');b=B=w=W=0
 for i,ch in enumerate(p[0]):
  if ch=='b': b|=1<<i
  elif ch=='B': B|=1<<i
  elif ch=='w': w|=1<<i
  elif ch=='W': W|=1<<i
 t=0 if p[1]=='b' else 1
 ms=G(b,B,w,W,t)
 if len(ms)==1: return ms[0]
 bm=ms[0]
 for d in range(1,15):
  ND[0]=0
  try: bm=P(b,B,w,W,t,d)
  except Out: break
 return bm
U=os.environ.get('MAKEFUN_ENV_URL','')
def H(p,o):
 q=u.Request(U+p,data=json.dumps(o).encode())
 with u.urlopen(q) as r: return json.load(r)
def N(m): return ''.join(chr(97+F[s])+str(R[s]+1) for s in m)
def main():
 while True:
  g=H('/game',{})
  if g['status']=='done': return
  while g['status']=='your_move':
   m=C(g['position']);s=N(m)
   if s not in g['legal_moves']: s=g['legal_moves'][0]
   g=H('/move',{'game':g['game'],'move':s})
main()
