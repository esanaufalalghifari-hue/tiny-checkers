import json,os,sys,urllib.request as R
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
F="abcdefgh"
def P(p,b):
 q=R.Request(U+p,json.dumps(b).encode(),{"content-type":"application/json"})
 with R.urlopen(q) as r:return json.load(r)
S=[];J=[];N=[]
for i in range(32):
 r=i//4;f=(i%4)*2+r%2;s=[];j=[]
 for dr,df in((1,1),(1,-1),(-1,1),(-1,-1)):
  a=r+dr;b=f+df;s.append(a*4+(b-a%2)//2 if 0<=a<8 and 0<=b<8 and not (a+b)%2 else -1)
  a=r+2*dr;b=f+2*df;j.append(a*4+(b-a%2)//2 if 0<=a<8 and 0<=b<8 and not (a+b)%2 else -1)
 S.append(s);J.append(j);N.append(F[f]+str(r+1))
AD=[2,2,3,4,6,9,13,0];CE=[0,1,2,2,2,2,1,0]
PM=[AD[i//4]+CE[(i%4)*2+(i//4)%2] for i in range(32)]
PK=[8-abs(i//4-3)-abs((i%4)*2+(i//4)%2-4) for i in range(32)]
def G(bm,bk,wm,wk,t):
 mm,mk=(bm,bk) if t else (wm,wk);fo=(wm|wk) if t else (bm|bk);oc=bm|bk|wm|wk;cp=[]
 def jp(c,pth,cm,oc2,kg):
  f=0
  for d in range(4):
   if not kg and (d>1 if t else d<2):continue
   m=S[c][d];l=J[c][d]
   if m>=0 and l>=0 and (fo>>m)&1 and not (cm>>m)&1 and not (oc2>>l)&1:
    f=1
    if not kg and (l//4==7 if t else l//4==0):cp.append((pth+(l,),cm|(1<<m)))
    else:jp(l,pth+(l,),cm|(1<<m),oc2&~(1<<m),kg)
  if not f and len(pth)>1:cp.append((pth,cm))
 p=mm|mk
 while p:
  l=p&-p;s=l.bit_length()-1;p^=l;jp(s,(s,),0,oc&~l,(mk>>s)&1)
 if cp:return cp
 mv=[];p=mm|mk
 while p:
  l=p&-p;s=l.bit_length()-1;p^=l;kg=(mk>>s)&1
  for d in range(4):
   if not kg and (d>1 if t else d<2):continue
   n=S[s][d]
   if n>=0 and not (oc>>n)&1:mv.append(((s,n),0))
 return mv
def A(bm,bk,wm,wk,t,mv):
 pth,cm=mv;s=pth[0];e=pth[-1]
 if t:
  if (bk>>s)&1:bk&=~(1<<s);bk|=1<<e
  else:
   bm&=~(1<<s)
   if e//4==7:bk|=1<<e
   else:bm|=1<<e
  c=cm
  while c:
   l=c&-c;w=l.bit_length()-1;c^=l
   if (wm>>w)&1:wm&=~(1<<w)
   else:wk&=~(1<<w)
 else:
  if (wk>>s)&1:wk&=~(1<<s);wk|=1<<e
  else:
   wm&=~(1<<s)
   if e//4==0:wk|=1<<e
   else:wm|=1<<e
  c=cm
  while c:
   l=c&-c;b=l.bit_length()-1;c^=l
   if (bm>>b)&1:bm&=~(1<<b)
   else:bk&=~(1<<b)
 return bm,bk,wm,wk
def V(bm,bk,wm,wk):
 s=0
 for b,w,p in((bm,100,PM),(bk,KV,PK)):
  while b:
   l=b&-b;s+=w+p[l.bit_length()-1];b^=l
 for b,w,p in((wm,100,PM),(wk,KV,PK)):
  while b:
   l=b&-b;s-=w+p[32-l.bit_length()];b^=l
 return s
TT={};CNT=[0];KV=130;KL={}
class Z(Exception):pass
def Q(bm,bk,wm,wk,t,a,b,pl):
 CNT[0]+=1
 if CNT[0]>BUD:raise Z
 v=V(bm,bk,wm,wk)*(1 if t else -1)
 if v>=b:return b
 if v>a:a=v
 if pl>12:return a
 mv=G(bm,bk,wm,wk,t)
 if not mv:return -100000
 if not mv[0][1]:return a
 mv.sort(key=lambda m:-m[1].bit_count())
 for m in mv:
  v=-Q(*A(bm,bk,wm,wk,t,m),not t,-b,-a,pl+1)
  if v>=b:return b
  if v>a:a=v
 return a
def X(bm,bk,wm,wk,t,d,a,b,pl):
 CNT[0]+=1
 if CNT[0]>BUD:raise Z
 if d<=0:return Q(bm,bk,wm,wk,t,a,b,0)
 k=(bm,bk,wm,wk,t);e=TT.get(k)
 mv=G(bm,bk,wm,wk,t)
 if not mv:return -100000+pl
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>=b:return b
  if e[2]==2 and e[1]<=a:return a
 bm0=e[3] if e else None
 mv.sort(key=lambda m:(m!=bm0,m!=KL.get(pl),-m[1].bit_count()))
 f=2;bs=None
 for m in mv:
  v=-X(*A(bm,bk,wm,wk,t,m),not t,d-1,-b,-a,pl+1)
  if v>=b:
   if not m[1]:KL[pl]=m
   TT[k]=(d,v,1,m);return b
  if v>a:a=v;f=0;bs=m
  elif bs is None:bs=m
 TT[k]=(d,a,f,bs)
 return a
def K(bm,bk,wm,wk,t):
 global BUD;BUD=20000 if (bm|bk|wm|wk).bit_count()>11 else 35000
 mv=G(bm,bk,wm,wk,t)
 if len(mv)==1:return mv[0]
 if len(TT)>200000:TT.clear()
 CNT[0]=0;bs=mv[0]
 mv.sort(key=lambda m:-m[1].bit_count())
 for d in range(2,21):
  try:
   al=-10**9;nb=None
   for m in mv:
    v=-X(*A(bm,bk,wm,wk,t,m),not t,d-1,-10**9,-al,1)
    if v>al:al=v;nb=m
   bs=nb;mv.sort(key=lambda m:m!=bs)
  except Z:break
 return bs
if __name__=='__main__':
 while True:
  g=P('/game',{})
  if g['status']=='done':break
  while g['status']=='your_move':
   p=g['position'].split();bm=bk=wm=wk=0
   for i,ch in enumerate(p[0]):
    if ch=='b':bm|=1<<i
    elif ch=='B':bk|=1<<i
    elif ch=='w':wm|=1<<i
    elif ch=='W':wk|=1<<i
   mv=K(bm,bk,wm,wk,p[1]=='b')
   g=P('/move',{'game':g['game'],'move':''.join(N[s] for s in mv[0])})
