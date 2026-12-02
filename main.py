import json,os,sys,http.client as h
U=os.getenv("MAKEFUN_ENV_URL") or sys.exit(1)
ho,po=U[7:].split(":");F="abcdefgh"
A=[0,2,4,7,11,16,22,0];MP=[0]*32;KP=[0]*32;ST=[-1]*128;JU=[-1]*128;NM=[]
for s in range(32):
 r=s//4;f=(s%4)*2+r%2;NM.append(F[f]+str(r+1));MP[s]=A[r]+3*(2<=r<=5)*(2<=f<=5)-2*(f in(0,7))+(r==0)*(5*(f in(2,6))+3*(f==4));KP[s]=2*(min(f,7-f)+min(r,7-r))-8
 for d,(a,b) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  for z,T in((1,ST),(2,JU)):
   x=r+z*a;y=f+z*b
   if 0<=x<8 and 0<=y<8:T[s*4+d]=x*4+y//2

KV=180;MA=100000;TT={};ND=[0];AB=[0];LM=[0];KIL=[0]*256;HIS=[0]*2048
def cap(p,s,g,d0,d1,o,t,c,cm,ms):
 a=0
 for d in range(d0,d1+1):
  j=JU[s*4+d]
  if j<0 or o>>j&1:continue
  m=ST[s*4+d]
  if not t>>m&1:continue
  a=1;v=c|1<<m;q=p+(j,)
  if not g and cm>>j&1:ms.append((q,v,1))
  else:cap(q,j,g,d0,d1,o&~(1<<m),t&~(1<<m),v,cm,ms)
 if not a and c:ms.append((p,c,0))
def gen(b,w,k,sd):
 us,th=(b,w)if sd==0 else(w,b);o=b|w;cm=(15<<28,15)[sd];ms=[];m=us
 while m:
  l=m&-m;s=l.bit_length()-1;m^=l;g=k>>s&1;d0=0 if g or sd==0 else 2;d1=3 if g else d0+1
  cap((s,),s,g,d0,d1,o^l,th,0,cm,ms)
 if ms:return list(dict.fromkeys(ms))
 m=us
 while m:
  s=(m&-m).bit_length()-1;m&=m-1;g=k>>s&1;d0=0 if g or sd==0 else 2;d1=3 if g else d0+1
  for d in range(d0,d1+1):
   t=ST[s*4+d]
   if t>=0 and not o>>t&1:ms.append(((s,t),0,1 if not g and cm>>t&1 else 0))
 return ms
def ev(b,w,k,sd):
 s=mt=n=0
 for m,sg in((b,1),(w,-1)):
  while m:
   q=(m&-m).bit_length()-1;m&=m-1;n+=1
   z=q if sg>0 else 31-q
   if k>>q&1:s+=sg*(KV+KP[z]);mt+=sg*KV
   else:s+=sg*(100+MP[z]);mt+=sg*100
 v=s+mt*(24-n)//96;return v if sd==0 else -v
def mk(b,w,k,sd,p,c,cr):
 s=p[0];t=p[-1];a=1<<s;z=1<<t
 nk=k&~c
 if sd==0:nb=b^a|z;nw=w&~c
 else:nw=w^a|z;nb=b&~c
 if k&a:nk^=a|z
 elif cr:nk|=z
 return nb,nw,nk
def sr(b,w,k,sd,d,a,be,pl):
 ND[0]+=1
 if ND[0]>LM[0]:AB[0]=1;return 0
 if pl>120:return ev(b,w,k,sd)
 ky=(b,w,k,sd);e=TT.get(ky);tm=None
 if e and e[0]>=d and(e[1]==0 or(e[1]==1 and e[2]>=be)or(e[1]==2 and e[2]<=a)):return e[2]
 if e:tm=e[3]
 mv=gen(b,w,k,sd)
 if not mv:return -MA+pl
 cp=mv[0][1]!=0
 if d<=0 and not cp:return ev(b,w,k,sd)
 def ok(x):
  p,c,cr=x
  if tm and x==tm:return-10**7
  if c:return-(10**6+10*c.bit_count()+30*(c&k).bit_count()+(50 if cr else 0))
  if cr:return-5000
  q=p[0]*32+p[-1]
  return-(4000 if KIL[pl*2]==q else 3000 if KIL[pl*2+1]==q else HIS[sd*1024+q])
 if len(mv)>1:mv.sort(key=ok)
 a0=a;bs=-MA-1;bm=mv[0]
 for x in mv:
  p,c,cr=x;nb,nw,nk=mk(b,w,k,sd,p,c,cr)
  sc=-sr(nb,nw,nk,sd^1,d-1,-be,-a,pl+1)
  if AB[0]:return 0
  if sc>bs:bs=sc;bm=x
  if sc>a:a=sc
  if a>=be:
   if not c and not cr:
    q=p[0]*32+p[-1]
    if KIL[pl*2]!=q:KIL[pl*2+1]=KIL[pl*2];KIL[pl*2]=q
    HIS[sd*1024+q]+=d*d+1
   break
 TT[ky]=(d,0 if bs>a0 and bs<be else 1 if bs>=be else 2,bs,bm)
 return bs
def choose(b,w,k,sd):
 mv=gen(b,w,k,sd)
 if len(mv)==1:return mv[0]
 n=(b|w).bit_count()
 if len(TT)>300000:TT.clear()
 LM[0]=10000 if n>16 else 16000 if n>10 else 30000 if n>6 else 48000
 bs=mv[0];sc=[0]*len(mv);od=list(range(len(mv)))
 for d in range(1,11):
  ND[0]=0;AB[0]=0;al=-MA-1
  for i in od:
   x=mv[i];p,c,cr=x;nb,nw,nk=mk(b,w,k,sd,p,c,cr)
   v=-sr(nb,nw,nk,sd^1,d-1,-MA-1,-al,1)
   if AB[0]:break
   sc[i]=v
   if v>al:al=v
  if AB[0]:break
  od.sort(key=lambda i:-sc[i]);bs=mv[od[0]]
  if sc[od[0]]>=MA-120:break
 return bs
def parse(p):
 b=w=k=0;t=p.split()
 for i,c in enumerate(t[0]):
  if c!='.':
   v=1<<i
   if c in'bB':b|=v
   else:w|=v
   if c.isupper():k|=v
 return b,w,k,t[1]=='w'
H=lambda:h.HTTPConnection(ho,int(po),9)
C=H()
def post(p,bo):
 global C
 for _ in range(2):
  try:
   C.request("POST",p,json.dumps(bo));r=C.getresponse();s=r.read()
   if r.status>=400:raise Exception
   return json.loads(s)
  except:C=H()
 sys.exit(1)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  b,w,k,sd=parse(g["position"])
  mv=choose(b,w,k,sd)
  s="".join(NM[x] for x in mv[0])
  if s not in g["legal_moves"]:
   print("MM",s,file=sys.stderr);s=g["legal_moves"][0]
  g=post("/move",{"game":g["game"],"move":s})
