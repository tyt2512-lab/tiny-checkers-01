import json as j,os,sys,urllib.request as u
E=os.getenv("MAKEFUN_ENV_URL") or sys.exit(1)
DL=(3,4,-5,-4,4,5,-4,-3);DR=(1,1,-1,-1)
ST=[-1]*128;JU=[-1]*128
for s in range(32):
 for d in range(4):
  t=s+DL[(s>>2&1)*4+d]
  if 0<=t<32 and(t>>2)-(s>>2)==DR[d]:ST[s*4+d]=t
  t=s+8*DR[d]+2*(d%2)-1
  if 0<=t<32 and(t>>2)-(s>>2)==2*DR[d]:JU[s*4+d]=t
CM=[4026531840,15]
MP=[0]*32;KP=[0]*32;AV=[0,1,3,6,10,15,22,0]
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1);v=AV[r]
 if 1<r<6 and 1<f<6:v+=3
 if f%7<1:v-=1
 if r==0:v+=6 if f%4==2 else 3*(f==4)
 MP[s]=v;KP[s]=2*(min(f,7-f)+min(r,7-r))-6
def sq(n):return(int(n[1])-1)*4+((ord(n[0])-97)>>1)
def jp(a,s,k,f,l,oc,th,tk,cm,o):
 an=False
 for d in range(f,l+1):
  x=JU[a*4+d]
  if x<0 or oc>>x&1:continue
  m=ST[a*4+d]
  if not th>>m&1:continue
  an=True;t=tk|1<<m
  if not k and cm>>x&1:o.append((s,x,t,1))
  else:jp(x,s,k,f,l,oc&~(1<<m),th&~(1<<m),t,cm,o)
 if not an and tk:o.append((s,a,tk,0))
def gn(B,W,K,s):
 us=(B,W)[s];th=(W,B)[s];oc=B|W;o=[]
 p=us
 while p:
  b=p&-p;q=b.bit_length()-1;p^=b;k=K>>q&1
  jp(q,q,k,2*s*(1-k),3 if k else 2*s+1,oc&~b,th,0,CM[s],o)
 if o:return o
 p=us
 while p:
  b=p&-p;q=b.bit_length()-1;p^=b;k=K>>q&1
  for d in range(2*s*(1-k),4 if k else 2*s+2):
   t=ST[q*4+d]
   if t>=0 and not oc>>t&1:o.append((q,t,0,1 if not k and CM[s]>>t&1 else 0))
 return o
def ev(B,W,K,s):
 m=0;p=0;x=B
 while x:
  b=x&-x;q=b.bit_length()-1;x^=b
  if K>>q&1:m+=130;p+=KP[q]
  else:m+=100;p+=MP[q]
 x=W
 while x:
  b=x&-x;q=b.bit_length()-1;x^=b
  if K>>q&1:m-=130;p-=KP[31-q]
  else:m-=100;p-=MP[31-q]
 v=m+p+m*(24-(B|W).bit_count())//64
 return v*(1-2*s)
T={};HI=[0]*2048;N=[0];LM=[0]
class AB(Exception):pass
def mk(B,W,K,s,m,q):
 f,t,c,cr=m[:4];wk=K>>f&1
 if s==0:B2=B^(1<<f)|(1<<t);W2=W&~c
 else:W2=W^(1<<f)|(1<<t);B2=B&~c
 K2=K&~c
 if wk:K2^=(1<<f)|(1<<t)
 elif cr:K2|=1<<t
 return B2,W2,K2,0 if c else q+1
def ng(B,W,K,s,d,a,b,pl,q,gp):
 N[0]+=1
 if N[0]>=LM[0]>0:raise AB
 if q>=40 or gp>=400:return 0
 ms=gn(B,W,K,s)
 if not ms:return -100000+pl
 if pl>119 or d<1 and not ms[0][2]:return ev(B,W,K,s)
 cp=400-gp;cp=cp*(cp<128)
 key=(B,W,K,s,q,cp);e=T.get(key);tm=None
 if e and e[1]>=d:
  if e[2]==0 or e[2]==1 and e[0]>=b or e[2]==2 and e[0]<=a:return e[0]
  tm=e[3]
 def ky(m):
  if m==tm:return 1<<30
  f,t,c,cr=m
  if c:return(1<<29)+(c.bit_count()*4+(c&K).bit_count())*2+cr
  if cr:return 1<<28
  return HI[s*1024+(f|(t<<5))]
 ms.sort(key=ky,reverse=True)
 bs=-100001;bm=ms[0];a0=a
 for m in ms:
  B2,W2,K2,q2=mk(B,W,K,s,m,q)
  sc=-ng(B2,W2,K2,1-s,d-1,-b,-a,pl+1,q2,gp+1)
  if sc>bs:bs=sc;bm=m
  if sc>a:a=sc
  if a>=b:
   if m[2]==m[3]==0:HI[s*1024+(m[0]|(m[1]<<5))]+=d*d+1
   break
 T[key]=(bs,d,2 if bs<=a0 else 1 if bs>=b else 0,bm)
 return bs
def post(p,b):
 try:
  with u.urlopen(u.Request(E+p,data=j.dumps(b).encode(),headers={"content-type":"application/json"})) as x:return j.load(x)
 except Exception as e:sys.exit(e)
def ch(pos,legal,pl):
 B=W=K=0;f0=pos.split()
 for i,c in enumerate(f0[0]):
  if c!='.':
   if c in 'bB':B|=1<<i
   else:W|=1<<i
   if c.isupper():K|=1<<i
 s=f0[1]=='w';q=int(f0[2]);lm=[]
 for mv in legal:
  sqs=[sq(mv[i:i+2]) for i in range(0,len(mv),2)];f=sqs[0];t=sqs[-1];c=0
  for a,b2 in zip(sqs,sqs[1:]):
   if(b2>>2)-(a>>2)in(2,-2):c|=1<<[ST[a*4+d]for d in range(4)if JU[a*4+d]==b2][0]
  lm.append((f,t,c,not(K>>f&1)and CM[s]>>t&1,mv))
 if len(lm)==1:return legal[0]
 if len(T)>262144:T.clear()
 N[0]=0;od=lm[:];bs=lm[0]
 for d in range(1,17):
  LM[0]=14000*(d>1)
  try:
   al=-100001;scs={}
   for m in od:
    B2,W2,K2,q2=mk(B,W,K,s,m,q)
    sc=-ng(B2,W2,K2,1-s,d-1,-100001,-al,1,q2,pl+1)
    scs[m]=sc
    if sc>al:al=sc
   od.sort(key=scs.get,reverse=True);bs=od[0]
   if al>=99880:break
  except AB:break
 return bs[4]
while 1:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=post("/move",{"game":g["game"],"move":ch(g["position"],g["legal_moves"],g["plies"])})
