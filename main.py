import http.client as H,json as J,os,urllib.parse as U
R,E,K,N=range,enumerate,abs,len
SC=[(r,c)for r in R(8)for c in R(8)if(r+c)%2<1]
SN=[chr(97+c)+str(r+1)for r,c in SC];CS={v:i for i,v in E(SC)}
ST=[[[],[],[]]for _ in R(32)];JP=[[[],[],[]]for _ in R(32)]
for i,(r,c)in E(SC):
 for x in(-1,1):
  for y in(-1,1):
   a,b=r+x,c+y
   if 0<=a<8>b>=0:
    n=CS[(a,b)];ST[i][2]+=[n];ST[i][x<0]+=[n];a+=x;b+=y
    if 0<=a<8>b>=0:j=CS[(a,b)];JP[i][2]+=[(n,j)];JP[i][x<0]+=[(n,j)]
PM=[[14,4,6,8,12,20,34,0][r]+6*(1<c<6)+10*(r<1 and c in(2,6))for r,c in SC]
PK=[int(20-4*(K(r-3.5)+K(c-3.5)))for r,c in SC]
CR=(15<<28,15);bc,bl=int.bit_count,int.bit_length
def ps(s):
 b,t,n=s.split();B=[0]*4
 for i,ch in E(b):
  k="bBwW".find(ch)
  if k>=0:B[k]|=1<<i
 return(B[0],B[1],B[2],B[3],0,int(n))if t<'c'else(B[2],B[3],B[0],B[1],1,int(n))
def gj(q,k,s,a,b,c,d,p,o):
 O=a|b|c|d;P=c|d;sb=1<<q;cr=CR[s]
 for m,t in JP[q][2 if k else s]:
  mb,tb=1<<m,1<<t
  if P&mb and not O&tb:
   C,D=c&~mb,d&~mb
   if k:A,B=a,(b^sb)|tb
   else:
    A=a^sb
    if tb&cr:o+=[(C,D,A,b|tb,p+(t,),2)];continue
    A|=tb;B=b
   u=[];gj(t,k,s,A,B,C,D,p+(t,),u)
   o+=u if u else[(C,D,A,B,p+(t,),1)]
def gm(a,b,c,d,s):
 o=[];O=a|b|c|d;cr=CR[s]
 for k,x in((1,b),(0,a)):
  while x:l=x&-x;q=bl(l)-1;gj(q,k,s,a,b,c,d,(q,),o);x^=l
 if o:return o,1
 for k,x in((1,b),(0,a)):
  while x:
   l=x&-x;q=bl(l)-1
   for t in ST[q][2 if k else s]:
    tb=1<<t
    if not O&tb:o+=[(c,d,a,(b^l)|tb,(q,t),0)if k else((c,d,a^l,b|tb,(q,t),3)if tb&cr else(c,d,(a^l)|tb,b,(q,t),0))]
   x^=l
 return o,0
def ev(a,b,c,d,s):
 i,j,k,m=bc(a),bc(b),bc(c),bc(d);x,y=i*100+j*155,k*100+m*155;v=x-y;T=i+j+k+m
 if v:v+=(v*(24-T))>>4
 bm,bk,wm,wk=(a,b,c,d)if s<1 else(c,d,a,b)
 z=16*(wm>0 and bm&10==10)-16*(bm>0 and wm&(5<<28)==5<<28)
 for w,t,g,rv in((bm,PM,1,0),(bk,PK,1,0),(wm,PM,-1,1),(wk,PK,-1,1)):
  while w:l=w&-w;q=bl(l)-1;z+=g*t[31-q if rv else q];w^=l
 v+=z if s<1 else-z
 if T<9 and K(x-y)>99:
  W,L=(b,c|d)if x>y else(d,a|b)
  if W and L:
   ds=0
   while W:
    l=W&-W;r1,c1=SC[bl(l)-1];u=L
    while u:q=u&-u;r2,c2=SC[bl(q)-1];ds+=K(r1-r2)+K(c1-c2);u^=q
    W^=l
   v+=max(0,80-ds*4)*(1 if x>y else-1)
 return v
tt={};nn=lim=ab=0
def S(a,b,c,d,s,np,dp,L,R,pl):
 global nn,ab;nn+=1
 if nn>=lim:ab=1;return 0
 if np>39:return 0
 k=(a,b,c,d,s);e=tt.get(k);tm=e[3]if e else 0
 if e and pl and dp>0 and e[0]>=dp and np<32 and(e[1]<1 or(e[1]==1 and e[2]>=R)or(e[1]==2 and e[2]<=L)):return e[2]
 ms,ic=gm(a,b,c,d,s)
 if not ms:return pl-20000
 if dp<1 and not ic:return ev(a,b,c,d,s)
 if pl and 0<dp<3 and not ic and K(R)<18000 and np<32:
  se=ev(a,b,c,d,s)
  if se-95*dp>=R:return se
 ex=dp>0 and N(ms)<2 and pl<26
 if dp>0 and N(ms)>1:ms.sort(key=lambda m:(m[4]==tm,m[5]>2,m[5]>0,N(m[4])),reverse=1)
 oa=L;bv=-30000;bm=ms[0][4]
 for i,(A,B,C,D,p,f)in E(ms):
  n2=0 if 0<f<3 else np+1;nd=0 if dp<1 else dp-1+ex
  if i<1 or dp<1:v=-S(A,B,C,D,1-s,n2,nd,-R,-L,pl+1)
  else:
   rd=dp>2 and i>2 and not f and not ex
   v=-S(A,B,C,D,1-s,n2,nd-rd,-L-1,-L,pl+1)
   if not ab and v>L and(rd or v<R):v=-S(A,B,C,D,1-s,n2,nd,-R,-L,pl+1)
  if ab:return 0
  if v>bv:
   bv=v;bm=p
   if v>L:
    L=v
    if L>=R:break
 if dp>0 and np<32:
  if N(tt)>9e4:tt.clear()
  tt[k]=(dp,0 if oa<bv<R else(1 if bv>=R else 2),bv,bm)
 return bv
def P(p,lm):
 global nn,lim,ab
 if N(lm)<2:return lm[0]
 a,b,c,d,s,np=ps(p);ms,_=gm(a,b,c,d,s)
 nn=0;lim=65000 if bc(a|b|c|d)<11 else 48000;ab=0;bp=ms[0][4];k=(a,b,c,d,s)
 for dp in R(1,25):
  v=S(a,b,c,d,s,np,dp,-30000,30000,0)
  if ab:break
  e=tt.get(k)
  if e:bp=e[3]
  if v>19000:break
 mv="".join(SN[q]for q in bp);return mv if mv in lm else lm[0]
def rq(p,d):c.request("POST",p,J.dumps(d).encode(),{"content-type":"application/json"});return J.loads(c.getresponse().read().decode())
u=U.urlparse(os.environ["MAKEFUN_ENV_URL"]);s=u.scheme>"http";c=(H.HTTPSConnection if s else H.HTTPConnection)(u.hostname,u.port or(443 if s else 80))
while 1:
 g=rq("/game",{})
 if g["status"]<"e":break
 tt.clear()
 while g["status"]>"x":g=rq("/move",{"game":g["game"],"move":P(g["position"],g["legal_moves"])})
