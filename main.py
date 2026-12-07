import json,os,urllib.request as u
B,W=0,1
M=10**5
S=[];J=[];T=[]
for s in range(32):
 r,f=s//4,2*(s%4)+(s//4&1)
 for dr in(1,-1):
  for df in(1,-1):
   a,b=r+dr,f+df;v=a*4+(b>>1)
   S.append(v if 0<=a<8 and 0<=b<8 else-1)
   c,e=r+2*dr,f+2*df
   J.append(c*4+(e>>1)if 0<=c<8 and 0<=e<8 else-1);T.append(v)
C=((15<<28),15)
VM=list(b"blimcdecdgifgjjhjmmkoqqmrtttdddc")
VK=[76+ord(c)for c in "06946<936<=9<@=99>?<:><65:;65860"]
PP=VM+VM[::-1]+VK+VK[::-1]
def f(b,w,k):
 v=0
 for q in range(32):
  if b>>q&1:v+=PP[q+64*(k>>q&1)]
  elif w>>q&1:v-=PP[q+32+64*(k>>q&1)]
 return v
def m(c):
 s=[]
 while c>1:
  q=c&31;s.append(chr(97+2*(q%4)+(q//4&1))+str(q//4+1));c>>=5
 return "".join(s[::-1])
def p(x,k,s):
 while x:
  l=x&-x;q=l.bit_length()-1;x^=l
  r=k>>q&1;yield q,r,range(4)if r else(2*s,2*s+1)
def j(q,a,k,d,o,h,n,c,O,s,t):
 z=0
 for i in d:
  l=J[q*4+i]
  if l<0 or o>>l&1:continue
  m=T[q*4+i]
  if not h>>m&1:continue
  z=1;e=n|(1<<m);r=c*32+l
  if not k and C[s]>>l&1:O.append(a|(l<<5)|(1<<10)|(e<<11)|((t+1)<<43)|(r<<49))
  else:j(l,a,k,d,o&~(1<<m),h&~(1<<m),e,r,O,s,t+1)
 if not z and n:O.append(a|(q<<5)|(n<<11)|(t<<43)|(c<<49))
def l(b,w,k,s):
 u,h=(b,w)if s==B else(w,b);o=b|w;z=0
 for q,r,d in p(u,k,s):
  for i in d:
   t=J[q*4+i]
   if t>=0 and not o>>t&1 and h>>T[q*4+i]&1:return-1
   v=S[q*4+i]
   if v>=0 and not o>>v&1:z+=1
 return z
def G(b,w,k,s):
 u,h=(b,w)if s==B else(w,b);o=b|w;O=[]
 for q,r,d in p(u,k,s):
  j(q,q,r,d,o^(1<<q),h,0,32+q,O,s,0)
 if O:return O
 for q,r,d in p(u,k,s):
  for i in d:
   v=S[q*4+i]
   if v>=0 and not o>>v&1:
    c=1 if not r and C[s]>>v&1 else 0
    O.append(q|(v<<5)|(c<<10)|(((32+q)*32+v)<<49))
 return O
T2={};K=[0]*64
n=0;X=0
def d(P,mv,ev):
 b,w,k,s=P
 f1=mv&31;t=mv>>5&31;c=mv>>11&(1<<32)-1;r=mv>>10&1;e=k>>f1&1;g=1-2*s
 u=(1<<f1)|(1<<t)
 if s==B:b^=u;w&=~c
 else:w^=u;b&=~c
 ev+=g*(PP[t+32*s+64*(e or r)]-PP[f1+32*s+64*e])
 z=k&c;k&=~c
 while c:
  l=c&-c;q=l.bit_length()-1;c^=l
  ev+=g*PP[q+32*(1-s)+64*(z>>q&1)]
 if r:k|=1<<t
 elif e:k^=(1<<f1)|(1<<t)
 return(b,w,k,s^1),ev
def A(P,q,y,h,e,al,be,ev):
 global n,X
 b,w,k,s=P
 n+=1
 if n>20000:X=1;return 0
 if q>=40 or y>=400:return 0
 z=b|w<<32|k<<64|s<<96|q<<97
 E=T2.get(z);tm=0
 if E and E[0]>=e:
  c,fl,tm=E[1:]
  if fl==1 or(fl==2 and c>=be)or(fl==3 and c<=al):return c
 if e<=0:
  c=l(b,w,k,s)
  if c==0:return-M+h
  if c>0:
   x=ev+(100*(b.bit_count()-w.bit_count())+30*((b&k).bit_count()-(w&k).bit_count()))*(24-(b|w).bit_count())//96
   return(x if s==B else-x)+4+2*c
 V=G(b,w,k,s)
 if not V:return-M+h
 O=sorted([((1<<30)if mv==tm else((c:=mv>>43&15)and(1<<28)+c*16+((mv>>47)&3)*8 or(1<<24)*(mv&1023==K[h])),mv)for mv in V],reverse=True)
 a0=al;bs=-M-1;bm=0
 for kk in O:
  mv=kk[1];P2,ev2=d(P,mv,ev);q2=0 if mv>>43&15 else q+1
  sc=-A(P2,q2,y+1,h+1,e-1,-al-1,-al,ev2)
  if bm==0 or al<sc<be:sc=-A(P2,q2,y+1,h+1,e-1,-be,-al,ev2)
  if X:return 0
  if sc>bs:bs=sc;bm=mv
  if sc>al:al=sc
  if al>=be:
   if not mv>>43&15:K[h]=mv&1023
   break
 fl=3 if bs<=a0 else 2 if bs>=be else 1
 T2[z]=(e,bs,fl,bm)
 return bs
def R(b,w,k,s,q,g):
 global n,X
 V=G(b,w,k,s)
 if len(V)==1:return m(V[0]>>49)
 C=[mv for mv in V if m(mv>>49)in g["legal_moves"]]
 if not C:return g["legal_moves"][0]
 n=0;X=0;T2.clear();P=(b,w,k,s);ev0=f(b,w,k)
 O=[(0,mv)for mv in C];bs=O[0][1];e=1
 while e<=64:
  al=-M-1;N2=[]
  for _,mv in O:
   P2,ev2=d(P,mv,ev0);q2=0 if mv>>43&15 else q+1
   sc=-A(P2,q2,g['plies']+1,1,e-1,-M-1,-al,ev2)
   if X:break
   N2.append((sc,mv))
   if sc>al:al=sc
  if X:break
  N2.sort(reverse=True);O=N2;bs=O[0][1]
  if O[0][0]>=M-99:break
  e+=1
 return m(bs>>49)
def U(z):
 a,t,q=z.split();b=w=k=0
 for i,ch in enumerate(a):
  b|=(ch in"bB")<<i;w|=(ch in"wW")<<i;k|=(ch in"BW")<<i
 return b,w,k,B if t=="b" else W,int(q)
V=os.environ["MAKEFUN_ENV_URL"]
def o(pa,bo):
 r=u.Request(V+pa,data=json.dumps(bo).encode(),headers={"content-type":"application/json"})
 with u.urlopen(r)as x:return json.load(x)
while(g:=o("/game",{}))["status"]!="done":
 while g["status"]=="your_move":
  b,w,k,s,q=U(g["position"]);g=o("/move",{"game":g["game"],"move":R(b,w,k,s,q,g)})
