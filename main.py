import os,json,urllib.request as U
D=((7,-1,1),(9,1,1),(-7,1,-1),(-9,-1,-1))
S=[tuple((s+d,y)for d,x,y in D if 0<=s%8+x<8 and 0<=s//8+y<8)for s in range(64)]
C=[tuple((m,2*m-s,y)for m,y in S[s]if 0<=2*m-s<64 and abs((2*m-s)%8-s%8)==2)for s in range(64)]
NA=0xfefefefefefefefe;NH=0x7f7f7f7f7f7f7f7f
P=b'6nniNPYIPLJE[HBC<OK8kFS:\\LLX@@@@qcmar`q^igkoudjv'
PM=[P[(s//8)*4+min(s%8,7-s%8)]for s in range(64)]
PW=[PM[(7-s//8)*8+s%8]for s in range(64)]
PK=[P[32+min(s//8,7-s//8)*4+min(s%8,7-s%8)]for s in range(64)]
TT={};N=0;BD=20000
M=lambda u,d,e:(((u&NH)<<9|(u&NA)<<7|(d&NH)>>7|(d&NA)>>9)&e).bit_count()
def ev(B,W,K):
 s=0;x=B
 while x:
  l=x&-x;q=l.bit_length()-1;x^=l;s+=PK[q]if K&l else PM[q]
 x=W
 while x:
  l=x&-x;q=l.bit_length()-1;x^=l;s-=PK[q]if K&l else PW[q]
 bk=B&K;wk=W&K;bm=B-bk;wm=W-wk;c=int.bit_count;e=~(B|W)
 s+=5*(M(bm|bk,bk,e)-M(wk,wm|wk,e));t=c(B|W)
 return s+s*(14-t)//30 if t<14 else s
def gen(B,W,K,sd):
 own,opp=(B,W)if sd==0 else(W,B);out=[];fw=1-2*sd;far=7-7*sd;x=own
 while x:
  l=x&-x;s=l.bit_length()-1;x^=l;kg=K&l;st=[(s,own,opp,K,(s,))]
  while st:
   sq,o,p,kk,path=st.pop();fd=0
   for mid,land,dr in C[sq]:
    if(kg or dr==fw)and p>>mid&1 and not(o|p)>>land&1:
     fd=1;o2=(o&~(1<<sq))|(1<<land);p2=p&~(1<<mid)
     k2=kk&~(1<<mid)&~(1<<sq)|(1<<land if kg else 0)
     if not kg and land//8==far:out.append((path+(land,),o2,p2,k2|(1<<land)))
     else:st.append((land,o2,p2,k2,path+(land,)))
   if not fd and len(path)>1:out.append((path,o,p,kk))
 cap=bool(out);x=own
 if not cap:
  occ=B|W
  while x:
   l=x&-x;s=l.bit_length()-1;x^=l;kg=K&l
   for d,dr in S[s]:
    if(kg or dr==fw)and not occ>>d&1:
     k2=K&~l
     if kg or d//8==far:k2|=1<<d
     out.append(((s,d),(own&~l)|(1<<d),opp,k2))
 return([(p,o,q,k)if sd==0 else(p,q,o,k)for p,o,q,k in out],cap)
def sr(B,W,K,sd,dep,a,b,ply,nc):
 global N;N+=1
 if N>BD:raise EOFError
 if nc>=40:return 0
 key=(B,W,K,sd);ent=dep>0 and TT.get(key);ttm=ent and ent[3]
 if ent:
  if ent[0]>=dep:
   if ent[2]==0:return ent[1]
   a,b=(max(a,ent[1]),b)if ent[2]==1 else(a,min(b,ent[1]))
   if a>=b:return ent[1]
 ms,cap=gen(B,W,K,sd)
 if not ms:return-100000+ply
 if dep<=0 and not cap:
  e=ev(B,W,K);v=e if sd==0 else-e
  return a if v<a else b if v>b else v
 if len(ms)>1:ms.sort(key=lambda m:(m[0]==ttm)*10**7+len(m[0])*1000,reverse=True)
 best=-10**9;bm=ms[0][0];a0=a
 for i,(p,x,y,k)in enumerate(ms):
  nc2=0 if cap else nc+1;crown=k>>p[-1]&1 and not K>>p[0]&1
  red=1 if i>=3 and dep>=3 and not cap and not crown else 0
  if i==0:v=-sr(x,y,k,sd^1,dep-1,-b,-a,ply+1,nc2)
  else:
   v=-sr(x,y,k,sd^1,dep-1-red,-a-1,-a,ply+1,nc2)
   if a<v<b:v=-sr(x,y,k,sd^1,dep-1,-b,-a,ply+1,nc2)
  if v>best:best,bm=v,p
  a=max(a,v)
  if a>=b:break
 if dep>0:TT[key]=(dep,best,0 if a0<best<b else 1+(best<b),bm)
 return best
def choose(B,W,K,sd,nc,rating):
 global N,BD
 if len(TT)>5**8:TT.clear()
 ms=gen(B,W,K,sd)[0]
 if len(ms)==1:return ms[0][0]
 BD=(2,4,8,14,22,30)[sum(rating>x for x in(900,1100,1250,1400,1600))]*1000
 pc=(B|W).bit_count();BD=BD*3//(1 if pc<=6 else 2)if pc<=10 else BD
 N=0;best=ms[0][0]
 for dep in range(1,41):
  try:
   cur=None;ca=-10**9
   for p,x,y,k in sorted(ms,key=lambda m:m[0]!=best):
    v=-sr(x,y,k,sd^1,dep-1,-10**9,-ca,1,0 if len(p)>2 or abs(p[1]-p[0])>9 else nc+1)
    if v>ca:ca,cur=v,p
   best=cur
   if N>BD//2:break
  except EOFError:break
 return best
def main():
 url=os.environ["MAKEFUN_ENV_URL"].rstrip("/")
 def post(route,obj):
  with U.urlopen(U.Request(url+route,data=json.dumps(obj).encode(),headers={"Content-Type":"application/json"}))as r:return json.load(r)
 while True:
  g=post("/game",{})
  if g.get("status")=="done":return
  while g.get("status")=="your_move":
   bd,turn,nc=g["position"].split();B=W=K=0
   for i,ch in enumerate(bd):
    r,f=divmod(i,4);sq=1<<(r*8+2*f+(r&1))
    if ch in"bB":B|=sq
    if ch in"wW":W|=sq
    if ch in"BW":K|=sq
   sd=0 if turn=="b"else 1
   p=choose(B,W,K,sd,int(nc),g.get("opponent_rating")or 1200)
   mv="".join("abcdefgh"[s%8]+str(s//8+1)for s in p)
   g=post("/move",{"game":g["game"],"move":mv})
if __name__=="__main__":main()
