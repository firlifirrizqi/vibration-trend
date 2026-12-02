import json,math,os
from statistics import median as M
A="sustained_rise";B="step_stable";C="spike_recovery";D="no_change";E="insufficient_data"
def m(a):
 return M(a) if a else 0.0
def tm(y):
 n=len(y);s=sorted(y);l=s[max(0,n//10)];h=s[min(n-1,9*n//10)]
 if h-l<1e-9:return None
 for _ in range(50):
  d=(l+h)/2;a=[v for v in s if v<=d];b=[v for v in s if v>d]
  if not a or not b:return None
  nl=sum(a)/len(a);nh=sum(b)/len(b)
  if abs(nl-l)<1e-12 and abs(nh-h)<1e-12:l,h=nl,nh;break
  l,h=nl,nh
 d=(l+h)/2;a=[v for v in s if v<=d];b=[v for v in s if v>d]
 if not a or not b:return None
 return d,l,h,b[0]-a[-1]
def sa(t,y):
 n=len(t);r=tm(y)
 if r is None:return list(range(n))
 q,cl,ch,g=r
 if ch-cl<.3 or g<.1:return list(range(n))
 lo=[i for i in range(n) if y[i]<=q];hi=[i for i in range(n) if y[i]>q]
 if len(lo)<3 or len(hi)<max(5,int(.1*n)):return list(range(n))
 u=1;p=0 if y[0]<=q else 1
 for i in range(1,n):
  c=0 if y[i]<=q else 1
  if c!=p:u+=1;p=c
 def mg(x):
  z=[t[i] for i in x]
  return 1e9 if len(z)<2 else m([z[j+1]-z[j] for j in range(len(z)-1)])
 if u>=6 or g>=1.2 or (g>=.7 and mg(lo)/max(mg(hi),1e-9)>=1.5):return hi
 return list(range(n))
def bo(t,y,nb):
 n=len(t);nb=max(2,min(nb,n));k=max(1,n//nb)
 if sum(1 for j in range(1,n) if t[j]-t[j-1]>7.)>nb:return be(t,y,nb)
 o=[];i=0
 while i<n:
  j=i+1
  while j<n and j-i<k and t[j]-t[j-1]<=7.:j+=1
  o.append({"t":m(t[i:j]),"y":m(y[i:j]),"w":j-i,"s":i,"e":j});i=j
 return o
def be(t,y,nb):
 n=len(t);nb=max(2,min(nb,n));o=[]
 for b in range(nb):
  s=b*n//nb;e=(b+1)*n//nb
  if e<=s:continue
  o.append({"t":m(t[s:e]),"y":m(y[s:e]),"w":e-s,"s":s,"e":e})
 return o
def br(t,i):
 if i<=0:return t[0]
 if i>=len(t):return t[-1]
 return (t[i-1]+t[i])*.5
def cf(t,v):
 n=len(t);y=[math.log10(x) for x in v];a=sa(t,y);ta=[t[i] for i in a];ya=[y[i] for i in a];z=len(ta)
 if z<15 or ta[-1]-ta[0]<14 or m(ya)<-.8:return E,None
 bl=bo(ta,ya,max(6,min(30,z//4)));nb=len(bl);Q=[b["y"] for b in bl]
 d2=[abs(Q[i+1]-2*Q[i]+Q[i-1]) for i in range(1,nb-1)]
 sb=max(.02,1.4826*m(d2)/math.sqrt(6))
 t0,t1=ta[0],ta[-1];er=[b["y"] for b in bl if b["t"]<=t0+.15*(t1-t0)]
 L0=m(er) if len(er)>=2 else m(Q[:3]);L2=m([b["y"] for b in bl[-3:]])
 pk=max(range(nb),key=lambda k:Q[k])
 if 1<=pk<=nb-3:
  bf=m(Q[max(0,pk-8):pk]) if pk>=2 else L0;af=Q[pk+5:min(nb,pk+9)];at=m(af) if af else L2;pe=Q[pk]
  rc=[i for i in range(z) if ta[i]>bl[pk]["t"] and ya[i]<bf+.15]
  if len(rc)>=3 and ta[rc[-1]]-ta[rc[0]]>=2 and pe-max(bf,at)>max(.15,3.5*sb) and abs(at-bf)<max(.15,3*sb):
   on=op(ta,ya,bl,pk,bf,pe)
   if on is not None:
    pr=[i for i in range(z) if ta[i]<on];po=[i for i in range(z) if ta[i]>=on]
    el=[i for i in po if ya[i]>bf+.5*(pe-bf)]
    if len(pr)>=6 and len(po)>=7 and ta[pr[-1]]-ta[pr[0]]>=10 and ta[po[-1]]-ta[po[0]]>=14 and len(el)>=3 and ta[el[-1]]-ta[el[0]]>=2:return C,on
 bt=None
 for s in range(2,nb-1):
  pr=m(Q[:s]);po=m(Q[s:]);ls=0.
  for k in range(nb):ls+=bl[k]["w"]*abs(Q[k]-(pr if k<s else po))
  if bt is None or ls<bt[0]:bt=(ls,s,pr,po)
 _,s,pr,po=bt;d=abs(po-pr);se=sb*math.sqrt(1/max(1,s)+1/max(1,nb-s))
 if d/max(se,1e-9)<3.5 or d<.03:return ct(ta,ya,sb)
 Lp=m(Q[s:]);pb=bl[s:];pp=max(b["y"] for b in pb);md=pb[len(pb)//3:2*len(pb)//3] or pb;L1=m([b["y"] for b in md])
 qq=pb[int(.55*len(pb)):int(.75*len(pb))] or pb;ls2=m([b["y"] for b in pb[-2:]])-m([b["y"] for b in qq])
 p2=max(range(s,nb),key=lambda k:Q[k]);r2=[i for i in range(z) if ta[i]>bl[p2]["t"] and ya[i]<L0+.15]
 hr=len(r2)>=3 and ta[r2[-1]]-ta[r2[0]]>=2
 if hr and abs(L2-L0)<max(.06,3*sb) and pp-L0>max(.15,4*sb):sh=C
 elif L2-L1>max(.08,3*sb) or ls2>max(.05,2*sb):sh=A
 else:sh=B
 if sh==C:on=op(ta,ya,bl,p2,L0,pp)
 elif sh==A:on=or_(ta,ya,bl,s,L0,L2)
 else:
  on=os_(ta,ya,bl,s,L0,Lp)
  ob=next((k for k in range(nb) if bl[k]["t"]>=on),nb-1);lo2=L0+max(.06,3*sb);hi2=Lp-.1
  if hi2>lo2:
   for k in range(max(0,ob-2),ob):
    if lo2<bl[k]["y"]<hi2:sh=A;on=or_(ta,ya,bl,s,L0,L2);break
 if on is None:on=br(ta,bl[s]["s"])
 pi=[i for i in range(z) if ta[i]<on];qi=[i for i in range(z) if ta[i]>=on];wk=abs(Lp-L0)<.15
 if len(pi)<6 or len(qi)<7:return ct(ta,ya,sb) if wk else (E,None)
 if ta[pi[-1]]-ta[pi[0]]<10:return ct(ta,ya,sb) if wk else (E,None)
 if ta[qi[-1]]-ta[qi[0]]<14:return ct(ta,ya,sb) if wk else (E,None)
 if sh==C:
  el=[i for i in qi if ya[i]>L0+.5*(pp-L0)]
  if len(el)<3 or ta[el[-1]]-ta[el[0]]<2:return ct(ta,ya,sb)
 if sh==B:
  pw=[ya[i] for i in pi if ta[i]>=on-7];qw=[ya[i] for i in qi if ta[i]<=on+7]
  if len(pw)>=2 and len(qw)>=2 and m(qw)-m(pw)<max(.035,2*sb):return ct(ta,ya,sb)
 return sh,on
def os_(t,y,bl,s,L0,L1):
 nb=len(bl);bt=None
 for b in range(1,nb):
  ls=0.
  for k in range(nb):ls+=bl[k]["w"]*abs(bl[k]["y"]-(L0 if k<b else L1))
  if bt is None or ls<bt[0]:bt=(ls,b)
 b=bt[1];n=len(t);p0=[0.]*(n+1);p1=[0.]*(n+1)
 for i in range(n):p0[i+1]=p0[i]+abs(y[i]-L0);p1[i+1]=p1[i]+abs(y[i]-L1)
 li=bl[max(0,b-1)]["s"];hi=bl[min(nb-1,b+1)]["e"];bk=None
 for k in range(li,hi+1):
  ls=p0[k]+p1[n]-p1[k]
  if bk is None or ls<bk[0]:bk=(ls,k)
 return br(t,bk[1])
def or_(t,y,bl,s,L0,L2):
 fb=be(t,y,max(6,min(30,len(t)//3)));nb=len(fb);FB=[b["y"] for b in fb]
 d2=[abs(FB[i+1]-2*FB[i]+FB[i-1]) for i in range(1,nb-1)];sg=max(.02,1.4826*m(d2)/math.sqrt(6))
 bt=None
 for k in range(2,nb-1):
  pr=m(FB[:k]);po=m(FB[k:]);dd=abs(po-pr);se=sg*math.sqrt(1/max(1,k)+1/max(1,nb-k))
  if bt is None or dd/max(se,1e-9)>bt[0]:bt=(dd/max(se,1e-9),k)
 sf=bt[1];d=max(0.,L2-L0);th=L0+.1*d;st=sf
 for k in range(sf,-1,-1):
  if fb[k]["y"]<=th:st=k;break
 st=max(0,st);tl=fb[-1]["t"];bt=None
 for b in range(st,min(nb-1,sf+2)+1):
  tb=fb[b]["t"];sp=tl-tb;ls=0.
  for k in range(nb):ls+=fb[k]["w"]*abs(fb[k]["y"]-(L0 if k<b else (L0 if sp<=0 else L0+d*(fb[k]["t"]-tb)/sp)))
  if bt is None or ls<bt[0]:bt=(ls,b)
 return br(t,fb[bt[1]]["s"])
def op(t,y,bl,pk,L0,pe):
 nb=len(bl);th=L0+.3*(pe-L0);b0=pk
 for k in range(pk,-1,-1):
  if bl[k]["y"]<=th:b0=k+1;break
 else:b0=0
 lo=bl[max(0,b0-1)]["s"];hi=min(len(t)-5,bl[min(nb-1,b0+1)]["e"])
 for i in range(lo,max(lo,hi)+1):
  if m(y[i:i+5])>th and m(y[i+5:i+10])>th:return br(t,i)
 return br(t,bl[b0]["s"])
def ct(t,y,sg):
 z=len(t);bs=m(y[max(0,z-18):max(0,z-6)]) if z>18 else m(y[:max(1,z-6)]);d=max(.15,4*sg);k=0
 for i in range(z-1,-1,-1):
  if y[i]>bs+d:k+=1
  else:break
 if 2<=k<=5 and z-k-1>=0:
  md=(t[z-k-1]+t[z-k])/2
  if t[-1]-md<7:return E,None
 return D,None
def main():
 a=os.environ.get("MAKEFUN_INPUT_DIR","/input");o=os.environ.get("MAKEFUN_OUTPUT_DIR","/output");os.makedirs(o,exist_ok=True)
 for f in sorted(os.listdir(a)):
  if f.endswith(".in"):
   d=json.load(open(os.path.join(a,f)));l,on=cf(d["timestamps"],d["values"])
   json.dump({"label":l,"onset_time":on},open(os.path.join(o,f[:-3]+".out"),"w"))
main()
