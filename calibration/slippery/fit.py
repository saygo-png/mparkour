from load import *
import sys
H,T,dh,n,spot=load('log-1.txt')
G=17.5;dt=.016;RUN=5.5
sub=lambda a,b:[x-y for x,y in zip(a,b)]
dot=lambda a,b:sum(x*y for x,y in zip(a,b))
hd=lambda ang:(math.sin(math.radians(dh+ang)),math.cos(math.radians(dh+ang)))
def air(v,wish,A,top=30,drain=True):
    h=[v[0],v[2]];s=math.hypot(*h)
    if s>RUN and drain: k=1-1.925*dt*(s-RUN)/s; h=[h[0]*k,h[1]*k]; s*=k
    if wish and A>0:
        f=max(RUN,s); t=[f*wish[0]-h[0],f*wish[1]-h[1]];m=math.hypot(*t)
        k=min(1,A*dt/m) if m else 0
        tu=[h[0]+k*t[0],h[1]+k*t[1]]
        if h[0]*wish[0]+h[1]*wish[1]<=0: h=tu
        else:
            m=math.hypot(*tu); s2=min(f,s+A*dt); h=[tu[0]/m*s2,tu[1]/m*s2]
    y=v[1]-G*dt
    if v[1]<=0: y+=min(math.sqrt(dot(v,v)),G*(v[1]/top)**2*dt)
    return [h[0],y,h[1]]
def slide(v,N):
    d=dot(v,N); return [x-d*k for x,k in zip(v,N)] if d<0 else v
if __name__=='__main__':
    # fit the main plane from steady slides without keys (trial 7, 20..66)
    import itertools
    pts=[]
    for i,(a,b) in {0:(12,38),1:(10,34),2:(26,30),4:(18,34),5:(20,28),7:(12,68),9:(22,36),6:(14,18),10:(14,16)}.items():
        pts+=[(i,s) for s in T[i][2] if a<=s[0]<=b]
    # least squares y=a x+b z+c
    import numpy as np
    M=np.array([[s[2][0],s[2][2],1] for _,s in pts]);y=np.array([s[2][1] for _,s in pts])
    c,r,_,_=np.linalg.lstsq(M,y,rcond=None); res=M@c-y
    N=np.array([-c[0],1,-c[1]]);N/=np.linalg.norm(N);print('plane',c,'N',N,'slope',math.degrees(math.acos(N[1])),'heading',math.degrees(math.atan2(N[0],N[2])),'max res',abs(res).max())
    for i in sorted({i for i,_ in pts}): print(i,T[i][0],np.round(res[[k for k,(j,_) in enumerate(pts) if j==i]],4))
    N=list(N)
    for A in (0,1,1.5,1.925,2.2,2.4,2.6,3,4,19.25):
        out=[]
        for i,(name,v,s) in enumerate(T):
            w=v[3]; wish=hd(w) if w>=0 else None
            ss=[q for j,q in pts if j==i];e=0
            if not ss: continue
            for a,b in zip(ss,ss[1:]):
                q=a[3]
                for _ in (0,1): q=slide(air(q,wish,A),N)
                e=max(e,math.dist(q,b[3]))
            out.append((i,round(e,4)))
        print(A,out)
