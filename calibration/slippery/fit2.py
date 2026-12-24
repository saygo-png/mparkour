from fit import *
import numpy as np
N1=np.array([0.29286816,0.70451635,0.64644022]);A=2.75
def plane(pts):
    M=np.array([[s[2][0],s[2][2],1] for s in pts]);y=np.array([s[2][1] for s in pts])
    c,_,_,_=np.linalg.lstsq(M,y,rcond=None);N=np.array([-c[0],1,-c[1]]);N/=np.linalg.norm(N);return N,c[2],abs(M@c-y).max()
def show(n,N,c,r): print(n,'N',np.round(N,4),'c %.3f'%c,'slope %.2f heading %.2f'%(math.degrees(math.acos(N[1])),math.degrees(math.atan2(N[0],N[2]))),'res %.4f'%r)
g=lambda i,a,b:[s for s in T[i][2] if a<=s[0]<=b]
W=plane(g(4,38,44)+g(5,32,44)+g(9,40,52)+g(8,24,30)); show('wall',*W)
for i,a,b in ((4,38,60),(5,30,60),(9,40,52),(8,22,30)):
    try: show(('wall',i),*plane(g(i,a,b)))
    except Exception as e: print(e)
P2=plane(g(0,40,44)+g(1,36,42)+g(2,32,38)+g(7,70,76)+g(3,34,36)); show('second',*P2)
# velocity-based check of the main fits with keys, A
for A in (2.7,2.75,2.8):
    for i,(a,b) in {4:(18,34),6:(14,18),9:(22,36)}.items():
        ss=g(i,a,b);e=0
        for p,q in zip(ss,ss[1:]):
            v=p[3]
            for _ in (0,1): v=slide(air(v,hd(T[i][1][3]),A),list(N1))
            e=max(e,math.dist(v,q[3]))
        print(A,i,round(e,4))
A=2.75
# the hits on the wall
for i,k in ((4,36),(5,28),(8,20),(9,38)):
    p,q=[s for s in T[i][2] if s[0] in (k,k+2)]; w=T[i][1][3]; wish=hd(w) if w>=0 else None
    print('hit',i,'to',np.round(q[3],3))
    Nw=W[0]
    for hit in (0,1):
      for e in (0,.1,.3):
        v=p[3]
        for t in (0,1):
            v=air(v,wish,A)
            v=slide(v,list(N1 if i!=8 and i!=4 and i!=9 else P2[0]))
            if t>=hit:
                d=dot(v,Nw)
                if d<0: v=[x-(1+(e if t==hit else 0))*d*n for x,n in zip(v,Nw)]
        print('  ',hit,e,np.round(v,3),round(math.dist(v,q[3]),3))
