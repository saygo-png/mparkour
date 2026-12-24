from fit2 import *
import sys
W9=plane(g(9,40,52)); 
f=open('roof.txt','w')
for N,c in ((N1,.14717577),(P2[0],P2[1]),(W9[0],W9[1])): f.write('plane %f %f %f %f\n'%(-N[0],N[1],-N[2],N[1]*c+.5*N[1]-.5))
# from when, for how long: until the player leaves the faces that are known
for i,(a,b) in {0:(0,44),1:(0,42),2:(2,38),3:(8,36),4:(2,56),5:(8,50),7:(8,76),8:(8,30),9:(8,52),10:(0,20),6:(2,20)}.items():
    w=T[i][1][3]; ss=g(i,a,b)
    f.write('trial %d %f\n'%(i,(dh+w) if w>=0 else 999))
    for s in ss: f.write('s %d %f %f %f %f %f %f\n'%((s[0],-s[2][0],s[2][1],-s[2][2],-s[3][0],s[3][1],-s[3][2])))
