import re,math
num=lambda l:[float(x) for x in re.findall(r'-?\d+\.?\d*',l)]
def load(f):
    H={};T=[];names=open('trials.txt').read().split('\n');dh=0;n=None
    for l in open(f):
        l=l[l.index(']')+1:].strip()
        if '*' in l: continue
        v=num(l)
        if l.startswith('ray'):
            i=int(v[0])
            for k in range(3): H[(i%100-15+k,i//100-15)]=v[1+3*k:4+3*k]
        elif l.startswith('downhill'): dh=v[0]
        elif l.startswith('spot'): n=[x/1000 for x in v[3:6]]; spot=[x/100 for x in v[:3]]
        elif l.startswith('trial'): T.append((names[len(T)],v[1:],[]))
        elif l.startswith('s '):
            k=int(v[0]); T[-1][2].append((k//1024*2,k%1024,[x/100 for x in v[1:4]],[x/100 for x in v[4:7]]))
    return H,T,dh,n,spot
