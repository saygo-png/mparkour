N=-1
T=[]
def t(name,left=0,up=1.0,down=0,push=(0,0),ticks=100,walk=N,jump=N,crouch=N): T.append((name,left,up,down,push,ticks,walk,jump,crouch))
t('drop 1 m'); t('drop 0.3 m',up=.3)
for a,n in ((0,'downhill'),(90,'across'),(180,'uphill')):
    t(f'walk {n}',up=.5,walk=a)
    t(f'pushed {n} at 8 m/s',up=.8,push=(a,8))
t('pushed across at 8 m/s, walking on',up=.8,push=(90,8),walk=90)
t('pushed across at 8 m/s, walking back',up=.8,push=(90,8),walk=270)
t('pushed downhill at 4 m/s, walking uphill',up=.5,push=(0,4),walk=180)
t('jump pressed on it',up=.3,jump=35); t('landing with jump held',up=1,jump=12)
t('crouch pressed on it',up=.3,crouch=35)
for x in (-.6,0,.6):
    for z in (-.6,0,.6):
        if x or z: t(f'touch {x} left, {z} downhill',left=x,down=z,up=.5,ticks=50)
rows=',\n'.join(f"        [vect({l}, {u}, {d}), vect({p[0]}, {p[1]}, {k}), vect({w}, {j}, {c})]" for _,l,u,d,p,k,w,j,c in T)
open('slippery.opy','w').write(open('slippery.in.opy').read().replace('@TRIALS@',rows))
open('trials.txt','w').write('\n'.join(x[0] for x in T)+'\n')
print(len(T),'trials',sum(x[5]//2 for x in T)+31*11*2,'lines',round(sum(x[5]*.016+.3+x[5]/2/3*.016 for x in T)+31*11*.016+5),'s')
