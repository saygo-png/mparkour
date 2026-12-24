#!/usr/bin/env python3
"""gen.py 1 to 7: writes that list of trials into experiments.in.opy, and into a text file
for Experiments.hs. A Workshop log ends at 200 KB, about 3600 lines."""
import sys
T=[]
def t(name, target, *steps, rec=4, end, every=2): T.append((name, target, (rec, end, every), sorted(steps, key=lambda s: s[0])))
GA='GA_DOWN';GU='GA_UP';J='JUMP_DOWN';JU='JUMP_UP';C='CROUCH_DOWN';CU='CROUCH_UP';P='PITCH';Y='YAW';W='WALK';S='STAND';AIM='AIM';TURN='TURN';TILT='TILT';UP='LIFT';R='RESET';TAP='TAP'
def first():
    # Where GA stops, by the height and distance of the target, then by the height of the player.
    for h,d,end in [(2.5,20,115),(7.5,20,120),(15,18,130),(20,4,125),(0,8,70),(0,28,150),(1,3,50)]: t(f'GA to {h} m up, {d} m away',(h,d),(5,GA,0),end=end)
    for s,d,end in [(4,20,115),(8,20,120),(12,12,110),(16,3,100)]: t(f'GA from {s} m above the target, {d} m away',(0,d),(3,UP,s),(4,AIM,0),(5,GA,0),end=end)
    # Launches by charge and pitch (degrees down).
    for c,p in [(c,0) for c in (1,2,4,8,20,35,50,62,70)]+[(c,p) for p in (-88,-45,88) for c in (20,45,70)]+[(70,p) for p in (-75,-60,-30,-15,15,30,45,60,75)]:
        t(f'slingshot {c} ticks after GA, {p} degrees down',(10,20),(5,GA,0),(max(5,c-5),P,p),(5+c,J,0),rec=max(4,2*((c+1)//2)),end=5+c+26)
    for c in (10,30,50,70): t(f'superjump {c} ticks after GA',(10,20),(5,GA,0),(5+c,C,0),(8+c,CU,0),rec=2*((c+1)//2),end=5+c+26)
    for c in (55,75,95): t(f'late slingshot, {c} ticks after GA',(5,12),(5,GA,0),(c-5,P,0),(5+c,J,0),rec=40,end=5+c+24)
    # GA that ends in the ground: does it charge, does it slide?
    for h,d in [(-0.8,20),(-1.6,20)]: t(f'GA to {-h} m under the ground',(h,d),(5,GA,0),end=130)
    t('GA into the ground, then a slingshot',(-0.8,12),(5,GA,0),(80,P,-30),(95,J,0),rec=30,end=125)
    t('GA from the air into the ground',(-0.8,12),(3,UP,6),(4,AIM,0),(5,GA,0),end=100)
    # Bunny hops.
    t('jump, hold jump on landing twice',(10,20),(5,J,0),(10,JU,0),(25,J,0),end=150)
    t('drop from 2 m, then two landings with jump',(10,20),(3,UP,2),(8,J,0),(85,JU,0),(100,J,0),end=170)
    t('slingshot, then two landings with jump',(0,20),(5,GA,0),(20,P,10),(30,J,0),(31,JU,0),(40,J,0),(100,JU,0),(110,J,0),rec=28,end=200)
    for h,what in [(-0.8,'touching the ground'),(3,'in the air')]:
        t(f'use the bhop, then GA {what}, wheel slingshot, landing with jump',(h,20),(5,J,0),(10,JU,0),(25,J,0),(40,JU,0),(42,GA,0),(80,P,30),(92,J,0),(93,JU,0),(96,J,0),rec=30,end=190)
    # Crouch GA by the ticks between the two keys, and standing up into GA.
    for g in (0,1,2,3,5,8,12): t(f'crouch, GA {g} ticks later',(0,20),(5,C,0),(5+g,GA,0),(50,CU,0),end=112)
    for g in (1,3,6): t(f'stand up, GA {g} ticks later',(0,20),(5,C,0),(45,CU,0),(45+g,GA,0),rec=44,end=150)
    # Steering in the air: 0 is forward, 90 left, 180 back.
    for a,b in [(0,180),(90,-90),(180,0),(45,135),(0,120),(0,None)]: t(f'steer to {a} degrees, then {"let go" if b is None else b}',(10,20),(3,UP,20),(6,W,a),(40,S,0) if b is None else (40,W,b),end=80)
    for a in (60,100,140,180): t(f'steer {a} degrees off after a slingshot',(10,20),(5,GA,0),(20,P,-10),(30,J,0),(32,GU,0),(33,JU,0),(36,W,a),rec=28,end=95)
    t('steer 140 degrees off with GA held',(10,20),(5,GA,0),(20,P,-10),(30,J,0),(33,JU,0),(36,W,140),rec=28,end=95)
    # GA from a motion, and GA let go.
    t('GA while running left',(0,20),(3,W,90),(19,AIM,0),(20,GA,0),rec=16,end=130)
    t('GA while falling fast',(0,20),(3,UP,25),(49,AIM,0),(50,GA,0),rec=44,end=130)
    for y in (90,180): t(f'GA after a slingshot at {y} degrees',(10,20),(5,GA,0),(15,Y,y),(30,J,0),(32,GU,0),(33,JU,0),(34,R,0),(39,AIM,0),(40,GA,0),rec=28,end=160)
    t('GA held through a superjump',(5,20),(5,GA,0),(40,C,0),(43,CU,0),*[(k,AIM,0) for k in (120,140,160,175,185,195,205)],rec=180,end=230)
    for k in (3,25): t(f'GA let go after {k} ticks',(10,20),(5,GA,0),(5+k,GU,0),end=60)
    # GA is held and starts by itself: how far to the side can the target be, and how far away?
    for d in (8,20,28): t(f'turn to a target {d} m away',(0,d),(3,Y,30),(6,TURN,-0.3),(8,GA,0),rec=30,end=100)
    for p,r in ((30,-0.3),(-75,0.3)): t(f'look {"up" if r<0 else "down"} to a target 10 m up',(10,20),(3,P,p),(6,TILT,r),(8,GA,0),rec=30,end=200)
    t('walk to a target 33 m away',(0,33),(3,W,0),(8,GA,0),end=90)
    t('fall for a long time',(10,20),(3,UP,60),end=164)
def second():
    # The end of the first list, which the log had no room for.
    for y in (90,180): t(f'GA after a slingshot at {y} degrees',(10,20),(5,GA,0),(15,Y,y),(30,J,0),(32,GU,0),(33,JU,0),(34,R,0),(39,AIM,0),(48,GA,0),rec=28,end=130)
    t('GA held through a superjump',(5,20),(5,GA,0),(40,C,0),(43,CU,0),*[(k,AIM,0) for k in (120,140,160,175,185,195,205)],rec=190,end=230)
    for k in (3,25): t(f'GA let go after {k} ticks',(10,20),(5,GA,0),(5+k,GU,0),end=55)
    for d in (8,28): t(f'turn to a target {d} m away',(0,d),(3,Y,30),(12,TURN,-0.3),(14,GA,0),rec=30,end=95)
    for p,r in ((30,-0.3),(-75,0.3)): t(f'look {"up" if r<0 else "down"} to a target 10 m up',(10,20),(3,P,p),(12,TILT,r),(14,GA,0),rec=40,end=170)
    t('walk to a target 33 m away',(0,33),(3,W,0),(8,GA,0),rec=20,end=70)
    t('fall for a long time',(10,20),(3,UP,60),rec=100,end=164)
    # How close to a target does GA start?
    for h,d in [(0,3.4),(0,3.6),(0,3.8),(0,4.2),(2,2.5),(2,2.9),(4,1.5),(4,1.9)]: t(f'GA to {h} m up, {d} m away',(h,d),(10,GA,0),rec=8,end=24)
    # Launches from the ground in the end window, and just after it.
    for c in (50,65,75): t(f'land before GA ends, jump at {c}',(-0.8,12),(5,GA,0),(c-12,P,-30),(c,J,0),rec=40,end=c+14)
    t('land before GA ends, crouch at 60',(-0.8,12),(5,GA,0),(60,C,0),(63,CU,0),rec=44,end=74)
    t('GA into the ground and arriving in the air, jump late',(0,8),(5,GA,0),(36,P,-30),(49,J,0),rec=40,end=62)
    # Which landings with jump held are bhops?
    t('fall 2 m with jump held, GA held on landing',(-0.3,12),(3,UP,2),(8,J,0),(9,AIM,0),(18,GA,0),rec=40,end=120)
    t('fall 2 m with jump held, GA let go before landing',(-0.3,12),(3,UP,2),(8,J,0),(9,AIM,0),(18,GA,0),(62,GU,0),rec=40,end=120)
    for w,k in (('held',None),('let go',34)): t(f'land within a second of a slingshot, GA {w}',(0,20),(5,GA,0),(20,P,30),(30,J,0),*([(k,GU,0)] if k else []),rec=30,end=100)
    t('land later after a slingshot, GA held',(0,20),(5,GA,0),(20,P,-20),(30,J,0),rec=80,end=170)
    # Does touching the ground in GA give the bhop back?
    for h,what,p in ((-0.8,'in the ground',10),(3,'in the air',60)): t(f'use the bhop, then GA {what}, slingshot, land with jump',(h,12),(5,J,0),(10,JU,0),(25,J,0),(40,JU,0),(42,GA,0),(66,P,p),(78,J,0),(79,JU,0),(80,GU,0),(84,J,0),rec=30,end=170)
    t('use the bhop, then crouch GA on the ground, slingshot, land with jump',(0,20),(5,J,0),(10,JU,0),(20,J,0),(60,JU,0),(63,C,0),(64,GA,0),(80,CU,0),(80,P,10),(90,J,0),(91,JU,0),(92,GU,0),(96,J,0),rec=50,end=170)
    # How deep can the body sink into the ground?
    t('settled crouch, GA into the ground',(-0.8,12),(5,C,0),(40,GA,0),(60,CU,0),rec=38,end=95)
    for g in (1,2,4,6): t(f'crouch, GA {g} ticks later, into the ground',(-0.8,12),(5,C,0),(5+g,GA,0),(40,CU,0),end=60)
    t('GA steeply into the ground',(-0.8,6),(3,UP,8),(4,AIM,0),(14,GA,0),rec=12,end=80)
    # Very early launches, with the look set in time.
    for c in (1,3): t(f'slingshot {c} ticks after GA',(4,20),(3,P,0),(16,GA,0),(16+c,J,0),rec=14,end=30)
    # Walking.
    t('walk forward, back, left, stop',(10,20),(3,W,0),(25,W,180),(50,W,90),(75,S,0),end=90)
    t('crouch and walk forward, back',(10,20),(3,C,0),(15,W,0),(40,W,180),(65,CU,0),(70,S,0),rec=14,end=85)

def third():
    # How far to the side can a held GA's target be? A slow turn past the expected angle.
    for h,d,y in ((0,5,19),(0,8,19),(0,14,19),(0,20,19),(0,29,19),(10,20,20),(8,14,22)): t(f'turn slowly to a target {h} m up, {d} m away',(h,d),(3,AIM,0),(4,Y,y),(10,TURN,-0.1),(12,GA,0),rec=20,end=110)
    # The same up and down: these start this many degrees above and below the target's eyes.
    for h,d,a in ((0,8,2),(0,20,0.5),(10,20,-26),(20,10,-62)):
        t(f'look slowly down to a target {h} m up, {d} m away',(h,d),(3,P,a-20),(10,TILT,0.1),(12,GA,0),rec=20,end=130)
        t(f'look slowly up to a target {h} m up, {d} m away',(h,d),(3,P,a+20),(10,TILT,-0.1),(12,GA,0),rec=20,end=130)
    # The nearest and farthest target that GA starts for.
    for h,d in ((0,3.9),(0,4),(0,4.1),(3.9,0.5),(4.1,0.5)): t(f'GA to {h} m up, {d} m away',(h,d),(10,GA,0),rec=8,end=20)
    t('walk to a target 20 m up, 26 m away',(20,26),(3,W,0),(8,GA,0),rec=16,end=80)
    # GA from a motion to the side, once the boost is over.
    for y in (90,180): t(f'GA after a slingshot at {y} degrees',(10,20),(5,GA,0),(15,Y,y),(30,J,0),(32,GU,0),(33,JU,0),(97,R,0),(98,AIM,0),(106,GA,0),rec=96,end=190)
    # Low targets again, now that they stand still.
    for g in (1,2,4): t(f'crouch, GA {g} ticks later',(0,14),(5,C,0),(5+g,GA,0),(40,CU,0),end=80)
    t('fall 1 m with jump held, GA held on landing, slingshot',(0,12),(3,UP,1),(8,J,0),(9,AIM,0),(18,GA,0),(70,JU,0),(74,J,0),rec=40,end=120)
    # Does landing before GA ends give the bhop back?
    t('use the bhop, then GA, land, slingshot, land with jump',(0,8),(5,J,0),(10,JU,0),(25,J,0),(40,JU,0),(42,GA,0),(70,P,10),(87,J,0),(88,JU,0),(89,GU,0),(95,J,0),rec=60,end=170)
    t('GA level, land, slingshot from the ground',(0,8),(5,GA,0),(36,P,-30),(50,J,0),rec=30,end=70)

def fourth():
    # What does GA held through a slingshot do, and what does tapping jump add to it?
    def sling(name, *steps, held=True, tap=0, pitch=10, target=(18,16), end=160):
        jump = {None: (), 0: ((33,JU,0),)}.get(tap, ((33,JU,0),(36,TAP,tap)))
        t(f'{name}, GA {"held" if held else "let go"}, '+{None:'jump held',0:'jump let go'}.get(tap, f'tapping {tap} ticks'),
          target,(5,GA,0),(24,P,pitch),(30,J,0),*jump,*steps,*(() if held else ((34,GU,0),)),rec=30,end=end)
    for held in (True,False):
        for tap in (0,None,2,5,12): sling('straight',(36,W,0),held=held,tap=tap)
        for tap in (0,5): sling('no keys',held=held,tap=tap)
        # Keys to the side, and keys with a turning look: left keys, turning left.
        for a in (45,90): sling(f'keys {a} degrees left',(36,W,a),held=held,tap=5)
        for a,r in ((0,1),(0,2.5),(90,1),(90,2.5)): sling(f'keys {a} degrees left, turning {r} per tick',(36,W,a),(36,TURN,r),held=held,tap=5)
        # Falling fast first.
        for p in (45,70): sling(f'{p} degrees down',(36,W,0),held=held,tap=12,pitch=p,target=(20,12),end=130)
    sling('keys 90 degrees left, turning 1 per tick',(36,W,90),(36,TURN,1),tap=None)
    sling('keys 90 degrees left, turning 1 per tick',(36,W,90),(36,TURN,1),tap=0)
    sling('keys backwards',(36,W,180),tap=5)
    sling('looking down and up',(36,W,0),(36,TILT,1),(90,TILT,-1),tap=5)
    sling('GA let go and pressed again',(36,W,0),(50,GU,0),(64,GA,0),tap=5)

def fifth():
    # Slingshots at full charge past the target, with a few short taps of jump.
    L=71
    TAPS={'no taps':(),'2 taps':(25,55),'4 taps':(15,30,45,60),'5 taps, also later':(15,35,55,75,95),'2 late taps':(50,75),'jump held':None}
    def sling(pitch,taps,*steps,keys=0,held=True,length=8,name=''):
        when=TAPS[taps]
        jump=() if when is None else ((L+3,JU,0),*[s for w in when for s in ((L+w,J,0),(L+w+length,JU,0))])
        t(f'{pitch} degrees down, {taps}, GA {"held" if held else "let go"}{name}',(10,22),(5,GA,0),(L-7,P,pitch),(L,J,0),*jump,(L+6,W,keys),*steps,*(() if held else ((L+4,GU,0),)),rec=L-1,end=L+130)
    for p in (0,10,20,30):
        for taps in ('no taps','2 taps','4 taps','jump held'): sling(p,taps)
    for taps in ('no taps','2 taps','4 taps','jump held'): sling(20,taps,held=False)
    for p in (0,30): sling(p,'4 taps',held=False)
    for taps in ('5 taps, also later','2 late taps'):
        for held in (True,False): sling(20,taps,held=held)
    for n in (4,16): sling(20,'2 taps',length=n,name=f', taps of {n} ticks')
    # Keys and look to the side.
    for a in (45,90): sling(20,'4 taps',keys=a,name=f', keys {a} degrees left')
    for a,r in ((0,0.5),(0,1),(45,1),(45,-1)): sling(20,'4 taps',(L+6,TURN,r),keys=a,name=f', keys {a} degrees left, turning {r} per tick')
    sling(20,'4 taps',(L+6,TURN,1),keys=45,held=False,name=', keys 45 degrees left, turning 1 per tick')

def flights(names):
    # Long flights that Experiments.hs planned ("Experiments flights > flights.txt"), then both again,
    # logged less often, to see how much Overwatch itself varies.
    for every in (2,10):
        for line in open('flights.txt'):
            name,rest=line.split('|')
            if name[-1] not in names: continue
            n=[float(x) if '.' in x else int(x) for x in rest.split()]
            (h,d,_),(rec,end,_),*steps=zip(n[::3],n[1::3],n[2::3])
            t(name+(', again' if every>2 else ''),(h,d),*[(k,NUM[c-1],x) for k,c,x in steps],rec=every,end=end,every=every)

NUM=['GA_DOWN','GA_UP','JUMP_DOWN','JUMP_UP','CROUCH_DOWN','CROUCH_UP','PITCH','YAW','WALK','STAND','AIM','TURN','TILT','LIFT','RESET','TAP','BOT_LEFT','BOT_UP','BOT_FORWARD']

if __name__=='__main__':
    which=sys.argv[1]
    {'1':first,'2':second,'3':third,'4':fourth,'5':fifth,'6':lambda: flights('AB'),'7':lambda: flights('BC')}[which]()
    vec=lambda v:'vect(%s)'%', '.join(map(str,v))
    rows='\n'.join('        # %s\n        [%s]'%(n[0].upper()+n[1:]+'.',', '.join(map(vec,[(a[0],a[1],0),h]+s)))+',' for n,a,h,s in T).rstrip(',')
    src=open('experiments.in.opy').read().replace('@TRIALS@',rows)
    open(f'experiments-{which}.opy','w').write(src)
    with open(f'trials-{which}.txt','w') as f:
        for n,a,h,s in T: f.write(n+'|'+' '.join('%g %g %g'%v for v in [(a[0],a[1],0),h]+[(k,NUM.index(c)+1,x) for k,c,x in s])+'\n')
    lines=sum((h[1]-h[0])//h[2]+2+len(s) for _,_,h,s in T); print(len(T),'trials',lines,'lines',sum(h[1]*.016+1.2+(h[1]-h[0])/6*.016 for _,_,h,_ in T)/60,'min')
