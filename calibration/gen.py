#!/usr/bin/env python3
"""gen.py 1 to 12: writes that list of trials into experiments.in.opy, and into a text file
for Experiments.hs. Lists 11 and 12 are for a wall and a slope that the player aims at. A Workshop log ends at 200 KB, about 3600 lines."""
import sys
T=[]
def t(name, target, *steps, rec=4, end, every=2): T.append((name, (*target, 0)[:3], (rec // every * every, end, every), sorted(steps, key=lambda s: s[0])))
GA='GA_DOWN';GU='GA_UP';J='JUMP_DOWN';JU='JUMP_UP';C='CROUCH_DOWN';CU='CROUCH_UP';P='PITCH';Y='YAW';W='WALK';S='STAND';AIM='AIM';TURN='TURN';TILT='TILT';UP='LIFT';R='RESET';TAP='TAP'
SK='S_KEY';EM='EMOTE';G='GRAVITY';PUSH='PUSH';H='HOLD';L='LETGO';F='FIRE';HIDE='HIDE';TOP='ON_TOP';EDGE='EDGE';JL='JUMP_LOW'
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

def launches():
    # Slingshots (jump) and superjumps (crouch) after GA is let go: how long after, how fast, by charge and pitch.
    def cancel(what, charge, gap, pitch=0, target=(10,20), more=(), name='', after=16):
        go=5+charge; k,ku=(J,JU) if what=='slingshot' else (C,CU)
        t(f'{what} {abs(gap)} ticks {"before" if gap<0 else "after"} letting go of GA, charge {charge}, {pitch} degrees down{name}',target,(5,GA,0),(max(4,go-10),P,pitch),(go,GU,0),(go+gap,k,0),(go+gap+3,ku,0),*more,rec=(go-2)//2*2,end=go+gap+after)
    for g in (-2,0,1,2,3,4,5,6,8,11,15,20): cancel('slingshot',40,g)
    for g in (-2,0,1,2,3,4,6,9,14): cancel('superjump',40,g)
    for g in (1,2):
        for c in (12,24,70): cancel('slingshot',c,g)
        for p in (-60,-30,30,60): cancel('slingshot',40,g,p)
        for c in (15,70): cancel('superjump',c,g)
    # Out of the dip at the end of GA.
    for g in (1,2,4):
        for what in ('slingshot','superjump'): cancel(what,34,g,target=(0,8),name=', in the dip')
    for g in (1,2): cancel('slingshot',40,g,more=((40,W,0),),name=', holding W, for longer',after=80)
    # The back key.
    def back(name,charge,pitch,*steps,what='slingshot',keys=None):
        go=5+charge; k,ku=(J,JU) if what=='slingshot' else (C,CU)
        t(f'{what} with {name}, charge {charge}, {pitch} degrees down',(10,20),(5,GA,0),(max(4,go-10),P,pitch),*(steps or ((max(4,go-10),W,keys),)),(go,k,0),(go+2,ku,0),(go+3,S,0),rec=(go-2)//2*2,end=go+14)
    for c,p in ((40,0),(70,0),(12,0),(40,-45),(40,30),(40,60),(70,85),(70,30)): back('S',c,p,keys=180)
    for c,p in ((40,0),(70,45)): back('S held for sure',c,p,(4,SK,0))
    for a,n in ((135,'S+A'),(90,'A'),(0,'W')): back(n,40,0,keys=a)
    back('S let go 2 ticks before',40,0,(30,W,180),(43,S,0)); back('S pressed 1 tick before',40,0,(44,W,180)); back('S pressed 1 tick after',40,0,(46,W,180))
    back('S',40,0,what='superjump',keys=180)
    cancel('slingshot',40,1,more=((35,W,180),),name=', with S')
    # Launches out of a crouch GA and its reverse.
    for c in (15,30,60):
        t(f'crouch GA, superjump at {c}',(0,20),(5,C,0),(6,GA,0),(12,CU,0),(6+c,C,0),(9+c,CU,0),rec=(4+c)//2*2,end=c+36)
        t(f'reverse crouch GA, superjump at {c}',(0,20),(5,C,0),(35,CU,0),(36,GA,0),(36+c,C,0),(39+c,CU,0),rec=(34+c)//2*2,end=c+66)
    for c in (15,30): t(f'crouch GA, slingshot at {c}',(0,20),(5,C,0),(6,GA,0),(12,CU,0),(12,P,0),(6+c,J,0),(7+c,JU,0),rec=(4+c)//2*2,end=c+30)
    # Crouchless crouch GA: jump, and GA just before or after landing.
    for g in (40,42,*range(44,54),56): t(f'jump, GA {g-5} ticks later',(0,20),(5,J,0),(8,JU,0),(g,GA,0),rec=g//2*2-6,end=g+44)
    for h,gs in ((3,(34,36,37,38,39,40,41)),): # falls from 3 m
        for g in gs: t(f'fall {h} m, GA at {g}',(0,20),(3,UP,h),(g,GA,0),rec=g//2*2-6,end=g+44)
    for g in (46,48,50): t(f'jump, GA {g-5} ticks later, superjump',(0,20),(5,J,0),(8,JU,0),(g,GA,0),(g+40,C,0),(g+43,CU,0),rec=g+36,end=g+70)

def bhops():
    # The jump at 5 uses the bhop. Then the player is put up in the air, so that GA comes down and its end touches the
    # ground early. A launch before and after that, and a landing with jump held: a hop means that the bhop is back.
    def regen(name,*steps,target=(0,6),up=6,first=((5,J,0),(10,JU,0)),rec,end,every=3): t(name+', land with jump',target,*first,(25,UP,up),(28,AIM,0),(36,GA,0),*steps,rec=rec//2*2,end=end,every=every)
    for g in (76,78,79,80,81,82,84,87,90): regen(f'use the bhop, GA, slingshot at {g}',(g-12,P,-15),(g,J,0),(g+1,JU,0),(g+2,GU,0),(g+4,JL,1),rec=g-8,end=g+110)
    for g in (78,80,82,85): regen(f'use the bhop, GA, superjump at {g}',(g,C,0),(g+3,CU,0),(g+4,GU,0),(g+6,JL,1),rec=g-8,end=g+170,every=4)
    for u in (76,78,79,80,81,82,84,87):
        for gap in (1,2): regen(f'use the bhop, GA, let go at {u}, superjump {gap} later',(u,GU,0),(u+gap,C,0),(u+gap+3,CU,0),(u+6,JL,1),rec=u-8,end=u+175,every=4)
    # For comparison: a bhop that was never used, and one that is used up, both without touching the ground.
    for first,n in (((),'keep'),(((5,J,0),(10,JU,0)),'use')): regen(f'{n} the bhop, GA in the air, slingshot',(60,P,-15),(72,J,0),(73,JU,0),(74,GU,0),(76,JL,1),target=(3,12),first=first,rec=70,end=205)
    regen('use the bhop, GA into the ground, slingshot while it pulls',(44,P,-15),(56,J,0),(57,JU,0),(58,GU,0),(60,JL,1),target=(-0.8,14),up=1,rec=50,end=165)
    # Fast bhops out of a slingdown: the speed they keep, and when jump may be pressed.
    def down(p,h): t(f'slingdown {p} degrees, jump pressed {h} m above the ground',(5,20),(5,GA,0),(63,P,p),(73,J,0),(74,JU,0),(75,GU,0),(77,JL,h),rec=72,end={20:172,30:160,45:144,60:140,80:145}[p]+(20 if h>1 else 0))
    for p in (20,30,45,60,80): down(p,1)
    for h in (2,0.6,0.4,0.2,0.1,0.02): down(45,h)
def emotes():
    # Rolls: thrown into flat ground.
    for v,p in ((12,20),(20,10),(20,20),(20,45),(30,20),(20,80)): t(f'thrown into the ground at {v} m/s, {p} degrees down',(10,20),(3,UP,1.5),(10,H,0),(10,P,p),(22,L,0),(23,PUSH,v),rec=20,end=62)
    # Standing still in the air: does Overwatch push a stuck player up after 3 s? How still is that?
    def still(v,g=0,end=330): t(f'floating at {v} m/s, {g}% gravity',(10,20),(3,UP,5),(10,H,0),(10,G,g),(10,P,0),(25,L,0),*(((27,PUSH,v),) if v else ()),rec=20,end=end,every=8)
    for v in (0,0.05,0.2,0.5,1.5): still(v)
    # The sit emote, which has to be in the top slot.
    def sit(name,*steps,rec=100,end=240,every=3): t(f'sit, {name}',(0,20),(5,EM,0),*steps,rec=rec,end=end,every=every)
    sit('nothing',rec=4,end=300,every=6)
    for k in (130,220): sit(f'tap jump at {k}',(k,J,0),(k+3,JU,0),rec=k-4,end=k+110)
    sit('hold jump',(130,J,0),rec=126,end=250)
    sit('tap jump, then hold it',(130,J,0),(133,JU,0),(140,J,0),rec=126,end=290)
    sit('walk',(130,W,0),rec=126,end=220)
    sit('walk, then hold jump',(130,W,0),(136,J,0),rec=126,end=250)
    sit('walk and hold jump at once',(130,W,0),(130,J,0),rec=126,end=250)
    sit('crouch',(130,C,0),(133,CU,0),rec=126,end=200)
    for k in (10,30): sit(f'walk at {k}',(k,W,0),rec=4,end=100)
    for g in (131,136,142): sit(f'walk at 130, GA at {g}',(130,W,0),(130,AIM,0),(g,GA,0),rec=126,end=g+50)
    sit('GA at 130',(130,GA,0),rec=126,end=190)

def walls():
    # The player starts so far back from the wall, and the target is so far ahead of it (behind it).
    # Thrown at the wall without gravity: how it bounces, by speed and angle.
    def throw(v,yaw=0,pitch=0,up=2,g=0,back=2,name=''): t(f'thrown at the wall at {v} m/s, {yaw} degrees left, {pitch} down{name}',(12,-6,1 if v<6 else back),(3,UP,up),(10,H,0),(10,G,g),(10,Y,yaw),(10,P,pitch),(22,L,0),(23,PUSH,v),rec=20,end=44+(20 if v<6 else 0))
    for v in (2,4,6,9,13,17,22): throw(v)
    for y in (30,60,80): throw(17,yaw=y,back=1.2)
    for p in (-45,45): throw(17,pitch=p)
    throw(9,yaw=45,pitch=-30,back=1.2)
    throw(17,g=100,name=', with gravity')
    # Real slingshots into it.
    for c in (12,30):
        for held in (True,False): t(f'slingshot {c} ticks after GA into the wall, GA {"held" if held else "let go"}',(3,-2,12),(5,GA,0),(6,P,0),(5+c,J,0),(6+c,JU,0),*(() if held else ((8+c,GU,0),)),rec=4+c,end=5+c+60)
    # Propjump: beam the target, move it behind the wall, GA. Then a slingshot away from the wall shows the charge.
    def prop(h,behind,*steps,beam=True,rec=26,end,every=2,name=''):
        t(f'propjump to {h} m up, {behind} m behind the wall{"" if beam else ", no beam"}{name}',(h,-2.5 if beam else -1.5,7 if beam else 9),(3,AIM,0),*(((8,F,0),(26,HIDE,behind),(28,Y,0),(28,P,0),(36,GA,0)) if beam else ((12,GA,0),(16,HIDE,behind))),*steps,rec=rec,end=end,every=every)
    for h in (0.3,4): prop(h,6,end=220,every=4)
    prop(0.3,4,end=170,every=4)
    prop(0.3,6,beam=False,end=190,every=4)
    prop(4,6,beam=False,end=190,every=4)
    for c in (30,50,70,100): prop(0.3,6,(36+c-12,Y,180),(36+c,J,0),(37+c,JU,0),rec=34+c,end=36+c+16,name=f', slingshot at {c}')
    for c in (50,70): prop(0.3,6,(36+c,C,0),(39+c,CU,0),rec=34+c,end=36+c+16,name=f', superjump at {c}')
    # Instant superjump: fall along the wall with a beamed target above, and tap GA.
    def instant(n,back,sj=None):
        t(f'fall {"along the wall" if back<1 else "in the open"}, GA for {n} ticks{"" if sj is None else ", superjump %d after it"%sj}',(12,-0.3-back,back),(3,UP,4),(9,H,0),(9,AIM,0),*(((9,W,0),) if back<1 else ()),(14,F,0),(24,L,0),(46,GA,0),(46+n,GU,0),*(() if sj is None else ((46+n+sj,C,0),(49+n+sj,CU,0))),rec=40,end=90)
    for n in (2,4,8,14): instant(n,0.52)
    for n in (4,14): instant(n,4)
    for n,s in ((4,0),(4,1),(8,-1),(8,1)): instant(n,0.52,s)
    for n,s in ((4,1),(8,-1)): instant(n,4,s)
    # The rest needs a top on the wall. Thrown at its edge, with the feet so far above it: rolls.
    for v,h,p in ((14,0.02,0),(14,-0.1,0),(14,-0.25,0),(14,-0.45,0),(14,-0.8,0),(22,-0.25,0),(6,-0.25,0),(14,0.6,30),(22,0.6,30)):
        t(f'thrown at the edge at {v} m/s, {p} degrees down, feet {h} m over it',(12,-6,1.5),(3,EDGE,h),(10,H,0),(10,G,0),(10,P,p),(22,L,0),(23,PUSH,v),rec=20,end=56)
    # Off the edge, with the sit emote started so long before walking.
    def off(name,*steps,end=170): t(f'off the edge, {name}',(12,-6,3),(3,TOP,1.2),(4,Y,180),(4,P,0),*steps,rec=16,end=end,every=3)
    off('walking',(20,W,0),end=100); off('walking and gliding',(20,W,0),(48,J,0),end=140)
    for k in (3,8,16,30,70): off(f'{k} ticks after the emote, gliding',(20,EM,0),(20+k,W,0),(50+k,J,0),end=150+k)
    off('8 ticks after the emote',(20,EM,0),(28,W,0))

def slopes():
    # Ahead is downhill. First without GA, to see how the slope moves the player.
    far=lambda a: 16 if a==0 else -16
    way={0:'down',180:'up'}
    for a,n in ((0,'down'),(180,'up'),(90,'across')): t(f'walk {n}',(1,16),(3,Y,0),(3,P,0),(10,W,a),rec=8,end=54)
    for a in (0,180):
        look=((3,Y,a),(3,P,0))
        t(f'GA {way[a]} the slope',(1,far(a)),*look,(6,AIM,0),(14,GA,0),rec=12,end=62)
        t(f'crouch GA {way[a]} the slope',(1,far(a)),*look,(6,AIM,0),(13,C,0),(14,GA,0),(40,CU,0),rec=12,end=62)
        # GA at different moments of a walk along the look, and of one against it.
        for g in (12,14,18,22,26,30): t(f'walk {way[a]}, GA the same way at {g}',(1,far(a)),*look,(6,AIM,0),(10,W,0),(g,GA,0),rec=g-2,end=g+46)
        for g in (14,22): t(f'walk {way[180-a]}, GA {way[a]} at {g}',(1,far(a)),*look,(6,AIM,0),(10,W,180),(g,GA,0),rec=g-2,end=g+46)
        # Jump on the spot, and GA around the landing.
        for g in (47,49,50,51,52,53,54,56): t(f'jump, GA {way[a]} at {g}',(1,far(a)),*look,(6,AIM,0),(10,J,0),(13,JU,0),(g,GA,0),rec=g//2*2-4,end=g+42)
        # Land while moving: thrown along the slope.
        for v in (9,18): t(f'thrown {way[a]} the slope at {v} m/s',(1,far(a)),(3,UP,1.5),(3,Y,a),(3,P,15),(10,H,0),(22,L,0),(23,PUSH,v),rec=20,end=70)
    for g in (44,50,56,60): t(f'run and jump down, GA at {g}',(1,16),(3,Y,0),(3,P,0),(6,AIM,0),(8,W,0),(10,J,0),(13,JU,0),(g,GA,0),rec=g-4,end=g+42)

NUM=['GA_DOWN','GA_UP','JUMP_DOWN','JUMP_UP','CROUCH_DOWN','CROUCH_UP','PITCH','YAW','WALK','STAND','AIM','TURN','TILT','LIFT','RESET','TAP','BOT_LEFT','BOT_UP','BOT_FORWARD','S_KEY','KEYS_FREE','EMOTE','GRAVITY','PUSH','HOLD','LETGO','FIRE','FIRE_UP','HIDE','JUMP_LOW','ON_TOP','EDGE']

if __name__=='__main__':
    which=sys.argv[1]
    {'1':first,'2':second,'3':third,'4':fourth,'5':fifth,'6':lambda: flights('AB'),'7':lambda: flights('BC'),'8':launches,'9':bhops,'10':emotes,'11':walls,'12':slopes}[which]()
    vec=lambda v:'vect(%s)'%', '.join(map(str,v))
    rows='\n'.join('        # %s\n        [%s]'%(n[0].upper()+n[1:]+'.',', '.join(map(vec,[a,h]+s)))+',' for n,a,h,s in T).rstrip(',')
    lines=sum((h[1]-h[0])//h[2]+2+len(s) for _,_,h,s in T); minutes=sum(h[1]*.016+1.6+(h[1]-h[0])/h[2]/3*.016 for _,_,h,_ in T)/60
    place={'11':('spot','wall'),'12':('spot','slope')}.get(which,('expanse',))
    untouched=f"then don't touch anything for about {minutes+.5:.0f} minutes, even if a flight goes wrong"
    hint={'10':'Put the sit emote in the TOP slot of the emote wheel. Then press Interact, ','11':'Aim at an upright wall, at least 5 m high and 10 m wide, with 13 m of free flat ground before it. Best is one below 12 m with a flat top to stand on. Press Interact, ','12':'Aim at the middle of a slight slope, press Interact, '}.get(which,'Press Interact, ')+untouched
    keep=place+(('extra',) if int(which)>7 else ())
    src='';on=True
    for l in open('experiments.in.opy'):
        if l.strip().startswith('#@'): on=l.strip()[2:] in ('end',*keep)
        elif on: src+=l
    open(f'experiments-{which}.opy','w').write(src.replace('@TRIALS@',rows).replace('@HINT@',hint))
    with open(f'trials-{which}.txt','w') as f:
        for n,a,h,s in T: f.write(n+'|'+' '.join('%g %g %g'%v for v in [a,h]+[(k,NUM.index(c)+1,x) for k,c,x in s])+'\n')
    print(len(T),'trials',lines,'lines',round(minutes,1),'min')
