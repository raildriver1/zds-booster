import math,random,wave,struct
random.seed(18)
for kind in ['fan','airmotor']:
 data=bytearray()
 low=high=0
 for i in range(96000):
  t=i/24000
  q=math.tau*t
  low+=.06*(random.uniform(-1,1)-low)
  high+=.32*(low-high)
  if kind=='airmotor':
   x=.19*math.sin(24*q)+.2*math.sin(72*q+.22*math.sin(24*q))+.08*math.sin(144*q)+.6*low+.8*(low-high)*max(0,math.cos(72*q))**3
  else:x=.045*math.sin(93*q)+.83*high+.45*(low-high)*(.92+.08*math.cos(31*q))
  data.extend(struct.pack('<h',int(25000*max(-1,min(1,x))*min(1,i/220,(95999-i)/220))))
 with wave.open('ra3_'+kind+'.wav','wb') as f:
  f.setparams((1,2,24000,0,'NONE',''));f.writeframes(data)
