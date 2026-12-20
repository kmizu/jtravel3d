"""Regional themes. 1..7 are scale degrees; a..g the next octave."""
from music import render
scores=[
 (94,2,'lead',2,'C Em F G Am Em Dm G7 F G Em Am F C G7 C',
  '1-3-5--6 7--53--- 4-6-a-65 2---5--- 6-a-c--a 7--53--- 2-46a-64 5---2--3 4--6a--b d---b-75 3-57b--7 a---6--- 4-6-a--6 5-31-35- 2--357-2 1-------'),
 (106,-3,'reed',0,'Am G F Em Am C Dm E7 F G Am Em F Dm E7 Am',
  '6--ac-a6 5-2-5--3 4-6-a-65 3---5--3 6-6ac-a- a--53-12 2-46a-64 3-----03 4-66a-c- b-7-5-23 6-a-c-65 3-5-7--5 4--6a-64 2-4-6-42 3--33-53 6-------'),
 (126,0,'keys',1,'F G Em Am Dm G7 C C F G7 Em Am Dm D7 G7 G7',
  '06a-c-a6 75-2-57- 037-b-75 6--3-6a- 0a6-4-24 57-b-75- 3-5a-53- 1---0-35 6-a-c-ac d-b7-52- 3-7b-d-b ca-6-35- 4-6a-d-a 62-6a-62 57-b-d-b 7-52-35-'),
 (114,5,'bell',0,'C G Am F C Em F G7 Am G F C Dm Em G7 C',
  '135-a-53 2-57b--- a-ca6-35 4-6a6--- 1-35a-53 3-57b-75 4-6ac-a6 5---2--- 6-ac-e-c b-757--- 6-4a-c-a 5-a53--- 2-46a-64 3-57b-75 2-57d-7- a-------'),
 (88,-2,'pluck',2,'Dm Am Dm C F Em Dm Am F G Am C Dm Am G7 C',
  '2--46-a- 6--53--- 2-462-4- 5---a--- 6-4-a--6 5-3-5--3 2-4-6-42 6------- 0ac-a-64 5-2-5--6 a--ce-c- a-535--- 6-4-26-4 3-6-a--6 5--2-35- 1-------'),
 (101,3,'lead',1,'F C Dm G7 Em Am Dm G7 F G Em Am F G7 C C',
  '4--6a-6- 5-31-35- 6-4-2-46 5---07b- 7-53-57- a-6-3--- 4-6a-d-a 7-5-2--- 06a-c-a6 7-5b-d-b c-75-37- 6--ac--- a-64-6a- 75-2-57- a--53-5- a-------'),
 (118,-5,'reed',3,'C F G C Am Em F G7 Dm G C Am Dm G7 C G7',
  '3-5-a35- 6--4-61- 2-57-52- 135-3--- 6-3a-6a- 7--5-73- 4-6a-c6- 5------- 2-46-a6- 7-5b-75- a-3-5a3- 6--ac--- 6-42-46- 5-7-b-d- a--53-1- 2--57-2-'),
 (132,1,'pluck',0,'Am F G Em Am Dm E7 Am F G7 Em Am Dm Am E7 Am',
  '6-6ac-a6 4-46a-64 5257b-75 3-5-7--- 6ac-e-ca 64246-42 3--37373 6---0-35 4-6ac-ac 7-5bd-b7 3-57b-75 6ac-e--- d-a6-42- 6-a-c-65 3-7-3-53 6---6---'),
 (96,0,'pluck',3,'C F C G C F G7 C F C G C F C G7 C',
  '1-34-53- 4-a5-43- 1-3-557- 5--7-5-- a-75-34- 4-3-1-34 5-77-a75 3---1--- 4-5a-c-a 5-34-53- 7-57-b75 a--c-a-- 4-ac-43- 1-35-75- 7-5-7-a7 a-------')
]
for i,(tempo,key,lead,groove,harmony,tune) in enumerate(scores):
    notes=dict(zip('1234567abcdefg',[60,62,64,65,67,69,71,72,74,76,77,79,81,83]))
    melody=[' '.join(str(notes.get(c,c)) for c in bar) for bar in tune.split()]
    assert len(melody)==16 and all(len(bar.split())==8 for bar in melody),i
    render('bgm'+str(i),tempo,' '.join(harmony.split()[:8]),' '.join(harmony.split()[8:]),melody,key,lead,groove)

