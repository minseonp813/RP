"""Read-only independent replay of all archived vs recomputed comparisons."""
from pathlib import Path
from hashlib import sha256
from decimal import Decimal
from fractions import Fraction
from collections import Counter
import csv, io, json, zipfile, argparse, numpy as np, pandas as pd
parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument('mode', choices=['input', 'output'])
parser.add_argument('--archive', type=Path, required=True, help='Path to RP_compress_20261202.zip')
parser.add_argument('--root', type=Path, default=Path(__file__).resolve().parents[1])
args = parser.parse_args()
root = args.root
z = zipfile.ZipFile(args.archive)
rel='RP_final/CEI2/data/P-RP/Replication_Package/'
fresh='RP_writing/Rationality_Based_Preference_Aggregation (2)/ceiv_audit_2026-10-09/rerun/out_new/'
def table(b):
 assert b.isascii()
 d=csv.DictReader(io.StringIO(b.decode('ascii'))); rows=list(d)
 assert len(d.fieldnames)==len(set(d.fieldnames));assert len(rows)==1304 and all(None not in v and None not in v.values() for v in rows)
 keys=[r['group_wave_id'] for r in rows];assert len(set(keys))==1304
 assert len({k[:-2] for k in keys if k.endswith('_0')} & {k[:-2] for k in keys if k.endswith('_1')})==652
 return d.fieldnames,keys,dict(zip(keys,rows))
def rows_for(name):return table(z.read(name))[2]
release=rows_for(rel+'results/collective_indices/group_indices.csv')
def dta(b):return pd.read_stata(io.BytesIO(b),convert_categoricals=False)
def summary(d0):
 def dd(r,k):return Decimal(r[k])
 flag=Counter(x['attained_at_1'] for x in d0.values()); assert set(flag)=={'TRUE','FALSE'}
 out={}
 for wave in (0,1):
  colors=[r for k,r in d0.items() if k.endswith('_'+str(wave))]
  out[wave]=[str(sum(dd(r,c) for r in colors)/len(colors)) for c in ['CEIV_lower','CEIV','CEIV_upper']]
 return out
for name in ('ceiv_fresh.csv','ceiv_fresh_3dp.csv'):
 a=z.read(fresh+name);ref=(root/'reference'/name).read_bytes()
 assert a==ref;print('reference byte-identical to original out_new',name,sha256(ref).hexdigest(),len(ref),len(table(ref)[1]))
if args.mode=='input':
 source_groups=dta(z.read(rel+'data/panel_group.dta'));gids=set(source_groups.group_id)
 actual={}
 for name in ['panel_group.dta','panel_final.dta','panel_individual.dta','base_raw.dta','end_raw.dta']:
  b=(root/'input'/'data'/name).read_bytes();d=dta(b);a=dta(z.read(rel+'data/'+name))
  if name.endswith('_raw.dta'):a=a.loc[a.group_id.isin(gids)]
  a=a[d.columns].reset_index(drop=True)
  # Compare cells of every provided column; object/numeric differences also fail.
  assert d.equals(a),(name,d.shape,a.shape)
  print('retained cells identical to original',name,d.shape,d.size)
  actual[name]=d
 panel=actual['panel_group.dta'];people=actual['panel_individual.dta'].set_index(['group_id','post','id'])
 wide=actual['panel_final.dta'].set_index('group_id')
 blocks={}
 for post,name in [(0,'base_raw.dta'),(1,'end_raw.dta')]:
  df=actual[name].sort_values('round_number')
  for (group,person),x in df.groupby(['group_id','id']):
   assert x.round_number.astype(int).tolist()==list(range(1,37))
   blocks[(group,post,person)]=x[['coord_x','coord_y','intercept_x','intercept_y']].to_numpy().astype(np.int64)
 def passes(w,strict):
  acc=w.copy(); np.fill_diagonal(acc,True)
  for k in range(len(w)):acc|=acc[:,k,None]&acc[None,k,:]
  return not np.any(acc&strict.T)
 def calib(a,stored):
  x,y,ix,iy=a.T;n=iy[:,None]*x+ix[:,None]*y; own=iy*x+ix*y
  r=int(np.argmin(abs(n/own[:,None]-stored)));i,j=divmod(r,len(a))
  e=Fraction(int(n[i,j]),int(own[i]));assert abs(float(e)-stored)<=5e-15
  unit=own[:,None]*e.denominator;D=n*e.denominator-own[:,None]*e.numerator
  assert passes(D<0,D<0)
  if e<1: assert not passes(D<=0,D<=0)
  attained=passes(D<=0,D<0)
  if not attained:
   # Direct integer comparison D < or <= -(own*den)/1,000,000 without 64-bit overflow.
   neg=-unit;assert passes(D<=neg//1000000,D<=(neg-1)//1000000)
  return e,attained
 observed=Counter();maxdiff=0;groups=0
 for row in panel.itertuples():
  group,post=row.group_id,int(row.post)
  rec=release[str(group)+'_'+str(post)]
  ids=(row.id_mover,row.id_nonmover);blocks1=[blocks[group,post,id] for id in ids]
  assert np.array_equal(blocks1[0][18:],blocks1[1][18:])
  for j in (0,1):
   id=ids[j];col=('i','j')[j]
   stored=getattr(row,'ccei_'+str(j+1));suffix=('base','end')[post]
   assert people.loc[(group,post,id),'ccei_i']==stored and wide.loc[group,'ccei_'+str(j+1)+'_'+suffix]==stored and people.loc[(group,post,id),'partner_id']==ids[1-j]
   e,attained=calib(blocks1[j][:18],stored)
   used=e if attained else e-Fraction(1,1000000)
   assert (rec[f'e_{col}_adjusted']=='TRUE')==(not attained) and Fraction(rec[f'e_{col}_exact'])==used
   observed[(post,not attained)]+=1;maxdiff=max(maxdiff,abs(float(e)-stored))
  group_e,_=calib(blocks1[0][18:],row.ccei_g); assert abs(float(group_e)-float(rec['ccei_group']))<1e-12
  groups+=1
 print('stored individual CCEI independent GARP checks',sum(observed.values()),'individual e_adjusted and exact calibration mismatches',0,'counts by wave/adjustment',dict(observed),'largest float discrepancy',maxdiff)
 print('full group CCEI, both members joint choices and archived scores independently checked',groups)
else:
 full=z.read(fresh+'ceiv_fresh.csv'); public=z.read(fresh+'ceiv_fresh_3dp.csv')
 calculated={}
 for name,orig in [('ceiv_fresh.csv',full),('ceiv_fresh_3dp.csv',public)]:
  bb=(root/'results'/name).read_bytes()
  aa,kk,rr=table(orig); cols,keys,vv=table(bb)
  assert cols==aa and keys==kk and set(keys)==set(release)
  calculated[name]=vv
  print('NEW', name,sha256(bb).hexdigest(),'raw bytes equal incl timing',bb==orig,'match order',keys==kk,'same six/nine headers',cols==aa)
  # Split bytes on the literal comma. These particular ASCII CSVs have no commas/newlines inside quoted fields.
  aa=orig.splitlines(); ab=bb.splitlines();it=cols.index('seconds')
  print('raw ASCII bytes canonicalized excluding clock field identical',all([s for i,s in enumerate(a.split(b',')) if i!=it]==[s for i,s in enumerate(b.split(b',')) if i!=it] for a,b in zip(aa,ab)) and len(aa)==len(ab))
  for c in cols:
   textdiff=sum(vv[k][c]!=rr[k][c] for k in kk)
   if c=='seconds':
    print('seconds differ',textdiff,'and max absolute seconds difference',float(max(abs(Decimal(rr[k][c])-Decimal(vv[k][c])) for k in kk)))
    assert all(Decimal(vv[k][c]).is_finite() and Decimal(vv[k][c])>=0 for k in kk); continue
   if c in ('CEIV','CEIV_lower','CEIV_upper','calls'):semantic=sum(Decimal(vv[k][c])!=Decimal(rr[k][c]) for k in kk)
   else: semantic=textdiff
   print(c, 'raw string mismatches',textdiff,'semantic mismatches',semantic);assert semantic==0
 n=calculated['ceiv_fresh.csv'];p=calculated['ceiv_fresh_3dp.csv']; assert set(n)==set(p)
 named=Counter();adjusted=Counter();bracket=Counter();both=Counter();means=summary(n);mn=Decimal(0);low_high=Decimal(0)
 for k,r in n.items():
  dec=lambda row,col:Decimal(row[col])
  a,b,c=[dec(r,col) for col in ('CEIV_lower','CEIV','CEIV_upper')]
  lower,center,upper=[dec(release[k],col) for col in ('CEIV_lower','CEIV','CEIV_upper')]
  att=r['attained_at_1']=='TRUE';pass_g=dec(release[k],'ccei_group')==1
  # Archived binary search grid has exact midpoint values; a full pass is assessed separately.
  assert 0<=a<=b<=c<=1 and (a+c)/2==b and (c-a)<=Decimal('.0001')
  assert att==(a==b==c==1) and att==(r['upper_engine2']=='NA') and (att or r['upper_engine2']=='unsat')
  assert r['flag']==p[k]['flag']=='' and p[k]['CEIV']==f'{b:.3f}' and p[k]['attained_at_1']==r['attained_at_1']
  assert np.isclose(float(r['seconds']),float(p[k]['seconds']),atol=.0051,rtol=0)
  named['attained' if att else 'interior']+=1;both[pass_g,att]+=1
  if p[k]['CEIV']=='1.000' and not att:
   print('nonattained row displaying 1.000 wave/bounds/mid',k[-1],str(a),str(b),str(c));named['false_display']+=1
  bracket[max(a,lower)<=min(c,upper)]+=1
  mn=max(mn,abs(center-b));low_high=max(low_high,c-a)
  for col in ['e_i_adjusted','e_j_adjusted']:adjusted[release[k][col]]+=1
 complete=json.loads(z.read(fresh+'summary.json'))
 assert complete==json.loads((root/'provenance'/'archived_summary.json').read_text())
 assert all(complete[f]==j for f,j in [('rows',len(n)),('errors',0),('flagged',0),('ceiv_eq_1_fresh',named['attained']),('ceiv_eq_1_delivered',sum(Decimal(r['CEIV'])==1 for r in release.values())),('attained_at_1',named['attained']),('classification_mismatch',sum((Decimal(release[k]['CEIV'])==1)!=(v['attained_at_1']=='TRUE') for k,v in n.items())),('brackets_overlap',bracket[True]),('brackets_disjoint',bracket[False])])
 assert abs(float(mn)-complete['max_abs_diff_midpoint'])<1e-15
 assert complete['upper_engine2']=={'not_needed_attained_at_1':named['attained'],'unsat':named['interior']}
 print('raw full precision wave means in order lower/mid/upper',means)
 print('count checks',dict(named),'max width',str(low_high),'max center change from release',str(mn),'brackets overlap',dict(bracket))
 print('release group-CCEI pass by new CEIV endpoint',dict(both),'stored private calibration flags',dict(adjusted))
