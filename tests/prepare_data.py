"""Aggregate official full RTT ZIPs to provider total (C_999 only).
Usage: python3 prepare_data.py /path/to/raw_zip_directory
Requires Python 3 standard library; original files remain unchanged.
"""
import csv, io, sys, zipfile, hashlib, re, collections, pathlib
from datetime import datetime
out=pathlib.Path(__file__).resolve().parents[1]/'data'
out.mkdir(exist_ok=True)
root=pathlib.Path(sys.argv[1])
parts={'Part_2':'incomplete','Part_1A':'admitted','Part_1B':'nonadmitted','Part_3':'new'}
bands=[f'Gt {i:02d} To {i+1:02d} Weeks SUM 1' for i in range(104)]+['Gt 104 Weeks SUM 1']
records=[]; manifests=[]; issues=[]
for path in sorted(root.glob('*.zip')):
    sha=hashlib.sha256(path.read_bytes()).hexdigest()
    with zipfile.ZipFile(path) as z:
        names=[m for m in z.namelist() if m.lower().endswith('.csv')]
        if len(names)!=1: raise ValueError(f'{path}: expected one CSV')
        with io.TextIOWrapper(z.open(names[0]),encoding='utf-8-sig',errors='strict',newline='') as f:
            r=csv.DictReader(f)
            assert set(bands+['Period','Treatment Function Code','Provider Org Code','Provider Org Name','Commissioner Org Code','RTT Part Type','Total','Total All','Patients with unknown clock start date'])<=set(r.fieldnames)
            acc={}; seen=set(); bad=set(); n=0; n_used=0
            for row in r:
                n+=1
                if row['Treatment Function Code']!='C_999' or row['RTT Part Type'] not in parts or row['Commissioner Org Code']=='NONC': continue
                n_used+=1
                month=datetime.strptime(row['Period'],'RTT-%B-%Y').strftime('%Y-%m')
                key=(month,row['Provider Org Code'],parts[row['RTT Part Type']])
                uni=key+(row['Commissioner Org Code'],)
                if uni in seen: raise ValueError(f'duplicate {uni}')
                seen.add(uni)
                if key not in acc: acc[key]=[row['Provider Org Name'],0,0,[0]*105]
                a=acc[key]
                try:
                    total=int(row['Total All'])
                    if total<0: raise ValueError('negative')
                    if key[-1]=='new':
                        unknown=0; b=[0]*105
                    else:
                        b=[int(row[k]) for k in bands]
                        # Incomplete rows leave the two auxiliary fields blank.
                        # Preserve any excess as unallocated, never assign to an age bin.
                        unknown=total-sum(b) if row['Patients with unknown clock start date']=='' else int(row['Patients with unknown clock start date'])
                        if min(b+[unknown])<0 or sum(b)+unknown!=total or (row['Total']!='' and sum(b)!=int(row['Total'])): raise ValueError('band totals disagree')
                    a[1]+=total;a[2]+=unknown;a[3]=[u+v for u,v in zip(a[3],b)]
                except ValueError as e:
                    bad.add(key);issues.append((path.name,key[0],key[1],key[2],row['Commissioner Org Code'],str(e)))
            for key,a in acc.items():
                if key not in bad: records.append([*key,a[0],a[1],a[2],*a[3]])
            manifests.append([path.name,sha,n,n_used,len(acc),len(bad)])
headers=['month','provider','part','name','total','unknown']+[f'band_{i}' for i in range(105)]
def write(name,header,rows):
    with (out/name).open('w',newline='',encoding='utf-8') as f:
        w=csv.writer(f);w.writerow(header);w.writerows(rows)
write('provider_bands.csv',headers,sorted(records))
write('extract_audit.csv',['archive','sha256','raw_rows','selected_rows','provider_part_groups','excluded_groups'],manifests)
write('excluded_rows.csv',['archive','month','provider','part','commissioner','issue'],issues)
print('groups',len(records),'audit',manifests,'issues',len(issues))
