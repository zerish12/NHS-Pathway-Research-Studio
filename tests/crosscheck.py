"""Independently cross-check provider totals with published Excel workbooks.
Usage: python3 crosscheck.py /path/to/raw_files
"""
import csv,sys,zipfile,xml.etree.ElementTree as E,re,pathlib
root=pathlib.Path(sys.argv[1]); ns={'m':'http://schemas.openxmlformats.org/spreadsheetml/2006/main'}
out=pathlib.Path(__file__).resolve().parents[1]/'data'
d={(r['month'],r['provider'],r['part']):r for r in csv.DictReader((out/'provider_bands.csv').open())}
def parse(path,sheets,target):
    with zipfile.ZipFile(path) as z:
        ss=[''.join(y.text or '' for y in x.findall('.//m:t',ns)) for x in E.fromstring(z.read('xl/sharedStrings.xml')).findall('m:si',ns)]
        for sheet in sheets:
            with z.open(f'xl/worksheets/sheet{sheet}.xml') as f:
                for _,row in E.iterparse(f,events=('end',)):
                    if row.tag!='{'+ns['m']+'}row':continue
                    cells={}
                    for c in row.findall('m:c',ns):
                        v=c.find('m:v',ns)
                        if v is not None:cells[re.match('[A-Z]+',c.attrib['r']).group()]=ss[int(v.text)] if c.attrib.get('t')=='s' else v.text
                    if cells.get('E')=='C_999':
                        if target=='new': val=cells.get('G')
                        else: val=cells.get('DH') # inspect header below; use exact header map
                        yield cells,target
                    elif cells.get('E')=='Treatment Function Code' and target=='incomplete':
                        print('Incomplete workbook total columns:',{k:v for k,v in cells.items() if 'Total' in v})
                    row.clear()
def check(month,path,sheets,target):
    n=0; mism=[]; absent=[]
    for cells,_ in parse(path,sheets,target):
        code=cells['C']
        if (month,code,target) not in d: absent.append(code);continue
        if target=='new':
            val=cells.get('G','')
        else:
            # sum published weekly columns G through DG plus DH? use header validated separately.
            def idx(s):
                v=0
                for c in s:v=v*26+ord(c)-64
                return v
            val=sum(int(float(v)) for k,v in cells.items() if 7<=idx(k)<=111 and v not in ('','-'))
        try: val=int(float(val))
        except ValueError: absent.append(code);continue
        x=int(d[(month,code,target)]['total']);n+=1
        if x!=val:mism.append((code,x,val))
    print(month,target,'matched rows',n-len(mism),'mismatches',len(mism),'absent',len(absent),'examples',mism[:5])
    return [month,target,n,n-len(mism),len(mism),len(absent)]
rows=[]
for m,tag in [('2026-08','Aug26'),('2026-09','Sep26'),('2026-10','Oct26')]:
    rows.append(check(m,root/(tag+'.xlsx'),[1,2],'new'))
rows.append(check('2026-10',root/'Incomplete-Oct26.xlsx',[1,3],'incomplete'))
with (out/'crosscheck.csv').open('w',newline='') as f:
    w=csv.writer(f);w.writerow(['month','part','compared','matched','mismatched','not_compared']);w.writerows(rows)
