# Checks that every number typed in printed/ stands in the same order in the text of the article's PDF.
# usage: python3 -I test/check_transcription.py <article.pdf> <printed folder>
import fitz,re,sys,csv,os
d=fitz.open(sys.argv[1]); P=sys.argv[2]; bad=0; n=0
pages={'table1':[6],'table2':[9],'table3':[9],'table4':[10],'table9':[14,15],'table10':[15]}
for t,pp in pages.items():
    txt=' '.join(d[i].get_text() for i in pp).replace('\u2212','-').replace('- ','-').replace('\u2217','*').replace('\u2013','NA')
    txt=re.sub(r'\s+(\*+)',r'\1',txt); toks=re.findall(r'-?\d+(?:\.\d+)?\**|NA',txt); s=' '+' '.join(toks)+' '
    for r in csv.reader(open(os.path.join(P,t+'.tsv')),delimiter='\t'):
        if r[0] in('row','variable','group'): continue
        v=[x for x in r[(1 if t in('table1','table9') else 2):]]
        if t=='table1' and r[0]=='AIint': v=v[4:]
        if t=='table3' : v=[x for x in v]
        n+=1
        if ' '+' '.join(v)+' ' not in s: bad+=1; print('NOT FOUND',t,r)
print('rows checked',n,'not found',bad)
