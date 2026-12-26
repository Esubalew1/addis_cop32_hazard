import csv, io, json, os, re, sys
from docx import Document
from docx.shared import Pt, Cm, RGBColor, Emu
from docx.enum.text import WD_ALIGN_PARAGRAPH as AL, WD_TAB_ALIGNMENT, WD_TAB_LEADER
from docx.enum.section import WD_ORIENT, WD_SECTION
from docx.enum.table import WD_TABLE_ALIGNMENT, WD_CELL_VERTICAL_ALIGNMENT as VA
from docx.oxml import OxmlElement as OE
from docx.oxml.ns import qn
from PIL import Image
P=os.path.dirname(os.path.dirname(os.path.abspath(__file__)))+'/'; OUT=P+'Addis_COP32_Hazard_Report.docx'
pages=json.load(open(P+'report/pages.json')) if os.path.exists(P+'report/pages.json') else {}
T=lambda f:list(csv.DictReader(open(P+'tables/'+f,encoding='utf8')))
code=['AAICC','ADWA','AIU','STADIUM','CHAKA','MERKATO']
name=dict(zip(code,['Convention Center (AAICC)','Adwa Museum','AI University*','Aday Ababa Stadium','Chaka / Palace','Merkato']))
B=lambda f:{r['code']:r for r in T(f)}
reg,tra,acc,fir,hea,air,flo=[B(f'site_{x}.csv') for x in('register','traffic','access','fire','heat','air','flood')]
sc={(r['code'],r['hazard']):r for r in T('risk_matrix_scores.csv')}
n=lambda x:f'{float(x):,.0f}'
NAVY='1F3A5F'
d=Document(); st=d.styles
def font(s,size,bold=None,color=None,name='Calibri'):
    s.font.name=name; s.font.size=Pt(size)
    rp=s.element.get_or_add_rPr(); rf=rp.find(qn('w:rFonts'))
    for a in('ascii','hAnsi','eastAsia','cs'): rf.set(qn('w:'+a),name)
    for a in('asciiTheme','hAnsiTheme','eastAsiaTheme','cstheme'):
        if rf.get(qn('w:'+a)) is not None: del rf.attrib[qn('w:'+a)]
    if bold is not None: s.font.bold=bold
    if color: s.font.color.rgb=RGBColor.from_string(color)
font(st['Normal'],10.5); st['Normal'].paragraph_format.space_after=Pt(7); st['Normal'].paragraph_format.line_spacing=1.12
for k,sz,b,a in(('Heading 1',17,20,7),('Heading 2',13,13,4),('Heading 3',11,9,3)):
    font(st[k],sz,True,NAVY); f=st[k].paragraph_format; f.space_before=Pt(b); f.space_after=Pt(a); f.keep_with_next=True
font(st['Title'],27,True,NAVY); font(st['Subtitle'],14,False,'555555'); st['Subtitle'].font.italic=False
for z in st['Subtitle'].element.rPr.findall(qn('w:spacing')): st['Subtitle'].element.rPr.remove(z)
for k in('List Bullet','List Number'):
    for z in st[k].element.pPr.findall(qn('w:contextualSpacing')): st[k].element.pPr.remove(z)
_nid=st['List Bullet'].element.pPr.numPr.numId.val; _nm=d.part.numbering_part.element
_ab=[x for x in _nm.findall(qn('w:num')) if x.get(qn('w:numId'))==str(_nid)][0].find(qn('w:abstractNumId')).get(qn('w:val'))
for x in _nm.findall(qn('w:abstractNum')):
    if x.get(qn('w:abstractNumId'))==_ab:
        l=x.find(qn('w:lvl')); l.find(qn('w:lvlText')).set(qn('w:val'),'•'); rf=l.find(qn('w:rPr')).find(qn('w:rFonts'))
        for q in list(rf.attrib): del rf.attrib[q]
        for q in('ascii','hAnsi','cs'): rf.set(qn('w:'+q),'Calibri')
pb=st['Title'].element.pPr.find(qn('w:pBdr'))
if pb is not None: st['Title'].element.pPr.remove(pb)
font(st['Caption'],9,False,'404040'); st['Caption'].paragraph_format.space_after=Pt(10)
for k in('List Bullet','List Number'): font(st[k],10.5); st[k].paragraph_format.space_after=Pt(4)
for k in('TOC 1','TOC 2'):
    from docx.enum.style import WD_STYLE_TYPE
    s=st.add_style(k,WD_STYLE_TYPE.PARAGRAPH); s.base_style=st['Normal']; s.paragraph_format.space_after=Pt(3); s.paragraph_format.tab_stops.add_tab_stop(Cm(17),WD_TAB_ALIGNMENT.RIGHT,WD_TAB_LEADER.DOTS)
    if k=='TOC 1': s.font.bold=True; s.paragraph_format.space_before=Pt(5)
    else: s.paragraph_format.left_indent=Cm(.6)
lang=OE('w:lang'); lang.set(qn('w:val'),'en-GB'); st['Normal'].element.get_or_add_rPr().append(lang)
s0=d.sections[0]
def setup(s,land):
    s.orientation=WD_ORIENT.LANDSCAPE if land else WD_ORIENT.PORTRAIT
    s.page_width,s.page_height=(Cm(29.7),Cm(21)) if land else (Cm(21),Cm(29.7))
    s.left_margin=s.right_margin=Cm(2); s.top_margin=Cm(1.6 if land else 2); s.bottom_margin=Cm(1.6 if land else 1.9); s.footer_distance=Cm(.8); s.header_distance=Cm(.8)
setup(s0,False); s0.different_first_page_header_footer=True
cur=[False]
def orient(land):
    if cur[0]!=land: setup(d.add_section(WD_SECTION.NEW_PAGE),land); d.sections[-1].different_first_page_header_footer=False; cur[0]=land
def fld(p,instr,cached,bold=None):
    for t,v in(('begin',None),('i',instr),('separate',None),('t',cached),('end',None)):
        r=p.add_run(); r.bold=bold
        if t=='i': e=OE('w:instrText'); e.set(qn('xml:space'),'preserve'); e.text=v; r._r.append(e)
        elif t=='t': r.text=v
        else: e=OE('w:fldChar'); e.set(qn('w:fldCharType'),t); r._r.append(e)
fp=s0.footer.paragraphs[0]; fp.alignment=AL.RIGHT; r=fp.add_run('COP32 multi-hazard mapping, Addis Ababa. Draft for validation.   Page '); fld(fp,'PAGE','1')
for r in fp.runs: r.font.size=Pt(8.5); r.font.color.rgb=RGBColor(0x66,0x66,0x66)
heads=[]; bid=[100]
def H(t,l=1,brk=False):
    p=d.add_heading(t,l); p.paragraph_format.page_break_before=brk
    bid[0]+=1; bm=f'_Toc{bid[0]:06d}'; a=OE('w:bookmarkStart'); a.set(qn('w:id'),str(bid[0])); a.set(qn('w:name'),bm); b=OE('w:bookmarkEnd'); b.set(qn('w:id'),str(bid[0]))
    p._p.insert(1 if p._p.pPr is not None else 0,a); p._p.append(b); heads.append((t,l,bm)); return p
def para(t,style=None,**k):
    p=d.add_paragraph(style=style)
    for i,x in enumerate(re.split(r'\*\*',t)):
        if x: p.add_run(x).bold=True if i%2 else None
    if k.get('keep'): p.paragraph_format.keep_with_next=True
    return p
bul=lambda t:para(t,'List Bullet')
cnt={'Figure':0,'Table':0}
def cap(kind,t,above=False):
    cnt[kind]+=1; p=d.add_paragraph(style='Caption'); r=p.add_run(kind+' '); r.bold=True; fld(p,f'SEQ {kind} \\* ARABIC',str(cnt[kind]),True); p.add_run('. ').bold=True; p.add_run(t)
    if above: p.paragraph_format.keep_with_next=True; p.paragraph_format.space_after=Pt(3); p.paragraph_format.space_before=Pt(6)
    return p
FN=json.load(open(P+'report/fignums.json')) if os.path.exists(P+'report/fignums.json') else {}; FNEW={}
FG=lambda f:FN.get(f,'?')
def fig(f,w,t,alt,px=1900):
    FNEW[f]=cnt['Figure']+1
    im=Image.open(P+'maps/'+f).convert('RGB'); im.thumbnail((px,px*2),Image.LANCZOS); b=io.BytesIO(); im.save(b,'JPEG',quality=90,subsampling=0); b.seek(0)
    p=d.add_paragraph(); p.alignment=AL.CENTER; p.paragraph_format.keep_with_next=True; p.paragraph_format.space_after=Pt(3); p.paragraph_format.line_spacing=1
    s=p.add_run().add_picture(b,width=Cm(w)); q=s._inline.docPr; q.set('descr',alt); q.set('title',t[:80]); cap('Figure',f'{t} Image file: maps/{f}')
def shade(c,h):
    e=OE('w:shd'); e.set(qn('w:val'),'clear'); e.set(qn('w:color'),'auto'); e.set(qn('w:fill'),h); c._tc.get_or_add_tcPr().append(e)
def table(hdr,rows,w,title,num=(),fills=None,size=9):
    cap('Table',title,True); t=d.add_table(rows=1,cols=len(hdr)); t.alignment=WD_TABLE_ALIGNMENT.CENTER; t.autofit=False
    pr=t._tbl.tblPr; bd=OE('w:tblBorders')
    for e in('top','bottom','insideH'):
        x=OE('w:'+e); x.set(qn('w:val'),'single'); x.set(qn('w:sz'),'4'); x.set(qn('w:color'),'B8C2CC'); bd.append(x)
    pr.append(bd); m=OE('w:tblCellMar')
    for e,v in(('top',45),('left',80),('bottom',45),('right',80)):
        x=OE('w:'+e); x.set(qn('w:w'),str(v)); x.set(qn('w:type'),'dxa'); m.append(x)
    pr.append(m)
    for ri,row in enumerate([hdr]+rows):
        cs=(t.rows[0] if ri==0 else t.add_row()); trp=cs._tr.get_or_add_trPr(); trp.append(OE('w:cantSplit'))
        if ri==0: trp.append(OE('w:tblHeader'))
        for i,v in enumerate(row):
            c=cs.cells[i]; c.width=Cm(w[i]); c.vertical_alignment=VA.CENTER; p=c.paragraphs[0]; p.paragraph_format.space_after=Pt(0); p.paragraph_format.line_spacing=1; r=p.add_run(str(v)); r.font.size=Pt(size)
            if i in num: p.alignment=AL.RIGHT
            if ri==0: r.bold=True; r.font.color.rgb=RGBColor(255,255,255); shade(c,NAVY)
            elif fills and fills(ri-1,i):
                h=fills(ri-1,i); shade(c,h); p.alignment=AL.CENTER; r.bold=True
                if h=='C4161C': r.font.color.rgb=RGBColor(255,255,255)
            if len(rows)<=9 and ri<len(rows): p.paragraph_format.keep_with_next=True
    for i,x in enumerate(w): t.columns[i].width=Cm(x)
    s=d.add_paragraph(); s.paragraph_format.space_after=Pt(4); s.paragraph_format.line_spacing=.7
    return t
note=lambda t:[setattr(r.font,'size',Pt(9)) for r in para(t).runs]

OSM='OpenStreetMap, December 2026'; GOB=['Buildings','Google Open Buildings v3','1.67 million outlines, confidence 0.664 or more']; WP=['Residents','WorldPop 2025, constrained','100 m grid']
def method(intro,data,dt,figf,figt,alt,steps,st_,trust,after=None,w=16.6):
    H('Data used',2); table(['Data','Source and period','Detail','Used for','Licence'],data,[2.7,4.3,3.4,3.9,2.7],dt,size=8.5)
    if after: note(after)
    H('Methodology',2)
    if intro: para(intro)
    if figf: fig(figf,w,figt+' Numbers in brackets are map file numbers.',alt)
    table(['Step','What was done','Main settings'],steps,[2.8,7.4,6.8],st_,size=8.5)
    if trust:
        H('How far to trust '+trust[0],2)
        for t in trust[1:]: bul(t)

# ---------- Title page ----------
_lg=d.add_paragraph(); _lg.paragraph_format.space_after=Pt(18)
def _logo(path,h_cm):
    from docx.shared import Cm as _Cm
    return _lg.add_run().add_picture(path,height=_Cm(h_cm))
if os.path.exists(P+'web/logo_aafdrmc.png'):
    _logo(P+'web/logo_aafdrmc.png',2.3); _lg.add_run('        ')
if os.path.exists(P+'web/logo_cop32.png'):
    _logo(P+'web/logo_cop32.png',1.55)
d.add_paragraph('Multi-hazard mapping of six COP32 priority sites in Addis Ababa',style='Title')
d.add_paragraph('Fire, traffic, access, heat, air quality, flood and storm water runoff within 1 km of each site',style='Subtitle')
para('Prepared for the Space Science and Geospatial Institute (SSGI) and the Addis Ababa Fire and Disaster Risk Management Commission (AAFDRMC).')
para('AAFDRMC: **www.addisfire.gov.et** · COP32 Ethiopia · 26 December 2026')
_c=d.add_paragraph(); _c.paragraph_format.space_before=Pt(26); _r=_c.add_run('Contents'); _r.bold=True; _r.font.size=Pt(15); _r.font.color.rgb=RGBColor.from_string(NAVY); tocmark=d.add_paragraph()

# ---------- 1 Summary ----------
H('1  Summary',1,True)
para('**Merkato and the Adwa Museum need attention first.** Merkato rates extreme for both fire and crashes, and Adwa rates extreme for crashes. Together, their 1 km buffers saw 1,912 crashes in one year, including 8 deaths and 187 serious injury crashes.')
haz=['Fire','Traffic crash','Access','Heat','Air quality','Flood']; col={'Low':'A6D96A','Moderate':'FFE08A','High':'F98E52','Extreme':'C4161C'}
rows=[[name[c]]+[sc[c,h]['class'].split(' ')[0] for h in haz] for c in code]
table(['Site','Fire','Crashes','Access','Heat','Air quality','Flood†'],rows,[4.4,2.1,2.1,2.1,2.1,2.1,2.1],'Provisional rating of each hazard at each site',fills=lambda r,i:col.get(rows[r][i]) if i else None,size=10)
note('* AI University is drawn as ICT Park, from your own 6_LOCATIONS file. Compare sites down a column. The six hazards are not added together. † Flood is rated for the June to September rains, not for the COP32 dates in November. Scoring rules are in section 10 and need AAFDRMC validation.')
H('Main findings',2)
bul('**Pedestrians carry the harm.** They are in 8% of crashes but 74% of the fatal and serious ones.')
bul('**Crashes are concentrated.** The statistically strongest hotspots cover 183 of 2,550 grid cells (7%) and hold 29% of all crashes.')
bul('**Merkato is the first place to look for fire risk.** It has the highest building cover, the most residents and 13 mapped fuel stations within its buffer.')
bul('**PM2.5 was above the WHO daily guideline on 71% of measured November days.** Levels peak around 08:00 to 09:00, when delegates would be arriving. One monitor supports this.')
bul('**November heat is mostly a comfort issue.** Midday sun brings moderate heat stress; strong heat stress is rare. Dawn is cold.')
bul('**The AI University position has only two independent main-road approaches,** the fewest of the six.')
bul('**Flood is a rainy-season hazard, so it matters for preparation rather than for the event days.** AAICC rates highest: a 25-year storm floods about 600 buildings within 1 km, and CMC square beside it flooded in June 2018. The flood map did not pass a clear test against reported floods, so use it to choose where to inspect, not to rule places out.')
H('Decisions and inputs needed',2)
table(['Needed','From','Why it matters'],[
 ['Official campus boundary, Medemer University of AI','Site owner','No source publishes the location. Every result for that site depends on it.'],
 ['Confirmation of which convention centre is meant','COP32 organisers','One listing separates the Lemi Kura centre mapped here from another exhibition centre.'],
 ['Fire incident log, all station and hydrant positions','AAFDRMC','No georeferenced fire records are openly available, so the fire map is a screening map.'],
 ['Flood-prone location list with coordinates, and drain and culvert records','AAFDRMC, City Roads Authority','The flood map cannot see street drains. The official list would test and correct it.'],
 ['Review of the scoring rules','AAFDRMC','The ratings above are a starting proposal, not an agreed assessment.']],[6,3.4,7.6],'What is needed to move from draft to final')

# ---------- 2 Sites ----------
H('2  Sites and approach',1,True)
para('The concept note names six sites. Each has its own ID and a 1 km buffer drawn in UTM zone 37N. No official boundaries were supplied, so positions come from OpenStreetMap or were drawn from October 2026 satellite imagery.')
conf={'AAICC':'High. Drawn from imagery beside CMC roundabout','ADWA':'High. OpenStreetMap','AIU':'Provisional. Bole Shubu Ejersa area; campus not published','STADIUM':'High. OpenStreetMap','CHAKA':'Medium. Extent drawn from imagery','MERKATO':'High. OpenStreetMap market area'}
table(['ID','Site','Longitude','Latitude','Site (ha)','With buffer (ha)','Confidence in position'],[[reg[c]['id'],name[c],f"{float(reg[c]['lon']):.4f}",f"{float(reg[c]['lat']):.4f}",n(reg[c]['area_ha']),n(reg[c]['buffer_area_ha']),conf[c]] for c in code],[.8,3.8,1.8,1.7,1.4,1.9,5.6],'Site register',num=(2,3,4,5),size=8.5)
fig('01_study_area_six_sites.png',12.2,'Study area and the six sites with 1 km buffers.','Map of Addis Ababa showing six COP32 sites, buffers, main roads, light rail and mapped fire stations')
H('Overall methodology',2)
para('All analyses share one base and then follow their own method. Each of sections 3 to 9 sets out its data, its steps and how far to trust the result. Section 10 explains the scoring.')
fig('30_overall_method.png',16,'Overall method: data, method and result of each analysis.','Flow diagram from common base through six analyses to risk matrix and fact sheets')
table(['Step','What was done','Main settings'],[
 ['1  Site outlines','All six outlines come from the user’s own 6_LOCATIONS file. The AI University is drawn as ICT Park; Chaka covers the whole project area.','ArcGIS export, WGS 84. Areas and buffers are in Table 3'],
 ['2  Buffers','A 1 km buffer was drawn around the whole outline of each site, not around its centre.','Six buffers, each with its own ID. Merkato and Adwa overlap, so their totals must not be added'],
 ['3  Common map base','Every layer was moved to one metric projection and cut to the city.','UTM zone 37N (EPSG:32637). City boundary from OpenStreetMap'],
 ['4  Separate analyses','Each hazard was analysed on its own, at the scale its data allow.','From 30 m (surface heat, flood) to 2 km (nitrogen dioxide)'],
 ['5  Site results','Each layer was summarised inside each buffer.','One results table per hazard']],[2.8,7.4,6.8],'Steps common to all analyses',size=8.5)
para('Each hazard is mapped separately, as the concept note requires. Crash hotspots and road access are two different products. Satellite air and weather data describe the city, not individual venues.')
para('The concept note leaves flood out. It was added later on request and is set out in section 8 with its data and methodology. Earthquake and slope hazards remain outside this work.')

# ---------- 3 Traffic ----------
H('3  Traffic accidents',1,True)
para('The supplied file holds 22,741 crashes for one Ethiopian year, 2015 E.C. (11 September 2022 to 10 September 2023): 164 fatal, 1,348 serious, 3,332 slight and 17,897 property damage only.')
H('Is the crash data sufficient?',2)
para('**Yes for hotspots and ranking; no for crash rates, trends or causes.** There are no traffic counts, and one year cannot show a trend. Three quality issues shaped the analysis:')
bul('3,250 records share a coordinate with 20 or more others, which points to landmark geocoding.')
bul('Kirkos codes 79% of its crashes as slight, against 4% elsewhere. Severity work therefore uses fatal and serious crashes only.')
bul('Lideta records use a 12-hour clock, so they are left out of the hourly chart.')
H('Where crashes happened',2)
fig('02_crash_points_severity.png',13.2,'Traffic accident map: all recorded crashes by severity.','Point map of 22,741 crashes in Addis Ababa coloured by severity')
H('Where the hazard is highest',2)
para('The hazard map below estimates the crashes to expect each year on every 200 m stretch of main road. It blends the recorded count with what is normal for that type of road, so one oddly placed point cannot dominate. **Use this map for road safety planning.**')
fig('05_crash_hazard_map_roads.png',14,'Traffic hazard map: expected crashes per year on each 200 m road cell.','Road map of Addis Ababa with five crash hazard classes from very low to very high')
para(f'Kernel density shows the broad pattern (Figure {FG("03_crash_density_kde.png")}). The Getis-Ord Gi* test then shows which clusters are statistically real (Figure {FG("04_crash_hotspots_gi_star.png")}). At 99% confidence, 183 cells hold 29.0% of all crashes, and 127 cells hold 25.7% of the fatal and serious ones.')
H('Junctions to inspect first',2)
top=T('top25_junction_hotspots.csv'); keep=[r for r in top if not r['note']][:8]
def road(r): return r['roads'].replace('getasew ','') or f"Unnamed junction ({r['lat']}, {r['lon']})"
table(['Rank','Junction','Sub-city','Crashes','Fatal + serious','Pedestrian'],[[r['rank'],road(r),{'AkakiKality':'Akaki Kality'}.get(r['subcity'],r['subcity']),r['crashes'],r['ksi'],r['pedestrian']] for r in keep],[1.3,6.7,3.2,1.8,2.2,1.9],'Leading junctions whose records are not mostly one repeated point',num=(0,3,4,5))
note('Counts are within 75 m of the junction. Ranks 1, 2, 6 and 10 are left out because more than half of their crashes share one identical coordinate. They may be landmark locations rather than true crash points and should be checked with the police.')
fig('06_top25_junction_hotspots.png',11,'The 25 junctions with the most crashes. Grey: mostly one repeated point.','Map of the top 25 crash junctions with grey markers for doubtful locations')
H('Around the six sites',2)
table(['Site','Crashes','Fatal','Serious','Pedestrian','Main road (km)','Crashes per km','Very high hazard (% of road)'],[[name[c],n(tra[c]['crashes']),tra[c]['fatal'],tra[c]['serious'],tra[c]['pedestrian'],tra[c]['major_road_km'],f"{float(tra[c]['crashes_per_km']):.1f}",tra[c]['very_high_road_pct']] for c in code],[4.2,1.6,1.3,1.5,1.9,1.9,2,2.6],'Crashes within 1 km of each site, one year',num=range(1,8))
para('Near the AI University position, all four deaths and both serious injuries involved pedestrians. They were recorded at two spots about 330 m apart, north of the site.')
H('When and how',2)
para('Most crashes happen in daytime, from about 07:00 to 16:00. Monday at 08:00 is the single busiest hour. Crashes are most severe late at night. Hidar, which begins on 10 November and so covers most of COP32, had the highest monthly count of the year (2,335).')
fig('07_crash_time_and_type.png',12.2,'Crashes by hour, day, month, severity and type.','Charts of crash timing and type')
method('Density shows the pattern, a statistical test confirms the clusters, and a road model gives the hazard map. Three methods are used because each answers a different question.',[
 ['Crashes','Supplied police file, 11 September 2022 to 10 September 2023','22,741 records with position, type, severity and time','All steps','Owner’s terms'],
 ['Roads',OSM,'1,739 km of main road (tertiary and above)','Hotspot cells, road model, junctions','ODbL'],
 ['City boundary',OSM,'Addis Ababa and its sub-cities','Limits of the analysis','ODbL']],'Data used for the traffic accident maps',
 '31_traffic_method.png','Data, method steps and results of the traffic accident work.','Flow diagram of traffic data, six method steps and outputs',[
 ['1  Clean and check','Dates were read as Ethiopian calendar. Crash types were grouped into five. Coordinates, duplicates and repeated points were checked.','No record was removed. Fatal and serious crashes are combined for severity work. Lideta (1,738 records) is left out of the hourly chart'],
 ['2  Density','A Gaussian kernel spreads each crash over its surroundings.','Bandwidth 350 m, 50 m cells. Run for all crashes and for fatal plus serious'],
 ['3  Hotspot test','The Getis-Ord Gi* test compares each cell and its neighbours with the city average. Moran’s I tests for clustering overall.','2,550 hexagons, 300 m wide, touching a main road. Neighbours within 750 m. Corrected for false discoveries. Moran’s I 0.19, p = 0.001'],
 ['4  Hazard map','A negative binomial model estimates the crashes normal for each cell. Empirical Bayes then blends that estimate with the recorded count.','3,923 road cells of 200 m. Inputs: road length, road class, junctions, distance from the centre. Classes: under 1, 1 to 3, 3 to 8, 8 to 20, over 20 crashes a year'],
 ['5  Junction ranking','Crashes near each junction were counted and ranked.','Within 75 m. Nodes closer than 45 m merged. Ranked junctions at least 150 m apart. Flagged if over half the crashes share one point'],
 ['6  Site summary','Crashes, road length and hazard class were added up inside each buffer.','1 km buffers']],'Traffic accident methodology, step by step',
 ['the traffic accident maps','**Strong for areas, weaker for exact points.** Most records sit almost on a road centre line (median 2.8 m), which suggests they were snapped to roads. Read the maps by road section, not by metre.',
 '**Not tested against another year.** The hazard map assumes that the 2022/23 pattern continues.',
 '**Not a rate.** Without traffic counts, a busy road can rank high simply because more vehicles use it.'])
orient(True)
fig('03_crash_density_kde.png',24.5,'Crash density, all crashes and fatal plus serious.','Two kernel density maps of crashes',2500)
fig('04_crash_hotspots_gi_star.png',24.5,'Statistically significant crash hotspots (Getis-Ord Gi*).','Two hexagon maps of significant crash hotspots',2500)
fig('08_crash_hazard_six_sites.png',21,'Crash hazard inside each 1 km site buffer.','Six small maps of road crash hazard',2500)

# ---------- 4 Access ----------
orient(False); H('4  Access and movement')
para('This product shows where many trips compete for little road space. It is modelled from about 90,000 sampled trips over OpenStreetMap roads. It is not a crash map and not measured congestion.')
fig('09_access_bottlenecks.png',14,'Access bottleneck map: modelled traffic pressure.','Road map of modelled traffic pressure in five rank bands')
table(['Site','Independent main-road approaches','Main road in the top 10% of pressure (%)','Airport, daytime (min)','Airport, peak (min)','Hospital, daytime (min)'],[[name[c],acc[c]['independent_major_approaches'],f"{float(acc[c]['pct_major_top10_pressure']):.0f}",acc[c]['airport_min_day'],acc[c]['airport_min_peak'],f"{float(acc[c]['hospital_min_day']):.0f}"] for c in code],[4.4,2.7,3.2,2.2,2,2.4],'Modelled access to each site',num=range(1,6))
para('Travel at peak takes roughly twice as long as in the daytime. AAICC to the airport, for example, goes from 29 to 53 minutes. Speeds are anchored on one field study of the Megenagna to CMC road, which measured 22.6 km/h at midday and 10.6 km/h at peak. Event closures and official convoys are not included.')
fig('10_intersite_routes.png',14.6,'Routes between the sites and the airport, with modelled times.','Map of inter-site routes and a matrix of travel times')
H('Emergency access',2)
para(f'The Adwa Museum is about 2 minutes from the Arada fire station and Merkato about 6 minutes from its nearest one, in daytime traffic. **Times for the other four sites cannot be relied on.** OpenStreetMap holds 7 fire stations, while a 2025 study lists 10, including Bole and Lemi Kura. Figure {FG("11_emergency_access.png")} marks the affected area.')
note('All times are modelled driving times. They leave out call handling, turnout and set-up, and are not measured response times.')
method('No open traffic counts or live speeds exist for the city, so traffic was modelled on the road network.',[
 ['Roads',OSM,'58,999 road lines, 10,226 km, with one-way streets','Network, routes and travel times','ODbL'],
 WP+['Where trips start','CC BY 4.0'],GOB+['Where trips end (roof area)','CC BY 4.0 / ODbL'],
 ['Road speeds','Sileshi (2019), Addis Ababa University','Field averages, Megenagna to CMC','Anchor for assumed speeds','Published thesis'],
 ['Fire stations, hospitals',OSM,'7 stations, 130 hospitals mapped','Emergency travel time','ODbL']],'Data used for the access maps',
 '32_access_method.png','Data, method steps and results of the access work.','Flow diagram of access data, six method steps and outputs',[
 ['1  Road network','Roads were joined into a directed network. Each road class was given a daytime and a peak speed.','Daytime / peak, km/h: trunk 35 / 18, primary 23 / 11, secondary 21 / 11, tertiary 19 / 11, residential 12 / 9'],
 ['2  Sample trips','Trips were sent by the fastest route from places where people live to places with many buildings.','300 origins x 300 destinations, about 90,000 pairs. Long trips count less: weight = exp(-minutes / 25)'],
 ['3  Traffic pressure','Trips on each road were divided by its assumed lanes, and main roads were ranked.','Lanes per direction: trunk 3, primary and secondary 2, tertiary 1. Bands: top 5, 10, 25 and 50% of road length'],
 ['4  Independent approaches','A minimum-cut test counts how many main-road links would have to close to cut a site off.','From the site edge to 3 km out. The lower of the inbound and outbound counts is used'],
 ['5  Routes','The fastest route and one alternative were found for each pair of sites and the airport.','21 pairs. For the alternative, links on the fastest route were made four times slower'],
 ['6  Emergency times','The fastest time was calculated from the nearest fire station and to the nearest hospital.','Stations: daytime and peak. Hospitals: daytime. 100 m grid']],'Access methodology, step by step',
 ['the access maps','**Useful for ranking roads, not for timing a convoy.** Speeds come from one corridor and were applied to the whole city.',
 '**Not checked against counts.** Through traffic, public transport routes, signals, parking and event closures are not in the model.',
 '**Stations are incomplete.** Fire engine times to AAICC, the AI University, the stadium and Chaka are upper limits.'])
orient(True)
fig('11_emergency_access.png',24.5,'Modelled emergency travel time. The dashed area is an upper limit.','Two maps of travel time from fire stations and to hospitals',2500)

# ---------- 5 Fire ----------
orient(False); H('5  Fire')
para('**These maps show where a fire could start, spread and be hard to reach. They do not show where fires have happened.** No open fire record includes locations. City-wide press figures give a sense of scale: about 523 fires in the year to October 2024, including the Shema Tera fire in Merkato that destroyed 550 shops.')
table(['Site','Buildings','Roof cover (%)','Over 100 m from a main road (%)','Residents','Spread index (0 to 1)','Fuel stations','Schools','Health facilities'],[[name[c],n(fir[c]['buildings']),n(fir[c]['footprint_pct']),fir[c]['buildings_over_100m_from_major_road_pct'],n(fir[c]['residents_worldpop']),fir[c]['spread_index'],fir[c]['fuel_stations'],fir[c]['schools'],fir[c]['hospitals_clinics']] for c in code],[3.7,1.7,1.4,2.3,1.8,1.8,1.5,1.5,1.6],'Fire exposure within 1 km of each site',num=range(1,9),size=8.5)
para('Addis Ketema, which contains Merkato, has the highest spread index of the ten sub-cities in OpenStreetMap, which does not yet show Lemi Kura separately. In its built-up area, 82% of cells fall in the highest fifth for the city, against 49% in Arada, the next highest.')
para('In Merkato, 44% of buildings are more than 100 m from a main road. Engine access, alley width and hydrant positions need a field survey, because no open dataset covers them.')
method('This is a screening by indicators, because no open record gives the location of past fires. It keeps two questions apart: could a fire start and spread here, and would it be hard to reach?',[
 GOB+['Building cover and number of structures','CC BY 4.0 / ODbL'],WP+['People exposed; ignition sources','CC BY 4.0'],
 ['Fuel, markets, industry, schools, clinics',OSM,'129 fuel stations and 22 markets mapped in the city','Ignition sources; exposed assets','ODbL'],
 ['Main roads',OSM,'Tertiary and above','Distance for engines and hoses','ODbL'],
 ['Fire engine time','Modelled in section 4','Peak time, 7 mapped stations','Difficulty of response','This project'],
 ['Satellite fire detections','VIIRS, NASA FIRMS, 2022 to 2025','375 m sensor','Shown on the map only. Not used in the index','Open']],'Data used for the fire maps',
 '33_fire_method.png','Data, method steps and results of the fire work.','Flow diagram of fire data, six method steps and outputs',[
 ['1  Built-up grid','The city was divided into cells, and cells with few buildings were left out.','100 m cells with 2 or more buildings, averaged with their neighbours'],
 ['2  Ignition and spread','Four indicators were scaled from 0 to 1 and averaged.','Building cover; number of structures; residents; fuel, markets and industry. The first three run from the 5th to the 95th percentile of the built-up city. Equal weights'],
 ['3  Difficulty of response','Two indicators were scaled from 0 to 1 and averaged.','Distance to a main road: 50 m = 0, 1,000 m = 1. Fire engine time at peak: 5 min = 0, 80 min = 1. Equal weights'],
 ['4  Ranking','Each index was divided into five equal groups of cells. The two are mapped side by side.','“Highest” means the top fifth of the built-up city, not a measured fire rate'],
 ['5  Sensitivity test','The four spread indicators were re-weighted at random to see whether the highest fifth moves.','500 random sets of weights'],
 ['6  Site summary','Buildings, residents and mapped facilities were counted inside each buffer.','Outlying building: centre more than 100 m from a main road']],'Fire methodology, step by step',
 ['the fire maps','**Not tested against real fires.** AAFDRMC incident records with locations are needed for that.',
 '**Fairly stable to the choice of weights.** In half of the 500 random re-weightings, at least 86% of the highest fifth stayed there. In the worst 5%, 56% or less stayed. AAFDRMC should agree the weights.',
 '**Response difficulty is overstated in the east**, where the Bole and Lemi Kura stations are not mapped.',
 '**Building materials, wiring, alley width and hydrants are missing.** No open dataset covers them.'])
orient(True)
fig('12_fire_risk_screening.png',24.5,'Fire-risk screening: ignition and spread, and difficulty of response.','Two maps ranking fire spread and response difficulty',2500)
fig('13_fire_assets_six_sites.png',21,'Fire: exposed buildings, assets and access at each site.','Six small maps of buildings coloured by fire spread rank with facilities',2500)

# ---------- 6 Heat ----------
orient(False); H('6  Heat and thermal comfort')
para('**Heat is a moderate, comfort-level hazard in November.** In full sun between 10:00 and 16:00, moderate heat stress occurs in 38% to 75% of hours depending on the site. Strong heat stress occurs in 3% of hours at most.')
para('Shade removes the problem: it lowers the felt temperature at midday by about 9 °C. Early mornings are the opposite. At 06:00 the felt temperature is about 6 to 8 °C, so outdoor security queues at dawn will be cold.')
table(['Site','Surface temp. (°C)','Against city (°C)','Tree cover (%)','Felt in sun, median (°C)','Felt in shade, median (°C)','Hours with moderate heat (%)','Felt at 06:00 (°C)'],[[name[c],f"{float(hea[c]['lst_median_c']):.1f}",f"{float(hea[c]['lst_minus_city_c']):+.1f}",n(hea[c]['tree_pct']),f"{float(hea[c]['utci_sun_median_10_16h']):.1f}",f"{float(hea[c]['utci_shade_median']):.1f}",hea[c]['pct_10_16h_moderate_heat_sun'],f"{float(hea[c]['utci_dawn_median']):.1f}"] for c in code],[3.9,1.7,1.7,1.5,2.1,2.1,2.3,1.8],'Surface temperature and felt temperature (UTCI), November',num=range(1,8),size=8.5)
para('Surface temperature is the heat of roofs and ground seen by satellite. It is **not** air temperature. Merkato has the hottest surfaces, 2.9 °C above the city median, and Chaka the coolest, 3.9 °C below.')
fig('15_thermal_comfort_utci.png',16.2,'Felt temperature through the day in November, in sun and in shade.','Six charts of hourly UTCI in sun and shade')
method('Two different things are measured and kept apart: how hot surfaces are, from satellite, and how hot a person feels, from weather data.',[
 ['Surface temperature','Landsat 8 and 9, Collection 2 Level 2 (USGS)','18 scenes, 25 October to 5 December, 2022 to 2026','Surface heat map','Public domain'],
 ['Tree and built-up cover','ESA WorldCover 2021','10 m','Shade gap','CC BY 4.0'],
 ['Greenness','Sentinel-2, 29 October 2026','20 m vegetation index (NDVI)','Shade gap','Copernicus'],
 ['Hourly weather','ERA5 via Open-Meteo, November 2021 to 2025','3,600 hours, one grid cell','Felt temperature','CC BY 4.0'],
 ['Ground height','Copernicus DEM GLO-30','30 m','Height correction for each site','Copernicus']],'Data used for the heat maps',
 '34_heat_method.png','Data, method steps and results of the heat work.','Flow diagram of heat data, six method steps and outputs',[
 ['1  Surface temperature','Clouds and shadows were removed from each scene, and the middle value was taken for each cell.','Scenes under 25% cloud. 30 m cells. About 10:40 local time'],
 ['2  Difference from the city','The city median was subtracted.','Classes: within 1 °C, 1 to 3 °C, over 3 °C, hotter or cooler'],
 ['3  Shade gap','Built-up cells with few trees and little greenery were marked, then split by whether they are hotter than the city median.','100 m cells: built-up 20% or more, trees under 10%, NDVI under 0.3'],
 ['4  Felt temperature','The Universal Thermal Climate Index (UTCI) combines air temperature, humidity, wind and radiation. It was worked out for full sun and for shade.','Air temperature adjusted by 6.5 °C per km of height. Radiation by the SolarCal method. Ground reflects 25%. In shade, 40% of the sky is visible'],
 ['5  Heat stress hours','Hours above the standard UTCI limits were counted.','Moderate: over 26 °C. Strong: over 32 °C. Hours 10:00 to 16:00'],
 ['6  Site summary','Surface heat, trees and felt temperature were summarised for each site.','1 km buffers; weather at the site centre']],'Heat methodology, step by step',
 ['the heat maps','**Surface heat is measured, but only in mid-morning.** Surfaces are usually hotter in the afternoon, and the pattern may differ.',
 '**Felt temperature is calculated, not measured.** One weather cell serves all six sites, so differences between sites come only from height.',
 '**Crowds, walls and paving are not included.** They can make a queue feel hotter than the figures here. Measure on site in November.'])
orient(True)
fig('14_heat_surface_and_shade.png',24.5,'Surface heat, and built-up areas with few trees.','Two maps of surface temperature and shade gap',2500)
fig('16_heat_six_sites.png',21,'Surface heat inside each 1 km site buffer.','Six small maps of surface temperature anomaly',2500)

# ---------- 7 Air ----------
orient(False); H('7  Air quality')
mo=T('air_monitor_november.csv')
para('**Fine particles are a city-wide November concern.** The only reference monitor with usable data recorded a daily mean above the WHO guideline of 15 µg/m³ on 82 of 116 November days (71%).')
assert sum(int(r['days_over_15']) for r in mo)==82 and sum(int(r['days']) for r in mo)==116
table(['November','Days measured','Mean (µg/m³)','Days over 15','Highest day (µg/m³)'],[[r['year'],r['days'],f"{float(r['mean']):.1f}",r['days_over_15'],f"{float(r['max_day']):.1f}"] for r in mo],[3,3,3,3,3.6],'PM2.5 at the US diplomatic post monitor',num=range(1,5))
note('This monitor has no usable data for November 2022 or 2026.')
fig('18_air_pm25_monitor.png',14,'Measured PM2.5 in November, by hour and by day.','Charts of hourly and daily PM2.5 at the reference monitor')
para('Satellite data show nitrogen dioxide, mainly a traffic and combustion gas, at its highest over the west-central city. It is 1.9 times the city mean at Merkato and 1.7 times at Adwa. These pixels are several kilometres wide, so they cannot rank streets or venues.')
H('Proposed monitor positions',2)
para('Two monitors per site are proposed: one by the roadside where people arrive, and one upwind as a background reference. Daytime November wind is mainly from the east. Power, security and permission need checking on site.')
m=T('proposed_air_monitors.csv')
table(['Site','Roadside ID','Longitude, latitude','Background ID','Longitude, latitude'],[[name[c]]+sum([[r['id'],f"{r['lon']}, {r['lat']}"] for r in m if r['code']==c],[]) for c in code],[4.6,2.2,4,2.5,3.7],'Proposed air monitor positions')
method('Satellites give the city picture, one ground monitor gives real November values, and modelled traffic guides where new monitors should go.',[
 ['Nitrogen dioxide (NO2)','Sentinel-5P TROPOMI, November 2022 to 2025','Pixels several km wide, placed on a grid of about 2 km','City map','Copernicus'],
 ['PM2.5 map','ACAG V6.GL.02.02, Washington University, 2022','1 km, annual mean','City map','CC BY 4.0'],
 ['PM2.5 monitor','US diplomatic post, OpenAQ location 9714','Hourly, November 2021, 2023, 2024 and 2025','Measured November values','See OpenAQ'],
 ['Traffic load','Modelled in section 4','Trips on main roads','Near-road indicator','This project'],
 ['Wind direction','ERA5 via Open-Meteo, November 2021 to 2025','Hourly, 07:00 to 18:00','Upwind monitor position','CC BY 4.0']],'Data used for the air quality maps',
 '35_air_method.png','Data, method steps and results of the air quality work.','Flow diagram of air data, five method steps and outputs',[
 ['1  NO2 mean','All good readings from four Novembers were averaged. Each site was compared with the city mean.','Quality value over 0.75. Between 32 and 110 overpasses per cell'],
 ['2  PM2.5 map','The published map was cut to the city and used without change.','Annual mean 2022'],
 ['3  Monitor record','Daily means were compared with the World Health Organization (WHO) guideline.','A day needs 18 or more hourly values. 116 days qualify. Guideline: 15 µg/m³ over 24 hours'],
 ['4  Near-road indicator','Modelled traffic was spread out from each main road, fading with distance.','Gaussian, 100 m, stopping at 300 m. Scaled from 0 to 1. An index, not a concentration'],
 ['5  Monitor layout','The highest near-road point close to each site was chosen, then a low-traffic point on the upwind side.','Roadside: within 400 m of the site. Background: over 500 m from the roadside point']],'Air quality methodology, step by step',
 ['the air quality maps','**The monitor is reliable but is only one place.** It shows that November days often exceed the guideline. It cannot show which site is worse.',
 '**NO2 is a column of air seen from space**, not the concentration people breathe.',
 '**The PM2.5 map reads higher than the monitor**: 25 µg/m³ as an annual mean, against 17 measured in November. Use the map for pattern, not for values.',
 '**The near-road indicator depends on the traffic model** in section 4 and shares its limits.'])
orient(True)
fig('17_air_no2_pm25.png',24.5,'City-scale air quality from satellite: NO2 and PM2.5.','Two coarse maps of NO2 and PM2.5',2500)
fig('19_air_monitor_layout.png',21,'Near-road traffic indicator and proposed monitor layout.','Six small maps with proposed monitor positions',2500)

# ---------- 8 Flood ----------
orient(False); H('8  Flood')
cx={r['storm']:r for r in T('flood_city_exposure.csv')}; ck=T('flood_check.csv')[0]; rn={r['run']:r for r in T('flood_model_runs.csv')}; dr={r['return_period_y']:r for r in T('flood_design_rain.csv')}; rp=T('flood_reported_places.csv')
para(f"**Flood threatens preparation for COP32 more than the event itself.** The conference falls after the main rains. In the airport gauge record the wettest November day brought 25 mm, against {float(dr['5']['daily_mm']):.0f} mm for a 5-year storm. Site works, access roads and temporary structures will, however, go through the June to September 2027 rains.")
fig('25_flood_hazard_map.png',14.6,'Flood hazard map: the storm size at which each place floods to 0.2 m or more.','Map of Addis Ababa with flood classes for 5, 25 and 100 year storms and reported flood places')
H('What the maps show',2)
bul(f"**Flooding follows the rivers and streams.** A 25-year storm floods {cx['rp25']['pct_city']}% of the city, with about {n(cx['rp25']['buildings'])} buildings and {n(cx['rp25']['residents'])} residents in the flooded area. A 100-year storm raises this to {cx['rp100']['pct_city']}% and about {n(cx['rp100']['buildings'])} buildings.")
bul(f"**Drains matter as much as rain.** With no working drains, a 5-year storm floods {cx['rp5_blocked']['pct_city']}% of the city instead of {cx['rp5']['pct_city']}%, about the same as a 25-year storm. Clearing drains before June is therefore a sensible early step.")
bul('**Among the sub-cities, Kirkos, Akaki Kaliti and Nefas Silk have the largest flooded share** in a 25-year storm (5.3%, 4.8% and 3.9%).')
table(['Site','Area flooded, 5-year (%)','Area flooded, 25-year (%)','Area flooded, 100-year (%)','Buildings, 25-year','Residents, 25-year','Main road under 0.3 m, 25-year (m)','Nearest reported flood place'],[[name[c],flo[c]['pct_5y'],flo[c]['pct_25y'],flo[c]['pct_100y'],n(flo[c]['buildings_25y']),n(flo[c]['residents_25y']),n(flo[c]['main_road_m_25y']),{'AAICC':'CMC square, 2018','ADWA':'Piassa, 2015','STADIUM':'Weregenu, 2024'}.get(c,'None within 1 km')] for c in code],[3.4,1.6,1.6,1.7,1.8,1.8,2.2,2.9],'Modelled flood within 1 km of each site',num=range(1,7),size=8.5)
para(f'**At AAICC**, two drainage lines cross the buffer. One runs along the east side of the site and past the roundabout. **At the AI University position**, the river just to the north floods the largest share of any buffer, but few buildings stand there today. **At the stadium**, water collects where the channel meets the main road to the south-east. **Merkato** has a small flooded share but many buildings packed along its streams. Depth maps and close-ups of all six sites are at the end of this section (Figures {FG("26_flood_depth_5y_100y.png")} and {FG("27_flood_six_sites.png")}).')
H('Data used',2)
table(['Data','Source and period','Detail','Used for','Licence'],[
 ['Yearly highest daily rain','Addis Ababa Observatory, 1980 to 2018 (Agza 2026)','39 values, one gauge','Size of the 5, 25 and 100-year storms','CC BY 4.0'],
 ['Daily rain','NOAA GHCN-Daily, Addis Ababa Bole','25 complete years, 1964 to 1988','Season; wettest November day','Public domain'],
 ['Ground height','FABDEM V1-2, trees and buildings removed','30 m','Flow paths and water depth','CC BY-NC-SA 4.0'],
 ['Rivers and roads','OpenStreetMap, December 2026','Lines','Channel positions; flooded road length','ODbL'],
 ['Land cover','ESA WorldCover 2021','10 m map; most common class in each 30 m cell','Runoff and surface roughness','CC BY 4.0'],
 ['Soil texture','ISRIC SoilGrids 2.0','250 m','Soil group for runoff','CC BY 4.0'],
 ['Buildings','Google Open Buildings v3','Footprints','Buildings exposed','CC BY 4.0 / ODbL'],
 ['Residents','WorldPop 2025','100 m','Residents exposed','CC BY 4.0'],
 ['Reported floods','News reports, 2015 to 2026','18 named places','Check of the map','Cited in the table file']],[2.7,4.3,3.2,4,2.8],'Data used for the flood maps',size=8.5)
note('FABDEM does not allow commercial use. If these maps will be used commercially, replace it with a survey or LiDAR ground model.')
fig('28_flood_rain_season_design.png',15.6,'Rain season, design rain and design storms.','Four charts of monthly rain, wettest days, rainfall frequency and storm shape')
H('Methodology',2)
para('The approach follows a published study that modelled rain directly on the ground across the Akaki catchment (Carr and others, 2024). The model was rebuilt here in R and C++ so that every step can be re-run.')
fig('29_flood_method.png',16.6,'Data, method steps and results of the flood work. Numbers in brackets are map file numbers.','Flow diagram of flood data, six method steps and outputs')
table(['Step','What was done','Main settings'],[
 ['1  Design storm','A Gumbel curve was fitted to the yearly maxima. The Ethiopian Roads Authority formula turns daily rain into a 6-hour storm with its peak in the middle.','; '.join(f"{k}-year: {float(dr[k]['daily_mm']):.0f} mm a day, {float(dr[k]['h6_mm']):.0f} mm in 6 h" for k in('5','25','100'))+'. Full rain over the city, 70% outside it'],
 ['2  Runoff','Drain capacity is taken off first. The SCS curve number method then removes what soaks in.','Drains, half blocked: 8.6 mm/h built-up, 1.8 mm/h elsewhere. Curve numbers from USDA TR-55'],
 ['3  Terrain','The catchment was traced, culverts opened where roads block a stream, and river channels cut into the ground model.','Channels sized for a 2-year flood where the upstream area is over 5 km²'],
 ['4  Flow','A two-dimensional model moves water between cells, using the local inertial form of the shallow water equations (Bates and others, 2010).','1,458 km², 30 m cells, 12 hours simulated. No water lost or gained in the calculation'],
 ['5  Exposure','Buildings, residents and main roads were overlaid on the deepest water at each place. Patches under four cells were dropped.','Flooded: 0.2 m or more. Road blocked: 0.3 m or more'],
 ['6  Check','Reported flood places were compared with 3,000 random points on main roads.','Match: modelled flooding within 300 m in a 25-year storm']],[2.5,8,6.5],'Flood methodology, step by step',size=8.5)
H('How far to trust the flood map',2)
para(f"**The check against reported floods was weak.** The model shows flooding within 300 m of {ck['with_modelled_flood_300m']} of the {ck['reported_places']} reported places ({ck['pct']}%), against {ck['pct_random_main_road_points']}% of random main-road points. That gap could be chance (p = {ck['p_value_separate_places']}).")
bul('**Found:** ' + ', '.join(re.sub(r' \(.*','',r['place']) for r in rp if r['flooded_within_300m']=='TRUE')+'.')
bul('**Missed:** ' + ', '.join(re.sub(r' \(.*','',r['place']) for r in rp if r['flooded_within_300m']!='TRUE')+'. Several positions are area centres, not flood spots. The CMC point, for example, is 430 m from the nearest modelled flooding, although the model does flood the line beside the roundabout.')
para('**A blank area is not a safe area.** The model has no street drains, surveyed channels, walls or bridge decks, so it can miss streets that flood because a drain is blocked or too small.')
bul(f"**River peaks are plausible, not proven.** The model gives {n(rn['rp100']['peak_q_akaki_m3s'])} m³/s at Akaki for the 100-year storm. Two published estimates are 635 and 925 m³/s.")
bul(f"**One setting was added after the first runs.** Equal rain over the whole catchment gave {n(rn['rp25_uniform']['peak_q_akaki_m3s'])} m³/s for a 25-year storm, above both 100-year estimates. Rain outside the city was therefore cut to 70%. This averages 81% over the catchment, close to the 80% that a standard formula gives. Because the river peaks prompted the change, they are not an independent test. At the six sites it changes the 25-year flooded area by less than one percentage point.")
bul(f"**Building counts may be low.** The published study counts 44,544 buildings exposed in a 5-year storm. This model counts about {n(cx['rp5']['buildings'])} in 0.2 m or more of water. Differences in rain, drains and depth limits have not been separated.")
bul('**Rainfall comes from the past.** No climate change allowance is included.')

orient(True)
fig('26_flood_depth_5y_100y.png',24.5,'Modelled flood depth in a 5-year and a 100-year storm.','Two maps of flood depth in Addis Ababa',2500)
fig('27_flood_six_sites.png',20.4,'Flood hazard inside each 1 km site buffer.','Six small maps of flood classes with flooded buildings in red',2500)
# ---------- 9 Crowd ----------
orient(False); H('9  Crowds and pedestrians')
para('Residents and gathering places are shown beside the places where pedestrians are killed or seriously hurt. The strongest pedestrian cluster is around the Adwa Museum. No delegate numbers are assigned to sites.')
method(None,[WP+['Residents per hectare','CC BY 4.0'],
 ['Markets, stadiums, universities, light rail',OSM,'Mapped points and lines','Gathering places','ODbL'],
 ['Pedestrian crashes','Supplied police file, 2022/23','1,118 fatal or serious pedestrian records','Pedestrian harm','Owner’s terms']],'Data used for the crowd and pedestrian map',None,None,None,[
 ['1  Residents','The population grid was turned into residents per hectare.','100 m cells. Classes: 25, 75, 150 and 300 per hectare'],
 ['2  Gathering places','Markets, stadiums, universities and the light rail were placed on top.','Only places mapped in OpenStreetMap'],
 ['3  Pedestrian harm','A density surface was made from fatal and serious pedestrian crashes only.','Gaussian kernel, 350 m, 100 m cells, per km² per year. Under 1 is left blank']],'Crowd and pedestrian methodology, step by step',
 ['the crowd map','**It shows residents, not event crowds.** Delegates, visitors, vendors and daytime workers are not counted.','**Crowd crush and queue length are not modelled.** They need gate positions, capacities and the event programme.'])
orient(True)
fig('20_crowd_pedestrian_exposure.png',23,'Crowd and pedestrian exposure.','Two maps of residential density and serious pedestrian crashes',2500)

# ---------- 9 Multi-hazard ----------
orient(False); H('10  Risk matrices and first actions')
para('Each hazard is scored for likelihood and consequence from 1 to 5. Hazards are never added together. How strong the evidence is differs: crash scores rest on police records, fire and heat scores on partial evidence, access and flood on models, and air on city-scale data. Flood scores describe the June to September rains; the others describe event conditions in November or the full crash year.')
fig('22_risk_matrices_six_sites.png',15.6,'Provisional 5 x 5 risk matrix for each site.','Six risk matrices with hazard labels')
fig('23_multi_hazard_summary.png',14.5,'Scores behind the ratings in Table 1. Read down a column; do not add across.','Grid of provisional scores for six hazards at six sites')
H('How the scores were set',2)
para('The scores use only results shown in this report, plus one published event: the 2024 Shema Tera fire adds one point to Merkato’s fire consequence.')
table(['Step','What was done','Main settings'],[
 ['1  Choose measures','One measure of likelihood and one or more of consequence were chosen for each hazard.','See the scoring rules below'],
 ['2  Score','Each measure was turned into a score from 1 to 5 with fixed cut points, the same for all six sites.','Cut points are a first proposal'],
 ['3  Multiply','Likelihood was multiplied by consequence.','Low 1 to 4, moderate 5 to 9, high 10 to 16, extreme 17 to 25'],
 ['4  Keep apart','Hazards were placed side by side in each matrix. They were not added or averaged.','Six scores per site'],
 ['5  Validate','AAFDRMC reviews the rules, and the scores are then run again.','Rules are in tables/risk_matrix_rules.csv and R/10_risk_summary.R']],[2.8,7.4,6.8],'Risk scoring methodology, step by step',size=8.5)
rl=T('risk_matrix_rules.csv'); table(['Hazard','Axis','Rule'],[[r['hazard'],r['axis'],r['rule'].replace('26 C','26 °C').replace('32 C','32 °C')] for r in rl],[2.6,2.5,11.9],'Provisional scoring rules, for AAFDRMC to revise',size=8.5)
para('**The scores order the work; they do not measure risk.** A score near a cut point can move a full class with a small change in the rule. Compare sites within one hazard, not one hazard with another.')
H('First actions',2)
src=open(P+'R/10_risk_summary.R',encoding='utf8').read(); acts={c:re.findall(r'"((?:[^"\\]|\\.)*)"',re.search(r'\n  '+c+r' = c\((.*?)\)[,)]?\n',src).group(1)) for c in code}
assert all(len(v)==4 for v in acts.values()),acts
table(['Site','Do first','Then'],[[name[c],acts[c][0],' '.join(acts[c][1:])] for c in code],[3.2,6,7.8],'Suggested first actions at each site')

# ---------- 10 Limits ----------
H('11  Limits and next steps')
H('What these results cannot tell you',2)
for t in ['**Site outlines.** All six come from the user’s own layer, including the whole Chaka project area. The 1 km buffer is measured out from each outline, so the large sites carry large buffers.',
 '**Fire.** The maps are a screening, not an incident record. Fire station and hydrant data are incomplete or missing.',
 '**Crashes.** One year of data, no traffic counts, and some doubtful locations. A hotspot shows where crashes concentrate, not why.',
 '**Newer roads.** Roads near Chaka and the AI University may have been built after the crash year.',
 '**Travel times.** All are modelled from assumed speeds.',
 '**Air and weather.** One monitor and one weather grid cell stand for the whole city. The satellite PM2.5 map is an annual mean for 2022 and reads 25 µg/m³ at the monitor, against a measured November mean of 17.']: bul(t)
bul('**Flood.** Modelled at 30 m without street drains, surveyed channels or walls. It was not clearly better than chance at finding reported flood places.')
H('Next steps',2)
for t in ['Confirm the six site boundaries and entry gates.','Obtain AAFDRMC fire logs, station and hydrant positions, then rebuild the fire maps.','Ask the police for two or more further years of crashes, and check the repeated locations.','Obtain the official flood-prone location list and drain records, then retest and correct the flood model before the June 2027 rains.','Collect traffic counts or vehicle speeds on the main approaches.','Measure heat and PM2.5 at the sites during November.','Hold a validation workshop with AAFDRMC to agree weights, thresholds and scores.']: para(t,'List Number')

# ---------- Annexes ----------
H('Annex A  Site fact sheets',1,True)
para('One page per site: context, six hazard maps, risk matrix and first actions.',keep=True)
for i,c in enumerate(code,1):
    p=H(f'{i}  {reg[c]["name"]}',2,i>1); fig(f'24_factsheet_{i}_{c}.png',16.8 if i>1 else 15.6,f'Fact sheet, {name[c]}.',f'One-page fact sheet for {name[c]}',2100)
H('Annex B  Site context maps',1,True)
for i,c in enumerate(code,1): fig(f'21_context_{i}_{c}.png',12.6,f'Site context, {name[c]}.',f'Context map of {name[c]} with roads, buildings and facilities',1700)
H('Annex C  Data and sources',1,True)
table(['Data','Source and date','Licence'],[
 ['Crashes','Supplied file, 22,741 records, 2015 E.C.','Owner’s terms'],['Roads, facilities, boundaries, light rail','OpenStreetMap, December 2026','ODbL'],['Buildings','Google Open Buildings v3','CC BY 4.0 / ODbL'],['Population','WorldPop 2025, 100 m','CC BY 4.0'],['Surface temperature','Landsat 8 and 9, Collection 2 Level 2, USGS','Public domain'],['Land cover','ESA WorldCover 2021','CC BY 4.0'],['Vegetation index','Sentinel-2, 29 October 2026','Copernicus'],['Elevation','Copernicus DEM GLO-30','Copernicus'],['Weather','ERA5 via Open-Meteo, November 2021 to 2025','CC BY 4.0'],['NO2','Sentinel-5P, November 2022 to 2025','Copernicus'],['PM2.5 surface','ACAG V6.GL.02.02, Washington University, 2022','CC BY 4.0'],['PM2.5 monitor','OpenAQ location 9714','See OpenAQ'],['Flood inputs','Listed in section 8, Data used','See section 8'],['Fire hot spots','VIIRS, NASA FIRMS, 2022 to 2025','Open']],[5,8.4,3.6],'Datasets used')
H('Published figures',2)
for t in ['Concept note: Site-Level Multi-Hazard Assessment and Hazard Mapping for Six Priority Locations in Addis Ababa in Support of COP32. SSGI and AAFDRMC, December 2026.',
 'Road speeds: Sileshi Setito (2019), Addis Ababa University. etd.aau.edu.et/items/b4ce9855-f5c0-4984-b5f9-e475782e1cb5',
 'Fire station list: Scientific Reports (2025). nature.com/articles/s41598-025-96776-z',
 'Fires in the year to October 2024, and the Shema Tera fire: Addis Fortune. addisfortune.news',
 'Flood method: Carr and others (2024), Frontiers in Environmental Science 12:1330295. Flow scheme: Bates and others (2010), Journal of Hydrology 387.',
 'Flood rainfall: Agza (2026), Hydrology 14(1), 1-14. River peaks: Beyene (2016) and Balta, SSRN 5415438. Rain over an area: Keers and Wescott (1977).',
 'Reported floods: source of each place is in tables/flood_reported_places.csv.',
 'R code, processed data and all map images: folder addis_cop32_hazard. Methods and re-run steps are in its README.md.']: bul(t)

# ---------- TOC ----------
def tocp(t,l,bm,first,last):
    p=OE('w:p'); tocmark._p.addprevious(p); from docx.text.paragraph import Paragraph; q=Paragraph(p,tocmark._parent); q.style=st[f'TOC {l}']
    def fc(k): r=q.add_run(); e=OE('w:fldChar'); e.set(qn('w:fldCharType'),k); r._r.append(e)
    if first:
        fc('begin'); r=q.add_run(); e=OE('w:instrText'); e.set(qn('xml:space'),'preserve'); e.text='TOC \\o "1-2" \\h \\z \\u'; r._r.append(e); fc('separate')
    h=OE('w:hyperlink'); h.set(qn('w:anchor'),bm); q._p.append(h); k=len(q._p); q.add_run(t+'\t'); fld(q,f'PAGEREF {bm} \\h',str(pages.get(t,'')))
    for e in list(q._p)[k:]: h.append(e)
    if last: fc('end')
hh=[x for x in heads if x[1]==1 or x[0][0].isdigit() is False and False or x[1]==1]
for i,(t,l,bm) in enumerate(hh): tocp(t,l,bm,i==0,i==len(hh)-1)
d.element.body.iter(); 
for e in d.element.body.iter(qn('w:instrText')):
    if e.text.startswith('TOC'): e.text='TOC \\o "1-1" \\h \\z \\u'
tocmark._p.getparent().remove(tocmark._p)
d.core_properties.title='Multi-hazard mapping of six COP32 priority sites in Addis Ababa'; d.core_properties.author='SSGI / AAFDRMC (draft)'; d.core_properties.subject='COP32 site hazard assessment'; d.core_properties.comments=''
for t in d.tables:
    for c in t._cells:
        for q in c.paragraphs:
            for r in q.runs: r.text=r.text.replace('on this sheet','for this site') if 'on this sheet' in r.text else r.text
json.dump(FNEW,open(P+'report/fignums.json','w'),indent=0)
if FNEW!=FN: print('FIGURE NUMBERS CHANGED: build again')
d.save(OUT); json.dump([h[0] for h in hh],open('/tmp/heads.json','w')); print(cnt,os.path.getsize(OUT)/1e6)
