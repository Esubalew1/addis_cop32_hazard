"""Builds Addis_COP32_Hazard_Atlas.pdf: one map per page, each method diagram before its maps. Needs pymupdf and Pillow."""
import glob,io,os,re,pymupdf
from PIL import Image
R=os.path.dirname(os.path.dirname(os.path.abspath(__file__))); m=sorted(glob.glob(R+'/maps/*.png')); n=lambda p:int(os.path.basename(p)[:2])
order=[23,30,1,31,*range(2,9),32,9,10,11,33,12,13,34,14,15,16,35,17,18,19,29,25,26,27,28,20,22,24,21,36,37,38,41,42,39,40]
files=[p for k in order for p in m if n(p)==k]; assert sorted(files)==m,set(m)-set(files)
d=pymupdf.open(); toc=[]
for f in files:
    im=Image.open(f).convert('RGB'); im.thumbnail((1900,3800),Image.LANCZOS); b=io.BytesIO(); im.save(b,'JPEG',quality=88)
    w=880 if im.width>1.4*im.height else 760; p=d.new_page(width=w,height=w*im.height/im.width); p.insert_image(p.rect,stream=b.getvalue()); toc.append([1,os.path.basename(f)[:-4].replace('_',' '),len(d)])
d.set_toc(toc); d.set_metadata({'title':'Multi-hazard map atlas, six COP32 sites, Addis Ababa'}); d.save(R+'/Addis_COP32_Hazard_Atlas.pdf'); print(len(d),'pages')
