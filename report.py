from pathlib import Path
import json, subprocess,sys,shutil
from PIL import Image,ImageDraw,ImageFont
root=Path('/tmp/tl-resume-646')
media=root/'media';media.mkdir(exist_ok=True)
head=sys.argv[1]
arm=sys.argv[2] if len(sys.argv)>2 else 'final'
b=json.loads((root/'base/receipt.json').read_text())
c=json.loads((root/arm/'receipt.json').read_text())
offline={'disconnected continuation','disconnected wheel','disconnected Safari events','disconnected touch','gesture started offline','old gesture after reconnect'}
for receipt,old in [(b,True),(c,False)]:
 assert sum(len(row['cancel']) for row in receipt['reports'] if row['label'] in offline)==12
 for row in receipt['reports']:
  expected=old if row['label'] in offline else row['label']!='ordinary scroll'
  assert row['cancel']==[expected]*len(row['cancel']),(expected,row)
 assert len(receipt['posts'])==3 and receipt['errors']==[] and receipt['final']=='±4 bars'
small=ImageFont.truetype('/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf',16)
bold=ImageFont.truetype('/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf',22)
frames=[]
for file,title,sub in [('01-connected','Connected · ±4 bars','A trackpad spread changed the shared window from ±8 to ±4 bars.'),
 ('02-disconnected','Disconnected · previous sample','Wheel, touch, and Safari-style pinch events kept their browser defaults.'),
 ('03-reconnected','Reconnected · ±2 bars','The unfinished gesture stayed with the browser. A new spread zoomed in.')]:
 im=Image.open(root/arm/(file+'.png')).convert('RGB')
 board=Image.new('RGB',(im.width+32,im.height+100),'#131815')
 board.paste(im,(16,84))
 draw=ImageDraw.Draw(board)
 draw.text((16,12),title,font=bold,fill='#edf3ed');draw.text((16,48),sub,font=small,fill='#bfcbc3')
 board.save(media/(file+'.png'));frames.append(board)
frames[0].save(media/'reconnect.gif',save_all=True,append_images=frames[1:],duration=[1600,2000,1800],loop=0)
for label, folder in [('base','base'),('final',arm)]:shutil.copyfile(root/folder/'receipt.json',media/(label+'.json'))
for f in ['browser.cjs','http.clj','report.py']:shutil.copyfile(root/f,media/f)
def git(*args,data=None):return subprocess.check_output(['git','-C','/workspace/tolglow',*args],input=data).strip()
entries=[]
for p in sorted(media.iterdir()):
 blob=git('hash-object','-w','--stdin',data=p.read_bytes())
 entries.append(b'100644 blob '+blob+b'\t'+p.name.encode()+b'\n')
tree=git('mktree',data=b''.join(entries)).decode()
sha=git('commit-tree',tree,'-m','Capture Timeline pinch through a disconnected show at '+head[:12]).decode()
git('push','origin',sha+':refs/heads/media/timeline-pinch-availability-'+head[:10])
(root/'media.sha').write_text(sha+'\n')
print(sha)
