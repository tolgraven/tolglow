"""Render packet-derived channel levels for the held cue replay."""
import io
import json
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from PIL import Image

root = Path(__file__).resolve().parent
capture = json.loads((root / "candidate" / "capture.json").read_text())
assert capture == json.loads((root / "stock" / "capture.json").read_text())
series = capture["transitions"]
channels = [("1 / 1", "Persistent wash", "#89c4bc"),
            ("1 / 2", "Push hold", "#f5af6d"),
            ("2 / 1", "Persistent wash", "#95b6ed"),
            ("2 / 2", "Lost browser hold", "#dd94aa")]

def frame(end):
    fig, axes = plt.subplots(4, 1, figsize=(8.8, 4.9), dpi=105, sharex=True)
    fig.subplots_adjust(left=.25, right=.955, top=.79, bottom=.17, hspace=.24)
    fig.patch.set_facecolor("#141b22")
    fig.text(.045,.90,"Quantized cue output",color="#f0f2f2",fontsize=20,weight="semibold")
    fig.text(.045,.835,"Four dimmer channels captured from two ArtDMX universes",color="#bfc9ca",fontsize=11)
    for idx,(ax,(address,label,color)) in enumerate(zip(axes, channels), 1):
        ax.set_facecolor("#1c262e")
        rows = [r for r in series if r[0] <= end]
        x = [r[0]/1000 for r in rows] + [end/1000]
        y = [r[idx] for r in rows] + [rows[-1][idx]]
        ax.step(x,y,where="post",color=color,lw=2.5,zorder=3)
        ax.set(xlim=(0,3.1),ylim=(-30,285),yticks=[], xticks=[0,.5,1,1.5,2,2.5,3])
        ax.grid(axis="x",color="#43505a",lw=.6)
        ax.tick_params(axis="both", colors="#cad2d5",labelsize=9,length=0,pad=4)
        for spine in ax.spines.values(): spine.set_visible(False)
        ax.text(-.03,.65,label,ha="right",va="center",color=color,fontsize=10,transform=ax.transAxes)
        ax.text(-.03,.24,"Universe / slot  "+address,ha="right",va="center",color="#bdc5c9",fontsize=8,transform=ax.transAxes)
        ax.text(.99,.62,str(y[-1]),ha="right",va="center",color="white",fontsize=10,
                bbox={"facecolor":"#1c262e","edgecolor":"none","pad":1},transform=ax.transAxes)
    axes[-1].set_xlabel("Show time (seconds)",color="#bdc5c9",fontsize=9)
    fig.text(.045,.037,"After 3 s the four levels held steady through 16.25 s, including the browser cue’s scheduled beat.",color="#cad2d5",fontsize=9)
    buf = io.BytesIO()
    fig.savefig(buf,format="png",facecolor=fig.get_facecolor())
    plt.close(fig)
    buf.seek(0)
    return Image.open(buf).convert("RGB")

if __name__ == "__main__":
    frame(3000).save(root / "cue-output.png")
    frames = [frame(t) for t in [0,500,1000,1500,2000,2250,2500,3000]]
    frames[0].save(root / "cue-output.gif",save_all=True,append_images=frames[1:],
                   duration=[450,450,700,450,700,450,650,1300],loop=0)
