"""Video (10 s, 1280x720, 30 fps) del elipsoide de nicho climático de Neomonachus tropicalis
girando en espacio ambiental (TSM media, intervalo anual de TSM, salinidad media).
Uso: python3 video_elipsoide.py <carpeta_fig_bin> <salida.mp4> [--frames i,j,...]"""
import sys, subprocess, pathlib
import numpy as np, pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from scipy.stats import chi2

base = pathlib.Path(sys.argv[1]); out = pathlib.Path(sys.argv[2])
solo = [int(x) for x in sys.argv[4].split(",")] if len(sys.argv) > 4 and sys.argv[3] == "--frames" else None
W, H, FPS, DUR = 1280, 720, 30, 10
N = FPS * DUR
rng = np.random.default_rng(2026)

bg = pd.read_csv(base / "espacio_fondo.csv"); oc = pd.read_csv(base / "espacio_presencias.csv")
el = pd.read_csv(base / "elipsoide.csv"); v = list(el["var"]); mu = el["mu"].values; S = el[v].values
bp = bg[bg.periodo == "presente"].sample(1800, random_state=1)
bl = bg[bg.periodo == "21ka"].sample(1800, random_state=1)
bp = bp[bp.sss_mean > 33.3]; bl = bl[bl.sss_mean > 33.3]          # excluye desembocaduras (baja salinidad)
hi = oc[oc.tipo != "arqueologico"]; ar = oc[oc.tipo == "arqueologico"]

# Superficie del elipsoide de 95 %
c = chi2.ppf(0.95, 3); w, V = np.linalg.eigh(S)
u, t = np.meshgrid(np.linspace(0, 2 * np.pi, 40), np.linspace(0, np.pi, 22))
esf = np.stack([np.cos(u) * np.sin(t), np.sin(u) * np.sin(t), np.cos(t)], -1)
E = esf @ (V @ np.diag(np.sqrt(w * c))).T + mu
X, Y, Z = E[..., 0], E[..., 1], E[..., 2]

plt.rcParams.update({"font.size": 15, "font.family": "DejaVu Sans"})
fig = plt.figure(figsize=(W / 100, H / 100), dpi=100)
ax = fig.add_axes([0.0, 0.02, 0.70, 0.90], projection="3d")
fig.text(0.03, 0.94, r"Nicho climático de la foca monje del Caribe ($\it{Neomonachus\ tropicalis}$)", fontsize=20, weight="bold")
fig.text(0.03, 0.895, "Elipsoide de 95 % ajustado a los registros de 1494–1952 y ambientes disponibles en el área accesible (M)", fontsize=14, color="#444")
leg = [Line2D([], [], ls="", marker="o", ms=8, color="#9e9e9e", label="Ambientes en M, presente"),
       Line2D([], [], ls="", marker="o", ms=8, color="#4a90c2", label="Ambientes en M, UMG (21 ka)"),
       Line2D([], [], ls="", marker="o", ms=8, color="#1b1b1b", label=f"Registros históricos (n = {len(hi)})"),
       Line2D([], [], ls="", marker="s", ms=8, mfc="none", mec="#e08a00", mew=2, label=f"Registros arqueológicos (n = {len(ar)})"),
       Line2D([], [], color="#c2185b", lw=3, label="Elipsoide de nicho (95 %)"),
       Line2D([], [], ls="", marker="P", ms=12, color="#c2185b", label="Centroide del nicho")]
fig.legend(handles=leg, loc="center left", bbox_to_anchor=(0.69, 0.55), frameon=False, fontsize=14)
fig.text(0.70, 0.20, "El clima del UMG (azul) queda\nfuera del elipsoide: el nicho\nhistórico está truncado por el\nclima disponible.", fontsize=13, color="#333", va="top")

ax.scatter(bp.sst_mean, bp.sst_range, bp.sss_mean, s=4, c="#9e9e9e", alpha=0.25, depthshade=False)
ax.scatter(bl.sst_mean, bl.sst_range, bl.sss_mean, s=4, c="#4a90c2", alpha=0.30, depthshade=False)
ax.plot_wireframe(X, Y, Z, color="#c2185b", lw=0.5, alpha=0.45, rstride=1, cstride=1)
ax.scatter(hi.sst_mean, hi.sst_range, hi.sss_mean, s=28, c="#1b1b1b", depthshade=False)
ax.scatter(ar.sst_mean, ar.sst_range, ar.sss_mean, s=40, marker="s", facecolors="none", edgecolors="#e08a00", linewidths=1.8, depthshade=False)
ax.scatter([mu[0]], [mu[1]], [mu[2]], s=260, marker="P", c="#c2185b", depthshade=False)
ax.set_xlabel("TSM media (°C)", labelpad=10); ax.set_ylabel("Intervalo anual de TSM (°C)", labelpad=10)
ax.set_zlabel("Salinidad media", labelpad=10)
# límites que contienen todo el elipsoide (en 3D matplotlib no recorta lo que sale de los ejes)
lim = lambda a, b: (min(a.min(), b) , max(a.max(), b))
ax.set_xlim(min(X.min(), 21) - 0.2, max(X.max(), 30) + 0.2)
ax.set_ylim(min(Y.min(), 0) - 0.5, max(Y.max(), 20) + 0.5)
ax.set_zlim(min(Z.min(), 33.3) - 0.1, max(Z.max(), 37.4) + 0.1)
ax.set_yticks([0, 5, 10, 15, 20]); ax.set_zticks([34, 35, 36, 37])
ax.set_box_aspect((1, 1, 0.8))

def vista(i):
    ax.view_init(elev=22 + 8 * np.sin(2 * np.pi * i / N), azim=-60 + 360 * i / N)

if solo is not None:
    for i in solo:
        vista(i); fig.savefig(out.parent / f"prueba_{i:03d}.png", dpi=100)
    sys.exit()

tmp = out.with_name(out.stem + "_tmp.mp4")
ff = subprocess.Popen(["ffmpeg", "-y", "-loglevel", "error", "-f", "rawvideo", "-pix_fmt", "rgba", "-s", f"{W}x{H}",
                       "-r", str(FPS), "-i", "-", "-c:v", "libx264", "-crf", "18", "-preset", "veryfast",
                       "-pix_fmt", "yuv420p", "-movflags", "+faststart", str(tmp)], stdin=subprocess.PIPE)
for i in range(N):
    vista(i); fig.canvas.draw()
    ff.stdin.write(np.asarray(fig.canvas.buffer_rgba()).tobytes())
ff.stdin.close()
if ff.wait() == 0:
    tmp.rename(out); print("listo:", out)
