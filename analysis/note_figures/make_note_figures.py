# Plain-label figures for the research note. Reads results tables from files 08 and 09.
# Run from analysis/note_figures/: python make_note_figures.py (needs matplotlib).
# Figure 1 intervals = estimate +/- 1.96 x bootstrap standard error.
import csv,matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
plt.rcParams.update({"font.size":10,"axes.spines.top":False,"axes.spines.right":False})
T="../../results/tables/"
OUT="../../results/figures/"
rows=list(csv.DictReader(open(T+"08_cs_group_estimates.csv")))
series=[("growth_group","Growth statistics (national accounts system and GDP base year)","#1f5fbf",-0.1),
        ("price_group_no_coicop","Price statistics (CPI base year)","#d9822b",0.1)]
fig,ax=plt.subplots(figsize=(7.5,3.8),dpi=200)
for key,lab,col,off in series:
    r=[x for x in rows if x["outcome"]==key]; r.sort(key=lambda x:int(x["event_time"]))
    t=[int(x["event_time"])+off for x in r]; e=[float(x["estimate"]) for x in r]
    se=[float(x["std_error"]) if x["std_error"] not in("NA","") else 0 for x in r]
    ax.errorbar(t,e,yerr=[1.96*s for s in se],fmt="o",color=col,capsize=3,lw=1.4,ms=5,label=lab)
ax.axhline(0,color="#555",lw=0.8); ax.axvline(-0.5,color="#999",ls="--",lw=0.8)
ax.set_xticks(range(-3,4)); ax.set_xticklabels(["3 years\nbefore","2 years\nbefore","1 year\nbefore","Onset\nyear","1 year\nafter","2 years\nafter","3 years\nafter"])
ax.set_ylabel("Change in score (0 to 100)\nrelative to the year before onset")
ax.legend(frameon=False,loc="upper left",fontsize=8.5)
fig.tight_layout(); fig.savefig(OUT+"note_fig1_growth_vs_price.png")
names={"UKR":"Ukraine","TCD":"Chad","SLV":"El Salvador","SLE":"Sierra Leone","SEN":"Senegal","SDN":"Sudan","MUS":"Mauritius","MNG":"Mongolia","MMR":"Myanmar","MLI":"Mali","MEX":"Mexico","LBN":"Lebanon","KOR":"South Korea","KGZ":"Kyrgyzstan","GUY":"Guyana","GTM":"Guatemala","GRC":"Greece","GNB":"Guinea-Bissau","GIN":"Guinea","GEO":"Georgia","GAB":"Gabon","CIV":"Côte d'Ivoire","BLR":"Belarus","BFA":"Burkina Faso","BEN":"Benin","ARM":"Armenia"}
L=[x for x in csv.DictReader(open(T+"09_leave_one_out.csv")) if x["comparison"]=="growth_vs_price_no_coicop"]
fig,axs=plt.subplots(1,2,figsize=(7.5,6.2),dpi=200,sharey=True)
for ax,h,title in zip(axs,[1,2],["One year after onset","Two years after onset"]):
    r=[x for x in L if int(x["event_time"])==h]
    full=[x for x in r if x["dropped"].startswith("none")][0]
    rest=sorted([x for x in r if not x["dropped"].startswith("none")],key=lambda x:names.get(x["dropped"],x["dropped"]),reverse=True)
    allr=rest+[full]
    for i,x in enumerate(allr):
        isf=x is full; c="#c0392b" if isf else "#333"
        ax.plot([float(x["ci_low"]),float(x["ci_high"])],[i,i],color=c,lw=1.2)
        ax.plot(float(x["estimate"]),i,"o",color=c,ms=4)
    ax.axvline(0,color="#555",lw=0.8)
    ax.set_yticks(range(len(allr))); ax.set_yticklabels([("Full sample" if x is full else names.get(x["dropped"],x["dropped"])) for x in allr],fontsize=8)
    ax.set_title(title,fontsize=10); ax.set_xlabel("Gap: growth minus price (points)",fontsize=9)
axs[0].set_ylabel("Eroding country left out")
fig.tight_layout(); fig.savefig(OUT+"note_fig2_leave_one_out.png")
