import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, Ellipse, FancyArrowPatch
from matplotlib.lines import Line2D
plt.rcParams['font.family']='Liberation Serif'
fig,ax=plt.subplots(figsize=(7.2,3.2),dpi=400)
ax.set_xlim(-0.2,10.4); ax.set_ylim(0,4.45); ax.axis('off')
lw=1.3
# X
ax.add_patch(Ellipse((1.15,2.55),2.4,1.7,fill=False,lw=lw))
ax.text(1.15,2.55,'Democracy\n(X)',ha='center',va='center',fontsize=12,linespacing=1.3)
# M
ax.add_patch(FancyBboxPatch((3.4,0.95),3.2,3.2,boxstyle='round,pad=0.02,rounding_size=0.25',fill=False,lw=lw))
ax.text(5.0,3.75,'Statistical capacity (M)',ha='center',va='center',fontsize=12)
for i,lab in enumerate(['Dissemination','Production','Infrastructure']):
    y=3.05-i*0.78
    ax.add_patch(FancyBboxPatch((3.85,y-0.28),2.3,0.56,boxstyle='round,pad=0.01,rounding_size=0.12',fill=False,lw=0.9))
    ax.text(5.0,y,lab,ha='center',va='center',fontsize=11)
# Y
ax.add_patch(Ellipse((8.95,2.55),2.4,1.7,fill=False,lw=lw))
ax.text(8.95,2.55,'SDG\nperformance\n(Y)',ha='center',va='center',fontsize=12,linespacing=1.3)
ax.add_patch(FancyArrowPatch((2.37,2.55),(3.38,2.55),arrowstyle='-|>',mutation_scale=16,lw=lw,color='k'))
ax.add_patch(FancyArrowPatch((6.62,2.55),(7.73,2.55),arrowstyle='-|>',mutation_scale=16,lw=lw,color='k',linestyle=(0,(4,3))))
# legend
ax.add_line(Line2D([1.4,2.2],[0.35,0.35],color='k',lw=lw)); ax.text(2.35,0.35,'Estimated in this study',va='center',fontsize=10.5)
ax.add_line(Line2D([5.6,6.4],[0.35,0.35],color='k',lw=lw,linestyle=(0,(4,3)))); ax.text(6.55,0.35,'Not tested (Appendix G)',va='center',fontsize=10.5)
fig.savefig('/mnt/project-files/figures/figure1_conceptual_framework.png',bbox_inches='tight',pad_inches=0.08,facecolor='white')
