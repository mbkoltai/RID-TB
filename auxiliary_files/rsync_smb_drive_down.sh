# access Q drive
# cd /run/user/1001/gvfs/smb-share\:server\=fi--san03.dide.ic.ac.uk\,share\=homes/mkoltai/research/models/TB_init/
# rsync -au --exclude=".*" --no-perms TB_papers/ ~/Desktop/research/models/TB_init/background/TB_papers/
rsync -au --exclude=".*" --no-perms /run/user/1001/gvfs/smb-share\:server\=fi--san03.dide.ic.ac.uk\,share\=homes/mkoltai/research/models/RID-TB/background/ background/
rsync -au --exclude=".*" --no-perms /run/user/1001/gvfs/smb-share\:server\=fi--san03.dide.ic.ac.uk\,share\=homes/mkoltai/research/models/RID-TB/data/ data/
rsync -au --exclude=".*" --no-perms /run/user/1001/gvfs/smb-share\:server\=fi--san03.dide.ic.ac.uk\,share\=homes/mkoltai/research/models/RID-TB/output/ output/
