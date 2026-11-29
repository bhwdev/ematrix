# Translate ement.el names to ematrix names.  Used for the fork's rename
# and for porting later upstream patches:
#   sed -f scripts/ement-to-ematrix.sed upstream.patch > ematrix.patch
# Diff headers are translated too (a/ement-room.el -> a/ematrix-room.el).

# Protect references to the upstream project.
s|alphapapa/ement\.el|@@EMATRIX_UPSTREAM@@|g
s|elpa\.gnu\.org/packages/ement|@@EMATRIX_ELPA@@|g
s|#ement\.el:matrix\.org|@@EMATRIX_ROOM@@|g

# The E2EE proxy's admin API prefix and markers.
s|/_ement\>|/_ematrix|g

# Symbols, files and features.
s|\<ement-|ematrix-|g
s|\<ement\>|ematrix|g
s|\<Ement\>|Ematrix|g
s|\<EMENT|EMATRIX|g

s|@@EMATRIX_UPSTREAM@@|alphapapa/ement.el|g
s|@@EMATRIX_ELPA@@|elpa.gnu.org/packages/ement|g
s|@@EMATRIX_ROOM@@|#ement.el:matrix.org|g
