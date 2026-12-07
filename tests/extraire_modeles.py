# Extrait les fichiers R intégrés dans posologie.html vers le dossier modeles/.
# Lancement : python3 tests/extraire_modeles.py posologie.html modeles
import re, sys, os
html = open(sys.argv[1], encoding='utf-8').read(); dest = sys.argv[2] if len(sys.argv) > 2 else 'modeles'
os.makedirs(dest, exist_ok=True)
blocs = re.findall(r'<script type="text/plain" class="modele-r" data-fichier="([^"]+)">\n?(.*?)</script>', html, re.S)
for nom, src in blocs: open(os.path.join(dest, nom), 'w', encoding='utf-8').write(src.rstrip() + '\n')
print(len(blocs), 'fichiers R extraits dans', dest)
