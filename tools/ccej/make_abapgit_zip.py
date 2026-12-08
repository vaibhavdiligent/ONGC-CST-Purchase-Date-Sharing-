"""The two CCBJI programs as a zip for abapGit ("New Offline" > "Import zip").

    python3 -I tools/ccej/make_abapgit_zip.py [target.zip]

The zip holds what abapGit needs and nothing else: .abapgit.xml, and under
src/ the two programs (source and text elements, English and Japanese) and
their two transactions. Built from the generated files in src/ - run
gen_bp_maint.py first; audit_generated.py says whether they are current.
"""
import importlib.util, os, sys, zipfile

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
spec = importlib.util.spec_from_file_location('gen', os.path.join(HERE, 'gen_bp_maint.py'))
gen = importlib.util.module_from_spec(spec)
spec.loader.exec_module(gen)

DOT = ('<?xml version="1.0" encoding="utf-8"?>\n'
       '<asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">\n'
       ' <asx:values>\n'
       '  <DATA>\n'
       '   <MASTER_LANGUAGE>E</MASTER_LANGUAGE>\n'
       '   <STARTING_FOLDER>/src/</STARTING_FOLDER>\n'
       '   <FOLDER_LOGIC>PREFIX</FOLDER_LOGIC>\n'
       '  </DATA>\n'
       ' </asx:values>\n'
       '</asx:abap>\n')

out = sys.argv[1] if len(sys.argv) > 1 else os.path.join(ROOT, 'CCBJI_BP_MAINT_abapGit.zip')
names = []
for side, v in gen.SIDES.items():
    names += [v['FILE'] + '.prog.abap', v['FILE'] + '.prog.xml', gen.tran_file(side)]
with zipfile.ZipFile(out, 'w', zipfile.ZIP_DEFLATED) as z:
    z.writestr('.abapgit.xml', DOT)
    for n in sorted(names):
        data = open(os.path.join(ROOT, 'src', n), 'rb').read()
        if n.endswith('.prog.abap') and data != gen.source('C' if 'cust' in n else 'V').encode('utf-8'):
            sys.exit(f'{n} is not what the generator makes - run gen_bp_maint.py first')
        z.writestr('src/' + n, data)
print('wrote', out)
for i in zipfile.ZipFile(out).infolist():
    print(f'  {i.file_size:>8}  {i.filename}')
