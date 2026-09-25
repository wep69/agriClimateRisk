from pathlib import Path
import sys,re,csv,hashlib,json
root=Path(sys.argv[1] if len(sys.argv)>1 else '.').resolve()
errors=[]

def err(x): errors.append(x)

required=[
 'DESCRIPTION','NAMESPACE','LICENSE','README.md','NEWS.md','ARCHITECTURE.md',
 'IMPLEMENTATION_SPEC.md','IMPLEMENTATION_STATUS_1.0.0.md','REFERENCE_AUDIT_1.0.0.md',
 'VALIDATION.md','LOCAL_VALIDATION.md','API_FREEZE_1.0.0.md','RELEASE_CHECKLIST_1.0.0.md',
 'VIGNETTE_ORGANIZATION.md','inst/CITATION','inst/metadata/API_MANIFEST_1.0.0.csv',
 'inst/metadata/S3_METHOD_MANIFEST_1.0.0.csv','inst/metadata/RELEASE_LINEAGE.csv',
 'inst/metadata/BUILD_METADATA.json','inst/metadata/DATA_MANIFEST.csv',
 'inst/validation/scenarios_1.0.0.csv','tests/testthat/test-api-freeze.R',
 'vignettes/v22-release-validation.Rmd','tools/final_release_validate.R',
 'tools/final_release_validate.sh','tools/final_release_validate.ps1'
]
for rel in required:
    if not (root/rel).exists(): err('Missing required file: '+rel)

# DESCRIPTION and release identity.
desc=(root/'DESCRIPTION').read_text(errors='ignore')
if 'Package: agriClimateRisk' not in desc: err('DESCRIPTION package mismatch')
if 'Version: 1.0.0' not in desc: err('DESCRIPTION version is not 1.0.0')
for pkg in ['S7 (>= 0.2.2)','cli','tibble','vctrs','testthat','sf','terra','qmap','reticulate','verification']:
    if pkg not in desc: err('Missing dependency declaration: '+pkg)
if 'Version 0.9.0' in desc: err('Stale current-version language in DESCRIPTION')

# Public API and API manifest.
ns=(root/'NAMESPACE').read_text(errors='ignore')
exports=re.findall(r'^export\(([^)]+)\)',ns,re.M)
if len(exports)!=len(set(exports)): err('Duplicate public export in NAMESPACE')
classes=['AcrCrop','AcrHazard','AcrPlan','AcrScenarioSpec']
functions=[x for x in exports if x not in classes]
if set(classes)-set(exports): err('Missing one or more frozen S7 class exports')
if len(functions)!=23: err(f'Expected 23 public functions, found {len(functions)}')
expected_functions={
 'climaterisk_weather','climaterisk_qc','climaterisk_crop','climaterisk_hazard','climaterisk_plan',
 'climaterisk_indices','climaterisk_stage','climaterisk_balance','climaterisk_extremes',
 'climaterisk_probability','climaterisk_completion','climaterisk_sowing','climaterisk_compare',
 'climaterisk_compound','climaterisk_uncertainty','climaterisk_map','climaterisk_zarc',
 'climaterisk_scenario','climaterisk_forecast','climaterisk_workflow','climaterisk_report',
 'climaterisk_capabilities','climaterisk_doctor'}
if set(functions)!=expected_functions: err('Frozen 1.0.0 function set differs from expected API')

api=list(csv.DictReader((root/'inst/metadata/API_MANIFEST_1.0.0.csv').open()))
if len(api)!=27: err(f'Expected 27 API manifest rows, found {len(api)}')
if {r['symbol'] for r in api}!=set(exports): err('API manifest symbols do not exactly match NAMESPACE exports')
api_sha=hashlib.sha256((root/'inst/metadata/API_MANIFEST_1.0.0.csv').read_bytes()).hexdigest()
freeze=(root/'API_FREEZE_1.0.0.md').read_text(errors='ignore')
if api_sha not in freeze: err('API freeze document does not contain current API manifest SHA-256')

# Parse function signatures from source and compare to frozen manifest.
def find_signature(symbol):
    pat=re.compile(r'(?m)^'+re.escape(symbol)+r'\s*<-\s*function\s*\(')
    for rf in sorted((root/'R').glob('*.R')):
        txt=rf.read_text(errors='ignore'); m=pat.search(txt)
        if not m: continue
        start=m.start(); pos=m.end()-1; depth=0; ins=None; esc=False
        for i in range(pos,len(txt)):
            ch=txt[i]
            if ins:
                if esc: esc=False
                elif ch=='\\': esc=True
                elif ch==ins: ins=None
                continue
            if ch in ('"',"'"): ins=ch; continue
            if ch=='(': depth+=1
            elif ch==')':
                depth-=1
                if depth==0:
                    return rf.name,re.sub(r'\s+',' ',txt[start:i+1]).strip()
    return '', ''
for r in api:
    rd=root/'man'/r['rd_topic']
    if not rd.exists(): err('Missing Rd topic from API manifest: '+r['rd_topic'])
    else:
        rt=rd.read_text(errors='ignore')
        if ('\\alias{'+r['symbol']+'}') not in rt: err('Missing Rd alias for '+r['symbol'])
    if r['type']=='function':
        sf,sig=find_signature(r['symbol'])
        if not sig: err('Public function not found in R sources: '+r['symbol'])
        if sf!=r['source_file']: err('API source_file mismatch for '+r['symbol'])
        if sig!=r['signature']: err('Frozen signature mismatch for '+r['symbol'])
    else:
        if not re.search(r'(?m)^'+re.escape(r['symbol'])+r'\s*<-\s*S7::new_class\s*\(', (root/'R/classes-s7.R').read_text()):
            err('Frozen S7 class definition missing: '+r['symbol'])

# S3 registrations and implementations.
s3ns=[{'generic':g,'class':c,'method':g+'.'+c} for g,c in re.findall(r'^S3method\(([^,]+),([^)]+)\)',ns,re.M)]
s3man=list(csv.DictReader((root/'inst/metadata/S3_METHOD_MANIFEST_1.0.0.csv').open()))
if {(r['generic'],r['class']) for r in s3man}!={(r['generic'],r['class']) for r in s3ns}:
    err('S3 method manifest differs from NAMESPACE registrations')
for r in s3man:
    if not r['source_file']: err('S3 method has no source file: '+r['method'])
    else:
        txt=(root/'R'/r['source_file']).read_text(errors='ignore')
        if not re.search(r'(?m)^'+re.escape(r['method'])+r'\s*<-\s*function\s*\(',txt): err('S3 implementation missing: '+r['method'])

# Examples: exactly three per function.
example_files=list((root/'inst/examples').glob('climaterisk_*.R'))
if len(example_files)!=23: err(f'Expected 23 example scripts, found {len(example_files)}')
for fn in expected_functions:
    p=root/'inst/examples'/(fn+'.R')
    if not p.exists(): err('Missing example script: '+fn+'.R'); continue
    n=len(re.findall(r'# Example [123]:',p.read_text(errors='ignore')))
    if n!=3: err(f'{p.name}: expected exactly 3 agronomic Example markers, found {n}')
exread=(root/'inst/examples/README.md').read_text(errors='ignore')
if '23 exported functions' not in exread or '69 examples' not in exread: err('Example README is not consolidated for 1.0.0')

# Dataset manifest integrity.
dm=list(csv.DictReader((root/'inst/metadata/DATA_MANIFEST.csv').open()))
if len(dm)!=17: err(f'Expected 17 datasets/fixtures, found {len(dm)}')
for r in dm:
    p=root/'inst/extdata'/r['file']
    if not p.exists(): err('Missing dataset: '+r['file']); continue
    n=sum(1 for _ in p.open(errors='ignore'))-1
    sha=hashlib.sha256(p.read_bytes()).hexdigest()
    if int(r['n_data_rows'])!=n: err('Dataset row-count mismatch: '+r['file'])
    if r['sha256']!=sha: err('Dataset SHA mismatch: '+r['file'])

# Validation scenarios: cumulative 60 + 10 release gates.
sc=list(csv.DictReader((root/'inst/validation/scenarios_1.0.0.csv').open()))
if len(sc)!=70: err(f'Expected 70 frozen validation scenarios, found {len(sc)}')
ids={r['scenario_id'] for r in sc}
for sid in ['API_FREEZE_001','API_SIGNATURE_001','S3_REGISTRY_001','DATA_MANIFEST_001','EXAMPLE_COVERAGE_001','VIGNETTE_COVERAGE_001','VERSION_CONSISTENCY_001','CANONICAL_TARBALL_001','CITATION_001','NO_NEW_API_001']:
    if sid not in ids: err('Missing 1.0.0 release scenario: '+sid)

# Counts and vignette organization.
if len(list((root/'R').glob('*.R')))!=28: err('Expected 28 R source files')
if len(list((root/'tests/testthat').glob('*.R')))!=29: err('Expected 29 test/helper files')
if len(list((root/'man').glob('*.Rd')))!=28: err('Expected 28 Rd topics')
vigs=sorted((root/'vignettes').glob('*.Rmd'))
if len(vigs)!=23: err('Expected 23 vignettes')
org=(root/'VIGNETTE_ORGANIZATION.md').read_text(errors='ignore')
for v in vigs:
    if v.name not in org: err('Vignette missing from organization guide: '+v.name)

# Release lineage and citation.
lineage=list(csv.DictReader((root/'inst/metadata/RELEASE_LINEAGE.csv').open()))
if [r['version'] for r in lineage]!=['0.1.0','0.2.0','0.3.0','0.4.0','0.5.0','0.6.0','0.7.0','0.8.0','0.9.0','1.0.0']:
    err('Release lineage is incomplete or out of order')
cit=(root/'inst/CITATION').read_text(errors='ignore')
if 'R package version 1.0.0' not in cit: err('CITATION does not identify package version 1.0.0')

# Build metadata consistency.
meta=json.loads((root/'inst/metadata/BUILD_METADATA.json').read_text())
if meta.get('version')!='1.0.0' or meta.get('parent_version')!='0.9.0': err('BUILD_METADATA version/parent mismatch')
if meta.get('new_exports') not in ([],None): err('1.0.0 must not add new exports')
if meta.get('public_s7_classes')!=4 or meta.get('public_functions')!=23: err('BUILD_METADATA API counts mismatch')
if meta.get('api_manifest_sha256')!=api_sha: err('BUILD_METADATA API hash mismatch')

# Final release scripts must build then check the exact 1.0.0 tarball and hash it.
fr=(root/'tools/final_release_validate.R').read_text(errors='ignore')
for term in ['CMD", "build"','agriClimateRisk_1.0.0.tar.gz','CMD", "check", "--as-cran"','sha256_file','digest::digest','CORE FINAL RELEASE GATE: PASS']:
    if term not in fr: err('Final release validator missing contract: '+term)
local=(root/'LOCAL_VALIDATION.md').read_text(errors='ignore')
if 'same immutable' not in local or 'R CMD check --as-cran' not in local: err('Local validation document lacks canonical tarball rule')

# Runtime status must not be overstated.
status=(root/'IMPLEMENTATION_STATUS_1.0.0.md').read_text(errors='ignore')
if '**Runtime R validation:** **NOT RUN**' not in status: err('Runtime validation state is not explicitly NOT RUN')
validation=(root/'VALIDATION.md').read_text(errors='ignore')
if 'R CMD check --as-cran: **NOT RUN**' not in validation: err('VALIDATION.md overstates runtime state')

# Stale engineering documents from 0.9 should not remain at root.
for nm in ['IMPLEMENTATION_STATUS_0.9.0.md','REFERENCE_AUDIT_0.9.0.md','STATIC_AUDIT_0.9.0.md']:
    if (root/nm).exists(): err('Stale 0.9 engineering file retained: '+nm)

# Operational current-version strings.
if 'error = function(e) "1.0.0"' not in (root/'R/utils.R').read_text(): err('Package-version fallback is not 1.0.0')
if '# agriClimateRisk 1.0.0' not in (root/'README.md').read_text(): err('README title is not 1.0.0')
if '# agriClimateRisk 1.0.0' not in (root/'NEWS.md').read_text().splitlines()[0]: err('NEWS does not begin with 1.0.0')

# Lightweight R delimiter/string scan.
def balanced_r(text):
    stack=[]; pairs={')':'(',']':'[','}':'{'}; opens=set(pairs.values())
    ins=None; esc=False; comment=False
    for ch in text:
        if comment:
            if ch=='\n': comment=False
            continue
        if ins:
            if esc: esc=False
            elif ch=='\\': esc=True
            elif ch==ins: ins=None
            continue
        if ch=='#': comment=True; continue
        if ch in ('"',"'"): ins=ch; continue
        if ch in opens: stack.append(ch)
        elif ch in pairs:
            if not stack or stack[-1]!=pairs[ch]: return False
            stack.pop()
    return not stack and ins is None
for p in list((root/'R').glob('*.R'))+[root/'data-raw/generate_demo_data.R',root/'tools/final_release_validate.R']:
    if not balanced_r(p.read_text(errors='ignore')): err('Unbalanced R delimiters/strings: '+str(p.relative_to(root)))
raw=(root/'data-raw/generate_demo_data.R').read_text(errors='ignore')
if '\\n\\n# ---- 0.7.0' in raw or '\\nacr_demo_cropmodel_build' in raw: err('Literal newline artifact remains in data-raw generator')

# Rd files must not contain literal escaped-newline control-sequence artifacts.
for p in (root/'man').glob('*.Rd'):
    txt=p.read_text(errors='ignore')
    if r'}\n\description{' in txt:
        err('Literal newline escape artifact in Rd: '+str(p.relative_to(root)))

# Temporary markers prohibited in package source/manuals/vignettes.
for p in list((root/'R').glob('*.R'))+list((root/'man').glob('*.Rd'))+list((root/'vignettes').glob('*.Rmd')):
    if re.search(r'\b(TODO|FIXME|PLACEHOLDER)\b',p.read_text(errors='ignore'),re.I): err('Temporary marker in '+str(p.relative_to(root)))

if errors:
    print('STATIC AUDIT: FAIL')
    for e in errors: print(' -',e)
    raise SystemExit(1)
print('STATIC AUDIT: PASS')
print('Public S7 classes checked: 4')
print('Public functions checked: 23')
print('Frozen API manifest rows: 27, SHA-256',api_sha)
print('S3 registrations checked:',len(s3man))
print('Agronomic example scripts: 23 x 3 = 69')
print('R source files checked: 28')
print('Test/helper files checked: 29')
print('Rd topics checked: 28')
print('Vignettes checked: 23')
print('Demo datasets/fixtures checked: 17 with SHA-256 and row counts')
print('Frozen validation scenarios checked: 70')
print('Release lineage checked: 0.1.0 through 1.0.0')
print('Final local build/check scripts checked')
print('Note: static validation only; R runtime, testthat, vignette rendering, R CMD build and R CMD check were NOT RUN in this environment.')
