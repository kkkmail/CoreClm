"""Summary of clm_roles.json. Usage: clm_table.py <clm_roles.json>"""
import json
import sys
import numpy as np
from clm_roles import GEN

d = json.load(open(sys.argv[1]))
for i in sorted({x['id'] for x in d}):
    o = [x for x in d if x['id'] == i]
    q = [x for x in o if 'memory' in x]
    print(f"\n{i}: {len(o)} sets; half of k0 reached in {len(q)}")
    print('  organic share of the material, median, from food alone:  flow ' + '  '.join(f"{k}: {np.median([x['content'][k] for x in o]):.2f} with catalysts, {np.median([x['content_plain'][k] for x in o]):.2f} without" for k in o[0]['content']))
    print(f"  catalysts of synthesis {np.median([x['catalysts'] for x in o]):.0f} of 64,000 chains of three = {-np.log2(np.median([x['share'] for x in o])):.1f} bits; what one says about the letter it makes {np.median([x['say'] for x in o]):.2f} bits")
    print(f"  letters made by one catalyst before it falls apart {np.median([x['per_life'] for x in q]):.0f}; catalysts that do 90% of the work {np.median([x['work90'] for x in q]):.0f}; share of catalysts that make one of their own letters {np.mean([x['own'] for x in q]):.2f}")
    print('  bits about the mother letter left after ' + ', '.join(f'{g}: {m:.3f}' for g, m in zip(GEN, np.median([x['memory'] for x in q], 0))) + ' generations, at the start ' + f"{np.median([x['start_bits'] for x in q]):.2f}; more than 0.1 bit left after 3: {sum(x['memory'][2] > .1 for x in q)} sets, after 5: {sum(x['memory'][3] > .1 for x in q)} sets")
    s = np.array([x['states'] for x in q])
    print('  number of states the soup can settle in: ' + ', '.join(f'{k}: {int((s == k).sum())} sets' for k in np.unique(s)) + f'; more than one: {int((s > 1).sum())}')
