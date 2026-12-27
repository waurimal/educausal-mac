# -*- coding: utf-8 -*-
"""분석 정의 → jamovi/*.a.yaml, *.r.yaml, *.u.yaml, 0000.yaml, NAMESPACE.  python tools/make_yaml.py"""
import os, json
R = os.path.dirname(os.path.dirname(os.path.abspath(__file__))); J = os.path.join(R, 'jamovi'); VER = '0.4.8'
q = lambda s: json.dumps(s, ensure_ascii=False)
def wr(p, s): open(p, 'w', encoding='utf-8', newline='\n').write(s)
# 옵션: (이름, 종류, 제목, 추가)  종류: var vars bool num int str list code
num = lambda n, t, f='': (n, t, 'number', f)
def T(n, t, *c, vis=None): return dict(k='Table', n=n, t=t, c=c, vis=vis)
def I(n, t, w, h, vis=None): return dict(k='Image', n=n, t=t, w=w, h=h, vis=vis)
def H(n, t=''): return dict(k='Html', n=n, t=t)
tx = lambda n, t: (n, t, 'text', ''); it = lambda n, t: (n, t, 'integer', '')
pv = lambda n='p', t='p': (n, t, 'number', 'zto,pvalue')
EST = [num('est', '추정값'), num('se', '표준오차'), num('lo', '하한'), num('hi', '상한')]
DAGOPT = [('syntax', 'hidden', '', ''), ('code', 'hidden', '', ''), ('toggle', 'hiddenb', '', ''),
          ('treat', 'str', '처치 변수 이름', ''), ('outcome', 'str', '결과 변수 이름', ''), ('latent', 'str', '관찰하지 못한 변수 (쉼표로 구분)', '')]
A = [
 dict(n='potential', t='잠재적 결과', sub='개념', st='ATE·ATT·ATU, 선택 편의의 분해, 다시 배정하기 (2장)',
  d='두 잠재적 결과를 모두 아는 가상 자료에서 평균 처치효과(ATE·ATT·ATU)를 구하고, 단순 평균 차이를 효과와 편향으로 나눈다. 무작위 배정을 되풀이하면 평균 차이가 어떻게 달라지는지도 보여 준다.',
  o=[('y1', 'var', '처치를 받을 때의 결과 Y(1)', ''), ('y0', 'var', '받지 않을 때의 결과 Y(0)', ''), ('z', 'varz', '실제 처치 (0·1)', ''),
     ('nshow', 'int', '표에 보일 사람 수', (8, 0, 50)), ('mask', 'bool', '관찰할 수 없는 값을 ?로 가리기', True),
     ('rerand', 'bool', '무작위로 다시 배정하기', True), ('reps', 'int', '되풀이 횟수', (1000, 100, 10000)), ('seed', 'int', '난수 시드', (1234, 1, 999999))],
  r=[T('people', '사람별 잠재적 결과', it('id', '번호'), tx('y1', 'Y(1)'), tx('y0', 'Y(0)'), tx('eff', 'Y(1) − Y(0)'), it('z', '처치'), num('y', '관찰된 Y')),
     T('effects', '처치효과', tx('name', '추정 대상'), tx('who', '대상'), it('n', '인원'), num('m1', '평균 Y(1)'), num('m0', '평균 Y(0)'), num('eff', '효과')),
     T('decomp', '단순 평균 차이의 분해', tx('part', '구성'), tx('form', '식'), num('val', '값')),
     T('rr', '무작위 배정을 되풀이한 결과', tx('q', '내용'), num('val', '값'), vis='(rerand)'),
     I('rplot', '무작위 배정마다 얻은 평균 차이의 분포', 560, 340, '(rerand)')]),
 dict(n='dag', t='인과 그래프 (DAG)', sub='인과 그래프', st='그리기, 경로, 조정 집합, 검증할 수 있는 독립성 (3·4장)',
  d='화살표를 글로 적으면 인과 그래프를 그리고, 처치와 결과 사이의 경로, 최소 조정 집합, 도구변수, 자료로 검증할 수 있는 독립성, 방향을 바꿔도 구별되지 않는 화살표를 알려 준다. 자료가 없어도 쓸 수 있다.',
  o=DAGOPT + [('cond', 'str', '통제한 변수 (쉼표로 구분)', ''), ('effect', 'list', '효과의 종류', [('total', '총효과'), ('direct', '직접효과')]),
     ('paths', 'bool', '경로', True), ('sets', 'bool', '조정 집합', True), ('iv', 'bool', '도구변수', False), ('indep', 'bool', '검증할 수 있는 독립성', False),
     ('equiv', 'bool', '방향을 구별할 수 없는 화살표', False), ('plot', 'bool', '그래프', True)],
  r=[H('msg'), I('dplot', '인과 그래프', 560, 360, '(plot)'),
     T('ptab', '처치와 결과 사이의 경로', tx('path', '경로'), tx('kind', '종류'), tx('raw', '통제하기 전'), tx('con', '통제한 뒤'), vis='(paths)'),
     T('stab', '최소 조정 집합', it('no', '번호'), tx('set', '통제할 변수'), vis='(sets)'),
     T('ctab', '통제한 변수 점검', tx('var', '변수'), tx('role', '그래프에서의 역할')),
     T('itab', '도구변수', tx('iv', '도구변수'), tx('z', '함께 통제할 변수'), vis='(iv)'),
     T('dtab', '자료로 검증할 수 있는 독립성', it('no', '번호'), tx('ind', '독립성'), tx('z', '통제할 변수'), vis='(indep)'),
     T('etab', '방향을 구별할 수 없는 화살표', tx('edge', '화살표'), tx('note', '설명'), vis='(equiv)')]),
 dict(n='dagdata', t='DAG와 자료', sub='인과 그래프', st='독립성 점검, 효과 추정, 경로모형, 인과 발견 (6장)',
  d='인과 그래프가 자료와 맞는지 조건부 독립성으로 점검하고, 조정 집합마다 처치효과를 추정한다. 같은 그래프를 경로모형으로 추정하거나, PC 알고리즘으로 자료에서 그래프를 찾아 비교할 수 있다.',
  o=[('vars', 'vars', '그래프에 나오는 변수', '')] + DAGOPT + [
     ('test', 'bool', '독립성 점검', True), ('rmin', 'num', '어긋남으로 볼 상관의 크기', (0.1, 0, 1)), ('est', 'bool', '조정 집합별 효과', True), ('plot', 'bool', '그래프', True),
     ('path', 'bool', '경로모형으로 추정', False), ('disc', 'bool', '자료에서 그래프 찾기 (PC 알고리즘)', False),
     ('alpha', 'num', '유의수준', (0.01, 0.0001, 0.2)), ('tiers', 'str', '시간 순서 (앞 | 뒤)', '')],
  r=[H('msg'), I('dplot', '인과 그래프', 560, 360, '(plot)'),
     T('ttab', '독립성 점검', tx('ind', '그래프가 뜻하는 독립성'), tx('z', '통제한 변수'), num('r', '편상관'), num('lo', '하한'), num('hi', '상한'), pv(), pv('padj', 'p (Holm)'), tx('res', '판정'), vis='(test)'),
     T('estt', '조정 집합별 처치효과', tx('set', '통제한 변수'), *EST, num('t', 't'), pv(), it('n', '인원'), vis='(est)'),
     T('fit', '경로모형의 적합도', num('chisq', 'χ²'), it('df', '자유도'), pv(), num('cfi', 'CFI'), num('rmsea', 'RMSEA'), num('srmr', 'SRMR'), vis='(path)'),
     T('ptab', '경로계수', tx('edge', '화살표'), *EST, num('std', '표준화 계수'), pv(), vis='(path)'),
     T('disct', '자료에서 찾은 화살표', tx('edge', '연결'), tx('dag', '연구자의 그래프'), vis='(disc)'),
     I('pplot', '자료에서 찾은 그래프', 560, 360, '(disc)')]),
 dict(n='adjcomp', t='통제변수 비교', sub='개념', st='통제하는 변수에 따라 달라지는 효과 추정값 (1·5장)',
  d='통제하는 변수를 바꾸어 가며 회귀분석을 되풀이하여 처치의 계수가 어떻게 달라지는지 한 표와 그림으로 비교한다. 층을 나눈 비교도 할 수 있다.',
  o=[('dep', 'var', '결과 변수', ''), ('z', 'varz', '처치 변수', ''), ('covs', 'vars', '통제변수 후보', ''), ('strata', 'varn', '층을 나눌 변수 (선택)', ''),
     ('single', 'bool', '하나씩 통제한 모형', True), ('sets', 'str', '비교할 묶음 (예: pretest, ses; pretest)', ''), ('truth', 'str', '참값 (선택)', ''), ('plot', 'bool', '그림', True)],
  r=[T('tab', '통제변수에 따른 처치효과 추정값', tx('set', '통제한 변수'), *EST, num('t', 't'), pv(), num('diff', '조정 전과의 차이'), it('n', '인원')),
     T('stab', '층별 비교', tx('s', '층'), it('n0', '비교 집단 인원'), num('m0', '비교 집단 평균'), it('n1', '처치 집단 인원'), num('m1', '처치 집단 평균'), num('d', '차이'), vis='(strata)'),
     I('cplot', '처치효과 추정값과 95% 신뢰구간', 580, 340, '(plot)')]),
]
DEP = ('dep', 'var', '결과 변수', ''); Z = ('z', 'varz', '처치 변수', ''); COV = ('covs', 'vars', '공변량(통제변수)', '')
BOOT = [('reps', 'int', '붓스트랩 횟수', (1000, 100, 10000)), ('seed', 'int', '난수 시드', (1234, 1, 999999))]
BAL = lambda b, a: T('bal', '공변량 균형', tx('var', '변수'), num('b', f'표준화 평균차: {b}'), num('a', f'표준화 평균차: {a}'), num('vb', f'분산비: {b}'), num('va', f'분산비: {a}'))
A += [
 dict(n='rct', t='무작위 실험', sub='실험', st='균형, 탈락, 효과, 효과크기, 불이행 (7장)',
  d='개인을 무작위로 배정한 실험을 분석한다. 사전 특성의 균형과 탈락을 점검하고, 평균 차이와 공변량을 조정한 효과를 강건 표준오차로 추정한다. 실제로 처치를 받았는지를 넣으면 배정의 효과(ITT)와 배정에 따른 사람의 효과(CACE)를 구한다.',
  o=[DEP, ('z', 'varz', '무작위 배정', ''), COV, ('recv', 'varn', '실제로 받은 처치 (선택)', ''), ('plot', 'bool', '그림', True)],
  r=[H('msg'), T('bal', '사전 특성의 균형', tx('var', '변수'), num('m1', '처치 평균'), num('m0', '비교 평균'), num('smd', '표준화 평균차'), num('vr', '분산비'), vis='(covs)'),
     T('att', '배정과 탈락', tx('g', '집단'), it('n', '배정'), it('obs', '결과 있음'), it('lost', '결과 없음'), num('rate', '탈락률(%)')),
     T('desc', '기술통계', tx('g', '집단'), it('n', '인원'), num('m', '평균'), num('sd', '표준편차')),
     T('eff', '처치효과', tx('model', '모형'), *EST, num('t', 't'), num('df', '자유도'), pv()),
     T('es', '효과크기', tx('name', '효과크기'), num('est', '추정값'), num('lo', '하한'), num('hi', '상한')),
     T('comp', '불이행', tx('name', '내용'), *EST, vis='(recv)'), I('eplot', '집단별 결과와 평균의 95% 신뢰구간', 480, 340, '(plot)')]),
 dict(n='crt', t='군집 실험', sub='실험', st='ICC, 설계 효과, 다층모형, 군집 강건 표준오차 (8장)',
  d='학급이나 학교를 통째로 배정한 실험을 분석한다. 급내상관과 설계 효과를 구하고, 군집을 무시한 분석, 군집 평균 분석, 군집 강건 표준오차(CR2), 다층모형의 결과를 견준다.',
  o=[DEP, ('z', 'varz', '군집 단위의 배정', ''), ('cluster', 'varn', '군집(학급·학교)', ''), COV, ('block', 'varn', '층·짝 (선택)', ''), ('plot', 'bool', '그림', True)],
  r=[H('msg'), T('desc', '집단별 요약', tx('g', '집단'), it('j', '군집'), it('n', '학생'), num('m', '평균'), num('sd', '표준편차')), T('iccT', '군집의 영향', tx('q', '내용'), num('val', '값')),
     T('eff', '처치효과', tx('model', '분석 방법'), *EST, num('t', 't'), num('df', '자유도'), pv()), T('es', '효과크기', tx('name', '효과크기'), num('est', '추정값'), num('lo', '하한'), num('hi', '상한')),
     I('cplot', '군집 평균의 분포', 480, 340, '(plot)')]),
 dict(n='samplesize', t='검정력과 표본 크기', sub='실험', st='개인 배정과 군집 배정 (7·8장)',
  d='개인이나 군집을 무작위로 배정하는 실험에 필요한 표본 크기, 검정력, 검출할 수 있는 가장 작은 효과크기를 구한다. 자료가 필요 없다.',
  o=[('design', 'list', '배정 단위', [('ind', '개인'), ('cluster', '군집')]), ('solve', 'list', '구할 것', [('n', '표본 크기'), ('power', '검정력'), ('mdes', '검출 가능한 효과크기')]),
     ('delta', 'num', '효과크기(표준편차 단위)', (0.3, 0.01, 5)), ('n', 'int', '전체 인원 또는 군집 수', (200, 4, 1000000)), ('power', 'num', '목표 검정력', (0.8, 0.1, 0.99)), ('alpha', 'num', '유의수준', (0.05, 0.001, 0.2)), ('ptreat', 'num', '처치 집단의 비율(%)', (50, 5, 95)),
     ('r2w', 'num', '공변량의 R² (개인 수준)', (0, 0, 0.95)), ('m', 'int', '군집 크기', (25, 1, 5000)), ('icc', 'num', '급내상관(ICC)', (0.15, 0, 0.9)), ('r2b', 'num', '공변량의 R² (군집 수준)', (0, 0, 0.95)), ('plot', 'bool', '그림', True)],
  r=[T('tab', '결과', tx('q', '내용'), num('val', '값')), T('grid', '효과크기에 따라 필요한 표본', num('d', '효과크기'), it('n', '필요한 단위 수'), it('tot', '학생 수')), I('pplot', '검정력 곡선', 520, 340, '(plot)')]),
 dict(n='gcomp', t='회귀 조정·g-계산', sub='조정', st='ATE·ATT·ATU, 함수 형태와 외삽 점검 (9장)',
  d='회귀식으로 모든 사람의 두 잠재적 결과를 예측하고 그 차이를 평균하여 ATE·ATT·ATU를 구한다(g-계산, 표준화). 회귀계수와 견주고, 두 집단이 겹치지 않아 외삽에 기대는 정도를 보여 준다.',
  o=[DEP, Z, COV, ('family', 'list', '회귀식', [('linear', '선형(연속형 결과)'), ('logit', '로지스틱(0·1 결과)')]), ('inter', 'bool', '집단마다 따로 맞추기(상호작용)', True), ('quad', 'bool', '제곱항 넣기', False)] + BOOT + [('plot', 'bool', '그림', True)],
  r=[H('msg'), T('eff', '평균 처치효과(g-계산)', tx('name', '추정 대상'), it('n', '인원'), *EST), T('po', '평균 잠재적 결과', tx('name', '조건'), *EST), T('cmp', '방법 비교', tx('name', '방법'), *EST),
     T('sup', '겹침 점검', tx('var', '변수'), tx('r1', '처치 집단의 범위'), tx('r0', '비교 집단의 범위'), num('o1', '처치 집단에서 벗어난 비율(%)'), num('o0', '비교 집단에서 벗어난 비율(%)'), num('smd', '표준화 평균차')),
     I('fplot', '첫 공변량에 따른 집단별 회귀선(점선 = 외삽)', 560, 360, '(plot)')]),
 dict(n='psmatch', t='성향점수 매칭', sub='조정', st='최근접 매칭, 캘리퍼, 균형 진단, 다층 자료 (10장)',
  d='성향점수나 마할라노비스 거리로 비슷한 사람끼리 짝지어 비교한다. 매칭 전후의 균형과 분포를 보여 주고, 짝을 고려한 강건 표준오차로 효과를 추정한다. 학생이 학교에 묶인 자료이면 군집을 넣어 성향점수, 짝을 찾는 범위, 표준오차에 반영한다. MatchIt 패키지를 쓴다.',
  o=[DEP, Z, COV, ('cluster', 'varid', '군집 (학교·학급, 선택)', ''), ('estimand', 'list', '추정 대상', [('ATT', 'ATT'), ('ATC', 'ATU')]), ('distance', 'list', '거리', [('ps', '성향점수(로짓)'), ('mahal', '마할라노비스 거리')]), ('ratio', 'int', '한 사람에 짝지을 인원', (1, 1, 10)), ('caliper', 'num', '캘리퍼(표준편차 단위, 0 = 쓰지 않음)', (0.2, 0, 5)),
     ('replace', 'bool', '비교 대상을 다시 쓰기(복원)', False), ('psmodel', 'list', '성향점수 모형의 군집', [('random', '임의절편(다층 로지스틱)'), ('fixed', '고정효과'), ('none', '넣지 않음')]), ('scope', 'list', '짝을 찾는 범위', [('all', '전체에서'), ('prefer', '같은 군집 먼저'), ('within', '같은 군집에서만')]), ('seed', 'int', '난수 시드', (1234, 1, 999999)), ('love', 'bool', '균형 그림', True), ('dist', 'bool', '분포 그림', True)],
  r=[H('msg'), T('cltab', '군집 정보', tx('q', '내용'), tx('val', '값'), vis='(cluster)'), T('nsize', '표본 크기', tx('g', '집단'), it('all', '전체'), it('used', '짝지음'), it('un', '빠짐'), num('ess', '유효 표본 크기')), BAL('매칭 전', '매칭 뒤'), I('lplot', '표준화 평균차', 560, 340, '(love)'), I('dplot', '성향점수의 분포', 560, 360, '(dist)'),
     T('eff', '처치효과', tx('name', '분석'), *EST, num('t', 't'), pv())]),
 dict(n='psweight', t='가중·층화·이중강건', sub='조정', st='역확률 가중, 중첩 가중, 층화, AIPW, 다층 자료 (11장)',
  d='성향점수로 가중치를 만들어 두 집단을 맞춘다. 가중치와 균형을 점검하고 층화, 역확률 가중, 회귀 조정, 이중강건 추정의 결과를 한 표에서 견준다. 학생이 학교에 묶인 자료이면 군집을 넣어 성향점수와 붓스트랩에 반영한다.',
  o=[DEP, Z, COV, ('cluster', 'varid', '군집 (학교·학급, 선택)', ''), ('estimand', 'list', '추정 대상', [('ATE', 'ATE'), ('ATT', 'ATT'), ('ATU', 'ATU'), ('ATO', 'ATO(중첩 가중)')]), ('psmodel', 'list', '성향점수 모형의 군집', [('random', '임의절편(다층 로지스틱)'), ('fixed', '고정효과'), ('none', '넣지 않음')]), ('trim', 'num', '가중치를 자를 백분위수(100 = 자르지 않음)', (100, 80, 100)), ('strata', 'int', '층의 수', (5, 2, 20))] + BOOT + [('love', 'bool', '균형 그림', True), ('dist', 'bool', '성향점수 분포', True)],
  r=[H('msg'), T('cltab', '군집 정보', tx('q', '내용'), tx('val', '값'), vis='(cluster)'), T('wts', '가중치', tx('g', '집단'), it('n', '인원'), num('min', '최솟값'), num('med', '중앙값'), num('max', '최댓값'), num('ess', '유효 표본 크기')), BAL('가중 전', '가중 뒤'), I('lplot', '표준화 평균차', 560, 340, '(love)'), I('dplot', '성향점수의 분포', 560, 360, '(dist)'),
     T('eff', '처치효과: 방법 비교', tx('name', '방법'), *EST), T('str', '층별 비교', it('s', '층'), tx('rng', '성향점수'), it('n1', '처치 인원'), it('n0', '비교 인원'), num('d', '평균 차이'))]),
 dict(n='sens', t='민감도 분석', sub='조정', st='강건성 값, 기준 변수, 등고선 그림, E-값 (12장)',
  d='재지 못한 혼재변수가 얼마나 강해야 결론이 뒤집히는지 구한다. 부분 R²와 강건성 값, 관찰한 변수를 기준으로 한 가늠, 등고선 그림, E-값을 보여 준다.',
  o=[DEP, Z, COV, ('bench', 'vars', '기준으로 삼을 공변량', ''), ('kmax', 'int', '기준 변수의 몇 배까지', (3, 1, 10)), ('ev', 'bool', 'E-값', True), ('plot', 'bool', '등고선 그림', True)],
  r=[H('msg'), T('main', '처치효과와 강건성 값', tx('name', '처치'), *EST, num('t', 't'), it('df', '자유도'), num('r2', '부분 R²(%)'), num('rv', 'RV(%)'), num('rva', 'RV, α = .05(%)')),
     T('bound', '기준 변수로 가늠하기', tx('name', '혼재변수의 세기'), num('rd', '처치 부분 R²(%)'), num('ry', '결과 부분 R²(%)'), num('est', '추정값'), num('lo', '하한'), num('hi', '상한'), vis='(bench)'),
     T('eval', 'E-값', tx('name', '대상'), num('d', '효과크기 d'), num('e', 'E-값'), vis='(ev)'), I('cplot', '혼재변수의 세기에 따른 추정값', 560, 420, '(plot)')]),
 dict(n='did', t='이중차분', sub='준실험', st='두 집단의 변화 비교, 사전 추세, 시점별 효과 (13장)',
  d='정책을 받은 집단과 받지 않은 집단의 변화를 견준다. 2×2 이중차분, 시점·개체 고정효과, 군집 강건 표준오차, 사전 추세 점검과 위약 검정을 보여 준다. 자료는 한 행이 한 사람(또는 학교)·한 시점인 긴 형식이다.',
  o=[DEP, ('z', 'varz', '정책 집단 (0·1)', ''), ('time', 'var', '시점', ''), ('id', 'varid', '개체 (되풀이 측정일 때만)', ''), ('cluster', 'varid', '군집 (학교 등)', ''), COV, ('start', 'num', '정책이 시작된 시점', (0, -1000000, 1000000)), ('plot', 'bool', '집단별 추이 그림', True), ('evp', 'bool', '시점별 추정값 그림', True)],
  r=[H('msg'), T('means', '집단과 시기에 따른 평균', tx('g', '집단'), it('n', 'n'), num('pre', '정책 전'), num('post', '정책 뒤'), num('d', '변화')), T('eff', '이중차분 추정값', tx('name', '모형'), *EST, num('t', 't'), num('df', '자유도'), pv()),
     T('ev', '시점별 추정값(기준 = 정책 직전 시점)', tx('t', '시점'), tx('ph', '구분'), *EST), I('tplot', '집단별 추이(점선 = 정책이 없었을 때의 예상)', 560, 380, '(plot)'), I('eplot', '시점별 추정값', 560, 360, '(evp)')]),
 dict(n='didstag', t='시차 도입 이중차분', sub='준실험', st='도입 시점이 다를 때의 집단-시점 효과 (14장)',
  d='학교마다 정책을 도입한 시점이 다를 때 쓴다. 양방향 고정효과 회귀의 추정값과 음의 가중치를 보여 주고, 시작 시점이 같은 집단마다 시점별 효과(ATT(g,t))를 구해 평균한다.',
  o=[DEP, ('id', 'varid', '개체 (학교 등)', ''), ('time', 'var', '시점', ''), ('first', 'var', '처음 처치받은 시점 (0 = 받지 않음)', ''), ('control', 'list', '비교 집단', [('never', '끝까지 받지 않은 개체'), ('notyet', '아직 받지 않은 개체')])] + BOOT + [('gtab', 'bool', '집단-시점 효과 표', False), ('plot', 'bool', '집단별 추이 그림', True), ('evp', 'bool', '경과 시점별 효과 그림', True)],
  r=[H('msg'), T('coh', '처치 시작 시점별 개체', tx('g', '시작 시점'), it('n', '개체 수'), it('pre', '처치 전 시점 수'), it('post', '처치 뒤 시점 수')), T('eff', '평균 효과', tx('name', '방법'), *EST), T('ev', '경과한 시점에 따른 효과', it('e', '경과한 시점'), it('ng', '집단 수'), *EST), T('gt', '집단-시점 효과 ATT(g, t)', tx('g', '시작 시점(g)'), tx('t', '시점(t)'), *EST, vis='(gtab)'),
     I('tplot', '시작 시점별 추이', 560, 380, '(plot)'), I('eplot', '경과한 시점에 따른 효과', 560, 360, '(evp)')]),
 dict(n='synth', t='합성통제', sub='준실험', st='한 지역만의 정책, 위약 검정 (14장)',
  d='정책을 받은 곳이 하나뿐일 때, 받지 않은 여러 곳을 가중 평균해 비교 대상을 만든다. 정책 전의 모든 시점과 공변량의 평균을 맞추며, 위약 검정과 한 곳씩 빼 보기를 함께 보여 준다.',
  o=[DEP, ('id', 'varid', '지역 (또는 학교)', ''), ('time', 'var', '시점', ''), ('z', 'varz', '정책을 받은 곳 (0·1)', ''), COV, ('start', 'num', '정책이 시작된 시점', (0, -1000000, 1000000)), ('placebo', 'bool', '위약 검정', True), ('loo', 'bool', '한 곳씩 빼 보기', False), ('plot', 'bool', '그림', True)],
  r=[H('msg'), T('main', '효과와 적합', tx('name', '내용'), num('v', '값')), T('wts', '합성통제의 가중치', tx('id', '지역'), num('w', '가중치')), T('fit', '정책 전 특성', tx('var', '변수'), num('tr', '정책을 받은 곳'), num('sy', '합성통제'), num('av', '비교 후보의 평균')), T('gap', '시점별 결과', tx('t', '시점'), tx('ph', '구분'), num('y', '실제 값'), num('sy', '합성통제'), num('d', '차이')),
     T('pla', '위약 검정', tx('id', '지역'), num('e', '정책 뒤 평균 차이'), num('r0', '정책 전 RMSPE'), num('ratio', '비'), vis='(placebo)'), T('loot', '한 곳씩 빼 보기', tx('id', '뺀 곳'), num('e', '효과'), vis='(loo)'), I('splot', '실제 값과 합성통제', 560, 380, '(plot)'), I('gplot', '차이와 위약 차이', 560, 360, '(plot && placebo)')]),
 dict(n='iv', t='도구변수', sub='준실험', st='1단계, 2단계 최소제곱, 순응자, 약한 도구 (15장)',
  d='도구변수로 처치의 효과를 추정한다. 1단계와 F값, 축약형, 2단계 최소제곱, 약한 도구에 강건한 신뢰구간, 순응자의 비율과 특성을 보여 준다.',
  o=[DEP, ('z', 'var', '처치 변수(내생변수)', ''), ('inst', 'vars', '도구변수', ''), COV, ('cluster', 'varid', '군집 (학교 등)', ''), ('ctype', 'bool', '순응자의 비율과 특성', True), ('plot', 'bool', '그림', True)],
  r=[H('msg'), T('fs', '1단계: 도구변수가 처치를 바꾼 정도', tx('name', '도구변수'), *EST, num('t', 't'), pv()), T('eff', '처치효과', tx('name', '방법'), *EST, num('t', 't'), pv()), T('test', '검정', tx('name', '검정'), tx('s', '통계량'), pv()), T('typ', '도구에 대한 반응 유형', tx('name', '유형'), num('v', '비율(%)'), vis='(ctype)'), T('chr', '순응자의 특성', tx('var', '변수'), num('a', '전체 평균'), num('c', '순응자 평균'), vis='(ctype)'), I('cplot', '회귀분석과 도구변수 추정값', 520, 240, '(plot)')]),
 dict(n='rdd', t='회귀단절', sub='준실험', st='기준점에서의 효과, 대역폭, 조작 검정, 퍼지 설계 (16장)',
  d='점수가 기준점을 넘는지에 따라 처치가 정해질 때 기준점에서의 효과를 구한다. 자료로 고른 대역폭과 강건 신뢰구간(rdrobust), 대역폭 민감도, 밀도 검정(rddensity), 공변량의 연속성, 가짜 기준점을 보여 준다.',
  o=[DEP, ('rv', 'var', '배정변수(점수)', ''), ('recv', 'varz', '실제로 받은 처치 (퍼지 설계)', ''), ('covs', 'vars', '연속성을 점검할 공변량', ''), ('cut', 'num', '기준점', (0, -1000000, 1000000)), ('side', 'list', '처치를 받는 쪽', [('above', '기준점 이상'), ('below', '기준점 미만')]), ('bw', 'num', '대역폭 (0 = 자동)', (0, 0, 1000000)), ('kernel', 'list', '가중 방법', [('triangular', '삼각'), ('uniform', '균등')]), ('order', 'int', '다항식의 차수', (1, 1, 2)), ('sens', 'bool', '대역폭 민감도', True), ('dens', 'bool', '밀도(조작) 검정', True), ('fake', 'bool', '가짜 기준점', False), ('plot', 'bool', '회귀단절 그림', True), ('hist', 'bool', '배정변수의 분포', True)],
  r=[H('msg'), T('eff', '기준점에서의 효과', tx('name', '내용'), *EST, pv()), T('bwt', '대역폭과 인원', num('h', '대역폭'), num('b', '편향 추정 대역폭'), it('nl', '기준점 미만 인원'), it('nr', '기준점 이상 인원'), it('N', '전체 인원')), T('bws', '대역폭 민감도(강건 신뢰구간)', tx('name', '대역폭'), num('h', 'h'), it('n', '인원'), num('est', '추정값'), num('lo', '하한'), num('hi', '상한'), pv(), vis='(sens)'),
     T('dent', '밀도 검정', num('hl', '왼쪽 대역폭'), num('hr', '오른쪽 대역폭'), it('nl', '왼쪽 인원'), it('nr', '오른쪽 인원'), num('t', '통계량'), pv(), vis='(dens)'), T('cont', '공변량의 연속성', tx('name', '변수'), num('est', '기준점에서의 차이'), num('lo', '하한'), num('hi', '상한'), pv(), vis='(covs)'), T('fk', '가짜 기준점', tx('name', '기준점'), num('est', '추정값'), num('lo', '하한'), num('hi', '상한'), pv(), vis='(fake)'), I('rplot', '기준점 앞뒤의 결과(회색 = 대역폭)', 560, 380, '(plot)'), I('hplot', '배정변수의 분포', 560, 280, '(hist)')]),
 dict(n='cmed', t='인과 매개분석', sub='확장', st='자연 직접·간접효과, 통제된 직접효과, 민감도 (17장)',
  d='처치의 효과 가운데 매개변수를 거치는 부분(간접효과)과 나머지(직접효과)를 잠재적 결과의 뜻으로 구한다. 처치와 매개변수의 상호작용을 넣을 수 있고, 매개변수와 결과 사이의 재지 못한 혼재에 대한 민감도를 보여 준다.',
  o=[DEP, Z, ('med', 'var', '매개변수', ''), COV, ('inter', 'bool', '처치 × 매개변수 상호작용', True)] + BOOT + [('sens', 'bool', '민감도 분석', True), ('plot', 'bool', '효과 그림', True)],
  r=[H('msg'), T('eff', '매개효과', tx('name', '효과'), *EST), T('coefs', '경로의 회귀계수', tx('name', '경로'), *EST, pv()), T('cmp', '간접효과를 구하는 방법 비교', tx('name', '방법'), *EST), T('cde', '통제된 직접효과', tx('name', '매개변수를 고정한 값'), *EST),
     T('sens', '간접효과의 민감도', num('rho', 'ρ'), num('est', '간접효과'), num('lo', '하한'), num('hi', '상한'), vis='(sens)'), I('dplot', '효과의 분해', 560, 240, '(plot)'), I('splot', '간접효과의 민감도', 560, 340, '(sens)')]),
 dict(n='hte', t='이질적 효과', sub='확장', st='조절효과, 하위집단, 인과 포리스트 (18장)',
  d='처치의 효과가 사람에 따라 달라지는지 본다. 조절효과를 여러 검정에 맞게 보정하여 검정하고, 하위집단별 효과를 그리며, 인과 포리스트(grf)로 효과가 큰 사람을 찾아 따로 떼어 둔 자료에서 확인한다.',
  o=[DEP, Z, ('mods', 'vars', '효과를 달라지게 할 만한 변수', ''), COV, ('design', 'list', '처치를 정한 방법', [('rct', '무작위 배정'), ('obs', '관찰연구(확률을 추정)')]), ('forest', 'bool', '인과 포리스트', False), ('trees', 'int', '나무의 수', (2000, 200, 10000)), ('seed', 'int', '난수 시드', (1234, 1, 999999)), ('plot', 'bool', '하위집단 그림', True)],
  r=[H('msg'), T('ate', '평균 효과', tx('name', '방법'), it('n', '인원'), *EST), T('mod', '조절효과', tx('name', '변수'), *EST, pv(), pv('padj', 'p(보정)')), T('sub', '하위집단별 효과', tx('var', '변수'), tx('level', '집단'), it('n', '인원'), *EST), I('splot', '하위집단별 효과', 560, 420, '(plot)'),
     T('gate', '예측한 순위에 따른 효과', tx('name', '집단'), it('n', '인원'), num('pred', '예측한 효과'), *EST, vis='(forest)'), T('cal', '포리스트의 보정 검정', tx('name', '내용'), num('est', '계수'), num('se', '표준오차'), pv(), vis='(forest)'), T('prof', '변수의 중요도와 두 집단의 평균', tx('var', '변수'), num('imp', '중요도'), num('lo3', '효과가 작은 1/3의 평균'), num('hi3', '효과가 큰 1/3의 평균'), vis='(forest)'), I('gplot', '예측한 순위에 따른 효과', 560, 340, '(forest)')]),
]
ORDER = ['potential', 'adjcomp', 'dag', 'dagdata', 'rct', 'crt', 'samplesize', 'gcomp', 'psmatch', 'psweight', 'sens', 'did', 'didstag', 'synth', 'iv', 'rdd', 'cmed', 'hte']
A.sort(key=lambda a: ORDER.index(a['n']))
for a in A:
    a['o'].append(('apa', 'bool', '논문용 결과(APA)', False)); a['r'].append(dict(k='Html', n='apaout', t='논문용 결과(APA)', vis='(apa)'))
DATA = json.load(open(os.path.join(R, 'tools', 'datasets.json'), encoding='utf-8'))

def opt(o):
    n, k, t, x = o
    s = f'    - name: {n}\n'
    if k.startswith('hidden'):
        return s + ('      type: Bool\n      hidden: true\n      default: false\n' if k == 'hiddenb' else "      type: String\n      hidden: true\n      default: ''\n")
    s += f'      title: {q(t)}\n'
    if k in ('var', 'varz', 'varn', 'varid'):
        sug, per = {'var': ('[continuous, ordinal]', '[numeric]'), 'varz': ('[nominal, ordinal]', '[factor, numeric]'), 'varn': ('[nominal, ordinal]', '[factor, numeric]'), 'varid': ('[id, nominal, ordinal]', '[factor, numeric, id]')}[k]
        return s + f'      type: Variable\n      suggested: {sug}\n      permitted: {per}\n      default: null\n'
    if k == 'vars': return s + '      type: Variables\n      suggested: [continuous, ordinal, nominal]\n      permitted: [numeric, factor]\n      default: null\n'
    if k == 'bool': return s + f'      type: Bool\n      default: {str(x).lower()}\n'
    if k in ('num', 'int'): return s + f"      type: {'Number' if k == 'num' else 'Integer'}\n      default: {x[0]}\n      min: {x[1]}\n      max: {x[2]}\n"
    if k == 'str': return s + "      type: String\n      default: ''\n"
    if k == 'list': return s + '      type: List\n      options:\n' + ''.join(f'        - name: {a}\n          title: {q(b)}\n' for a, b in x) + f'      default: {x[0][0]}\n'

def res(r):
    s = f"    - name: {r['n']}\n      title: {q(r['t'])}\n      type: {r['k']}\n"
    if r.get('vis'): s += f"      visible: {r['vis']}\n"
    if r['k'] == 'Html': return s + ('' if r.get('vis') else '      visible: false\n')
    if r['k'] == 'Image': return s + f"      width: {r['w']}\n      height: {r['h']}\n      renderFun: .{r['n']}\n"
    s += '      rows: 0\n      columns:\n'
    for n, t, ty, f in r['c']:
        s += f'        - name: {n}\n          title: {q(t)}\n          type: {ty}\n' + (f'          format: {f}\n' if f else '')
        if n in ('lo', 'hi'): s += '          superTitle: "95% 신뢰구간"\n'
    return s

def ui(a):
    v = [o for o in a['o'] if o[1].startswith('var')]; rest = [o for o in a['o'] if not o[1].startswith(('var', 'hidden'))]
    code = any(o[0] == 'code' for o in a['o'])
    s = f"title: {q(a['t'])}\nname: {a['n']}\njus: '3.0'\nstage: 0\ncompilerMode: tame\n" + ('events:\n  update: ./dageditor::update\n' if code else '') + 'children:\n'
    if v:
        s += '- type: VariableSupplier\n  persistentItems: ' + ('true' if a['n'] in ('sens', 'adjcomp') else 'false') + '\n  stretchFactor: 1\n  children:\n'
        for n, k, t, _ in v:
            s += f'  - type: TargetLayoutBox\n    label: {q(t)}\n    children:\n    - type: VariablesListBox\n      name: {n}\n      isTarget: true\n' + ('' if k == 'vars' else '      maxItemCount: 1\n')
    if code:
        s += '- type: LayoutBox\n  stretchFactor: 1\n  children:\n  - type: CustomControl\n    name: syntax\n    stretchFactor: 1\n    events:\n      creating: ./dageditor::editor_creating\n'
    s += '- type: LayoutBox\n  margin: large\n  children:\n'
    for n, k, t, _ in rest:
        s += {'bool': f'  - type: CheckBox\n    name: {n}\n', 'list': f'  - type: ComboBox\n    name: {n}\n' + ('    enable: (cluster)\n' if n in ('psmodel', 'scope') else ''),
              'str': f'  - type: TextBox\n    name: {n}\n    format: string\n    width: ' + ('largest' if n in ('sets', 'tiers') else 'large') + '\n'}.get(k, f'  - type: TextBox\n    name: {n}\n    format: number\n')
    return s

for a in A:
    wr(f"{J}/{a['n']}.a.yaml", f"---\nname: {a['n']}\ntitle: {q(a['t'])}\nmenuGroup: EduCausal\nversion: '{VER}'\njas: '1.2'\ndescription:\n    main: {q(a['d'])}\noptions:\n    - name: data\n      type: Data\n" + ''.join(map(opt, a['o'])) + '...\n')
    wr(f"{J}/{a['n']}.r.yaml", f"---\nname: {a['n']}\ntitle: {q(a['t'])}\njrs: '1.1'\nitems:\n" + ''.join(map(res, a['r'])) + '...\n')
    wr(f"{J}/{a['n']}.u.yaml", ui(a))
s = f"---\ntitle: 교육연구를 위한 인과추론 (EduCausal)\nname: educausal\nversion: {VER}\njms: '1.0'\nauthors:\n  - 곽현석\nmaintainer: 곽현석\ndate: '2026-12-27'\ntype: R\nminApp: 2.7.0\ndescription: {q('「교육연구를 위한 인과추론 with jamovi」의 실습용 모듈. 잠재적 결과, 인과 그래프(DAG), DAG와 자료의 대조, 통제변수 비교, 무작위·군집 실험, 검정력, 회귀 조정, 성향점수 매칭·가중, 민감도 분석, 이중차분, 합성통제, 도구변수, 회귀단절, 인과 매개분석, 이질적 효과.')}\nanalyses:\n"
for a in A:
    s += f"  - title: {q(a['t'])}\n    name: {a['n']}\n    ns: educausal\n    category: analyses\n    menuGroup: EduCausal\n    menuSubgroup: {a['sub']}\n    menuTitle: {q(a['t'])}\n    description: {q(a['d'])}\n"
s += 'datasets:\n' + ''.join(f"  - name: {q(d['name'])}\n    path: {d['path']}\n    description: {q(d['desc'])}\n    tags:\n      - {q(d['tag'])}\n" for d in DATA) + '...\n'
wr(f'{J}/0000.yaml', s)
wr(f'{R}/NAMESPACE', 'exportPattern("^[[:alpha:]]+")\n' + ''.join(f"\nexport({a['n']}Class)\nexport({a['n']}Options)\n" for a in A))
print('ok', len(A))
