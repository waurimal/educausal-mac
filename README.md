# EduCausal

「교육연구를 위한 인과추론 with jamovi」(곽현석)의 분석을 jamovi 메뉴에서 할 수 있게 만든 무료 모듈의 소스이다. 잠재적 결과, 인과 그래프(DAG), 무작위·군집 실험, 회귀 조정, 성향점수 매칭과 가중(학교에 묶인 자료 포함), 민감도 분석, 이중차분, 합성통제, 도구변수, 회귀단절, 인과 매개분석, 이질적 효과 등 분석 18개와 실습 데이터 22개가 들어 있다.

*EduCausal is a free jamovi module with 18 causal inference analyses for educational research, written for a Korean graduate textbook. The interface is in Korean.*

## 설치

바로 설치할 수 있는 `.jmo` 파일은 [실습 데이터 폴더](https://drive.google.com/drive/folders/1BfJkRJ2lC-2jErz9PCjheqhGo6L5Nih5?usp=sharing)의 ‘EduCausal_jamovi모듈’에 있다. 운영체제와 jamovi의 판에 맞는 파일을 내려받아 jamovi의 Modules(＋) → jamovi library → Sideload에서 고른다.

## 폴더

| 자리 | 내용 |
|---|---|
| `educausal/R` | 분석 코드 |
| `educausal/jamovi` | 메뉴와 결과표의 정의(yaml) |
| `educausal/data` | 실습 데이터(CSV) |
| `educausal/tools` | yaml을 만드는 스크립트 |
| `build_windows.sh` | Windows용 빌드 |
| `build_mac.sh`, `smoke.R`, `.github/workflows` | Mac용 빌드와 점검 |

실습 데이터 가운데 `ch05_berkeley`(R의 UCBAdmissions)와 `ch06_college`(R 패키지 AER의 CollegeDistance를 다듬은 것)만 실제 자료이고, 나머지는 책을 위해 만든 가상 자료이다. 가상 자료의 결과를 실제 정책이나 프로그램의 효과로 인용하지 않는다.

## 직접 빌드하기

`.jmo` 파일은 운영체제, 칩, jamovi의 판(2.7 = R 4.5.0, 28 = R 4.6.0)마다 따로 만든다.

- **Windows**(Git Bash): `bash build_windows.sh "C:/Program Files/jamovi 2.7.41.0/bin"`
- **Mac**: jamovi와 R을 설치하고 `bash build_mac.sh educausal ~/Desktop`
- **GitHub Actions**(Mac 4종): Actions → EduCausal macOS → Run workflow

`smoke.R`은 Mac에서 만든 모듈로 책의 분석 10개를 돌려 Windows의 값과 견준다.

## 라이선스

EduCausal의 소스는 **GNU 일반 공중 사용 허가서(GPL) 2판 또는 그 이후 판**으로 배포한다. 전문은 [LICENSE](LICENSE)에 있다. 아무런 보증도 하지 않는다.

`.jmo` 파일에는 다음 R 패키지가 함께 들어 있으며, 저마다의 라이선스를 따른다. 소스는 [CRAN](https://cran.r-project.org)에서 구할 수 있다.

| 패키지 | 판 | 라이선스 |
|---|---|---|
| MatchIt | 4.7.1 | GPL (>= 2) |
| rdrobust | 2.2 | GPL-2 |
| rddensity | 2.6 | GPL-2 |
| lpdensity | 2.5 | GPL-2 |
| dagitty | 0.3-4 | GPL-2 |
| bnlearn | 5.0.2 | GPL (>= 2) |
| grf | 2.4.0 | GPL-3 |
| DiceKriging | 1.6.0 | GPL-2 \| GPL-3 |
| RcppProgress | 0.4.2 | GPL (>= 3) |
| V8 | 6.0.3 | MIT |
| chk | 0.10.0 | MIT |

위의 판 번호는 Windows의 jamovi 2.7용 파일을 기준으로 적었다.
