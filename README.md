# EduCausal Mac용 빌드

Mac용 .jmo는 Mac에서만 만들 수 있고, 칩(애플칩·인텔)과 jamovi 판(2.7 = R 4.5.0, 28 = R 4.6.0)마다 하나씩, 모두 4개다.

- 내 Mac에서: jamovi와 R을 설치하고 `bash build_mac.sh ../src/educausal ~/Desktop`
- GitHub Actions에서: 이 폴더의 내용(.github 포함)과 `src/educausal`을 저장소에 올리고 Actions → EduCausal macOS → Run workflow

`smoke.R`은 만든 모듈로 책의 분석 10개를 돌려 Windows의 값과 견준다. 배포 전에 실제 Mac에서도 화면을 확인한다.
