# EduMeasure Mac용 빌드 (2026-12-25 준비, 아직 Mac에서 실행해 보지 않음)

Mac용 .jmo는 Mac에서만 만들 수 있다. jamovi는 모듈의 R 버전이 자기 것과 정확히 같아야 실행한다.
- jamovi 2.7.41 = R 4.5.0, jamovi 28.21 = R 4.6.0
- 칩도 Apple silicon(arm64)과 Intel(x64)이 따로다. → 모두 만들면 4개

## 방법 1. 내 Mac
1. jamovi를 응용 프로그램 폴더에 설치하고, cran.r-project.org에서 R을 설치한다.
2. 터미널: `bash build_mac.sh ../src/edmeasure_1.2.1 ~/Desktop`
3. 그 Mac의 칩·jamovi 버전용 .jmo 하나가 나온다.

## 방법 2. GitHub Actions (Mac이 없을 때)
1. 저장소를 만들고 이 폴더의 내용(.github 포함)과 `src/edmeasure_1.2.1`(이름을 `edmeasure`로)을 올린다.
2. Actions → EduMeasure macOS → Run workflow → 결과 4개를 내려받는다.

어느 쪽이든 배포 전에 실제 Mac에서 설치해 분석을 하나씩 실행해 보아야 한다.
