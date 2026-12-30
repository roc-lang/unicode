app [target] {
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.12.1/CjMze4KByNnYZDSbv1N3NyGWAbbuMA4mJExQ7mLUuLQ9.tar.zst",
	unicode: "../package/main.roc",
}

import star.Star
import CaseTarget
import CollationTarget
import NormalizationTarget
import PropertyTarget

target = Star.suite([
	CaseTarget.target,
	CollationTarget.target,
	NormalizationTarget.target,
	PropertyTarget.target,
])
