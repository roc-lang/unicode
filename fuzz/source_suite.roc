app [target] {
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.12.1/CjMze4KByNnYZDSbv1N3NyGWAbbuMA4mJExQ7mLUuLQ9.tar.zst",
	unicode: "../package/main.roc",
}

import star.Star
import Utf8Target
import Utf8Model
import Utf8LimitProof
import GraphemeTarget
import WordTarget
import SentenceTarget
import SentenceModel
import LineBreakTarget

target = Star.suite([
	Utf8Target.target,
	Utf8Model.target,
	GraphemeTarget.target,
	WordTarget.target,
	SentenceTarget.target,
	LineBreakTarget.target,
])
