app [target] {
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.12.1/CjMze4KByNnYZDSbv1N3NyGWAbbuMA4mJExQ7mLUuLQ9.tar.zst",
	unicode: "../package/main.roc",
}

import star.Star
import ThaiModel
import ThaiTarget

target = Star.suite([ThaiTarget.target])
