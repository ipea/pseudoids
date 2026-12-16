test_that("errors on empty key", {
  expect_error(hmac_pads(""), "non-empty")
  expect_error(hmac_pads(raw(0)), "non-empty")
})

test_that("returns 128-char lowercase hex ipad/opad", {
  pads <- hmac_pads("Jefe")
  expect_named(pads, c("ipad", "opad"))
  expect_match(pads$ipad, "^[0-9a-f]{128}$")
  expect_match(pads$opad, "^[0-9a-f]{128}$")
  expect_false(identical(pads$ipad, pads$opad))
})

test_that("deterministic for the same key, differs across keys", {
  expect_identical(hmac_pads("Jefe"), hmac_pads("Jefe"))
  expect_false(identical(hmac_pads("Jefe")$ipad, hmac_pads("other")$ipad))
})

test_that("string key and equivalent raw key give identical pads", {
  expect_identical(hmac_pads("Jefe"), hmac_pads(charToRaw("Jefe")))
})

test_that("ipad XORed with 0x36 recovers the zero-padded key bytes", {
  key <- "Jefe"
  key_raw <- c(charToRaw(key), raw(64 - length(charToRaw(key))))
  pads <- hmac_pads(key)
  ipad_bytes <- strtoi(substring(pads$ipad, seq(1, 127, 2), seq(2, 128, 2)), 16L)
  recovered <- as.raw(bitwXor(ipad_bytes, 0x36L))
  expect_identical(recovered, key_raw)
})

test_that("key longer than 64 bytes is reduced via SHA-256 first", {
  skip_if_not_installed("openssl")
  long_key <- as.raw(rep(0xaa, 131))
  pads <- hmac_pads(long_key)
  reduced <- openssl::sha256(long_key)
  expect_identical(pads, hmac_pads(as.raw(reduced)))
  expect_match(pads$ipad, "^[0-9a-f]{128}$")
})
