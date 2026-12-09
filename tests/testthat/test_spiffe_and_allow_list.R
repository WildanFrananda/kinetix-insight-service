testthat::test_that("extract_spiffe_service reads URI SAN in trusted domain and ignores CN", {
  domains <- parse_trust_domains("kinetix.local, kinetix.prod")
  peer_ids <- c(
    "kinetix-identity-service",
    "spiffe://kinetix.local/service/review",
    "localhost"
  )

  testthat::expect_equal(extract_spiffe_service(peer_ids, domains), "review")
  testthat::expect_equal(extract_spiffe_service(c("kinetix-identity-service"), domains), "")
  testthat::expect_equal(
    extract_spiffe_service(c("spiffe://untrusted.local/service/identity"), domains),
    ""
  )
  testthat::expect_equal(
    extract_spiffe_service(c("spiffe://kinetix.local/service/identity/extra"), domains),
    ""
  )
})

testthat::test_that("parse_allow_list enforces explicit method or service scopes per caller", {
  empty_res <- parse_allow_list("   ")
  testthat::expect_false(empty_res@ok)

  bare_res <- parse_allow_list("identity")
  testthat::expect_false(bare_res@ok)

  missing_scope <- parse_allow_list("identity@")
  testthat::expect_false(missing_scope@ok)

  valid <- parse_allow_list(
    paste(
      "identity@insight.v1.InsightService/ParseAddress",
      "matching@/insight.v1.InsightService/ParseAddress",
      sep = ","
    )
  )
  testthat::expect_true(valid@ok)
  testthat::expect_equal(allow_list_peers(valid), c("identity", "matching"))

  testthat::expect_true(
    caller_permits(valid, "identity", "/insight.v1.InsightService/ParseAddress")
  )
  testthat::expect_false(
    caller_permits(valid, "identity", "/insight.v1.InsightService/OtherMethod")
  )
  testthat::expect_false(
    caller_permits(valid, "review", "/insight.v1.InsightService/ParseAddress")
  )
  testthat::expect_true(
    caller_permits(valid, "identity", "/grpc.health.v1.Health/Check")
  )
  testthat::expect_true(
    caller_permits(valid, "matching", "/grpc.reflection.v1.ServerReflection/ServerReflectionInfo")
  )
  testthat::expect_false(
    caller_permits(valid, "review", "/grpc.health.v1.Health/Check")
  )
})
