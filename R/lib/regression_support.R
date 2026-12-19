# Native-unit fitted components over the observed first-to-99th percentile
# support. The positive branch starts at the right-hand limit at zero.
write_regression_support <- function(risk_path, table_dir = "output/tables/baseline_status") {
  domains <- c("Cognitive", "Physical")
  pieces <- lapply(c("adoption", "abandonment"), function(flow) {
    d <- data.table::as.data.table(readRDS(sprintf(risk_path, flow)))
    limits <- d[is.finite(status_gap_pc1) & domain %in% domains,
      .(lower = as.numeric(quantile(status_gap_pc1, .01)),
        upper = as.numeric(quantile(status_gap_pc1, .99))), by = domain]
    if (!setequal(limits$domain, domains))
      stop("Incomplete observed status support for ", flow)
    rm(d)
    invisible(gc())
    coefficients <- data.table::fread(file.path(table_dir, paste0("coefs_", flow, ".csv")))
    data.table::rbindlist(lapply(c("A", "B"), function(panel_name) {
      panel_coefs <- coefficients[panel == panel_name]
      beta <- setNames(panel_coefs$Estimate, panel_coefs$term)
      data.table::rbindlist(lapply(domains, function(domain_name) {
        terms <- paste0(c("pc1_dummy", "pc1_up", "pc1_down"), ":domain", domain_name)
        if (anyDuplicated(names(beta)) || any(!is.finite(beta[terms])))
          stop("Invalid fitted status terms for ", flow, "/", panel_name, "/", domain_name)
        support <- limits[domain == domain_name]
        gap <- c(seq(min(0, support$lower), 0, length.out = 180L),
                 seq(0, max(0, support$upper), length.out = 180L))
        positive <- rep(c(FALSE, TRUE), each = 180L)
        basis <- cbind(as.numeric(positive), pmax(0, gap), pmin(0, gap))
        data.table::data.table(event = flow, panel = panel_name, domain = domain_name,
          branch = ifelse(positive, "gap > 0", "gap <= 0"), gap = gap,
          log_hazard = as.numeric(basis %*% beta[terms]))
      }))
    }))
  })
  data.table::fwrite(data.table::rbindlist(pieces), file.path(table_dir, "regression_curves.csv"))
}
