#' The ID* Algorithm
#'
#' @param g A `dag` object.
#' @param gamma A `counterfactual_conjunction` object.
#' @return A `list` with two components: `id` and `formula` giving
#' the identifiability status as a `logical` value and the identifying
#' functional as a `functional` or a `probability` object, respectively.
#' @noRd
id_star <- function(g, gamma) {
  # ID* algorithm line order changed here to avoid unnecessary recursion
  # Line 2
  if (is_inconsistent(gamma)) {
    return(list(id = TRUE, formula = probability(val = 0L)))
  }
  # Line 3
  gamma <- remove_tautologies(gamma)
  # Line 1
  if (length(gamma) == 0L) {
    return(list(id = TRUE, formula = probability(val = 1L)))
  }
  # Line 4
  tmp <- make_cg(g, gamma)
  # Line 5
  if (!tmp$consistent) {
    return(list(id = TRUE, formula = probability(val = 0L)))
  }
  g_prime <- tmp$graph
  lab_prime <- attr(g_prime, "labels")
  v_g <- unique(
    vars(lab_prime[!attr(g_prime, "latent") & !assigned(lab_prime)])
  )
  gamma_prime <- tmp$conjunction
  gamma_prime[duplicated(gamma_prime)] <- NULL
  gamma_var <- vars(gamma)
  gamma_obs <- obs(gamma)
  gamma_obs_var <- vars(gamma_obs)
  evs_u <- unlist(evs(gamma_prime))
  evs_df <- data.frame(var = names(evs_u), val = evs_u)
  merged <- tmp$merged
  comp <- c_components(g_prime)
  n_comp <- length(comp)
  if (n_comp > 1L) {
    # Line 6
    c_factors <- vector(mode = "list", length = n_comp)
    free_vars <- vector(mode = "list", length = n_comp)
    form_terms <- vector(mode = "list", length = n_comp)
    nonid_factors <- rep(TRUE, n_comp)
    prob_zero <- FALSE
    # Each vertex of G' is a distinct counterfactual variable. The vertices
    # not in gamma' are summed over, so each of them is assigned a new value
    # that differs from all other values of the same variable in the event.
    # Otherwise, a summation variable could be mistaken for an observed or an
    # intervened value of another vertex of the same variable.
    lab_var <- vars(lab_prime)
    v_ix <- which(!attr(g_prime, "latent") & !assigned(lab_prime))
    v_val <- integer(length(lab_prime))
    v_free <- logical(length(lab_prime))
    for (k in v_ix) {
      gamma_val <- val(lab_prime[[k]], gamma_prime)
      if (is.null(gamma_val)) {
        used_val <- c(
          evs_df[evs_df$var == lab_var[k], , drop = FALSE]$val,
          v_val[v_free & lab_var == lab_var[k]]
        )
        v_val[k] <- ifelse_(length(used_val) > 0L, 1L + max(used_val), 0L)
        v_free[k] <- TRUE
      } else {
        v_val[k] <- gamma_val
      }
    }
    sumset <- unique(lab_var[v_free])
    for (i in seq_len(n_comp)) {
      s_var <- vars(comp[[i]])
      s_ix <- which(cf_in(lab_prime, comp[[i]]))
      s_sub <- setdiff(v_g, s_var)
      n_terms <- length(comp[[i]])
      sub_new <- vector(mode = "list", length = n_terms)
      for (j in seq_len(n_terms)) {
        k_ix <- which(cf_in(lab_prime, comp[[i]][j]))
        comp[[i]][[j]]$obs <- v_val[k_ix]
        sub_var <- names(comp[[i]][[j]]$sub)
        s_sub_j <- setdiff(s_sub, sub_var)
        s_len <- length(s_sub_j)
        if (s_len > 0) {
          sub_new[[j]] <- set_names(integer(s_len), s_sub_j)
          obs_ix <- which(gamma_obs_var %in% s_sub_j)
          if (length(obs_ix) > 0) {
            s_val <- unlist(evs(gamma_obs)[obs_ix])
            sub_new[[j]][names(s_val)] <- s_val
          }
          sum_ix <- which(sumset %in% s_sub_j)
          if (length(sum_ix) > 0) {
            for (k in sum_ix) {
              max_ev <- 0L
              if (sumset[k] %in% evs_df$var) {
                max_ev <- 1L + max(
                  evs_df[evs_df$var == sumset[k], , drop = FALSE]$val
                )
              }
              sub_new[[j]][sumset[k]] <- max_ev # represent summation
            }
          }
          # The intervention value of a variable is the value of the
          # vertex of that variable that is an ancestor of this vertex in G'
          an_ix <- setdiff(intersect(ancestors(k_ix, g_prime), v_ix), s_ix)
          an_ix <- an_ix[lab_var[an_ix] %in% s_sub_j]
          sub_new[[j]][lab_var[an_ix]] <- v_val[an_ix]
          comp[[i]][[j]]$sub <- c(comp[[i]][[j]]$sub, sub_new[[j]])
        }
      }
      # The summation variables of this level and their values
      free_vars[[i]] <- set_names(v_val[v_free], lab_var[v_free])
      s_conj <- try(
        do.call(counterfactual_conjunction, comp[[i]]), silent = TRUE
      )
      if (inherits(s_conj, "try-error")) {
        return(list(id = TRUE, formula = probability(val = 0L)))
      }
      c_factors[[i]] <- id_star(g, s_conj)
      if (is.probability(c_factors[[i]]$formula) &&
          length(c_factors[[i]]$formula$val) > 0L &&
          c_factors[[i]]$formula$val == 0L) {
        return(list(id = TRUE, formula = probability(val = 0L)))
      }
      if (c_factors[[i]]$id) {
        form_terms[[i]] <- c_factors[[i]]$formula
        attr(form_terms[[i]], "free_vars") <- free_vars[[i]]
        nonid_factors[i] <- FALSE
      }
    }
    if (any(nonid_factors)) {
      return(list(id = FALSE, formula = NULL))
    }
    if (length(sumset) > 0L) {
      form_out <- functional(
        sumset = lapply(sumset, function(x) cf(var = x, obs = 0L)),
        terms = form_terms
      )
    } else {
      form_out <- functional(terms = form_terms)
    }
    return(list(id = TRUE, formula = form_out))
  }
  # Consider the case where the variables in gamma is a subset of S
  # (single c-component)
  gamma_vars <- unique(vars(gamma_prime))
  s_vars <- unique(vars(comp[[1L]]))
  sumset <- character(0L)
  if (!setequal(gamma_vars, s_vars)) {
    sumset <- setdiff(s_vars, gamma_vars)
    for (i in seq_along(sumset)) {
      max_ev <- 0L
      if (sumset[i] %in% evs_df$var) {
        max_ev <- 1L + max(
          evs_df[evs_df$var == sumset[i], , drop = FALSE]$val
        )
      }
      gamma_prime <- gamma_prime + cf(sumset[i], max_ev)
    }
  }
  # Line 7
  gamma_sub <- subs(gamma_prime)
  gamma_cfvar <- cfvars(gamma_prime)
  gamma_sub_var <- lapply(gamma_sub, names)
  # Simplify subscripts to ancestors
  for (i in seq_along(gamma_prime)) {
    if (length(gamma_sub_var[[i]]) > 0L) {
      g_ix <- which(cf_in(lab_prime, gamma_cfvar[i]))
      an <- ancestors(g_ix, g_prime)
      an_var <- vars(lab_prime[an])
      an_sub <- which(gamma_sub_var[[i]] %in% an_var)
      gamma_prime[[i]]$sub <- gamma_prime[[i]]$sub[an_sub]
    }
  }
  s_sub <- unlist(unique(subs(gamma_prime)))
  s_sub <- split(s_sub, names(s_sub))
  for (i in seq_along(s_sub)) {
    if (length(unique(s_sub[[i]])) > 1) {
      return(list(id = FALSE, formula = NULL))
    } else {
      s_sub[[i]] <- s_sub[[i]][1L]
    }
  }
  s_val <- unlist(evs(gamma_prime))
  s_val <- split(s_val, names(s_val))
  s_val_names <- names(s_val)
  for (i in seq_along(s_val)) {
    uniq_val <- unique(s_val[[i]])
    n_val <- length(uniq_val)
    if (n_val > 1L) {
      val_pairs <- which(
        lower.tri(matrix(0L, n_val, n_val)),
        arr.ind = TRUE
      )
      sub_i <- s_sub[[s_val_names[[i]]]]
      val_i <- s_val[[s_val_names[[i]]]]
      for (j in seq_len(nrow(val_pairs))) {
        if (val_i[val_pairs[, 1L]] %in% sub_i ||
            val_i[val_pairs[, 2L]] %in% sub_i) {
          return(list(id = FALSE, formula = NULL))
        }
      }
    }
  }
  if (length(sumset) > 0) {
    free_vars <- which(!vars(gamma_prime) %in% sumset)
    gamma_prime <- gamma_prime[free_vars]
  }
  lab <- attr(g, "labels")
  obs <- unique(vals(gamma_prime))
  obs_var <- vars(obs)
  obs_ix <- which(lab %in% obs_var)
  obs_an <- ancestors(obs_ix, g)
  s_sub_an <- intersect(names(s_sub), lab[obs_an])
  do <- integer(0L)
  if (length(s_sub_an) > 0L) {
    do <- lapply(s_sub_an, function(i) cf(var = i, obs = s_sub[i]))
  }
  list(id = TRUE, formula = probability(var = obs, do = do))
}

#' The IDC* Algorithm
#'
#' @param g A `dag` object.
#' @param gamma A `counterfactual_conjunction` object.
#' @param delta A `counterfactual_conjunction` object.
#' @return A `list` with two components: `id` and `formula` giving
#' the identifiability status as a `logical` value and the identifying
#' functional as a `functional` or a `probability` object, respectively.
#' If the probability is undefined, a `list` with the components `id`
#' and `undefined` are returned, with values `FALSE` and `TRUE`, respectively.
#' @noRd
idc_star <- function(g, gamma, delta) {
  if (length(delta) == 0L) {
    return(id_star(g, gamma))
  }
  delta_out <- id_star(g, delta)
  if (is.probability(delta_out$formula) &&
      length(delta_out$formula$val) > 0L &&
      delta_out$formula$val == 0L) {
    return(list(id = FALSE, undefined = TRUE))
  }
  gamma_delta <- try(gamma + delta, silent = TRUE)
  if (inherits(gamma_delta, "try-error")) {
    # Inconsistent directly after merge
    return(list(id = TRUE, formula = probability(val = 0L)))
  }
  tmp <- make_cg(g, gamma_delta)
  if (!tmp$consistent) {
    return(list(id = TRUE, formula = probability(val = 0L)))
  }
  gamma_orig_ix <- which(cf_in(gamma_delta, gamma))
  delta_orig_ix <- which(cf_in(gamma_delta, delta))
  # Variables of gamma that correspond to the same vertex of G' with the same
  # value as some variable of delta are implied by delta
  gamma_given <- cf_in(
    .subset(tmp$conjunction, gamma_orig_ix),
    .subset(tmp$conjunction, delta_orig_ix)
  )
  if (all(gamma_given)) {
    return(list(id = TRUE, formula = probability(val = 1L)))
  }
  gamma_orig_ix <- gamma_orig_ix[!gamma_given]
  gamma_prime <- tmp$conjunction[gamma_orig_ix]
  delta_prime <- tmp$conjunction[delta_orig_ix]
  # Line 4 uses a counterfactual graph where vertices are merged based on the
  # values in delta only. Otherwise the graph could imply independencies that
  # hold only for the specific values of gamma.
  gamma_orig <- gamma_delta[gamma_orig_ix]
  delta_orig <- gamma_delta[delta_orig_ix]
  n_gamma <- length(gamma_orig)
  tmp_delta <- make_cg(
    g,
    structure(
      c(cfvars(gamma_orig), delta_orig),
      class = "counterfactual_conjunction"
    ),
    union_parents = TRUE
  )
  g_prime <- tmp_delta$graph
  lab_prime <- attr(g_prime, "labels")
  gamma_orig_prime <- .subset(tmp_delta$conjunction, seq_len(n_gamma))
  delta_orig_prime <- .subset(
    tmp_delta$conjunction,
    n_gamma + seq_along(delta_orig)
  )
  gamma_prime_ix <- which(cf_in(lab_prime, cfvars(gamma_orig_prime)))
  delta_cfvar <- cfvars(delta_orig_prime)
  fixed_ix <- fixed(g_prime)
  delta_nonfixed <- which(cf_in(delta_cfvar, lab_prime))
  for (i in delta_nonfixed) {
    d_prime_ix <- which(cf_in(lab_prime, delta_cfvar[i]))
    # Rule 2 of do-calculus in G': the remaining conditioning variables
    # are also conditioned on
    delta_rest_ix <- setdiff(which(cf_in(lab_prime, delta_cfvar)), d_prime_ix)
    g_temp <- g_prime
    g_temp[d_prime_ix, ] <- 0L
    if (dsep(g_temp, d_prime_ix, gamma_prime_ix,
             union(fixed_ix, delta_rest_ix))) {
      # The intervention only affects the descendants of y_x in G',
      # including those that remain in delta'. The original variables are
      # used, because the vertices of G' may have been merged based on the
      # value of y_x, which is no longer part of the conditional query.
      de_prime <- lab_prime[descendants(d_prime_ix, g_prime)]
      new_sub <- set_names(
        delta_orig_prime[[i]]$obs,
        delta_orig_prime[[i]]$var
      )
      # Several variables of delta may correspond to the same vertex of G'
      delta_keep <- !cf_in(delta_cfvar, delta_cfvar[i])
      gamma_new <- add_intervention(
        gamma_orig, gamma_orig_prime, de_prime, new_sub
      )
      delta_new <- add_intervention(
        delta_orig[delta_keep], delta_orig_prime[delta_keep], de_prime, new_sub
      )
      return(idc_star(g, gamma_new, delta_new))
    }
  }
  gamma_delta <- gamma_prime + delta_prime
  out <- id_star(g, gamma_delta)
  if (out$id) {
    if ((is.probability(out$formula) && length(out$formula$val) == 0L) ||
        is.functional(out$formula)) {
      # The vertices of G' may have been merged based on the values in gamma,
      # so the denominator is identified from delta instead of delta'
      if (!delta_out$id) {
        return(list(id = FALSE, formula = NULL))
      }
      num <- out$formula
      den <- delta_out$formula
      cond_form <- FALSE
      if (is.probability(num) && is.probability(den) &&
          length(den$val) == 0L) {
        gamma_vars <- which(vars(num$var) %in% vars(gamma_prime))
        delta_vars <- which(vars(num$var) %in% vars(delta_prime))
        cond_form <- length(intersect(gamma_vars, delta_vars)) == 0L &&
          setequal(cf_key(den$do), cf_key(num$do)) &&
          setequal(cf_key(den$var), cf_key(num$var[delta_vars]))
      }
      if (cond_form) {
        out$formula <- probability(
          var = num$var[gamma_vars],
          do = num$do,
          cond = num$var[delta_vars]
        )
      } else {
        out$formula <- functional(numerator = num, denominator = den)
      }
    }
  }
  out
}

#' Add an Intervention to Descendants in a Counterfactual Conjunction
#'
#' @param gamma A `counterfactual_conjunction` object.
#' @param gamma_prime A `list` of `counterfactual_variable` objects of the
#' same length as `gamma` giving the vertices of the counterfactual graph
#' that correspond to the variables of `gamma`.
#' @param de A `list` of `counterfactual_variable` objects (without value
#' assignments) corresponding to the descendants of the intervened
#' variable in the counterfactual graph.
#' @param new_sub A named `integer` vector of length one giving the
#' intervention.
#' @return A modified version of `gamma` where `new_sub` has been added to
#' the subscripts of those counterfactual variables whose vertices are in `de`.
#' @noRd
add_intervention <- function(gamma, gamma_prime, de, new_sub) {
  for (j in seq_along(gamma)) {
    if (cf_in(list(cfvar(gamma_prime[[j]])), de) &&
        !names(new_sub) %in% names(gamma[[j]]$sub)) {
      gamma[[j]]$sub <- c(gamma[[j]]$sub, new_sub)
    }
  }
  gamma
}

#' The ID Algorithm
#'
#' @param y_var A `character` vector of response variables.
#' @param x_var A `character` vector of intervention variables.
#' @param p A `probability` object
#' @param g A `dag` object.
#' @return A `list` with two components: `id` and `formula` giving
#' the identifiability status as a `logical` value and the identifying
#' functional as a `functional` or a `probability` object, respectively.
#' @noRd
id <- function(y_var, x_var, p, g) {
  lat <- attr(g, "latent")
  pi_obs <- setdiff(attr(g, "order"), which(lat))
  vu_var <- attr(g, "labels")
  vu <- seq_len(ncol(g))
  v <- vu[!lat]
  ord <- order(match(v, pi_obs))
  v <- v[ord]
  v_var <- vu_var[!lat]
  v_var <- v_var[ord]
  y <- which(vu_var %in% y_var)
  x <- which(vu_var %in% x_var)
  # Line 1
  if (length(x) == 0) {
    if (is.probability(p)) {
      p <- probability(var = cflist(y_var))
    } else {
      p$sumset <- union(p$sumset, cflist(vu_var[setdiff(v, y)]))
    }
    return(list(id = TRUE, formula = p))
  }
  # Line 2
  an <- sort(union(ancestors(y, g), y))
  if (length(setdiff(vu, an)) > 0) {
    an_var <- vu_var[intersect(v, an)]
    if (is.probability(p)) {
      p <- probability(var = cflist(an_var))
    } else {
      p$sumset <- union(p$sumset, cflist(setdiff(v_var, an_var)))
    }
    return(id(y_var, intersect(an_var, x_var), p, subgraph(an, g)))
  }
  # Line 3
  g_xbar <- g
  g_xbar[, x] <- 0L
  vmx <- setdiff(v, x)
  w <- setdiff(vmx, union(ancestors(y, g_xbar), y))
  if (length(w) > 0L) {
    return(id(y_var, vu_var[union(x, w)], p, g))
  }
  # Line 4
  comp_gmx <- c_components(subgraph(setdiff(vu, x), g))
  n_s <- length(comp_gmx)
  if (n_s > 1L) {
    c_factors <- vector(mode = "list", length = n_s)
    for (i in seq_len(n_s)) {
      s_var <- comp_gmx[[i]]
      c_factors[[i]] <- id(s_var, setdiff(v_var, s_var), p, g)
      if (!c_factors[[i]]$id) {
        return(list(id = FALSE, formula = NULL))
      }
    }
    form_terms <- lapply(c_factors, "[[", "formula")
    return(
      list(
        id = TRUE,
        formula = functional(
          sumset = cflist(vu_var[setdiff(v, union(x, y))]),
          terms = form_terms
        )
      )
    )
  }
  # Line 5
  comp_g <- c_components(g)
  if (setequal(comp_g[[1L]], v_var)) {
    return(list(id = FALSE, formula = NULL))
  }
  # Line 6
  s_var <- comp_gmx[[1L]]
  pos <- Position(function(i) identical(s_var, i), comp_g, nomatch = 0L)
  if (pos > 0L) {
    return(
      list(
        id = TRUE,
        formula = functional(
          sumset = cflist(setdiff(s_var, y_var)),
          terms = factorize_probability(s_var, v_var, p)
        )
      )
    )
  }
  # Line 7
  s_prime_var <- Find(function(i) all(s_var %in% i), comp_g)
  p_new <- functional(
    terms = factorize_probability(s_prime_var, v_var, p)
  )
  s_prime <- which(vu_var %in% s_prime_var)
  s_prime_lat <- intersect(parents(s_prime, g), which(lat))
  s_vu <- union(s_prime, s_prime_lat)
  id(y_var, intersect(s_prime_var, x_var), p_new, subgraph(s_vu, g))
}

#' The IDC Algorithm
#'
#' @param y_var A `character` vector of response variables.
#' @param x_var A `character` vector of intervention variables.
#' @param z_var A `character` vector of conditioning variables.
#' @param p A `probability` object
#' @param g A `dag` object.
#' @return A `list` with two components: `id` and `formula` giving
#' the identifiability status as a `logical` value and the identifying
#' functional as a `functional` or a `probability` object, respectively.
#' @noRd
idc <- function(y_var, x_var, z_var, p, g) {
  lat <- attr(g, "latent")
  pi_obs <- setdiff(attr(g, "order"), which(lat))
  vu_var <- attr(g, "labels")
  vu <- seq_len(ncol(g))
  v <- vu[!lat]
  ord <- order(match(v, pi_obs))
  v <- v[ord]
  v_var <- vu_var[!lat]
  v_var <- v_var[ord]
  y <- which(vu_var %in% y_var)
  x <- which(vu_var %in% x_var)
  z <- which(vu_var %in% z_var)
  # Line 1
  for (zi in z) {
    g_xz <- g
    g_xz[, x] <- 0L
    g_xz[zi, ] <- 0L
    zmzi <- setdiff(z, zi)
    if (dsep(g_xz, y, zi, union(x, zmzi))) {
      return(idc(y_var, union(x_var, vu_var[zi]), vu_var[zmzi], p, g))
    }
  }
  # Line 2
  if (length(z_var) == 0) {
    # Simplify cases where denominator would be equal to 1.
    return(id(y_var, x_var, p, g))
  }
  out <- id(union(y_var, z_var), x_var, p, g)
  if (!out$id) {
    return(list(id = FALSE, formula = NULL))
  }
  d <- out$formula
  d$sumset <- union(d$sumset, cflist(y_var))
  list(
    id = TRUE,
    formula = functional(
      numerator = out$formula,
      denominator = d
    )
  )
}

#' Compute the C-component Factorization of a Probability Distribution
#'
#' @param s_var A `character` vector of the variables in the C-component.
#' @param v_var A `character` vector of observed variables in the graph.
#' @param p A `probability` object.
#' @return The C-factors a `list` of `probability` or `functional` objects.
#' @noRd
factorize_probability <- function(s_var, v_var, p) {
  n_s <- length(s_var)
  p_terms <- vector(mode = "list", length = n_s)
  s_var <- s_var[order(match(s_var, v_var))]
  if (is.probability(p)) {
    for (i in seq_len(n_s)) {
      j <- which(v_var == s_var[i])
      cond_vars <- cflist(v_var[seq_len(j - 1L)])
      p_terms[[n_s + 1 - i]] <- probability(
        var = list(cf(s_var[i])),
        cond = cond_vars
      )
    }
  } else {
    for (i in seq_len(n_s)) {
      j <- which(v_var == s_var[i])
      n <- p
      d <- p
      n$sumset <- union(
        p$sumset,
        cflist(setdiff(v_var, v_var[seq_len(j)]))
      )
      d$sumset <- union(
        p$sumset,
        cflist(setdiff(v_var, v_var[seq_len(j - 1L)]))
      )
      if (length(d$sumset) == length(d$terms) && is.null(d$numerator)) {
        p_terms[[n_s + 1 - i]] <- n
      } else {
        p_terms[[n_s + 1 - i]] <- functional(numerator = n, denominator = d)
      }
    }
  }
  p_terms
}
