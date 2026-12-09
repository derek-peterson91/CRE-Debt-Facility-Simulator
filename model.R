# Lender repo planning model - self-contained calculation engine
# Values and decisions are scenario estimates, not Buyer determinations.

required_columns <- c('Loan Name','UPB','Financed UPB','Property Type','Est Payoff Date',
                      'Est Payoff Amount (override)','Current Advance Rate','Target Advance Rate',
                      'Current Advance','Property Value','Participations Sold UPB')

# Locate the optional Partial Paydowns section below the main loan table.
# Read as text for detection only, so mixed section headers do not alter
# the numeric/date types of the loan inputs.
# Locate the optional principal-events section in the workbook without changing input types.
partial_section_row <- function(path) {
  raw <- readxl::read_excel(path, sheet=1, col_names=FALSE,
                            range=readxl::cell_limits(c(1L,1L),c(NA_integer_,2L)),
                            col_types='text', .name_repair='minimal')
  if(ncol(raw)<2L) return(NA_integer_)
  matches <- which(trimws(as.character(raw[[2L]])) == 'Partial Paydowns')
  if(!length(matches)) NA_integer_ else matches[1L]
}

# Load and normalize loan-level assumptions, including the scheduled-payoff flags.
read_inputs <- function(path) {
  section <- partial_section_row(path)
  if(is.na(section)) {
    x <- as.data.frame(readxl::read_excel(path, sheet=1, skip=1), check.names=FALSE)
  } else {
    # Main table header starts at B2 and ends at M2; stop before partial paydowns.
    if(section<=3L) stop('Partial Paydowns section overlaps loan input table')
    x <- as.data.frame(readxl::read_excel(
      path, sheet=1,
      range=readxl::cell_limits(c(2L,2L),c(section-2L,13L))),
      check.names=FALSE)
  }
  names(x) <- trimws(names(x))
  missing <- setdiff(required_columns,names(x))
  if(length(missing)) stop('Missing input columns: ',paste(missing,collapse=', '))
  x <- x[!is.na(x[['Loan Name']]) & nzchar(trimws(as.character(x[['Loan Name']]))), ,drop=FALSE]
  # Optional workbook Exclude column: Y excludes scheduled payoff; N includes it.
  # Keep this as metadata so it never becomes a model numeric input or editable DT column.
  if ('Exclude' %in% names(x)) {
    flags <- toupper(trimws(as.character(x[['Exclude']])))
    flags[is.na(flags) | flags == ''] <- 'N'
    if (any(!flags %in% c('Y','N')))
      stop('Exclude column must contain Y or N (blank defaults to N)')
    excluded_names <- as.character(x[['Loan Name']][flags == 'Y'])
  } else excluded_names <- character()
  if (!'Participations Sold UPB' %in% names(x)) x[['Participations Sold UPB']] <- 0
  x[['Participations Sold UPB']][is.na(x[['Participations Sold UPB']])] <- 0
  x <- x[,required_columns,drop=FALSE]
  attr(x,'excluded_payoffs') <- excluded_names
  x$`Est Payoff Date` <- as.Date(x$`Est Payoff Date`)
  x
}

# Return validated principal events from the optional table at B:D below loans.
# The workbook section uses: Loan Name | Paydown Amount | Date.
# All event amounts represent retained participation principal only.
# Extract optional partial principal payments from the input workbook.
read_principal_events <- function(path, inputs) {
  section <- partial_section_row(path)
  if(is.na(section)) return(empty_principal_events())
  rows <- readxl::read_excel(path, sheet=1,
                             range=readxl::cell_limits(c(section+1L,2L),c(NA_integer_,4L)))
  names(rows) <- trimws(names(rows))
  required <- c('Loan Name','Paydown Amount','Date')
  if(!all(required %in% names(rows)))
    stop('Partial Paydowns section must have columns: ',paste(required,collapse=', '))
  rows <- rows[!is.na(rows[['Loan Name']]) &
                 nzchar(trimws(as.character(rows[['Loan Name']]))),,drop=FALSE]
  if(!nrow(rows)) return(empty_principal_events())
  dates <- rows[['Date']]
  if(inherits(dates,'POSIXt')) dates <- as.Date(dates)
  else if(is.numeric(dates)) dates <- as.Date(dates,origin='1899-12-30')
  else dates <- as.Date(dates)
  events <- data.frame(loan=trimws(as.character(rows[['Loan Name']])),
                       date=as.Date(dates),
                       amount=suppressWarnings(as.numeric(rows[['Paydown Amount']])),
                       stringsAsFactors=FALSE)
  validate_principal_events(events, inputs, as.Date('2027-01-01'))
}

# Fictional priority asset group for this demonstration.
schedule_ii <- c('Metro Plaza', 'Lakeshore Office Park', 'Cedar Point Tower', 'Parkside Commons', 'Ironwood Distribution Center', 'Harborview Corporate Center')

# Check required columns, numeric assumptions, dates, and portfolio integrity.
validate_inputs <- function(x, start_date=as.Date('2027-01-01')) {
  missing <- setdiff(required_columns,names(x))
  if(length(missing)) stop('Missing columns: ',paste(missing,collapse=', '))
  if(!nrow(x)) stop('No loans supplied')
  x[['Loan Name']] <- trimws(as.character(x[['Loan Name']]))
  if(anyNA(x[['Loan Name']]) || any(!nzchar(x[['Loan Name']])) || anyDuplicated(x[['Loan Name']])) stop('Loan Names must be unique and nonblank')
  x[['Est Payoff Date']] <- as.Date(x[['Est Payoff Date']])
  if(anyNA(x[['Est Payoff Date']]) || any(x[['Est Payoff Date']] < start_date)) stop('Every payoff date must be on or after 2027-01-01')
  numcols <- setdiff(required_columns,c('Loan Name','Property Type','Est Payoff Date'))
  for(col in numcols) x[[col]] <- suppressWarnings(as.numeric(x[[col]]))
  mandatory <- setdiff(numcols,'Est Payoff Amount (override)')
  for(col in mandatory) if(any(!is.finite(x[[col]]))) stop('Invalid or missing values in ',col)
  if(any(x$UPB<=0 | x[['Financed UPB']]<=0 | x[['Property Value']]<=0)) stop('UPB, financed UPB, and property value must be positive')
  if(any(x[['Participations Sold UPB']]<0)) stop('Participations Sold UPB must be nonnegative')
  if(any(x[['Current Advance']]<0) || any(x[['Current Advance Rate']]<0 | x[['Current Advance Rate']]>1) || any(x[['Target Advance Rate']]<0 | x[['Target Advance Rate']]>1)) stop('Invalid advance or rate')
  if(any(!is.na(x[['Est Payoff Amount (override)']]) & (x[['Est Payoff Amount (override)']]<0 | !is.finite(x[['Est Payoff Amount (override)']])))) stop('Invalid payoff override')
  x
}

# Return the contractual facility LTLTV trigger threshold for the selected date.
ltv_limit <- function(day) {
  if(day<as.Date('2028-01-01')) .62 else if(day<as.Date('2029-01-01')) .57 else if(day<as.Date('2030-01-01')) .52 else .47
}
# Return the date-dependent office concentration trigger threshold.
office_limit <- function(day) if(day<as.Date('2027-10-01')) .58 else .53
# Return the cumulative repo reduction milestone applicable on a given date.
reduction_requirement <- function(day) {
  dates <- as.Date(c('2027-06-30','2027-12-31','2028-06-30','2028-12-31','2029-06-30'))
  vals <- c(45, 95, 150, 210, 270)*1e6
  idx <- which(day>=dates)
  if(!length(idx)) 0 else vals[max(idx)]
}

# Effective-rate trigger is the user's selected scenario proxy, NOT the legal contractual test.
# Calculate facility-level exposure, concentration, leverage, and trigger measures.
facility_metrics <- function(s, day, cfg) {
  alive <- s$active & s$collateral
  debt <- pmax(0,s$repo)
  total_repo <- sum(debt)
  total_upb <- sum(s$upb[alive])
  office_upb <- sum(s$upb[alive & s$is_office])
  office <- if(total_upb>cfg$tol) office_upb/total_upb else 0
  underlying_ltv <- (s$upb+s$sold_participation)/s$value
  # Sold participations contribute only to the property-value allocation, never cash flows.
  allocated_value <- ifelse(s$upb+s$sold_participation>cfg$tol,
                            s$value*s$upb/(s$upb+s$sold_participation),s$value)
  loan_ltv <- ifelse(allocated_value>cfg$tol, debt/allocated_value, 0)
  weighted_underlying_ltv <- if(total_repo>cfg$tol) sum(underlying_ltv*debt)/total_repo else 0
  blended <- if(total_upb>cfg$tol) total_repo/total_upb else 0
  ltltv <- weighted_underlying_ltv*blended
  effective <- debt/s$financed_upb
  above <- alive & s$specified & effective > s$target+cfg$rate_tol
  reduction <- cfg$initial_repo_balance-total_repo
  required <- reduction_requirement(day)
  trig <- c(ltltv=ltltv>ltv_limit(day)+cfg$rate_tol,
            office=office>office_limit(day)+cfg$rate_tol,
            reduction=reduction+cfg$tol<required,
            specified=any(above))
  list(date=day,repo=total_repo,upb=total_upb,office=office,office_limit=office_limit(day),
       ltltv=ltltv,ltltv_limit=ltv_limit(day),blended=blended,
       reduction=reduction,required=required,trigger=trig,sequential=any(trig),
       pro_rata=ltltv<=.40+cfg$rate_tol,specified_count=sum(above),
       loan_ltv=loan_ltv,underlying_ltv=underlying_ltv,effective=effective)
}

# Wide month-end outstanding repo by loan, preserving input workbook order.
# Each column represents a true calendar month-end (including the final month).
# Aggregate projected loan-level repo balances into month-end reporting data.
monthly_loan_repo <- function(model) {
  x <- model$inputs
  opening_day <- as.Date(model$config$start)
  final_day <- max(model$daily$date)
  month_start <- as.Date(format(opening_day, '%Y-%m-01'))
  final_month_start <- as.Date(format(final_day, '%Y-%m-01'))
  months <- seq(month_start, final_month_start, by='month')
  month_ends <- as.Date(vapply(seq_along(months), function(i) {
    d <- months[i] # Date indexing preserves the Date class.
    as.character(seq(d, by='month', length.out=2L)[2L] - 1L)
  }, character(1)))
  opening_repo <- as.numeric(x[['Current Advance']])
  states <- model$states
  result <- data.frame(Loan=x[['Loan Name']], check.names=FALSE, stringsAsFactors=FALSE)
  for(i in seq_along(month_ends)) {
    day <- month_ends[i] # A for(day in dates) loop strips the Date class in R.
    eligible <- which(states$date <= day)
    if(length(eligible)) {
      # Each event stores a complete portfolio snapshot in input order.
      last_date <- max(states$date[eligible])
      same_day <- eligible[states$date[eligible]==last_date]
      n <- nrow(x)
      if(length(same_day) < n) stop('Incomplete loan state at month-end')
      last_snapshot <- tail(same_day,n)
      balances <- states$repo[last_snapshot]
      names(balances) <- states$loan[last_snapshot]
      balances <- as.numeric(balances[match(x[['Loan Name']],names(balances))])
      if(anyNA(balances)) stop('Loan state mismatch in month-end export')
    } else {
      balances <- opening_repo
    }
    result[[format(day,'%Y-%m-%d')]] <- balances
  }
  totals <- data.frame(Loan='Total Repo',check.names=FALSE,stringsAsFactors=FALSE)
  for(nm in names(result)[-1L]) totals[[nm]] <- sum(result[[nm]])
  rbind(result,totals)
}

# Provide a typed empty table for scenarios without partial principal events.
empty_principal_events <- function() data.frame(loan=character(), date=as.Date(character()), amount=numeric(), stringsAsFactors=FALSE)
# Validate partial payments against the loan tape and permissible event dates.
validate_principal_events <- function(events, inputs, start) {
  if(is.null(events) || !nrow(events)) return(empty_principal_events())
  stopifnot(all(c('loan','date','amount') %in% names(events)))
  e <- events[,c('loan','date','amount'),drop=FALSE]
  e$loan <- as.character(e$loan); e$date <- as.Date(e$date); e$amount <- as.numeric(e$amount)
  if(anyNA(e$loan) || anyNA(e$date) || anyNA(e$amount) || any(!is.finite(e$amount)) || any(e$amount<=0)) stop('Partial principal events require a valid loan, date, and positive amount')
  if(any(!e$loan %in% inputs[['Loan Name']])) stop('Partial event references an unknown loan')
  idx <- match(e$loan,inputs[['Loan Name']])
  if(any(e$date < start | e$date >= as.Date(inputs[['Est Payoff Date']][idx]))) stop('Partial events must occur on/after facility start and before the loan final payoff')
  e[order(e$date,idx,seq_len(nrow(e))),,drop=FALSE]
}
# Shared slider floor, rounded upward to the slider's 0.1 percentage-point precision.
cure_floor_pct <- function(inputs) {
  ceiling(min(inputs[['Target Advance Rate']]) * 1000 - 1e-9) / 10
}
# Run the event-driven simulation: process paydowns and payoffs, evaluate triggers, allocate proceeds, and store daily results.
make_model <- function(inputs, cfg=list(), principal_events=NULL) {
  defaults <- list(start=as.Date('2027-01-01'),
                   mixed_use_office=FALSE, sweep=.80, tol=.01, rate_tol=1e-7,
                   initial_repo_balance=372550000,
                   # Legal trigger uses contractual rates; effective-rate proxy is an explicit scenario option.
                   trigger_mode='effective', release_unallocated=TRUE, spreadsheet_tiebreak=FALSE,
                   specified_milestone='split', specified_cure_split=.80, office_zero_repo='retain', excluded_payoffs=character())
  cfg <- modifyList(defaults,cfg)
  if(length(cfg$specified_cure_split)!=1L || !is.numeric(cfg$specified_cure_split) || !is.finite(cfg$specified_cure_split) || cfg$specified_cure_split<0 || cfg$specified_cure_split>1) stop('Specified cure lender share must be between 0 and 1')
  if(!cfg$specified_milestone %in% c('continue','split','cash')) stop('Invalid specified milestone option')
  if(!cfg$office_zero_repo %in% c('retain','remove')) stop('Invalid office collateral option')
  cfg$start <- as.Date(cfg$start)
  if(length(cfg$initial_repo_balance)!=1 || !is.finite(cfg$initial_repo_balance) || cfg$initial_repo_balance<0) stop('Initial facility repo balance must be a nonnegative number')
  x <- validate_inputs(inputs,cfg$start)
  if(cfg$specified_milestone %in% c('split','cash') && cfg$specified_cure_split + 1e-9 < cure_floor_pct(x)/100) stop('Specified cure lender share cannot be below the lowest target advance rate')
  excluded <- unique(as.character(cfg$excluded_payoffs))
  if(any(!excluded %in% x[['Loan Name']])) stop('Excluded payoff references an unknown loan')
  principal_events <- validate_principal_events(principal_events,x,cfg$start)
  s <- data.frame(loan=x[['Loan Name']],property=x[['Property Type']],
                  upb=x[['UPB']],financed_upb=x[['Financed UPB']],repo=x[['Current Advance']],
                  contract_rate=x[['Current Advance Rate']],target=x[['Target Advance Rate']],
                  value=x[['Property Value']],payoff_date=as.Date(x[['Est Payoff Date']]),
                  proceeds=ifelse(is.na(x[['Est Payoff Amount (override)']]),x[['UPB']],x[['Est Payoff Amount (override)']]),
                  source_row=seq_len(nrow(x)),stringsAsFactors=FALSE)
  s$opening_repo <- s$repo
  s$active <- TRUE
  s$collateral <- TRUE
  s$sold_participation <- x[['Participations Sold UPB']]
  s$is_office <- s$property=='Office' | (s$property=='Mixed-Use' & cfg$mixed_use_office)
  s$specified <- s$loan %in% schedule_ii
  
  # Input current advance rate is used as the contractual rate scenario.
  # Recompute covenant and sweep metrics from the current simulated loan state.
  metrics <- function(day) {
    m <- facility_metrics(s,day,cfg)
    if(cfg$trigger_mode=='contractual') {
      active_spec <- s$active & s$collateral & s$specified & s$contract_rate>s$target+cfg$rate_tol
      m$trigger['specified'] <- any(active_spec)
      m$specified_count <- sum(active_spec)
      m$sequential <- any(m$trigger)
    }
    m
  }
  events <- list(); allocations <- list(); snapshots <- list(); states <- list(); flags <- list(); paydown_logic <- list(); collateral_removals <- list()
  # Record an individual principal allocation for the audit trail.
  add_alloc <- function(day,origin,to,kind,amount) {
    if(amount>cfg$tol) allocations[[length(allocations)+1L]] <<- data.frame(date=day,origin=origin,destination=to,kind=kind,amount=amount)
  }
  # Record a facility or loan-level event annotation.
  add_flag <- function(day,loan,level,description) {
    flags[[length(flags)+1L]] <<- data.frame(date=day,loan=loan,level=level,description=description)
  }
  # A fully paid-down office loan remains active but may be released as collateral.
  # Apply the scenario assumption for releasing fully de-levered office collateral.
  remove_zero_repo_office <- function(day, origin) {
    if(cfg$office_zero_repo != 'remove') return(invisible(NULL))
    ids <- which(s$active & s$collateral & s$is_office & s$repo <= cfg$tol)
    for(j in ids) {
      s$repo[j] <<- 0
      s$collateral[j] <<- FALSE
      collateral_removals[[length(collateral_removals)+1L]] <<- data.frame(
        date=day, origin=origin, loan=s$loan[j], upb_excluded=s$upb[j],
        reason='Active office loan removed from facility after repo reaches zero',
        stringsAsFactors=FALSE)
      add_flag(day,origin,'Assumption',paste('Office collateral released:',s$loan[j]))
    }
    invisible(NULL)
  }
  # Capture the current loan and facility state for reporting and historical comparisons.
  snap <- function(day,kind='daily',payoff='') {
    m <- metrics(day)
    data.frame(date=day,kind=kind,payoff_loan=payoff,repo=m$repo,upb=m$upb,
               ltltv=m$ltltv,ltltv_limit=m$ltltv_limit,office=m$office,office_limit=m$office_limit,
               blended_advance=m$blended,repo_reduction=m$reduction,required_reduction=m$required,
               trigger_ltltv=unname(m$trigger['ltltv']),trigger_office=unname(m$trigger['office']),
               trigger_reduction=unname(m$trigger['reduction']),trigger_specified=unname(m$trigger['specified']),
               sequential=m$sequential,pro_rata=m$pro_rata,specified_above=m$specified_count)
  }
  # Apply the same assumption to office loans that open with no repo borrowing.
  remove_zero_repo_office(cfg$start, 'Opening balance')
  opening <- snap(cfg$start,'opening')
  dates <- seq(cfg$start,max(s$payoff_date),by='day')
  payoff_order <- order(s$payoff_date,s$source_row)
  for(di in seq_along(dates)) {
    day <- dates[di]
    ids <- payoff_order[s$payoff_date[payoff_order]==day & !(s$loan[payoff_order] %in% excluded)]
    todays <- character()
    partial_today <- which(principal_events$date == day)
    operations <- c(if(length(partial_today)) paste0('P', partial_today) else character(0),
                    if(length(ids)) paste0('F', ids) else character(0))
    for(op in operations) {
      partial <- substr(op,1,1)=='P'
      if(partial) {
        event_index <- as.integer(substring(op,2))
        k <- match(principal_events$loan[event_index],s$loan)
      } else k <- as.integer(substring(op,2))
      if(!s$active[k]) next
      origin <- s$loan[k]; todays <- c(todays,if(partial) paste0(origin," (partial)") else origin)
      event_start <- s
      audit_start <- list(allocations=allocations, flags=flags, paydown_logic=paydown_logic,
                          collateral_removals=collateral_removals)
      try_cash <- cfg$specified_milestone == 'cash' && isTRUE(metrics(day)$trigger['specified']) && s$collateral[k]
      baseline_net <- NA_real_
      trial <- 'baseline'
      repeat {
      before <- metrics(day)
      above_target_before <- sum(s$active & s$collateral &
                                   s$repo / s$financed_upb > s$target + cfg$rate_tol)
      above_target_dollars_before <- sum(pmax(0, s$repo - s$target * s$financed_upb)[s$active & s$collateral])
      # A loan previously released as collateral is no longer a Purchased Asset.
      # Its subsequent payoff is outside the facility principal waterfall.
      previously_unpledged <- !s$collateral[k]
      if(previously_unpledged && s$repo[k] > cfg$tol)
        stop('Unpledged loan unexpectedly has outstanding repo: ', s$loan[k])
      mode <- if(previously_unpledged) 'Unpledged collateral / Seller payoff' else
        if(before$sequential) '100% sequential' else if(!before$pro_rata) '80% sweep' else 'Pro rata / full payoff'
      beginning <- s$repo[k]
      opening_upb <- s$upb[k]
      opening_financed_upb <- s$financed_upb[k]
      if(partial) {
        principal <- principal_events$amount[event_index]
        if(principal > opening_upb + cfg$tol) stop('Partial principal exceeds remaining UPB for ',origin,' on ',day)
        # An active loan must retain a positive financed-UPB denominator.
        if(principal >= opening_financed_upb - cfg$tol)
          stop('Partial principal must be less than remaining Financed UPB for ',origin,' on ',day,
               '; review the financed-UPB assumption or event amount')
        proceeds <- principal
        own <- if(previously_unpledged) 0 else min(beginning,principal*beginning/opening_upb)
      } else {
        # Final payoff at par uses the remaining UPB after partial principal events.
        # An explicit payoff override remains an absolute proceeds assumption.
        override <- x[['Est Payoff Amount (override)']][k]
        proceeds <- if(is.na(override)) s$upb[k] else override
        own <- if(previously_unpledged) 0 else min(beginning,proceeds)
      }
      seller_contribution <- 0
      cash_reason <- ''
      if(trial == 'cash') {
        cure <- which(s$active & s$collateral & s$specified &
                        s$repo-s$target*s$financed_upb > cfg$tol)
        for(j in cure) {
          pay <- max(0,s$repo[j]-s$target[j]*s$financed_upb[j])
          s$repo[j] <- s$repo[j]-pay
          seller_contribution <- seller_contribution+pay
          add_alloc(day,origin,s$loan[j],'Seller cash contribution before payoff',pay)
        }
        remove_zero_repo_office(day,origin)
        cured <- metrics(day)
        if(!cured$sequential && seller_contribution > cfg$tol) {
          mode <- if(cured$pro_rata) 'Pro rata / full payoff' else '80% sweep'
          beginning <- s$repo[k]
          own <- if(partial) min(beginning,proceeds*beginning/opening_upb) else min(beginning,proceeds)
          cash_reason <- sprintf('Specified trigger cured before payoff using Seller cash: $%.2f',seller_contribution)
        }
      }
      requested <- if(previously_unpledged) 0 else if(mode=='80% sweep') cfg$sweep*proceeds else proceeds
      if(previously_unpledged)
        add_flag(day,origin,'Assumption','Previously unpledged office loan: payoff proceeds entirely to Seller; no repo sweep')
      s$repo[k] <- max(0,s$repo[k]-own)
      add_alloc(day,origin,origin,'Originating repo',own)
      if(own > cfg$tol) {
        paydown_logic[[length(paydown_logic)+1L]] <- data.frame(
          date=day,origin=origin,step=0L,stage='Originating loan',
          destination=origin,selected=TRUE,rank=1L,
          repo_before=beginning,advance_rate=beginning/s$financed_upb[k],
          target_rate=s$target[k],excess_pp=100*(beginning/s$financed_upb[k]-s$target[k]),
          lookthrough_ltv=before$loan_ltv[k],source_row=s$source_row[k],
          available_budget=proceeds,capacity=beginning,amount=own,
          reason='Originating repo is repaid first from its own payoff proceeds',
          stringsAsFactors=FALSE)
      }
      if(own>requested+cfg$tol) add_flag(day,origin,'Review','Originating repo exceeds 80% sweep; full payoff prioritizes its repayment')
      cross_budget <- if(previously_unpledged || grepl('^Pro rata',mode)) 0 else max(0,requested-own)
      # Cross-asset allocations follow a two-stage waterfall:
      # (1) specified assets above target, ranked by largest percentage-point
      #     effective advance-rate excess, then CURRENT repo/property value;
      #     each is capped at its target;
      # (2) remaining outstanding assets, ranked by CURRENT repo/property value.
      # Re-rank after EACH allocation. A contractual specified-asset trigger
      # does not cure merely because the economic ratio reaches its target.
      cross_paid <- 0
      allocation_step <- 0L
      # Remove originating collateral from the facility at the actual payoff.
      # Any remaining repo liability is retained and flagged below.
      if(partial) {
        # Financed UPB is a remaining funded-principal basis, not a fixed opening amount.
        # Reduce it dollar-for-dollar with principal so post-event advance rates,
        # specified-asset tests, and waterfall target capacities use the current basis.
        s$upb[k] <- max(0,opening_upb-proceeds)
        s$financed_upb[k] <- opening_financed_upb-proceeds
      } else {
        s$active[k] <- FALSE
        s$collateral[k] <- FALSE
        s$upb[k] <- 0
        s$sold_participation[k] <- 0
      }
      discretionary_release <- 0
      milestone_reason <- cash_reason
      step_down_applied <- FALSE
      # Apply once per event, including a cure caused by the originating payoff.
      step_down <- function() {
        if(step_down_applied || mode != '100% sequential' ||
           !isTRUE(before$trigger['specified']) || cross_budget <= cfg$tol) return(invisible(NULL))
        now <- metrics(day)
        if(now$sequential) return(invisible(NULL))
        fraction <- switch(cfg$specified_milestone, continue=1, split=cfg$specified_cure_split, cash=cfg$specified_cure_split)
        discretionary_release <<- cross_budget*(1-fraction)
        cross_budget <<- cross_budget*fraction
        step_down_applied <<- TRUE
        milestone_reason <<- sprintf('Specified trigger cured: %.0f%% Lender / %.0f%% Borrower',100*fraction,100*(1-fraction))
        add_flag(day,origin,'Assumption',milestone_reason)
        invisible(NULL)
      }
      step_down()
      allocation_step <- 0L
      while(cross_budget > cfg$tol) {
        # A partial principal event leaves the originating loan outstanding.
        # It must remain eligible for additional target-driven allocations.
        # Only exclude the origin on a final payoff, when it has exited collateral.
        remaining <- which(s$active & s$collateral & s$repo>cfg$tol &
                             (partial | seq_len(nrow(s))!=k))
        if(!length(remaining)) break
        excess_to_target <- pmax(0,s$repo-s$target*s$financed_upb)
        spec <- remaining[s$specified[remaining] & excess_to_target[remaining]>cfg$tol]
        if(length(spec)) {
          pool <- spec
          target_stage <- TRUE
        } else {
          # Legal/contractual restriction: if the specified-asset trigger
          # persists, the model cannot sweep into unrelated assets.
          specified_still_triggered <- if(cfg$trigger_mode=='contractual') {
            any(s$active & s$collateral & s$specified & s$contract_rate>s$target+cfg$rate_tol)
          } else FALSE
          if(specified_still_triggered) break
          pool <- remaining
          target_stage <- FALSE
        }
        participation_share <- ifelse(s$upb+s$sold_participation>cfg$tol,
                                      s$upb/(s$upb+s$sold_participation),1)
        allocated_property_value <- s$value*participation_share
        loan_ltltv_now <- ifelse(allocated_property_value>cfg$tol,
                                s$repo/allocated_property_value,0)
        if(target_stage) {
          distance_to_target <- s$repo/s$financed_upb - s$target
          # Rank by percentage-point distance above target. Only when the
          # distance ranking keys match, use the selected tie-break method.
          # source_row is the original input workbook row order and is never
          # re-sorted when loans are edited or payoff dates change.
          distance_rank <- round(distance_to_target[pool]/cfg$rate_tol)*cfg$rate_tol
          if(isTRUE(cfg$spreadsheet_tiebreak)) {
            j <- pool[order(-distance_rank,s$source_row[pool])][1]
          } else {
            j <- pool[order(-distance_rank,-loan_ltltv_now[pool],s$source_row[pool])][1]
          }
        } else {
          j <- pool[order(-loan_ltltv_now[pool],s$source_row[pool])][1]
        }
        # Capture the complete eligible candidate ranking BEFORE any repo is reduced.
        # Each step records why the winner outranked the alternatives.
        allocation_step <- allocation_step + 1L
        if(target_stage) {
          if(isTRUE(cfg$spreadsheet_tiebreak)) {
            ranked <- pool[order(-distance_rank,s$source_row[pool])]
            tie_method <- 'original spreadsheet row order'
          } else {
            ranked <- pool[order(-distance_rank,-loan_ltltv_now[pool],s$source_row[pool])]
            tie_method <- 'higher repo/property value, then spreadsheet row'
          }
          stage_name <- 'Specified assets above target'
          rationale <- paste0('Highest percentage-point advance-rate excess above target; ties: ',tie_method)
        } else {
          ranked <- pool[order(-loan_ltltv_now[pool],s$source_row[pool])]
          stage_name <- 'Other funded loans'
          rationale <- 'Highest current repo/property value; ties: original spreadsheet row'
        }
        cap <- if(target_stage) excess_to_target[j] else s$repo[j]
        pay <- min(cap,cross_budget)
        if(pay > cfg$tol) {
          for(rank_index in seq_along(ranked)) {
            candidate <- ranked[rank_index]
            candidate_cap <- if(target_stage) excess_to_target[candidate] else s$repo[candidate]
            paydown_logic[[length(paydown_logic)+1L]] <- data.frame(
              date=day,origin=origin,step=allocation_step,stage=stage_name,
              destination=s$loan[candidate],selected=(candidate==j),rank=rank_index,
              repo_before=s$repo[candidate],
              advance_rate=s$repo[candidate]/s$financed_upb[candidate],
              target_rate=s$target[candidate],
              excess_pp=100*(s$repo[candidate]/s$financed_upb[candidate]-s$target[candidate]),
              lookthrough_ltv=loan_ltltv_now[candidate],source_row=s$source_row[candidate],
              available_budget=cross_budget,capacity=candidate_cap,
              amount=if(candidate==j) pay else 0,
              reason=if(candidate==j) paste('Selected:',rationale) else paste('Not selected at this step:',rationale),
              stringsAsFactors=FALSE)
          }
        }
        if(pay<=cfg$tol) break
        s$repo[j] <- max(0,s$repo[j]-pay)
        cross_paid <- cross_paid+pay
        cross_budget <- cross_budget-pay
        add_alloc(day,origin,s$loan[j],if(target_stage) 'Specified target paydown' else 'Highest LTLTV paydown',pay)
        remove_zero_repo_office(day, origin)
        step_down()
      }
      orphan <- if(partial) 0 else s$repo[k]
      if(orphan>cfg$tol) add_flag(day,origin,'Critical',sprintf('Payoff proceeds below outstanding originating repo by $%.2f; liability remains',orphan))
      # The sweep instruction is capped by available repo debt. Residual cash is
      # treated as seller release only under a no-other-obligations scenario.
      unallocated <- max(0,cross_budget)
      normal_release <- max(0,proceeds-own-cross_paid-unallocated-discretionary_release)
      conditional_release <- if(cfg$release_unallocated) unallocated else 0
      restricted <- if(cfg$release_unallocated) 0 else unallocated
      cash_released <- normal_release+conditional_release+discretionary_release
      if(unallocated>cfg$tol) add_flag(day,origin,'Review',sprintf('Sweep cannot be allocated: $%.2f; release assumes no other amounts due / restrictions',unallocated))
      if(cash_released>cfg$tol) add_alloc(day,origin,'Seller','Seller cash (conditional if applicable)',cash_released)
      if(restricted>cfg$tol) add_alloc(day,origin,'Restricted / unresolved','Unallocated sweep',restricted)
      net_seller <- cash_released-seller_contribution
      if(try_cash && trial == 'baseline') {
        baseline_net <- net_seller
        trial <- 'cash'
        s <- event_start
        allocations <- audit_start$allocations; flags <- audit_start$flags
        paydown_logic <- audit_start$paydown_logic; collateral_removals <- audit_start$collateral_removals
        next
      }
      if(trial == 'cash' && (!nzchar(cash_reason) || net_seller <= baseline_net+cfg$tol)) {
        # Replay the configured step-down from the original state.
        trial <- 'fallback'
        s <- event_start
        allocations <- audit_start$allocations; flags <- audit_start$flags
        paydown_logic <- audit_start$paydown_logic; collateral_removals <- audit_start$collateral_removals
        next
      }
      break
      }
      if(seller_contribution > cfg$tol) add_flag(day,origin,'Assumption',cash_reason)
      after <- metrics(day)
      above_target_after <- sum(s$active & s$collateral &
                                  s$repo / s$financed_upb > s$target + cfg$rate_tol)
      above_target_dollars_after <- sum(pmax(0, s$repo - s$target * s$financed_upb)[s$active & s$collateral])
      events[[length(events)+1L]] <- data.frame(date=day,loan=origin,is_partial=partial,waterfall=mode,
                                                proceeds=proceeds,origin_repo_open=beginning,origin_repo_paid=own,
                                                cross_repo_paid=cross_paid+seller_contribution,cash_released=net_seller,
                                                seller_contribution=seller_contribution,gross_seller_release=cash_released,baseline_net_seller=baseline_net,net_buyer=own+cross_paid+seller_contribution,normal_release=normal_release,discretionary_release=discretionary_release,
                                                milestone_reason=milestone_reason,conditional_release=conditional_release,unresolved_cash=restricted,
                                                unpaid_origin_repo=orphan,repo_before=before$repo,repo_after=after$repo,
                                                above_target_before=above_target_before,above_target_after=above_target_after,
                                                above_target_dollars_before=above_target_dollars_before,above_target_dollars_after=above_target_dollars_after,
                                                ltltv_before=before$ltltv,ltltv_after=after$ltltv,
                                                office_before=before$office,office_after=after$office,
                                                repo_reduction_before=before$reduction,repo_reduction_after=after$reduction,
                                                reduction_required=before$required,
                                                reduction_trigger_before=unname(before$trigger['reduction']),
                                                reduction_trigger_after=unname(after$trigger['reduction']),
                                                sequential_before=before$sequential,sequential_after=after$sequential)
      states[[length(states)+1L]] <- data.frame(date=day,origin=origin,loan=s$loan,
                                                active=s$active,collateral=s$collateral,repo=s$repo,upb=s$upb,financed_upb=s$financed_upb,effective_advance=s$repo/s$financed_upb,
                                                loan_ltv=metrics(day)$loan_ltv,
                                                target=s$target,stringsAsFactors=FALSE)
    }
    snapshots[[length(snapshots)+1L]] <- snap(day,'daily',paste(todays,collapse='; '))
  }
  # Combine accumulated event records into a consistently structured data frame.
  bind <- function(z,template) if(length(z)) do.call(rbind,z) else template[FALSE,,drop=FALSE]
  daily <- bind(snapshots,opening)
  event_template <- data.frame(date=as.Date(character()),loan=character(),is_partial=logical(),waterfall=character(),
                               proceeds=numeric(),origin_repo_open=numeric(),origin_repo_paid=numeric(),cross_repo_paid=numeric(),
                               cash_released=numeric(),seller_contribution=numeric(),gross_seller_release=numeric(),baseline_net_seller=numeric(),net_buyer=numeric(),normal_release=numeric(),discretionary_release=numeric(),milestone_reason=character(),
                               conditional_release=numeric(),unresolved_cash=numeric(),unpaid_origin_repo=numeric(),
                               repo_before=numeric(),repo_after=numeric(),above_target_before=integer(),above_target_after=integer(),
                               above_target_dollars_before=numeric(),above_target_dollars_after=numeric(),
                               ltltv_before=numeric(),ltltv_after=numeric(),
                               office_before=numeric(),office_after=numeric(),
                               repo_reduction_before=numeric(),repo_reduction_after=numeric(),reduction_required=numeric(),
                               reduction_trigger_before=logical(),reduction_trigger_after=logical(),
                               sequential_before=logical(),sequential_after=logical())
  alloc_template <- data.frame(date=as.Date(character()),origin=character(),destination=character(),kind=character(),amount=numeric())
  logic_template <- data.frame(date=as.Date(character()),origin=character(),step=integer(),
                               stage=character(),destination=character(),selected=logical(),rank=integer(),
                               repo_before=numeric(),advance_rate=numeric(),target_rate=numeric(),excess_pp=numeric(),
                               lookthrough_ltv=numeric(),source_row=integer(),available_budget=numeric(),
                               capacity=numeric(),amount=numeric(),reason=character(),stringsAsFactors=FALSE)
  flag_template <- data.frame(date=as.Date(character()),loan=character(),level=character(),description=character())
  state_template <- data.frame(date=as.Date(character()),origin=character(),loan=character(),active=logical(),collateral=logical(),repo=numeric(),upb=numeric(),financed_upb=numeric(),effective_advance=numeric(),loan_ltv=numeric(),target=numeric())
  events_df <- bind(events,event_template); alloc_df <- bind(allocations,alloc_template)
  flags_df <- bind(flags,flag_template); states_df <- bind(states,state_template)
  logic_df <- bind(paydown_logic,logic_template)
  removal_template <- data.frame(date=as.Date(character()),origin=character(),loan=character(),upb_excluded=numeric(),reason=character())
  removals_df <- bind(collateral_removals,removal_template)
  daily$month <- format(daily$date,'%Y-%m')
  daily$payoff_proceeds <- vapply(daily$date,function(day) sum(events_df$proceeds[events_df$date==day]),numeric(1))
  daily$repo_paydowns <- vapply(daily$date,function(day) sum(events_df$origin_repo_paid[events_df$date==day]+events_df$cross_repo_paid[events_df$date==day]),numeric(1))
  daily$cash_released <- vapply(daily$date,function(day) sum(events_df$cash_released[events_df$date==day]),numeric(1))
  monthly <- do.call(rbind,lapply(split(daily,daily$month),function(z) {
    end <- z[nrow(z),,drop=FALSE]
    end$payoff_proceeds <- sum(z$payoff_proceeds)
    end$repo_paydowns <- sum(z$repo_paydowns)
    end$cash_released <- sum(z$cash_released)
    end$payoff_loan <- paste(z$payoff_loan[nzchar(z$payoff_loan)],collapse='; ')
    end$kind <- 'month end'
    end
  }))
  rownames(monthly) <- NULL
  # Validate cash conservation for every payoff; unallocated amounts are not silently lost.
  if(nrow(events_df)) {
    delta <- events_df$proceeds-events_df$origin_repo_paid-events_df$cross_repo_paid-events_df$cash_released-events_df$unresolved_cash
    if(any(abs(delta)>max(cfg$tol,.05))) stop('Cash conservation failed: ',paste(which(abs(delta)>.05),collapse=', '))
  }
  list(opening=opening,inputs=x,principal_events=principal_events,daily=daily,monthly=monthly,events=events_df,
       allocations=alloc_df,paydown_logic=logic_df,flags=flags_df,states=states_df,collateral_removals=removals_df,config=cfg)
}