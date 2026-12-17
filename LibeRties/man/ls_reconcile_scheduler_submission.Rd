\name{ls_reconcile_scheduler_submission}
\alias{ls_reconcile_scheduler_submission}
\title{Reconcile an unconfirmed Slurm or Grid Engine submission}
\usage{
ls_reconcile_scheduler_submission(
  queue,
  id,
  scheduler_job_id = NULL,
  confirmed_absent = FALSE,
  user = queue$user
)
}
\arguments{
\item{queue}{A local \code{\link{LibeRQueue}} reopened with its original scheduler executor.}
\item{id}{Durable LibeRties job identifier.}
\item{scheduler_job_id}{Verified positive decimal scheduler ID as a string.}
\item{confirmed_absent}{Set to \code{TRUE} only after confirming non-acceptance.}
\item{user}{Tenant owning this job.}
}
\value{
Updated job metadata, invisibly. No scheduler command is issued.
}
\description{
Resolve a job with \code{scheduler_state} equal to \code{SUBMISSION_UNCONFIRMED}
after a missing acknowledgement. This is a local operator action. The function
does not authenticate against a scheduler or verify external history.
}
\details{
Stop all submitting supervisors and wait for any submission command to finish.
Call \code{queue$poll(start = FALSE)} to recover saved receipts first.
Independently verify the allocation's owner, name, script, submission time
and working directory in scheduler records. Supply the verified scheduler ID
to restore tracking. If non-acceptance is certain, supply
\code{confirmed_absent = TRUE} to mark the attempt failed. A missing entry
in the live queue alone is insufficient evidence.

If the evidence remains ambiguous, leave the job on hold. Neither outcome
starts new work. Poll the original queue again before restarting supervisors.
}
