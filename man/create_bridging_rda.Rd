\name{create_bridging_rda}
\alias{create_bridging_rda}
\title{Create Standardized Bridging Analysis Table and Figure \code{.rda} Files}
\usage{
create_bridging_rda(
  bridge_models,
  step_descriptions = NULL,
  out_dir = getwd(),
  table_caption = "Sequential bridging steps from the previous assessment model to the current base model, with terminal-year spawning biomass and fishing mortality estimates.",
  figure_caption = "Comparison of spawning biomass (top) and fishing mortality (bottom) time series across sequential bridging steps.",
  figure_alt_text = "Two-panel line plot comparing spawning biomass and fishing mortality trajectories across sequential model bridging runs."
)
}
\arguments{
\item{bridge_models}{Named list of standardized model output \code{data.frame}s matching the \code{stockplotr::convert_output()} schema.}
\item{step_descriptions}{Optional character vector describing each sequential bridge step.}
\item{out_dir}{Parent directory where \code{tables/} and \code{figures/} subdirectories will be written.}
\item{table_caption}{Caption for the bridging summary table.}
\item{figure_caption}{Caption for the bridging comparison figure.}
\item{figure_alt_text}{Alternative text for Section 508 accessibility.}
}
\value{
Invisibly returns a list containing \code{table_rda} and \code{figure_rda}.
}
\description{
Compiles sequential bridging model outputs into \code{asar}-compatible \code{.rda} table and figure files.
}
