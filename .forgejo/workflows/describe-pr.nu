#!/usr/bin/env nix-shell
#!nix-shell -i nu -p nushell nix-eval-jobs dix
# Describe the "update flake inputs" pull request: which inputs moved (with the upstream
# commits), and, once nixbot has built the branch, which packages changed in every
# nixos-*/home-manager-* job.
#
# Runs after create-pr.sh (run it directly: the shebang gets its tools from <nixpkgs>, which the
# runner pins to this flake's nixpkgs), in the checkout where `nix flake update --commit-lock-file`
# just made the HEAD commit.
#
# It runs on the machine that also hosts forgejo, nixbot and the binary cache, which has four
# slow cores: CPU is the scarce resource, so the work is kept small:
#   - the jobs are evaluated by one nix-eval-jobs worker (nixpkgs stays evaluated between jobs),
#   - the store paths of a revision are remembered, so last week's head is this week's base,
#   - packages are compared with dix on the local store (no network), and the closure of every
#     built job is saved as a dix snapshot, so the next run can diff against it even after the
#     garbage collector removed the paths.
#
# Settings are arguments (see --help); only the secrets come from the environment:
#   FORGEJO_TOKEN    updates the pull request (not needed with --dry-run)
#   GITHUB_TOKEN     optional, lifts the GitHub API and nix fetch rate limits

const branch = "update-flake-inputs"
# A short upstream range is worth listing; a huge one (nixpkgs) only gets the compare link.
const max_listed_commits = 40
const max_table_rows = 150
const max_description_chars = 60000
# Revisions whose store paths and snapshots are kept.
const keep_revisions = 6

def forgejo-headers []: nothing -> record {
  let token = ($env.FORGEJO_TOKEN? | default "")
  # Reading the public repository works without a token (dry runs).
  if $token == "" { {} } else { {Authorization: $"token ($token)"} }
}

def github-get [url: string]: nothing -> any {
  let token = ($env.GITHUB_TOKEN? | default "")
  let headers = if $token == "" { {} } else { {Authorization: $"Bearer ($token)"} }
  try { http get --headers $headers $url } catch { null }
}

# Commit titles come from upstream: point #N at the upstream repository (not at issue N
# here) and break @mentions so nobody on this Forgejo gets pinged.
def sanitize-title [title: string, repo: string]: nothing -> string {
  $title
  | str replace --all "@" "@\u{200b}"
  | str replace --all --regex '(^|[^\w/])#([0-9]+)' $"${1}[#${2}]\(https://github.com/($repo)/issues/${2}\)"
}

def lock-nodes [rev: string]: nothing -> record {
  ^git show $"($rev):flake.lock" | from json | get nodes
}

# Inputs whose locked revision (or hash, for tarballs) differs between the two commits.
def changed-inputs [base: string, head: string]: nothing -> table {
  let old_nodes = (lock-nodes $base)
  lock-nodes $head
  | transpose name node
  | where {|r| $r.name != "root" and ($r.node.locked? != null) }
  | each {|r|
      let new = $r.node.locked
      let old = ($old_nodes | get --optional $r.name | default {} | get --optional locked | default {})
      {
        name: $r.name
        type: ($new.type? | default "")
        owner: ($new.owner? | default "")
        repo: ($new.repo? | default "")
        old: ($old.rev? | default ($old.narHash? | default ""))
        new: ($new.rev? | default ($new.narHash? | default ""))
        old_date: ($old.lastModified? | default 0)
      }
    }
  | where {|c| $c.old != $c.new }
}

# One input: its row in the table and, for a short range, the upstream commit list.
def describe-input [input: record]: nothing -> record {
  mut link = "-"
  mut details = ""
  if $input.type == "github" and $input.old != "" {
    let repo = $"($input.owner)/($input.repo)"
    let compare = $"https://github.com/($repo)/compare/($input.old)...($input.new)"
    let since = ($input.old_date | into string | into datetime --format "%s" | format date "%F")
    let issues = $"https://github.com/($repo)/issues?q=is%3Aissue+created%3A%3E%3D($since)"
    let cmp = (github-get $"https://api.github.com/repos/($repo)/compare/($input.old)...($input.new)")
    if $cmp != null and ($cmp.total_commits? != null) {
      let count = $cmp.total_commits
      $link = $"[($count) commits]\(($compare)\), [issues since ($since)]\(($issues)\)"
      if $count <= $max_listed_commits {
        let list = (
          $cmp.commits
          | each {|c|
              let title = (sanitize-title ($c.commit.message | lines | first) $repo)
              $"- [`($c.sha | str substring 0..<7)`]\(($c.html_url)\) ($title)"
            }
          | str join "\n"
        )
        $details = $"<details><summary><b>($input.name)</b>: ($count) commits</summary>\n\n($list)\n\n</details>\n\n"
      }
    } else {
      $link = $"[compare]\(($compare)\), [issues since ($since)]\(($issues)\)"
    }
  }
  {
    row: $"| ($input.name) | `($input.old | str substring 0..<7)` | `($input.new | str substring 0..<7)` | ($link) |"
    details: $details
  }
}

# nixbot's verdict on a commit: "success" (eval and build passed), "failed" or "pending".
def nixbot-state [api: string, head: string]: nothing -> string {
  try {
    let statuses = (
      http get --headers (forgejo-headers) $"($api)/commits/($head)/status"
      | get statuses? | default []
      | where {|s| $s.context | str starts-with "nixbot/" }
    )
    let succeeded = (
      $statuses
      | where {|s| $s.context in ["nixbot/nix-eval" "nixbot/nix-build"] and $s.status == "success" }
      | length
    )
    if ($statuses | any {|s| $s.status in ["failure" "error"] }) {
      "failed"
    } else if $succeeded >= 2 {
      "success"
    } else {
      "pending"
    }
  } catch { "pending" }
}

# Waits for nixbot: "success", "failed", or "timeout" when it did not finish in time.
def wait-for-nixbot [api: string, head: string, timeout: duration]: nothing -> string {
  let deadline = ((date now) + $timeout)
  mut state = (nixbot-state $api $head)
  while $state == "pending" and (date now) < $deadline {
    sleep 30sec
    $state = (nixbot-state $api $head)
  }
  if $state == "pending" { "timeout" } else { $state }
}

# --- what is remembered between runs (best effort) -----------------------------------------

def cache-dir []: nothing -> path {
  ($env.XDG_CACHE_HOME? | default ($env.HOME? | default "/tmp" | path join ".cache")) | path join "describe-pr"
}

def paths-file [rev: string]: nothing -> path { cache-dir | path join "paths" $"($rev).json" }

def snapshot-file [rev: string, job: string]: nothing -> path {
  cache-dir | path join "snapshots" $rev $"($job).json"
}

# Keeps the newest entries of a directory.
def prune [dir: path, keep: int] {
  if ($dir | path exists) {
    ls $dir | sort-by modified --reverse | skip $keep | each {|e| rm --recursive --force $e.name } | ignore
  }
}

# --- evaluation ------------------------------------------------------------------------------

# Keep only the jobs that build a machine: nixos-* and home-manager-*.
const job_select = '
  j: builtins.listToAttrs (map (n: { name = n; value = j.${n}; })
       (builtins.filter (n: builtins.match "(nixos|home-manager)-.*" n != null) (builtins.attrNames j)))'

# The store paths nixbot built for a commit: {job: path}, or null when nixbot has no successful
# build of it. This is what was built, not a re-evaluation, and costs two HTTP requests.
def nixbot-paths [nixbot_url: string, repository: string, rev: string]: nothing -> any {
  try {
    let repo = (nixbot-repo-url $nixbot_url $repository)
    let builds = (
      http get $"($repo)/builds?commit=($rev)" | get items
      | where {|b| $b.commit_sha == $rev and $b.status == "succeeded" }
      | sort-by number
    )
    if ($builds | is-empty) { return null }
    let number = ($builds | last | get number)
    let prefix = "nixbotJobs.x86_64-linux."
    let paths = (
      http get $"($repo)/builds/($number)" | get attributes
      | where {|a| $a.attr =~ '^nixbotJobs\.x86_64-linux\.(nixos|home-manager)-' and ($a.outputs?.out? | default null) != null }
      | reduce --fold {} {|a, acc| $acc | insert ($a.attr | str replace $prefix "") $a.outputs.out }
    )
    if ($paths | is-empty) { return null }
    print --stderr $"store paths of ($rev | str substring 0..<8) taken from nixbot build #($number)"
    $paths
  } catch { null }
}

# Store paths of every nixos-*/home-manager-* job at a revision: remembered, else what nixbot
# built, else (an old or unbuilt commit) evaluated here.
# rev is what to evaluate; nixbot_rev is the commit nixbot knows with the same content (the
# pushed pull request head when rev is a re-run's unpushed commit), also the key of the memory.
def out-paths [rev: string, nixbot_rev: string, eval_memory: filesize, nixbot_url: string, repository: string]: nothing -> record {
  let cached = (paths-file $nixbot_rev)
  if ($cached | path exists) {
    try { return (open $cached) }
  }
  let built = (nixbot-paths $nixbot_url $repository $nixbot_rev)
  if $built != null {
    try {
      mkdir ($cached | path dirname)
      $built | save --force $cached
    }
    return $built
  }
  print --stderr $"nixbot has no successful build of ($rev | str substring 0..<8), evaluating"
  let token = ($env.GITHUB_TOKEN? | default "")
  let opts = if $token == "" { [] } else { ["--option" "access-tokens" $"github.com=($token)"] }
  let root = (^git rev-parse --show-toplevel | str trim)
  # shallow=1: the runner's checkout is a shallow clone, for which Nix cannot compute the
  # flake's revCount (nix-eval-jobs asks for it, plain nix eval does not).
  let flake = $"git+file://($root)?rev=($rev)&shallow=1#nixbotJobs.x86_64-linux"
  let budget = ($eval_memory / 1MiB | into int)
  let result = (
    ^nix-eval-jobs --flake $flake --select $job_select --no-instantiate --workers 1
      --max-memory-size $budget ...$opts
    | complete
  )
  if $result.exit_code != 0 {
    error make {msg: $"nix-eval-jobs failed: ($result.stderr | str trim)"}
  }
  # nix-eval-jobs reports a job it could not evaluate (for instance one above the memory
  # budget) as a line with an "error" and no outputs, and still exits 0: check every line.
  let evaluated = ($result.stdout | lines | where {|l| $l != "" } | each {|l| $l | from json })
  let paths = (
    $evaluated
    | reduce --fold {} {|job, acc|
        let out = ($job.outputs?.out? | default null)
        if $job.error? == null and $out != null {
          $acc | insert $job.attr $out
        } else {
          # Evaluate that one job on its own.
          print --stderr $"nix-eval-jobs could not evaluate ($job.attr): ($job.error? | default 'no output'); retrying alone"
          $acc | insert $job.attr (^nix eval --raw ...$opts $"($flake).($job.attr).outPath" | str trim)
        }
      }
  )
  try {
    mkdir ($cached | path dirname)
    $paths | save --force $cached
    prune ($cached | path dirname) ($keep_revisions * 2)
  }
  $paths
}

# --- package changes -----------------------------------------------------------------------

# Saves the closure of a built job as a dix snapshot (once), so a later run can diff against it
# even after the store paths are gone. null when the path is not in the local store.
def ensure-snapshot [rev: string, job: string, store_path: string]: nothing -> any {
  let file = (snapshot-file $rev $job)
  if ($file | path exists) { return $file }
  if (^nix path-info $store_path | complete).exit_code != 0 { return null }
  let snapshot = (^dix snapshot $store_path | complete)
  if $snapshot.exit_code != 0 { return null }
  mkdir ($file | path dirname)
  $snapshot.stdout | save --force $file
  prune (snapshot-file $rev $job | path dirname | path dirname) $keep_revisions
  $file
}

# What dix can read for one side: the snapshot, else the path itself when it is in the store.
def closure-ref [rev: string, job: string, store_path: string]: nothing -> any {
  let file = (snapshot-file $rev $job)
  if ($file | path exists) {
    $file
  } else if (^nix path-info $store_path | complete).exit_code == 0 {
    $store_path
  } else {
    null
  }
}

# A store path of a package has outputs (-bin, -dev, -man, ...); dix lists them as versions
# ("8.23.0-bin"). They are not versions, so they are stripped from the labels, and an entry
# that only gained or lost an output is not a package update.
const output_suffix = '-(bin|dev|doc|docs|man|lib|info|devdoc|debug|static|out|terminfo|libgcc|jar|data|fonts|jre|su)$'

def version-name [v: record]: nothing -> string { $v.name? | default "(no version)" }

def is-output [v: record]: nothing -> bool { (version-name $v) =~ $output_suffix }

def bare-version [v: record]: nothing -> string { version-name $v | str replace --regex $output_suffix "" }

# Versions of one dix entry on each side: {old: [...], new: [...]}, outputs stripped.
def entry-versions [entry: record]: nothing -> record {
  let old = ($entry.versions | each {|v|
    if $v.kind == "changed" { bare-version $v.old } else if $v.kind == "removed" { bare-version $v.version }
  } | compact | uniq)
  let new = ($entry.versions | each {|v|
    if $v.kind == "changed" { bare-version $v.new } else if $v.kind == "added" { bare-version $v.version }
  } | compact | uniq)
  {old: $old, new: $new}
}

# Is this entry a real version change (as opposed to an output appearing or disappearing)?
# A package whose name was added or removed as a whole (no versions left unchanged on either
# side) counts even when all it has is a lib output.
def is-version-change [entry: record]: nothing -> bool {
  if $entry.status in ["Added" "Removed"] and not ($entry.has_omitted_versions? | default false) {
    return true
  }
  $entry.versions | any {|v|
    match $v.kind {
      "changed" => { (bare-version $v.old) != (bare-version $v.new) }
      "added" | "removed" => { not (is-output $v.version) }
      _ => false
    }
  }
}

# Real version changes of a dix diff (size- and count-only changes are not package updates).
def bumps-of [diffs: list]: nothing -> list {
  $diffs
  # "Changed" is also a version change when its kind is "version" (a git revision cannot be
  # ordered as an upgrade or a downgrade); with kind amount or size it is not.
  | where {|d| $d.status in ["Added" "Removed" "Upgraded" "Downgraded"] or ($d.status == "Changed" and $d.kind == "version") }
  | where {|d| not ($d.name | str starts-with "nixos-system-") and $d.name not-in ["home-manager-generation" "home-manager-path"] }
  | where {|d| is-version-change $d }
  | each {|d|
      let v = (entry-versions $d)
      let side = {|l| if ($l | is-empty) { "∅" } else { $l | str join ", " } }
      {name: $d.name, old: $v.old, new: $v.new, change: $"(do $side $v.old) → (do $side $v.new)"}
    }
  | where {|b| ($b.old | sort) != ($b.new | sort) }
}

# The package changes of every job that has a different store path.
def closure-diffs [base: string, head: string, built: string, eval_memory: filesize, nixbot_url: string, repository: string]: nothing -> table {
  let old_paths = (out-paths $base $base $eval_memory $nixbot_url $repository)
  let new_paths = (out-paths $head $built $eval_memory $nixbot_url $repository)
  $new_paths
  | transpose job new
  | each {|r|
      let old = ($old_paths | get --optional $r.job)
      # Remember the head's closure for the next run, changed or not. Key it by
      # the pushed head: a re-run's local commit has a new id but the same content.
      ensure-snapshot $built $r.job $r.new | ignore
      if $old == null or $old == $r.new {
        null
      } else {
        let old_ref = (closure-ref $base $r.job $old)
        let new_ref = (closure-ref $built $r.job $r.new)
        if $old_ref == null or $new_ref == null {
          let which = if $old_ref == null { "base" } else { "head" }
          {job: $r.job, ok: false, bumps: [], text: $"the ($which) closure is not available: not in the local store and no snapshot"}
        } else {
          let json = (^dix diff --output json $old_ref $new_ref | complete)
          if $json.exit_code != 0 {
            {job: $r.job, ok: false, bumps: [], text: $"dix failed: ($json.stderr | str trim)"}
          } else {
            let bumps = (bumps-of ($json.stdout | from json | get diffs))
            # The human readable diff, only for jobs that have something to show.
            let text = if ($bumps | is-empty) { "" } else {
              # Without dix's two "<<< old" / ">>> new" header lines: they would show cache file
              # paths of this machine, and the job is already named by the collapsible.
              ^dix --color never diff $old_ref $new_ref | complete | get stdout | lines
              | where {|l| not ($l | str starts-with "<<<") and not ($l | str starts-with ">>>") }
              | str join "\n" | str trim
            }
            {job: $r.job, ok: true, bumps: $bumps, text: $text}
          }
        }
      }
    }
  | compact
}

def packages-section [diffs: table]: nothing -> string {
  let bumps = ($diffs | where ok | each {|r| $r.bumps | insert job $r.job } | flatten)
  let failed = ($diffs | where {|r| not $r.ok } | length)
  let note = if $failed > 0 { $"\n\n($failed) job\(s\) could not be compared, see below." } else { "" }
  if ($bumps | is-empty) {
    return $"No package versions changed in any nixos-*/home-manager-* job \(only generated configuration, e.g. the nix registry and home-manager's own files\).($note)"
  }
  let groups = ($bumps | group-by name change --to-table | sort-by name change)
  let total = ($groups | length)
  let rows = (
    $groups
    | first $max_table_rows
    | each {|g|
        let jobs = ($g.items | get job | uniq | sort)
        let where = if ($jobs | length) > 3 { $"($jobs | length) configurations" } else { $jobs | str join ", " }
        $"| ($g.name) | ($g.change) | ($where) |"
      }
    | str join "\n"
  )
  let jobs_changed = ($diffs | where {|r| $r.ok and not ($r.bumps | is-empty) } | length)
  mut section = $"**($total) package change\(s)** across ($jobs_changed) configuration\(s):\n\n| package | change | where |\n|---|---|---|\n($rows)\n"
  if $total > $max_table_rows {
    $section += $"\n… and ($total - $max_table_rows) more, see the per-configuration diffs below.\n"
  }
  $section + $note
}

def per-job-details [diffs: table]: nothing -> string {
  let blocks = (
    $diffs
    | where {|r| not $r.ok or $r.text != "" }
    | each {|r|
        let text = ($r.text | lines | first 80 | str join "\n")
        $"<details><summary>($r.job)</summary>\n\n```\n($text)\n```\n\n</details>\n\n"
      }
    | str join
  )
  if $blocks == "" { "" } else { $"<details><summary>Per-configuration diffs \(dix\)</summary>\n\n($blocks)</details>" }
}

# All open pull requests, page by page (the API returns a page at a time).
def open-prs [api: string]: nothing -> list {
  mut page = 1
  mut prs = []
  loop {
    let batch = (http get --headers (forgejo-headers) $"($api)/pulls?state=open&limit=50&page=($page)")
    $prs = ($prs ++ $batch)
    if ($batch | length) < 50 { break }
    $page += 1
  }
  $prs
}

def find-open-pr [api: string]: nothing -> string {
  let open = (open-prs $api | where {|p| $p.head.ref == $branch and $p.base.ref == "main" })
  if ($open | is-empty) { "" } else { $open | first | get number | into string }
}

# The pull request (from --pr or the open one), as the API returns it; null when there is none.
def pr-details [api: string, number: string]: nothing -> any {
  if $number == "" { return null }
  try { http get --headers (forgejo-headers) $"($api)/pulls/($number)" } catch { null }
}

# nixbot's API for the repository (public, no token needed); the forge is called "gitea" for Forgejo too.
def nixbot-repo-url [nixbot_url: string, repository: string]: nothing -> string {
  $"($nixbot_url)/api/repos/gitea/($repository)"
}

# The commit nixbot builds for this run. A re-run makes a new local lock commit with the same
# content, which create-pr.sh does not push (nothing changed), so nixbot never sees it: the
# pushed pull request head is the one to ask about. nixbot records the git tree hash of every
# build, so "same content" is exact.
def published-head [nixbot_url: string, repository: string, pr_number: string, head: string]: nothing -> string {
  if $pr_number == "" { return $head }
  try {
    let tree = (^git rev-parse $"($head)^{tree}" | str trim)
    let builds = (http get $"(nixbot-repo-url $nixbot_url $repository)/builds?pr_number=($pr_number)" | get items)
    let same = ($builds | where {|b| $b.tree_hash == $tree })
    if ($same | is-empty) { $head } else { $same | first | get commit_sha }
  } catch { $head }
}

# Describe the update-flake-inputs pull request: inputs that moved, and the package bumps.
def main [
  --api-url: string # Forgejo API URL, e.g. https://git.example.org/api/v1 (the runner has it as $FORGEJO_API_URL)
  --repository: string # Forgejo repository, owner/name (the runner has it as $FORGEJO_REPOSITORY)
  --base-rev: string # commit before the lock update (default HEAD~1)
  --head-rev: string # the lock update commit (default HEAD)
  --pr: int # pull request to update (default: the open one from update-flake-inputs)
  --nixbot-url: string = "https://nixbot.bl.beastade.top" # nixbot web address (its API gives the store paths it built)
  --nixbot-wait: duration = 40min # how long to wait for nixbot to build the branch
  --eval-memory: filesize = 2560MiB # memory the evaluation may use (the work laptop's home-manager job needs about 2 GiB)
  --force # describe again even when the description is already up to date
  --dry-run # print the description instead of updating the pull request
] {
  if $api_url == null or $repository == null {
    error make {msg: "--api-url and --repository are required"}
  }
  let api = $"($api_url)/repos/($repository)"

  let base = (^git rev-parse ($base_rev | default "HEAD~1") | str trim)
  let head = (^git rev-parse ($head_rev | default "HEAD") | str trim)

  if $base_rev == null and not ((^git log -1 --format=%s $head) | str starts-with "flake.lock: Update") {
    print "HEAD is not a lock update commit, nothing to describe"
    return
  }

  let changed = (changed-inputs $base $head)
  if ($changed | is-empty) {
    print "flake.lock has no changed inputs, nothing to describe"
    return
  }

  # The pull request, and the commit of it that nixbot builds (see published-head).
  let pr_number = ($pr | default (find-open-pr $api) | into string)
  let pr_info = (pr-details $api $pr_number)
  let built = (published-head $nixbot_url $repository $pr_number $head)

  # A re-run on the same lock update: the description is already there, so skip the waiting
  # and the evaluation. A description that says the diff could not be made is redone.
  let existing = try { $pr_info.body? | default "" | into string } catch { "" }
  if not $force and ($existing | str contains $"from ($base) to ($built)") and not ($existing | str contains "no package diff was made") {
    print $"the description of pull request #($pr_number) is already up to date \(--force to redo it\)"
    return
  }

  # 1. Inputs that moved
  let described = ($changed | each {|i| describe-input $i })
  let inputs_md = $"| input | old | new | upstream |\n|---|---|---|---|\n($described | get row | str join "\n")\n"
  let details_md = ($described | get details | str join)

  # 2. Package changes (needs nixbot's builds in the local store)
  let state = (wait-for-nixbot $api $built $nixbot_wait)
  mut per_job_md = ""
  let packages_md = match $state {
    "success" => {
      let diffs = (closure-diffs $base $head $built $eval_memory $nixbot_url $repository)
      $per_job_md = (per-job-details $diffs)
      packages-section $diffs
    }
    "failed" => "nixbot reported a failure on this branch, so no package diff was made."
    _ => "nixbot did not finish in time, so no package diff was made (re-run the workflow to add it)."
  }

  # 3. Write the description. Keep it well below any size limit: the per-configuration
  # dumps go first.
  let footer = $"_Generated by .forgejo/workflows/describe-pr.nu from ($base) to ($built)._\n"
  let build = {|tail| $"## Inputs\n\n($inputs_md)\n($details_md)## Package changes\n\n($packages_md)($tail)\n\n($footer)" }
  mut description = (do $build (if $per_job_md == "" { "" } else { "\n\n" + $per_job_md }))
  if ($description | str length) > $max_description_chars and $per_job_md != "" {
    $description = (do $build "\n\n(per-configuration diffs left out, they were too large)\n")
  }

  if $dry_run {
    print --no-newline $description
    return
  }

  let token = ($env.FORGEJO_TOKEN? | default "")
  if $token == "" {
    error make {msg: "FORGEJO_TOKEN is required to update the pull request"}
  }
  if $pr_number == "" {
    print $"no open pull request from ($branch), not updating a description"
    return
  }
  http patch --content-type application/json --headers (forgejo-headers) $"($api)/pulls/($pr_number)" {body: $description} | ignore
  print $"updated the description of pull request #($pr_number)"
}
