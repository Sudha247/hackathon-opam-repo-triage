open Suggestion.T
open Ci

let starts_day10 j = match j.platform with "day10" :: _ -> true | _ -> false

(* Python's str() of a (target, revdep, kind) tuple: the groups are sorted by it. *)
let key_str (target, revdep, kind) =
  let s = function Some x -> Util.repr x | None -> "None" in
  Printf.sprintf "(%s, %s, %s)" (s target) (s revdep)
    (Util.repr (Kind.to_string kind))

let matrix_groups jobs match_ =
  Util.group_by
    (fun j -> (j.target, j.revdep, j.kind))
    (List.filter
       (fun j ->
         List.mem j.kind [ Kind.Build; Tests; Revdeps ]
         && (match j.target with Some t -> t <> "" | None -> false)
         &&
         match match_ with
         | None | Some "" -> true
         | Some m -> Rx.test (Rx.v m) j.variant)
       jobs)

let sorted_strings l = List.sort_uniq compare l

(* The jobs the patterns count: not on an experimental platform, failed (a
   build, test, dependency or solver failure) or passed. *)
let real_fail j = (not j.experimental) && List.mem j.category failing_cats
let real_pass j = (not j.experimental) && j.category = Category.passed
let real_fails js = List.filter real_fail js
let real_passes js = List.filter real_pass js

(* A group's name in its suggestions: "pkg [kind]", "pkg [revdeps, revdep of
   target]". *)
let group_label ~pkg ~kind ~revdep ~target =
  Printf.sprintf "%s [%s%s]" pkg (Kind.to_string kind)
    (match revdep with
    | Some r when r <> "" -> ", revdep of " ^ target
    | _ -> "")

(* A job's outcome in the patterns (a failure sorts first). *)
type outcome = Fail | Pass

(* An OCaml bound: [>= v] or [< v]. *)
type bound = Ge | Lt

let bound_op = function Ge -> ">=" | Lt -> "<"

(** Fails on every job of the older (or newer) OCaml versions, passes on the
    others -> ([Ge] | [Lt], version, failing versions, passing versions). *)
let compiler_matrix js =
  let per = Odict.create () in
  List.iter
    (fun j ->
      let s =
        if real_fail j then Some Fail
        else if real_pass j then Some Pass
        else None
      in
      match ((job_dims j).ocaml, s) with
      | Some v, Some s when v <> "" ->
          let cur = Option.value ~default:[] (Odict.get per v) in
          if not (List.mem s cur) then Odict.set per v (s :: cur)
      | _ -> ())
    js;
  let kv = Odict.to_list per in
  if List.length kv < 2 || List.exists (fun (_, s) -> List.length s > 1) kv then
    None
  else begin
    let vs =
      List.stable_sort (fun (a, _) (b, _) -> compare (vkey a) (vkey b)) kv
    in
    let seq = List.map (fun (_, s) -> List.hd s) vs in
    let fails =
      List.filter_map
        (fun (v, s) -> if List.hd s = Fail then Some v else None)
        vs
    in
    let passes =
      List.filter_map
        (fun (v, s) -> if List.hd s = Pass then Some v else None)
        vs
    in
    if fails = [] || passes = [] then None
    else if seq = List.sort compare seq then (* fail ... fail pass ... pass *)
      Some (Ge, List.hd passes, fails, passes)
    else if seq = List.rev (List.sort compare seq) then
      (* pass ... pass fail ... fail *)
      Some (Lt, List.hd fails, fails, passes)
    else None
  end

(* The dimension of a platform pattern: Windows (the values: its
   distributions), one architecture, some distributions. *)
type dim = Os | Arch | Distro

(** Fails only on Windows, one arch, or some distros -> (dimension, values). *)
let platform_matrix js =
  let fails = real_fails js and passes = real_passes js in
  if fails = [] || passes = [] then None
  else begin
    let fd = List.map job_dims fails and pd = List.map job_dims passes in
    (* Not when a Windows job passes (#29582: ocaml-compiler.5.3 fails on
       msys2, without diff, and passes on cygwin): see the distributions. *)
    if
      List.for_all (fun d -> d.os = "win32") fd
      && List.exists (fun d -> d.os <> "win32") pd
      && not (List.exists (fun d -> d.os = "win32") pd)
    then
      Some
        ( Os,
          sorted_strings
            (List.map (fun d -> Option.value ~default:"" d.distro) fd) )
    else
      let archs = sorted_strings (List.map (fun d -> d.arch) fd) in
      let parchs = List.map (fun d -> d.arch) pd in
      if
        List.length archs = 1
        && archs <> [ "x86_64" ]
        && not (List.exists (fun a -> List.mem a parchs) archs)
      then Some (Arch, archs)
      else
        let dists = List.sort_uniq compare (List.map (fun d -> d.distro) fd) in
        let pdists = List.map (fun d -> d.distro) pd in
        let pocaml = List.map (fun d -> d.ocaml) pd in
        if
          (not (List.mem None dists))
          && (not (List.exists (fun d -> List.mem d pdists) dists))
          && List.for_all (fun d -> List.mem d.ocaml pocaml) fd
        then Some (Distro, List.map Option.get dists)
        else None
  end

(** The architecture of a job, with one name per architecture (the FreeBSD jobs
    say amd64). *)
let job_arch job =
  match (job_dims job).arch with
  | "amd64" -> "x86_64"
  | "aarch64" -> "arm64"
  | a -> a

let cygwin_pkg =
  [
    ("awk", "gawk");
    ("gawk", "gawk");
    ("gcc", "gcc-core");
    ("cc", "gcc-core");
    ("g++", "gcc-g++");
    ("make", "make");
    ("autoconf", "autoconf");
    ("automake", "automake");
    ("m4", "m4");
    ("patch", "patch");
    ("perl", "perl");
    ("python3", "python3");
    ("bison", "bison");
    ("flex", "flex");
  ]

(* What to do when [pkg] finds no `pkg-config` on [on] (Windows): #31054,
   conf-pkg-config.5 is installed on cygwin, with its depext, and
   conf-glib-2.1 still finds no `pkg-config`. Also Rules' missing-tool. *)
let pkgconf_on_windows ~on ~pkg ~excluded =
  Printf.sprintf
    "On Windows, conf-pkg-config provides `pkgconf`, and no `pkg-config` on %s \
     (a depext does not change that): %s should run `pkgconf` on Windows, as \
     conf-zstd does, or exclude %s (`x-ci-accept-failures` or `available`)."
    on pkg excluded

(* The missing-tool results of the logs about [culprit] (the failing
   dependency of a pattern), in order. *)
let missing_tool_of earlier culprit =
  List.filter
    (fun r ->
      Suggestion.get r.Suggestion.failing = culprit
      && r.rule = Some Rule.Missing_tool)
    earlier

(* Whether a missing-tool note already says what to change in the package
   metadata: Rules' "... Nothing to change in conf-x." (a depext the CI did
   not install) and "... Add one, unless the CI image should already have
   it." (no depext for the platform). The rule's result says so only in
   its note. *)
let says_what_to_change note =
  Util.contains note "Nothing to change" || Util.contains note "Add one"

let keys_of js = List.map failure_key js
let variants js = List.map (fun j -> j.variant) js
let program_re = Rx.v {|(?:Program "?|")([\w.+-]+)|}

type run = { day : int option; base : string option }

(* A passing job of the main builder vouches for a day10 failure only if it
   ran on the same master commit, or within [twin_max_days] of it: master
   gains dozens of releases a week, and the builders' images change. One push
   starts its jobs within the hour, and a rebuild of failed jobs follows
   within a day or two. *)
let twin_max_days = 3

type twin = High | Medium

(* How much a passing main-builder job [t] vouches for the day10 failure [j]:
   [Some High] on the same master commit or the same push (a day apart at
   most: the builders merge the PR onto master when the job starts, so the
   commits of one push differ), [Some Medium] within [twin_max_days], else
   [None] (an older run, or a run the logs do not date). Without [run], as
   before: the job list alone. *)
let twin_confidence run j t =
  match run with
  | None -> Some High
  | Some run -> (
      let a = run j and b = run t in
      match (a.base, b.base, a.day, b.day) with
      | Some x, Some y, _, _ when x = y -> Some High
      | _, _, Some x, Some y when abs (x - y) <= 1 -> Some High
      | _, _, Some x, Some y when abs (x - y) <= twin_max_days -> Some Medium
      | _ -> None)

(* The builder (day10 or the main one) and distribution of a job: one image. *)
let builder_distro j = (starts_day10 j, (job_dims j).distro)

let on_broken_images ~broken jobs =
  let images = List.map builder_distro broken in
  List.filter
    (fun j ->
      let ((_, distro) as k) = builder_distro j in
      distro <> None && List.mem k images)
    jobs

(* One run per builder and distribution: the jobs of a push run together. *)
let per_builder run =
  let memo = Hashtbl.create 8 in
  fun j ->
    let k = builder_distro j in
    match Hashtbl.find_opt memo k with
    | Some r -> r
    | None ->
        let r = run j in
        Hashtbl.replace memo k r;
        r

(* The main builder's pass, among [passes], on the distribution, architecture
   and OCaml version of the day10 failure [j]. Not when day10 passes on another
   architecture of the same distribution and OCaml version: the failure then
   depends on the architecture. *)
let classic_twin passes j =
  let d = job_dims j in
  let same =
    List.filter
      (fun p ->
        let dp = job_dims p in
        dp.distro = d.distro
        && (match d.distro with Some s -> s <> "" | None -> false)
        && dp.ocaml = d.ocaml)
      passes
  in
  if List.exists (fun p -> starts_day10 p && job_arch p <> job_arch j) same then
    None
  else
    List.find_opt
      (fun p -> (not (starts_day10 p)) && job_arch p = job_arch j)
      same

(* The day10 failures among [fails] whose distribution, architecture and
   OCaml version pass on the main builder, with that pass. *)
let day10_twins passes fails =
  List.filter_map
    (fun j ->
      if starts_day10 j then
        Option.map (fun t -> (j, t)) (classic_twin passes j)
      else None)
    fails

let stale_twins ~run ~among jobs match_ =
  List.concat_map
    (fun (_, js) ->
      List.filter_map
        (fun (j, t) ->
          if List.memq j among && twin_confidence (Some run) j t = None then
            Some j
          else None)
        (day10_twins (real_passes js) (real_fails js)))
    (matrix_groups jobs match_)

(* A job the CI failed (a broken image, a crashed worker: see
   Rules.ci_failure) neither passes nor fails: it is left out of the
   patterns. But the platform it ran on is not known to pass either: a
   pattern "fails only on [vals]" holds only if each such job of the group,
   outside [vals], has a real pass on its platform (distribution and
   architecture). #28291: archive fails on cygwin and msys2, passes on the
   other distributions but fedora-45, whose image could not start a
   container: nothing says it does not fail there, and the log of the
   Windows jobs (archive.h missing) says more than the pattern. *)
let unknown_covered (dim, vals) passes unknown =
  let plat j =
    let d = job_dims j in
    (d.os, d.distro, job_arch j)
  in
  List.for_all
    (fun u ->
      let d = job_dims u in
      u.experimental
      || (match dim with
        | Os -> d.os = "win32"
        | Arch -> List.mem d.arch vals
        | Distro -> (
            match d.distro with Some x -> List.mem x vals | None -> false))
      || List.exists (fun p -> plat p = plat u) passes)
    unknown

(* The compiler options of the CI's extras variants ([extras,ocaml-5.5-flambda]),
   the opam packages that select them (ocaml-option-NAME), and why a package
   fails with one: [`Unsupported] what it does not support, declared with a
   conflict on the option's package (owl 1.3 for no-flat-float-array,
   #31274); [`Upstream] what changes code that works otherwise (optimisation,
   instrumentation), for upstream to fix. *)
let compiler_options =
  let no_flat =
    `Unsupported
      "Without flat float arrays, code that reads a float array as an array of \
       doubles (C stubs, Obj.magic) breaks."
  and nnp =
    `Unsupported
      "Without naked pointers, code that stores pointers outside the OCaml \
       heap in OCaml values breaks."
  and flambda =
    `Upstream
      "Only flambda fails: its optimisations change what code relying on \
       unspecified behaviour sees (the physical equality `==` of immutable \
       values, their sharing, the evaluation order), or make deep recursion \
       use more stack."
  and slower what =
    `Upstream
      (Printf.sprintf
         "It fails only with %s: the same code runs slower there, and tests \
          that depend on time or speed fail."
         what)
  in
  [
    ("no-flat-float-array", ([ "ocaml-option-no-flat-float-array" ], no_flat));
    ("flambda", ([ "ocaml-option-flambda" ], flambda));
    ("flambda-fp", ([ "ocaml-option-flambda"; "ocaml-option-fp" ], flambda));
    ("fp", ([ "ocaml-option-fp" ], slower "frame pointers (fp)"));
    ("afl", ([ "ocaml-option-afl" ], slower "afl's instrumentation"));
    ("nnp", ([ "ocaml-option-nnp" ], nnp));
    ("nnpchecker", ([ "ocaml-option-nnpchecker" ], nnp));
  ]

let option_variant_re = Rx.v {|^ocaml-(\d+\.\d+)-([a-z-]+)$|}

(* The OCaml version and option of a job on a compiler-option variant. *)
let compiler_option j =
  match j.platform with
  | [ "extras"; e ] -> (
      match Rx.match_ option_variant_re e with
      | Some m when List.mem_assoc (Rx.group m 2) compiler_options ->
          Some (Rx.group m 1, Rx.group m 2)
      | _ -> None)
  | _ -> None

(* The rules whose diagnosis is a property of the platform (a tool, header,
   library or system package it lacks): a failure only there may be
   accepted on it. *)
let platform_property_rules : Rule.t list =
  [
    Missing_tool;
    Missing_header;
    Missing_library;
    Missing_pkg_config;
    Conf_no_depext;
    Missing_system_package;
  ]

(* The rules that recognise an error in the code (an API, a link, the C
   compiler, x86-only flags, test output): something to fix upstream. *)
let code_error_rules : Rule.t list =
  [
    Library_api;
    Stdlib_change;
    Safe_string;
    Link_error;
    Ocaml_runtime_api;
    Newer_c_compiler;
    Platform_unsupported;
    Install_missing_files;
    Test_output;
    Test_output_ocaml;
  ]

(* What the logs say about a job: [earlier] are the results of the logs
   read (Suggest's), each with its failure key ([key]) and jobs; the
   patterns read them only through the functions below. *)

(* The results of the logs about job [j]: those of its failure key that list
   it (a key split by OS has one result per OS: see Suggest.os_splits; so has
   a dependency failure, one per distribution), else all of its key's (a job
   whose group was not analysed). Not a failure of the CI: it says nothing
   about the package, and its own jobs are left out of the patterns. *)
let results_of earlier j =
  let k = failure_key j in
  let on_key =
    List.filter
      (fun r ->
        r.Suggestion.key = Some k
        && not (Titles.has_rule [ Transient; Ci_failure ] r))
      earlier
  in
  match
    List.filter (fun r -> List.mem j.variant (Checks.jobs_or_variant r)) on_key
  with
  | [] -> on_key
  | l -> l

(* A result that says why its job fails: a rule's diagnosis of the log. Not
   a failure of the CI (Transient, Ci_failure) or of the tool (Rule_error),
   nor a failure no rule explains (unexplained, for the LLM). *)
let diagnosed (r : Suggestion.t) =
  match r.rule with
  | None | Some (Rule_error | Transient | Ci_failure | Unrecognised) -> false
  | Some _ -> not r.unexplained

(* The package whose step failed in the job's log. *)
let log_failing earlier j =
  List.find_map
    (fun r ->
      match Suggestion.get r.Suggestion.failing with
      | Some f when f <> "" -> Some f
      | _ -> None)
    (results_of earlier j)

(* The job's log gave a change (a line, a candidate, an advice): a pattern
   adds only a workaround next to it (liquidsoap 2.4.6, #30906: its tests
   need base-bytes on OCaml 5, not to be disabled there). *)
let log_change earlier j =
  List.exists
    (fun r ->
      Suggestion.is_set r.Suggestion.new_
      || Suggestion.list r.candidates <> []
      || r.advice <> None)
    (results_of earlier j)

(* That, or a result kept beside the patterns: experimental-only leaves the
   job's own entry. *)
let log_kept earlier j =
  log_change earlier j
  || List.exists (fun r -> r.Suggestion.keep) (results_of earlier j)

(* A rule's diagnosis of the job's log: compiler-option does not override
   it. *)
let log_explained earlier j = List.exists diagnosed (results_of earlier j)

(* The job's log was read and says nothing: no rule's diagnosis, no
   compiler's error line (experimental-only leaves the job's entry, for the
   LLM, unless a conf package fails). *)
let log_silent earlier j =
  let rs = results_of earlier j in
  rs <> []
  && List.for_all
       (fun r ->
         (not (diagnosed r))
         &&
         match r.key_line with
         | Some l -> not (Rx.test compiler_error_re l)
         | None -> true)
       rs

(* The results of the logs of [jobs], in the order of [earlier]: whether one
   was read, the first diagnosis (quoted by experimental-only), the first
   compiler's error line. *)
let logs_of earlier jobs =
  let theirs = List.concat_map (results_of earlier) jobs in
  List.filter (fun r -> List.memq r theirs) earlier

(* The dependency through which job [j] of package [pkg] fails: the package
   whose step failed in its log (the log names the failure itself; the CI's
   reason for a dependency failure names only the first of the failed
   packages, in its own order), else the one the CI's reason names. None
   when it is [pkg] itself. *)
let job_culprit earlier pkg j =
  let other d =
    if d <> "" && fst (split_pkg d) <> fst (split_pkg pkg) then Some d else None
  in
  match Option.bind (log_failing earlier j) other with
  | Some d -> Some d
  | None ->
      if j.category = Dependency then Option.bind (failing_dep j.reason) other
      else None

let os_words = function
  | "macos" -> "macOS"
  | "freebsd" -> "FreeBSD"
  | "win32" -> "Windows"
  | "linux" -> "Linux"
  | o -> o

(* The kind of cause of an experimental-only failure, which decides its
   entry's place and confidence (and is read back from them when entries are
   collapsed: see collapse_systemic). *)
type exp_cause = Platform_cause | Code_cause | Unknown_cause

let exp_cause_fields = function
  | Code_cause ->
      Where.fix_where Upstream "upstream (the package's source)"
      @ [ `Confidence "medium" ]
  | (Platform_cause | Unknown_cause) as c ->
      Where.fix_where Nothing
        "nothing (an experimental platform does not block the merge)"
      @ [ `Confidence (if c = Platform_cause then "high" else "medium") ]

let exp_cause_of (r : Suggestion.t) =
  if r.where_kind = Some Upstream then Code_cause
  else if Suggestion.get r.confidence = Some "high" then Platform_cause
  else Unknown_cause

(* The end of an experimental-only entry's first sentence: what follows is
   its log's (see collapse_systemic). *)
let exp_head_end = "the same job passes on other platforms."

(* A failure only on experimental platforms (macOS and FreeBSD on
   opam-repo-ci), which do not block the merge: the failed jobs of a failure
   key that are all experimental (no non-experimental job, CI failures
   included, fails with that key), in a group where a non-experimental job
   passes (#30751: randoml's vendored ocaml-interop on macOS arm64; #31316:
   conf-postgresql.2 and conf-mariadb.2 under veins' tests on macOS). The
   matrix's other patterns leave experimental jobs out. Not the keys for
   which a job's log gave a change, or a result kept beside the patterns
   (that suggestion stays, marked experimental). The diagnosis of a log on
   those keys is carried over (the results without a change on a key the
   matrix explains are dropped). Its place follows the cause: a property of
   the platform, nothing to fix (accepting the failure there is the
   alternative); an error in the code, upstream (medium confidence); not
   known, nothing to fix with medium confidence. One entry per kind of
   cause: the failures of a group may have different ones. *)
let experimental_only ~earlier ~group_unknown ~label ~pkg ~kind js =
  let failed j = List.mem j.category failing_cats in
  let blocking =
    keys_of
      (List.filter
         (fun j -> (not j.experimental) && failed j)
         (js @ group_unknown))
  in
  let culprit = job_culprit earlier pkg in
  (* a read log without a rule's diagnosis, an error line or a conf package
     failing: the cause is not known, and that job's own entry (marked
     experimental) stays, for the LLM as before *)
  let unknown_read j =
    log_silent earlier j
    &&
    match culprit j with
    | Some d -> not (String.starts_with ~prefix:"conf-" d)
    | None -> true
  in
  let only =
    List.filter
      (fun j ->
        j.experimental && failed j
        && (not (List.mem (failure_key j) blocking))
        && (not (log_kept earlier j))
        && not (unknown_read j))
      js
  in
  let kind_of = function
    | `Platform _ -> Platform_cause
    | `Code _ -> Code_cause
    | `Unknown -> Unknown_cause
  in
  (* What the logs of [jobs] say, and the dependencies they name. *)
  let cause_of jobs =
    let named = Util.dedup (List.filter_map culprit jobs) in
    let logs = logs_of earlier jobs in
    let evidence = List.find_opt diagnosed logs in
    let read = logs <> [] in
    (* the conf packages failing: those named, and the package itself when
       the CI's reason of its unread job names it (day10's "conf-gtk4.3
       failed:" on conf-gtk4.3's own job, #31054) *)
    let conf =
      named
      @
      if
        List.exists
          (fun j ->
            log_failing earlier j = None
            && j.category = Dependency
            && Option.map (fun d -> fst (split_pkg d)) (failing_dep j.reason)
               = Some (fst (split_pkg pkg)))
          jobs
      then [ pkg ]
      else []
    in
    (* What the logs on those keys say: a property of the platform (a rule's
       missing tool, header, library, depext or system package, or a conf
       package's check failing: #31316's conf-postgresql and conf-mariadb on
       macOS), an error in the code (a rule's, or a key error line that is a
       compiler's: #30751's Rust "error[E0308]: mismatched types"), or
       nothing known (no log read, beyond --max, or no error line in it). *)
    let names l =
      List.sort_uniq compare (List.map (fun p -> fst (split_pkg p)) l)
    in
    let cause =
      match evidence with
      | Some r when Titles.has_rule platform_property_rules r ->
          `Platform
            (names
               [
                 (match Suggestion.get r.failing with
                 | Some f when f <> "" -> f
                 | _ -> pkg);
               ])
      | _
        when conf <> []
             && List.for_all
                  (fun p -> String.starts_with ~prefix:"conf-" p)
                  conf ->
          `Platform (names conf)
      | Some r when Titles.has_rule code_error_rules r -> `Code None
      | _ -> (
          match
            List.find_map
              (fun r ->
                match r.Suggestion.key_line with
                | Some l when Rx.test compiler_error_re l -> Some l
                | _ -> None)
              logs
          with
          | Some l -> `Code (Some l)
          | None -> `Unknown)
    in
    (named, evidence, read, cause)
  in
  (* One entry per kind of cause, each with its jobs: the place of a
     failure follows its own log's cause (a header macOS lacks does not make
     FreeBSD's error in the code nothing to fix). A failure key, or a part
     of it split by OS (one result per OS), has one cause. *)
  let entry only =
    let keys = Util.dedup (keys_of only) in
    let named, evidence, read, cause = cause_of only in
    let dims = List.map job_dims only in
    let distros = sorted_strings (List.map distro_or_os dims) in
    let oses = sorted_strings (List.map (fun d -> os_words d.os) dims) in
    let tests_only =
      kind = Kind.Tests
      || List.for_all (fun j -> j.category = Category.Build_or_test) only
    in
    let failing =
      match named with
      | [] -> pkg
      | l -> String.concat ", " (List.sort_uniq compare l)
    in
    let alternative =
      match cause with
      | `Platform owners ->
          [
            `Alternative
              (Printf.sprintf "%s   (in %s, if %s cannot support %s)"
                 (accept_failures distros)
                 (String.concat ", " owners)
                 (if List.length owners > 1 then "they" else "it")
                 (String.concat ", " oses));
          ]
      | _ -> []
    in
    let note =
      Printf.sprintf
        "%s experimental on opam-repo-ci: %s failures do not block the merge, \
         and %s"
        (String.concat " and " oses
        ^ if List.length oses > 1 then " are" else " is")
        (if List.length oses > 1 then "their" else "its")
        exp_head_end
      ^ (match evidence with
        | Some r ->
            Printf.sprintf " Its log: %s: %s%s" (Titles.title_of r)
              (Util.rstrip ~chars:"." (Suggestion.str r.error))
              (match r.note with Some n when n <> "" -> ". " ^ n | _ -> ".")
        | None -> "")
      ^
      match cause with
      | `Code (Some l) ->
          Printf.sprintf
            " Its log shows an error in the build, for upstream to fix: `%s`."
            (Util.prefix_chars l 200)
      | `Code None -> " An error in the code, for upstream to fix."
      | `Unknown when evidence <> None -> "" (* a rule's diagnosis, above *)
      | `Unknown when read ->
          " The logs read do not show it: the cause is not known."
      | `Unknown -> " No log of these jobs was read: the cause is not known."
      | `Platform _ -> ""
    in
    Suggestion.make
      ([ `Variant label; `Failing (Some failing) ]
      @ exp_cause_fields (kind_of cause)
      @ [
          `Rule Rule.Experimental_only;
          `Experimental true;
          (* day10 only: a package that accepts these failures is
               Context.accepted_but_failing's (#30785, yices2 on FreeBSD) *)
          `Distros (if List.for_all starts_day10 only then distros else []);
          `Error
            (Printf.sprintf "%s only on %s (%s), %s%s"
               (if tests_only && named = [] then "Tests fail" else "Fails")
               (String.concat ", " oses)
               (String.concat ", " distros)
               (if List.length oses > 1 then "experimental platforms"
                else "an experimental platform")
               (match named with
               | [] -> ""
               | l ->
                   "; the failure is in "
                   ^ (if List.length l > 1 then "the dependencies "
                      else "the dependency ")
                   ^ String.concat ", " (List.sort_uniq compare l)));
          `Note note;
          `Keys keys;
          `Jobs (variants only);
        ]
      @ alternative)
  in
  if only = [] || real_passes js = [] then []
  else begin
    (* the jobs of one failure key and the same results *)
    let unit_of j =
      let k = failure_key j and rs = results_of earlier j in
      List.filter
        (fun j' ->
          failure_key j' = k
          &&
          let rs' = results_of earlier j' in
          List.length rs' = List.length rs && List.for_all2 ( == ) rs' rs)
        only
    in
    let kind j =
      let _, _, _, c = cause_of (unit_of j) in
      kind_of c
    in
    let kinds = List.map (fun j -> (j, kind j)) only in
    List.map
      (fun k ->
        entry
          (List.filter_map
             (fun (j, k') -> if k = k' then Some j else None)
             kinds))
      (Util.dedup (List.map snd kinds))
  end

(* What a group's analysis knows of it: its label, and who has to change (a
   failing dependency, named by CI or found in the log's ERROR block, or the
   package itself) and where. *)
type group = {
  label : string;
  pkg : string;
  culprit : string option;  (** the one failing dependency, if any *)
  owner : string;  (** [culprit], or [pkg] *)
  tests_only : bool;  (** only the tests fail *)
  where : Suggestion.set list;  (** where the owner's fix goes *)
}

(* A day10 failure whose distribution, architecture and OCaml version pass
   on the classic builder is a problem of the day10 environment, not of the
   package: the suggestion, and those failures (left out of the analyses
   that follow). *)
let builder_specific ~earlier ~run g ~passes fails =
  let { label; pkg; culprit; _ } = g in
  let twins =
    List.filter_map
      (fun (j, t) -> Option.map (fun c -> (j, c)) (twin_confidence run j t))
      (day10_twins passes fails)
  in
  if twins = [] then None
  else begin
    let tj = List.map fst twins in
    let dists =
      sorted_strings
        (List.map (fun j -> Option.value ~default:"" (job_dims j).distro) tj)
    in
    (* the first missing-tool diagnosis of the failing package *)
    let evidence =
      match missing_tool_of earlier culprit with r :: _ -> r.note | [] -> None
    in
    let note =
      Printf.sprintf
        "For example, it fails on %s and passes there on the main builder."
        (platform_words (List.hd tj))
      ^ (match evidence with Some e when e <> "" -> " " ^ e | _ -> "")
      ^
      (* Not after a depext to add (conf-bison's {os-family =
           "centos"}, which opam never matches: the main builder's
           image has bison anyway). *)
      if says_what_to_change (Option.value ~default:"" evidence) then ""
      else " Nothing to change in the package metadata."
    in
    Some
      ( Suggestion.make
          ([
             `Variant label; `Failing (Some (Option.value ~default:pkg culprit));
           ]
          @ Where.fix_where Ci "the CI environment (day10 builder)"
          @ [
              `Rule Rule.Builder_specific;
              `Error
                (Printf.sprintf
                   "Fails only on the day10 builder on %s; the main builder \
                    passes there."
                   (String.concat ", " dists));
              `Confidence
                (if List.for_all (fun (_, c) -> c = High) twins then "high"
                 else "medium");
              `Note note;
              (* the keys whose failed jobs are all day10's here:
                 another failure of a key (on the main builder, on
                 another distribution) is the package's, and the
                 result of its log stays *)
              `Keys
                (List.filter
                   (fun k ->
                     List.for_all
                       (fun j -> failure_key j <> k || List.memq j tj)
                       fails)
                   (Util.dedup (keys_of tj)));
              `Jobs (variants tj);
            ]),
        tj )
  end

let compiler_option_rule ~earlier g js fails =
  let { label; culprit; owner; tests_only; where; _ } = g in
  (* A failure on a compiler-option variant (extras,ocaml-5.5-flambda)
     when the same job passes on the plain compiler of that version
     (compilers,5.5: the same builder and image): the option breaks
     it. Not when a rule explained the failure from its log (flambda's
     stack overflow, a timeout: the job of the log may be another of
     its failure's), and the failure is the option's only when all
     its failed jobs are on such variants (#31312: nx's tests are
     killed by SIGSEGV on no-flat-float-array, and fail differently on
     ppc64, riscv64 and FreeBSD under the same CI reason). *)
  let option_fails =
    List.filter_map
      (fun j ->
        match compiler_option j with
        | Some (v, opt)
          when (not (log_explained earlier j))
               && List.exists
                    (fun p -> p.platform = [ "compilers"; v ])
                    (real_passes js) ->
            Some (opt, (v, j))
        | _ -> None)
      fails
  in
  let entries =
    List.map
      (fun (opt, vjs) ->
        let ojs = List.map (fun (_, (_, j)) -> j) vjs
        (* the OCaml versions it fails on (flambda on 4.14 and 5.5) *)
        and v =
          String.concat ", "
            (List.sort_uniq
               (fun a b -> compare (vkey a, a) (vkey b, b))
               (List.map (fun (_, (v, _)) -> v) vjs))
        in
        let keys =
          List.filter
            (fun k ->
              List.for_all
                (fun j ->
                  failure_key j <> k
                  || List.exists (fun (_, (_, o)) -> o == j) option_fails)
                fails)
            (Util.dedup (keys_of ojs))
        in
        let packages, why = List.assoc opt compiler_options in
        let conflicts =
          Printf.sprintf "conflicts: [%s]"
            (String.concat " " (List.map (fun p -> "\"" ^ p ^ "\"") packages))
          ^ match culprit with Some c -> "   (in " ^ c ^ ")" | None -> ""
        in
        let r =
          Suggestion.make
            ([ `Variant label; `Failing (Some owner) ]
            @ (match why with
              | `Upstream _ ->
                  Where.fix_where Upstream "upstream (the package's source)"
              | `Unsupported _ -> where)
            @ [
                `Rule Rule.Compiler_option;
                `Error
                  (Printf.sprintf
                     "%s only with OCaml %s built with %s (%s), %s on the \
                      plain OCaml %s%s"
                     (if tests_only then "Tests fail" else "Fails")
                     v opt
                     (String.concat ", " packages)
                     (if tests_only then "pass" else "passes")
                     v
                     (match culprit with
                     | Some c -> "; the failure is in the dependency " ^ c
                     | None -> ""));
                `Confidence "medium";
                `Keys keys;
                `Jobs (variants ojs);
              ]
            @
            match why with
            | `Upstream w ->
                [
                  `Alternative
                    (conflicts ^ "   (only hides it: prefer the upstream fix)");
                  `Note
                    (w
                   ^ " The fix is upstream; the conflict with the option's \
                      package in the alternative only hides it.");
                ]
            | `Unsupported w ->
                [
                  `Old None;
                  `New (Some conflicts);
                  `Note
                    (w
                    ^ Printf.sprintf
                        " If the package cannot support OCaml built with %s, \
                         declare the conflict with the option's package, as \
                         owl 1.3 does for no-flat-float-array; otherwise fix \
                         it upstream."
                        opt);
                ])
        in
        r)
      (Util.group_by fst option_fails)
  in
  (entries, List.map (fun (_, (_, o)) -> o) option_fails)

(* The pattern of the remaining failures over OCaml versions (an [ocaml]
   bound) or platforms (Windows, an architecture, distributions), unless
   their logs gave a change. *)
let pattern_rule ~earlier ~done_ g ~passes ~group_unknown js fails =
  let { label; pkg; culprit; owner; tests_only; where } = g in
  if fails = [] || List.for_all (log_change earlier) fails then None
  else begin
    let cm = compiler_matrix js in
    match cm with
    | Some (op, v, fv, pv) when not (List.mem (Some owner, Some "ocaml") done_)
      ->
        let filt =
          if tests_only then
            Printf.sprintf "with-test & %s \"%s\"" (bound_op op) v
          else Printf.sprintf "%s \"%s\"" (bound_op op) v
        in
        let gap =
          if op = Ge then
            Printf.sprintf
              " OCaml versions between %s and %s were not tested, so the bound \
               may be lower."
              (Util.last fv) v
          else ""
        in
        let error =
          (if tests_only then
             Printf.sprintf "Tests fail on OCaml %s, pass on %s"
               (String.concat ", " fv) (String.concat ", " pv)
           else
             Printf.sprintf "Fails on OCaml %s, passes on %s"
               (String.concat ", " fv) (String.concat ", " pv))
          ^
          match culprit with
          | Some c -> "; the failure is in the dependency " ^ c
          | None -> ""
        in
        Some
          (Suggestion.make
             ([ `Variant label; `Failing (Some owner) ]
             @ where
             @ [
                 `Rule Rule.Compiler_matrix;
                 `Error error;
                 `Dep "ocaml";
                 `Old None;
                 `New
                   (Some
                      (Printf.sprintf "\"ocaml\" {%s}" filt
                      ^ if tests_only then "   (new line in depends)" else ""));
                 `Confidence "medium";
                 `Note ("Based only on which jobs pass and fail." ^ gap);
                 `Keys (keys_of fails);
                 `Jobs (variants fails);
               ]))
    | _ -> (
        match platform_matrix js with
        | None -> None
        | Some p when not (unknown_covered p passes group_unknown) -> None
        | Some (dim, vals) ->
            let cond, what =
              if dim = Os then
                ( Some "os != \"win32\"",
                  "Windows (" ^ String.concat ", " vals ^ ")" )
              else if dim = Arch then
                ( Some
                    (String.concat " & "
                       (List.map
                          (fun a -> Printf.sprintf "arch != \"%s\"" a)
                          vals)),
                  String.concat ", " vals )
              else (None, "distributions " ^ String.concat ", " vals)
            in
            let advice = ref None in
            let new_ =
              match culprit with
              | Some culprit -> (
                  (* the tool of the last missing-tool diagnosis of
                     the failing package (none if its error names no
                     program) *)
                  let tool =
                    match List.rev (missing_tool_of earlier (Some culprit)) with
                    | r :: _ ->
                        Option.map
                          (fun m -> Rx.group m 1)
                          (Rx.search program_re (Suggestion.str r.error))
                    | [] -> None
                  in
                  (* A cygwin depext only for a failure on Windows only
                     (not cygwin, fedora-45 and msys2). *)
                  let windows_only =
                    dim = Os
                    || dim = Distro
                       && List.for_all
                            (fun v ->
                              String.starts_with ~prefix:"cygwin" v
                              || String.starts_with ~prefix:"msys2" v)
                            vals
                  in
                  let dep =
                    match tool with
                    | Some t when windows_only -> List.assoc_opt t cygwin_pkg
                    | _ -> None
                  in
                  let excluded =
                    if dim = Os then "Windows" else String.concat "/" vals
                  in
                  match dep with
                  | Some dep
                    when List.exists
                           (fun v -> String.starts_with ~prefix:"cygwin" v)
                           vals ->
                      Some
                        (Printf.sprintf
                           "depexts: [\"%s\"] {os-distribution = \"cygwin\"}   \
                            (in %s)"
                           dep culprit)
                  | _ ->
                      (* Not an opam line: the change is described in the note. *)
                      advice :=
                        Some
                          (match tool with
                          | Some "pkg-config" when windows_only ->
                              pkgconf_on_windows ~on:"cygwin" ~pkg:culprit
                                ~excluded
                          | _ ->
                              Printf.sprintf
                                "Add the missing depext%s to %s, or exclude %s \
                                 there (`x-ci-accept-failures` or \
                                 `available`)."
                                (if dim <> Arch then
                                   " for " ^ String.concat "/" vals
                                 else "")
                                culprit excluded);
                      None)
              | None -> (
                  match cond with
                  | Some cond when tests_only ->
                      Some
                        (Printf.sprintf
                           "\"@runtest\" {with-test & %s}   (or the equivalent \
                            filter on the test command)"
                           cond)
                  | Some cond ->
                      Some
                        (Printf.sprintf
                           "available: %s   (combined with any existing \
                            `available`)"
                           cond)
                  | None -> Some (accept_failures vals))
            in
            let reason =
              List.hd
                (sorted_strings
                   (List.map
                      (fun j ->
                        Util.prefix_chars
                          (Option.value ~default:"" j.reason)
                          120)
                      fails))
            in
            (* The CI's own reason is a sentence ("The compilation of …"): here it follows a colon. *)
            let reason = Util.lstrip ~chars:": " reason in
            let reason =
              if String.starts_with ~prefix:"The " reason then
                "t" ^ Util.drop_chars reason 1
              else reason
            in
            let distros =
              if List.for_all starts_day10 fails then
                sorted_strings
                  (List.map (fun j -> distro_or_os (job_dims j)) fails)
              else []
            in
            let error =
              (if tests_only then "Tests fail" else "Fails")
              ^ " only on " ^ what
              ^ (match culprit with
                | Some c -> "; the failure is in the dependency " ^ c
                | None -> "")
              ^ ": " ^ reason
            in
            let note =
              match culprit with
              | Some _ -> (
                  Printf.sprintf "Nothing to change in %s." pkg
                  ^ match !advice with Some a -> " " ^ a | None -> "")
              | None ->
                  if tests_only && cond <> None then
                    "This change only skips the tests on these platforms. \
                     Prefer fixing the failing tests."
                  else
                    "This change only hides the failure on these platforms. \
                     Prefer an upstream fix or the missing depext."
            in
            let r =
              Suggestion.make
                ([ `Variant label; `Failing (Some owner) ]
                @ where
                @ [
                    `Rule Rule.Platform_matrix;
                    `Distros distros;
                    `Error error;
                    `Old None;
                    `New new_;
                    `Confidence "medium";
                    `Note note;
                    `Keys (keys_of fails);
                    `Jobs (variants fails);
                  ])
            in
            (match !advice with Some a -> r.advice <- Some a | None -> ());
            Some r)
  end

let matrix_rules ?(unknown = []) ?(unsure = []) ?run jobs
    (earlier : Suggestion.t list) match_ pr_packages =
  let unknown = matrix_groups unknown match_ in
  let done_ =
    List.map (fun r -> (Suggestion.get r.Suggestion.failing, r.dep)) earlier
  in
  let groups =
    List.stable_sort
      (fun (a, _) (b, _) -> compare (key_str a) (key_str b))
      (matrix_groups jobs match_)
  in
  List.concat_map
    (fun ((target', revdep, kind), js) ->
      let target = Option.value ~default:"" target' in
      let pkg = match revdep with Some r when r <> "" -> r | _ -> target in
      let label = group_label ~pkg ~kind ~revdep ~target in
      let group_unknown =
        Option.value ~default:[]
          (List.assoc_opt (target', revdep, kind) unknown)
      in
      (* the failures [unsure] of (see below) are not known to be
         experimental-only failures either *)
      let exp =
        let unsure_here, sure =
          List.partition (fun j -> List.memq j unsure) js
        in
        experimental_only ~earlier
          ~group_unknown:(group_unknown @ unsure_here)
          ~label ~pkg ~kind sure
      in
      let fails = real_fails js in
      if fails = [] then exp
      else begin
        (* Who has to change: a failing dependency (named by CI, or found in
           the log's ERROR block), or the package itself. *)
        let named = Util.dedup (List.map (job_culprit earlier pkg) fails) in
        let culprit = match named with [ Some d ] -> Some d | _ -> None in
        let owner = Option.value ~default:pkg culprit in
        let tests_only =
          kind = Kind.Tests
          || List.for_all (fun j -> j.category = Category.Build_or_test) fails
        in
        let where = Where.pr_or_other owner (List.mem owner pr_packages) in
        let g = { label; pkg; culprit; owner; tests_only; where } in
        let passes = real_passes js in
        let bs, js, fails =
          match builder_specific ~earlier ~run g ~passes fails with
          | Some (r, tj) ->
              let keep j = not (List.memq j tj) in
              ([ r ], List.filter keep js, List.filter keep fails)
          | None -> ([], js, fails)
        in
        (* The failures [unsure] of: unread, on a builder and distribution
           whose image the CI broke (#29582: ocaml-option-llvm.1's on day10's
           fedora-45, beyond --max, made a pattern of cygwin, fedora-45 and
           msys2). Not a failure of the package, nor a pass: unknown, as the
           CI's failures. After the day10 twins: a pass of the main builder
           still says the package builds there. *)
        let doubtful = List.filter (fun j -> List.memq j unsure) fails in
        let js, fails, group_unknown =
          let keep j = not (List.memq j doubtful) in
          (List.filter keep js, List.filter keep fails, group_unknown @ doubtful)
        in
        let co, consumed = compiler_option_rule ~earlier g js fails in
        let js, fails =
          let keep j = not (List.memq j consumed) in
          (List.filter keep js, List.filter keep fails)
        in
        exp @ bs @ co
        @ Option.to_list
            (pattern_rule ~earlier ~done_ g ~passes ~group_unknown js fails)
      end)
    groups

let dependency_re = Rx.v {|the dependency \S+|}
let in_re = Rx.v {|\(in (\S+)\)|}

(* An experimental-only entry's platforms, without the dependency its
   failure is in: the packages whose own check fails there (conf-gtk4 on
   FreeBSD, #31054) and those that fail in it are one pattern. *)
let exp_platforms error =
  List.hd (Util.split_on ~maxsplit:1 "; the failure is in " error)

let collapse_systemic ?(threshold = 5) (out : Suggestion.t list) =
  let sig_ r =
    let rule = r.rule in
    let pattern =
      if rule = Some Rule.Platform_matrix then
        List.hd (Util.split_on ~maxsplit:1 ": " (Suggestion.str r.error))
      else if rule = Some Rule.Experimental_only then
        exp_platforms (Suggestion.str r.error)
      else Suggestion.str r.error
    in
    ( rule,
      Rx.sub dependency_re "a dependency" pattern,
      if rule = Some Rule.Compiler_matrix then
        List.hd (Util.split_on "   " (Suggestion.str_field r.Suggestion.new_))
      else "" )
  in
  List.concat_map
    (fun ((rule, pattern, _), rs) ->
      (* Not compiler-option: the option's package and where the fix goes
         (upstream or the package) are each package's. *)
      if List.length rs < threshold || rule = Some Rule.Compiler_option then rs
      else begin
        let names =
          sorted_strings
            (List.map
               (fun r ->
                 List.hd
                   (Util.split_on ~maxsplit:1 " ["
                      (Suggestion.str r.Suggestion.variant)))
               rs)
        in
        let culprits =
          Util.counter
            (List.filter
               (fun f -> not (List.mem f names))
               (List.map
                  (fun r -> Suggestion.str_field r.Suggestion.failing)
                  rs))
        in
        let r0 = List.hd rs in
        if rule = Some Rule.Experimental_only then
          (* One entry, still not blocking, whose place is the most
             conservative of theirs: upstream when a log shows an error in the
             code (with that example), else nothing to fix, with medium
             confidence when a cause is not known. *)
          let base r =
            let b, m, _ =
              Util.partition (Suggestion.str r.Suggestion.note) exp_head_end
            in
            b ^ m
          in
          let detail r =
            let n = Suggestion.str r.Suggestion.note in
            String.trim (Util.slice ~start:(String.length (base r)) n)
          in
          let upstream = List.filter (fun r -> exp_cause_of r = Code_cause) rs
          and unknown =
            List.filter (fun r -> exp_cause_of r = Unknown_cause) rs
          in
          (* a package may have an entry per kind of cause *)
          let packages l =
            List.length
              (Util.dedup
                 (List.map
                    (fun r ->
                      List.hd
                        (Util.split_on ~maxsplit:1 " ["
                           (Suggestion.str r.Suggestion.variant)))
                    l))
          in
          let in_dep =
            List.filter
              (fun r ->
                Util.contains
                  (Suggestion.str r.Suggestion.error)
                  "; the failure is in ")
              rs
          in
          let error =
            pattern
            ^
            if in_dep = [] then ""
            else if packages in_dep = List.length names then
              "; the failure is in a dependency"
            else
              Printf.sprintf "; the failure is in a dependency for %d of them"
                (packages in_dep)
          in
          let cons =
            match (upstream, unknown) with
            | r :: _, _ | [], r :: _ -> r
            | [], [] -> r0
          in
          let note =
            base r0
            ^
            match upstream with
            | r :: _ ->
                Printf.sprintf
                  " %d of the %d packages fail with an error in the code, for \
                   upstream to fix; %s: %s"
                  (packages upstream) (List.length names)
                  (Suggestion.str_field r.failing)
                  (detail r)
            | [] when unknown <> [] ->
                Printf.sprintf " The cause is not known for %d of them."
                  (packages unknown)
            | [] -> ""
          in
          [
            Suggestion.make
              ([
                 `Variant
                   (Printf.sprintf "%d packages [experimental-only]"
                      (List.length names));
                 `Failing
                   (Some
                      (String.concat ", " (Util.take 6 names)
                      ^ if List.length names > 6 then " ..." else ""));
               ]
              @ Where.fix_where
                  (Option.value ~default:Where_kind.Nothing cons.where_kind)
                  (Suggestion.str cons.fix_in)
              @ [
                  `Rule Rule.Experimental_only;
                  `Experimental true;
                  `Error error;
                  `Confidence
                    (Option.value ~default:"high"
                       (Suggestion.get cons.confidence));
                  `Note note;
                  `Keys (List.concat_map (fun r -> r.Suggestion.keys) rs);
                  `Jobs
                    (Ci.merge_jobs []
                       (List.concat_map
                          (fun r -> Suggestion.list r.Suggestion.jobs)
                          rs));
                ]);
          ]
        else
          let error, note =
            if rule = Some Rule.Builder_specific then
              ( List.hd (Util.split_on ~maxsplit:1 ";" pattern) ^ ".",
                r0.Suggestion.note )
            else begin
              let error = Util.rstrip ~chars:"." pattern ^ "." in
              let code, _, hint =
                Util.partition (Suggestion.str_field r0.Suggestion.new_) "   "
              in
              let m = Rx.fullmatch in_re (String.trim hint) in
              let fix =
                match m with
                | Some m when code <> "" ->
                    Printf.sprintf "Possible fix, in %s: `%s`." (Rx.group m 1)
                      code
                | _ ->
                    if code <> "" then
                      Printf.sprintf "Possible fix for each package: `%s`" code
                      ^
                      if String.trim hint <> "" then
                        " " ^ String.trim hint ^ "."
                      else "."
                    else Suggestion.str r0.advice
              in
              let prefix =
                if culprits <> [] then
                  (if List.length culprits = 1 then
                     "The failure is in a dependency: "
                   else "The failure is in dependencies: ")
                  ^ String.concat ", "
                      (List.map
                         (fun (d, n) ->
                           Printf.sprintf "%s (%s)" d
                             (Words.counted n "package"))
                         (Util.take 3 culprits))
                  ^ ". "
                else ""
              in
              (error, Some (prefix ^ fix))
            end
          in
          let entry =
            Suggestion.make
              ([
                 `Variant
                   (Printf.sprintf "%d packages [%s]" (List.length rs)
                      (Option.fold ~none:"" ~some:Rule.to_string rule));
                 `Failing
                   (Some
                      (String.concat ", " (Util.take 6 names)
                      ^ if List.length names > 6 then " ..." else ""));
               ]
              @ (if rule = Some Rule.Builder_specific then
                   Where.fix_where Ci (Suggestion.str r0.fix_in)
                 else
                   Where.fix_where Unknown
                     "the PR, a shared dependency, or the CI")
              @ [
                  `Rule
                    (Rule.systemic
                       (Option.value ~default:(Rule.of_string "") rule));
                  `Error error;
                  `Confidence "medium";
                  `Keys (List.concat_map (fun r -> r.Suggestion.keys) rs);
                  `Jobs
                    (Ci.merge_jobs []
                       (List.concat_map
                          (fun r -> Suggestion.list r.Suggestion.jobs)
                          rs));
                ])
          in
          entry.note <- note;
          (match culprits with
          | [ (d, n) ]
            when rule <> Some Rule.Builder_specific && n = List.length rs ->
              (* Every package fails through the same dependency: the fix goes there (shown as such). *)
              entry.failing_dep <- Some d;
              entry.where_kind <- Some Other_package;
              entry.where_pkg <- Set d
          | _ -> ());
          [ entry ]
      end)
    (Util.group_by sig_ out)
