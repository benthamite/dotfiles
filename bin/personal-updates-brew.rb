# frozen_string_literal: true

# Runs inside Homebrew (see the end of this file): checks the objects Homebrew
# actually installs, rather than approving a package name that a later
# resolver can interpret differently.
require "json"
require "digest"
require "cmd/upgrade"
require "formulary"
require "cask/cask_loader"

module PersonalUpdatePolicy
  class Rejected < StandardError; end

  def self.canonical(value)
    case value
    when Hash
      value.transform_keys(&:to_s).sort.to_h.transform_values { |v| canonical(v) }
    when Array
      value.map { |v| canonical(v) }
    else
      value
    end
  end

  def self.checked?(checksum)
    checksum.to_s.match?(/\A[0-9a-f]{64}\z/)
  end

  # The bottle Homebrew would pour on this host. Bottles built from a pinned
  # VCS source (git tag, svn revision) carry the only download checksum.
  def self.host_bottle_checksum(formula)
    formula.bottle_specification.collector.specification_for(Utils::Bottles.tag)&.checksum
  end

  def self.describe(kind, item)
    if kind == "brew_formula"
      version = item.pkg_version.to_s
      artifact = [version, item.urls_hash, item.bottle_hash]
      # HEAD builds cannot identify an immutable release. A checked source
      # download or a checked host bottle can; the install guard already refuses
      # source builds, so a bottle checksum alone is sufficient identity.
      supported = !item.head? && (checked?(item.stable&.checksum) || checked?(host_bottle_checksum(item)))
    else
      version = item.version.to_s
      checksum = item.sha256.to_s
      artifact = [version, checksum, item.url.to_s]
      supported = version != "latest" && checked?(checksum)
    end
    {"name" => item.full_name, "available" => version,
     "artifact" => supported ? Digest::SHA256.hexdigest(JSON.generate(canonical(artifact))) : nil}
  end

  # The minimum dependency versions recorded in the tab of the bottle Homebrew
  # would pour, keyed by full name, as FormulaInstaller#determine_bottle_tab_attributes
  # reads them; nil when there is no host bottle or its tab cannot be read.
  def self.bottle_minimums(formula)
    bottle = formula.bottle
    return nil unless bottle

    bottle.fetch_tab(quiet: true)
    deps = bottle.tab_attributes.fetch("runtime_dependencies", nil)
    deps.is_a?(Array) ? deps.to_h { |dep| [dep["full_name"], dep] } : nil
  rescue => e
    # Conservative, not permissive: without minimums every outdated
    # dependency counts as upgraded with the item, so more is deferred.
    warn "personal-updates: no bottle tab for #{formula.full_name} (#{e.class}); counting all outdated dependencies"
    nil
  end

  # Dependencies Homebrew would install or upgrade together with the item.
  # This mirrors FormulaInstaller#expand_dependencies_for_formula_once: a
  # runtime dependency is upgraded only when the installed version is older
  # than the minimum recorded in the item's bottle tab; a satisfied one is
  # skipped but its own dependencies are still expanded (Dependable::SKIP), so
  # an outdated dependency below a current one can be upgraded with the item.
  # Counting every outdated dependency instead starved packages for weeks:
  # some dependency in a large tree almost always has a release younger than
  # the waiting period (2026-11: gtk+3 deferred 33 days by a rotating set).
  # Without a readable tab, every outdated dependency counts (the installer
  # then has no minimum either). A cask install brings formulae without a
  # linked installation and casks that are not installed
  # (Cask::Installer#missing_cask_and_formula_dependencies).
  def self.pending_dependencies(kind, item)
    pending = []
    if kind == "brew_formula"
      minimums = nil
      minimums_read = false
      upgraded = item.recursive_dependencies do |_dependent, dep|
        next Dependable::PRUNE if dep.test? || dep.optional? || dep.build?
        next Dependable::SKIP if dep.satisfied?

        unless minimums_read
          minimums = bottle_minimums(item)
          minimums_read = true
        end
        minimum = minimums&.fetch(dep.name, nil)
        version = minimum && minimum["version"].to_s
        Dependable::SKIP if version && !version.empty? &&
                            dep.satisfied?(minimum_version: Version.new(version),
                                           minimum_revision: minimum["revision"]&.to_i)
      end
      upgraded.each { |dep| pending << ["brew_formula", dep.to_formula, false] }
    else
      Array(item.depends_on.formula).each do |dep|
        formula = Formulary.factory(dep)
        pending << ["brew_formula", formula, formula.any_version_installed? && formula.optlinked?]
      end
      Array(item.depends_on.cask).each do |dep|
        cask = Cask::CaskLoader.load(dep)
        pending << ["brew_cask", cask, cask.installed?]
      end
    end
    pending
  end

  # Whether Homebrew itself would upgrade the installed cask to CASK: the test
  # Cask::Upgrade applies to a named cask before it does anything. For a cask
  # that updates itself Homebrew compares the installed application's bundle
  # version in its own way, which can disagree with bin/personal-updates
  # (2026-11-29: Brave's bundle is 157.1.99.57 for release 1.99.57; Homebrew
  # read it as newer than cask 1.100.58.0 and refused, failing the job). The
  # lanes ask first and defer such a cask instead of attempting it.
  def self.homebrew_outdated?(cask)
    !cask.outdated_version(greedy: true).nil?
  end

  def self.observe(request)
    result = {"brew_formula" => {}, "brew_cask" => {}}
    visit = lambda do |kind, item|
      name = item.full_name
      return if result.fetch(kind).key?(name)

      entry = result.fetch(kind)[name] = describe(kind, item)
      entry["homebrew_outdated"] = homebrew_outdated?(item) if kind == "brew_cask" && item.installed?
      dependencies = pending_dependencies(kind, item)
      pending = dependencies.reject { |_, _, satisfied| satisfied }
      entry["pending_deps"] = pending.map { |dep_kind, dep, _| "#{dep_kind}/#{dep.full_name}" }.sort
      if kind == "brew_formula"
        entry["pending_minimums"] = pending_minimums(item, pending.map { |_, dep, _| dep })
      end
      dependencies.each { |dep_kind, dep, _| visit.call(dep_kind, dep) }
    end
    request.each do |kind, updates|
      updates.each do |entry|
        item = kind == "brew_formula" ? Formulary.factory(entry.fetch("name")) : Cask::CaskLoader.load(entry.fetch("name"))
        visit.call(kind, item)
        # Keep the observed outdated name as an alias (core casks use full taps).
        result.fetch(kind)[entry.fetch("name")] = result.fetch(kind).fetch(item.full_name)
      end
    end
    result
  end

  # Homebrew installs only a formula's newest release, so waiting for the
  # newest release to age starved every formula released more often than the
  # waiting period (awscli, almost daily). homebrew/core's history keeps every
  # earlier release: the commit "NAME: update VERSION bottle." publishes its
  # bottles, which stay downloadable. These helpers find the newest release
  # published before CUTOFF and load it as Homebrew would have then.
  def self.core_formula_path(name)
    core = CoreTap.instance
    paths = Dir.glob(core.path/"Formula/**/#{name}.rb")
    raise Rejected, "#{name} is not a homebrew/core formula" unless paths.length == 1

    Pathname(paths.first)
  end

  # Newest first. A release newer than the installed one was published after
  # the installed one's recipe commit, which its receipt records as
  # source_modified_time; reading history only from then keeps this to well
  # under a second per formula instead of about two minutes. A keg poured
  # from a bottle file records no source time, so all history is read.
  def self.published_releases(name, path)
    keg = Formulary.factory(name).any_installed_keg
    since = keg && Tab.for_keg(keg).source_modified_time.to_i
    window = since&.positive? ? ["--since=#{Time.at(since - 86_400).utc.iso8601}"] : []
    log = Utils.safe_popen_read("git", "-C", CoreTap.instance.path.to_s, "log", "--format=%H %cI %s", *window, "--",
                                path.relative_path_from(CoreTap.instance.path).to_s)
    log.lines.filter_map do |line|
      commit, time, subject = line.chomp.split(" ", 3)
      next unless subject == "#{name}: update #{subject[/ update (\S+) bottle\.\z/, 1]} bottle."

      [commit, Time.iso8601(time)]
    end
  end

  # NAME's recipe at COMMIT, as a homebrew/core formula. To install it, pass
  # RECIPE_DIR: the recipe is written there and loaded from that file.
  # Homebrew hands a formula's path to child processes (post-install), and
  # homebrew-core's own file holds the newest recipe: node 26.13.1_2 loaded
  # from it ran 26.13.1_4's post-install, which failed on the missing
  # 26.13.1_4 keg (2026-11-28).
  def self.formula_at(name, path, commit, recipe_dir = nil)
    contents = Utils.safe_popen_read("git", "-C", CoreTap.instance.path.to_s, "show",
                                     "#{commit}:#{path.relative_path_from(CoreTap.instance.path)}")
    return Formulary.from_contents(name, path, contents) unless recipe_dir

    file = Pathname(recipe_dir)/"#{name}@#{commit[0, 12]}"/"#{name}.rb"
    file.dirname.mkpath
    file.write(contents)
    Formulary.from_contents(name, file, contents, tap: CoreTap.instance)
  end

  # The newest release of NAME published before CUTOFF, if it is newer than
  # the installed one.
  def self.aged_release(name, cutoff)
    path = core_formula_path(name)
    installed = Formulary.factory(name).any_installed_version
    published_releases(name, path).each do |commit, time|
      next if time > cutoff

      formula = formula_at(name, path, commit)
      if installed && formula.pkg_version <= installed
        raise Rejected, "no release newer than the installed #{installed} was published before the cutoff"
      end
      raise Rejected, "release #{formula.pkg_version} has no bottle for this host" unless formula.bottle

      return [formula, commit, time]
    end
    raise Rejected, "no release was published before the cutoff"
  end

  # The minimum version of each pending dependency recorded in FORMULA's
  # bottle tab, as a PkgVersion string; nil where the tab records none, in
  # which case Homebrew installs the dependency's newest release.
  def self.pending_minimums(formula, pending)
    minimums = pending.any? ? (bottle_minimums(formula) || {}) : {}
    pending.to_h do |dep|
      minimum = minimums[dep.full_name]
      version = minimum && minimum["version"].to_s
      ["brew_formula/#{dep.full_name}",
       version && !version.empty? ? PkgVersion.new(Version.new(version), minimum["revision"].to_i).to_s : nil]
    end
  end

  # For each requested formula, its newest release published before the
  # cutoff, the dependencies installing it brings and their minimums, its
  # and which of the given minimum versions it satisfies.
  # Casks: homebrew-cask's history keeps every earlier cask file. The cask as
  # it stood at the cutoff is its newest release published that long ago
  # (the commit that introduced it is no later than the cutoff).
  def self.core_cask_path(token)
    tap = CoreCaskTap.instance
    paths = Dir.glob(tap.path/"Casks/**/#{token}.rb")
    raise Rejected, "#{token} is not a homebrew/cask cask" unless paths.length == 1

    Pathname(paths.first)
  end

  def self.cask_at(token, path, commit)
    tap = CoreCaskTap.instance
    contents = Utils.safe_popen_read("git", "-C", tap.path.to_s, "show",
                                     "#{commit}:#{path.relative_path_from(tap.path)}")
    Cask::CaskLoader::FromContentLoader.new(contents, tap:).load(config: nil)
  end

  def self.aged_cask(token, cutoff)
    path = core_cask_path(token)
    relative = path.relative_path_from(CoreCaskTap.instance.path).to_s
    git = ["git", "-C", CoreCaskTap.instance.path.to_s, "log", "--format=%H %cI"]
    line = Utils.safe_popen_read(*git, "-1", "--until=#{cutoff.utc.iso8601}", "--", relative).chomp
    raise Rejected, "no version was published before the cutoff" if line.empty?

    commit, time = line.split(" ", 2)
    cask = cask_at(token, path, commit)
    installed = Cask::CaskLoader.load(token).installed_version.to_s
    if cask.version.to_s == installed
      raise Rejected, "the installed #{installed} is its newest version published before the cutoff"
    end
    # The receipt's version reappearing after the cutoff means it is newer.
    Utils.safe_popen_read(*git, "#{commit}..HEAD", "--", relative).lines.each do |later|
      if cask_at(token, path, later.split.first).version.to_s == installed
        raise Rejected, "the installed #{installed} is newer than its newest version published before the cutoff"
      end
    end
    raise Rejected, "version #{cask.version} has no checksum" unless checked?(cask.sha256.to_s)

    [cask, commit, Time.iso8601(time)]
  end

  def self.aged_cask_plan(token, cutoff)
    cask, commit, time = aged_cask(token, cutoff)
    pending = pending_dependencies("brew_cask", cask).reject { |_, _, satisfied| satisfied }
    describe("brew_cask", cask).merge(
      "commit" => commit, "published" => time.utc.iso8601, "url" => cask.url.to_s,
      "auto_updates" => cask.auto_updates ? true : false,
      "homebrew_outdated" => homebrew_outdated?(cask),
      "pending_deps" => pending.map { |dep_kind, dep, _| "#{dep_kind}/#{dep.full_name}" }.sort,
      "pending_minimums" => {}, "satisfies" => {}
    )
  end

  def self.aged_plan(request)
    cutoff = Time.iso8601(request.fetch("cutoff"))
    casks = request.fetch("casks", []).to_h do |token|
      [token, aged_cask_plan(token, cutoff)]
    rescue Rejected, ErrorDuringExecution, Cask::CaskError => e
      [token, {"error" => e.message}]
    end
    formulae = request.fetch("items").to_h do |name, minimums|
      formula, commit, time = aged_release(name, cutoff)
      pending = pending_dependencies("brew_formula", formula).map { |_, dep, _| dep }
      entry = describe("brew_formula", formula).merge(
        "commit" => commit, "published" => time.utc.iso8601,
        "pending_deps" => pending.map { |dep| "brew_formula/#{dep.full_name}" }.sort,
        "pending_minimums" => pending_minimums(formula, pending),
        "satisfies" => minimums.to_h { |minimum| [minimum, formula.pkg_version >= PkgVersion.parse(minimum)] }
      )
      [name, entry]
    rescue Rejected, ErrorDuringExecution, FormulaUnavailableError => e
      [name, {"error" => e.message}]
    end
    {"brew_formula" => formulae, "brew_cask" => casks}
  end

  # Download (checksum-verified) the bottles of planned earlier releases,
  # {name: commit}, and return where each is.
  def self.fetch_earlier(request)
    request.to_h do |name, commit|
      formula = formula_at(name, core_formula_path(name), commit)
      formula.bottle.fetch(quiet: true)
      [name, formula.bottle.cached_download.to_s]
    end
  end

  # Install the planned earlier releases in order, each through the guard.
  def self.install_aged(request)
    configure(request.fetch("allowed"))
    request.fetch("items").each do |item|
      name = item.fetch("name")
      if item["kind"] == "brew_cask"
        cask = cask_at(name, core_cask_path(name), item.fetch("commit"))
        upgraded = Cask::Upgrade.upgrade_casks!(cask, args: Homebrew::CLI::Args.new, greedy: true, require_sha: true)
        abort "Homebrew did not upgrade #{name} to #{cask.version}; its messages above say why" unless upgraded
        abort "Homebrew reported a failure installing #{name} #{cask.version}" if Homebrew.failed?
        next
      end
      formula = formula_at(name, core_formula_path(name), item.fetch("commit"), request.fetch("recipe_dir"))
      installers = Homebrew::Upgrade.formula_installers([formula], flags: [])
      raise Rejected, "Delayed update refused: no installer for #{name} #{formula.pkg_version}" if installers.empty?

      Homebrew::Upgrade.upgrade_formulae(installers, cleanup: false)
      # Not a refusal: Homebrew's own messages above say what failed.
      abort "Homebrew reported a failure installing #{name} #{formula.pkg_version}" if Homebrew.failed?
    end
  end

  def self.install_guards
    FormulaInstaller.prepend(FormulaGuard)
    Cask::Installer.prepend(CaskGuard)
    Cask::Upgrade.singleton_class.prepend(CaskUpgradeGuard)
  end

  def self.main(mode, request)
    case mode
    when "observe"
      puts JSON.generate(observe(request))
    when "aged-plan"
      puts JSON.generate(aged_plan(request))
    when "fetch-earlier"
      puts JSON.generate(fetch_earlier(request))
    when "install-aged"
      install_guards
      begin
        install_aged(request)
      rescue Rejected => e
        abort e.message
      end
    when "upgrade"
      configure(request.fetch("allowed"))
      install_guards
      upgrade_args = request.fetch("upgrade_args")
      Homebrew::Cmd::UpgradeCmd.new(upgrade_args).run
      exit(1) if Homebrew.failed?
      # Homebrew only warns, and exits 0, when it declines to upgrade a named
      # cask ("no newer app version was detected"). The lanes defer a cask
      # Homebrew says it would decline, so a cask still behind here is a
      # refusal the plan did not predict: fail rather than report an upgrade
      # that did not happen.
      if upgrade_args.include?("--cask")
        cask = Cask::CaskLoader.load(upgrade_args.last)
        if cask.installed_version.to_s != cask.version.to_s
          abort "Homebrew did not upgrade #{cask.token} to #{cask.version}; its messages above say why"
        end
      end
      exit(0)
    else
      abort "Unknown personal-updates Homebrew operation"
    end
  end

  def self.configure(allowed)
    @allowed = allowed
    @predecessors = {}
    @restoring = nil
  end

  def self.restoration_identity(cask)
    Digest::SHA256.hexdigest(JSON.generate([cask.full_name, cask.version.to_s, cask.sha256.to_s, cask.url.to_s]))
  end

  def self.with_predecessor(cask)
    key = cask.object_id
    previous = @predecessors[key]
    @predecessors[key] = [cask, restoration_identity(cask)]
    yield
  ensure
    previous ? @predecessors[key] = previous : @predecessors.delete(key)
  end

  def self.with_restoration(cask)
    registered = @predecessors[cask.object_id]
    unless registered && registered[0].equal?(cask) && registered[1] == restoration_identity(cask)
      raise Rejected, "Delayed update refused: cask restoration is not the recorded predecessor"
    end
    previous = @restoring
    @restoring = registered
    begin
      yield
    ensure
      @restoring = previous
    end
  end

  def self.check!(kind, item)
    if kind == "brew_cask" && @restoring && @restoring[0].equal?(item) &&
       @restoring[1] == restoration_identity(item)
      return
    end
    actual = describe(kind, item)
    expected = @allowed.fetch(kind, {}).fetch(actual.fetch("name"), nil)
    unless expected && actual["artifact"] &&
           expected["available"] == actual["available"] && expected["artifact"] == actual["artifact"]
      raise Rejected, "Delayed update refused: #{kind}/#{actual['name']} #{actual['available']} is not age-qualified with this artifact"
    end
  end

  # A formula installer can be created for an implicit dependency or dependent.
  # Validate before initialization/fetch, and again before its install operation.
  module FormulaGuard
    def initialize(formula, *args, **kwargs)
      PersonalUpdatePolicy.check!("brew_formula", formula)
      super
    end

    def install(...)
      PersonalUpdatePolicy.check!("brew_formula", formula)
      raise PersonalUpdatePolicy::Rejected, "Delayed update refused: source builds cannot retain an immutable recipe" unless pour_bottle?
      super
    end

    def build(...)
      raise PersonalUpdatePolicy::Rejected, "Delayed update refused: bottle failure cannot fall back to a source build"
    end

    def install_dependency(dep, dep_formula = dep.to_formula)
      PersonalUpdatePolicy.check!("brew_formula", dep_formula)
      super
    end
  end

  module CaskGuard
    def revert_upgrade(...)
      PersonalUpdatePolicy.with_restoration(cask) { super }
    end

    def fetch(...)
      PersonalUpdatePolicy.check!("brew_cask", cask)
      super
    end

    def install_artifacts(...)
      PersonalUpdatePolicy.check!("brew_cask", cask)
      super
    end
  end

  # An upgrade may uninstall the old cask before installing the new one.
  module CaskUpgradeGuard
    def upgrade_cask(old_cask, new_cask, ...)
      PersonalUpdatePolicy.check!("brew_cask", new_cask)
      PersonalUpdatePolicy.with_predecessor(old_cask) { super }
    end
  end
end

# The Homebrew command `brew personal-updates-helper MODE REQUEST' (from
# macos/personal-updates/personal-updates-helper.rb, linked into a tap) runs
# this inside Homebrew's own process. Run directly, the file is the same entry
# point for the tests' stand-in Homebrew.
if $PROGRAM_NAME == __FILE__
  mode, request_path = ARGV
  PersonalUpdatePolicy.main(mode, JSON.parse(File.read(request_path)))
end
