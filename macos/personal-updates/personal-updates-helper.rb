# typed: false
# frozen_string_literal: true

# `brew personal-updates-helper MODE REQUEST': the Homebrew side of
# bin/personal-updates. `personal-updates install-helper' links this file into
# the local tap benthamite/local as cmd/personal-updates-helper.rb, so it runs
# inside Homebrew's own process with Homebrew's environment intact. It used to
# run through `brew ruby', which re-executes Ruby after Homebrew has deleted
# HOMEBREW_MACOS_ARM_DEFAULT_PREFIX from the environment, so the default
# cellar became "/Cellar" and bottles that rely on it looked unusable.

require "abstract_command"
require "json"

module Homebrew
  module Cmd
    class PersonalUpdatesHelper < AbstractCommand
      cmd_args do
        description <<~EOS
          Internal helper of bin/personal-updates in Pablo's dotfiles: observe pending
          updates, plan earlier releases, and install through the age guard. <mode> is
          observe, aged-plan, install-aged or upgrade; <request> is a JSON file.
        EOS
        named_args number: 2
        hide_from_man_page!
      end

      def run
        require Pathname(__FILE__).realpath.dirname.parent.parent/"bin/personal-updates-brew.rb"
        mode, request_path = args.named
        PersonalUpdatePolicy.main(mode, JSON.parse(File.read(request_path)))
      end
    end
  end
end
