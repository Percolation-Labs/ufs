class Recollectd < Formula
  desc "Durable bitemporal record engine (UFS) with Raft consensus and live console"
  homepage "https://github.com/Percolation-Labs/ufs"
  head "https://github.com/Percolation-Labs/ufs.git", branch: "main"

  depends_on "dune" => :build
  depends_on "ocaml" => :build
  depends_on "pkg-config" => :build
  depends_on "protobuf" => :build
  depends_on "rust" => :build

  def install
    system "dune", "build", "--profile", "release",
           "bin/recollectd.exe",
           "bin/ufs.exe",
           "applications/postgres/recollect_project.exe"

    bin.install "_build/default/bin/recollectd.exe" => "recollectd"
    bin.install "_build/default/bin/ufs.exe" => "ufs"
    bin.install "_build/default/applications/postgres/recollect_project.exe" => "recollect_project"
  end

  test do
    assert_match "--endpoint-file", shell_output("#{bin}/recollectd --help")
    assert_match "ufs ask", shell_output("#{bin}/ufs --help")
    assert_match "--feed-cursor", shell_output("#{bin}/recollect_project --help")
  end
end
