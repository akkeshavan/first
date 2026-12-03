# Homebrew formula for First compiler.
#
# Installs pre-built binaries from GitHub Releases — no compilation needed.
# Installs: firstc, fir, first-lsp (bin); stdlib .first files (lib/first/).
#
# Install:
#   brew tap akkeshavan/first
#   brew install first-compiler
#
# Upgrade:
#   brew upgrade first-compiler
#
# Uninstall:
#   brew uninstall first-compiler

class FirstCompiler < Formula
  desc "First programming language compiler — functional, proven, native"
  homepage "https://github.com/akkeshavan/first"
  version "0.5.4"

  # Pre-built binaries — no C++ toolchain required.
  on_macos do
    if Hardware::CPU.arm?
      url "https://github.com/akkeshavan/first/releases/download/v0.5.3/first-compiler-0.5.3-Darwin-arm64.tar.gz"
      sha256 "924b7cb3cadccc2e50788dbe708316698ac0ff7931e3c64ed334ede36bceab8b"
    else
      url "https://github.com/akkeshavan/first/releases/download/v0.5.3/first-compiler-0.5.3-Darwin-arm64.tar.gz"
      sha256 "924b7cb3cadccc2e50788dbe708316698ac0ff7931e3c64ed334ede36bceab8b"
    end
  end

  # Build from source (developers / CI only)
  head "https://github.com/akkeshavan/first.git", branch: "main"

  # Build-from-source dependencies — only needed with --HEAD
  depends_on "cmake" => [:build, :optional]
  depends_on "llvm" => :optional
  depends_on "antlr4-cpp-runtime" => :optional
  depends_on "antlr" => [:build, :optional]
  depends_on "bdw-gc" => :optional

  def install
    if build.head?
      # Build from source (--HEAD path)
      antlr_bin = Formula["antlr"].opt_bin
      ENV.prepend_path "PATH", antlr_bin
      llvm_cmake_dir = "#{Formula["llvm"].opt_lib}/cmake/llvm"
      system "cmake", "-S", ".", "-B", "build",
                      "-DCMAKE_BUILD_TYPE=Release",
                      "-DCMAKE_INSTALL_PREFIX=#{prefix}",
                      "-DLLVM_DIR=#{llvm_cmake_dir}",
                      "-DBUILD_TESTS=OFF",
                      "-DBUILD_EXAMPLES=OFF",
                      "-DFIRST_USE_GC=ON"
      system "cmake", "--build", "build"
      system "cmake", "--install", "build", "--component", "first"
      fir = "tools/fir"
      bin.install fir => "fir" if File.exist?(fir)
    else
      # Homebrew chdir's into the extracted tarball root automatically.
      # Tarball layout: usr/local/{bin,lib/first/*.first,lib/*.a,include/}
      bin.install Dir["usr/local/bin/*"]
      (lib/"first").mkpath
      (lib/"first").install Dir["usr/local/lib/first/*.first"] if Dir.exist?("usr/local/lib/first")
      lib.install Dir["usr/local/lib/*.a"] if !Dir["usr/local/lib/*.a"].empty?
      include.install Dir["usr/local/include/*"] if Dir.exist?("usr/local/include")
    end
  end

  test do
    assert_match(/firstc version #{version}/, shell_output("#{bin}/firstc --version"))
    (testpath/"hello.first").write <<~EOS
      import "Prelude"
      interaction main() -> Unit {
        println("Hello from First");
      }
    EOS
    system bin/"firstc", "hello.first", "-o", "hello"
    assert_predicate testpath/"hello", :exist?
    assert_equal "Hello from First\n", shell_output("./hello")
  end
end
