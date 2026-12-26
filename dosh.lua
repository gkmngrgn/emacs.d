local config_dir = "~/.config/emacs/"

cmd.add_task {
  name = "setup",
  description = "setup my emacs",
  command = function()
    cmd.run("mkdir -p " .. config_dir)
    cmd.copy("*.el", config_dir)
  end
}
