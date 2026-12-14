{ den, ... }:
{
  den.aspects.neovim = {
    includes = [
      (den.batteries.unfree [
        "YankRing.vim"
      ])
    ];
    homeManager =
      {
        config,
        lib,
        pkgs,
        ...
      }:
      {
        programs.yazi = {
          enable = true;
          shellWrapperName = "y";
          settings = {
            tasks = {
              image_bound = [
                65535
                65535
              ];
            };
          };
        };
        programs.neovim = {
          withRuby = true;
          withPython3 = true;
          enable = true;
          viAlias = true;
          vimAlias = true;
          vimdiffAlias = true;
          withNodeJs = true;
          coc = {
            enable = true;
          };
          plugins = with pkgs.vimPlugins; [
            (pkgs.callPackage ./_neovim/smart-splits-backend-wezterm.nix { })
            {
              plugin = smart-splits-nvim;
              config = (builtins.readFile ../../config/neovim/smart-splits.lua);
              type = "lua";
            }
            YankRing-vim
            vim-nix
            telescope-manix
            {
              plugin = telescope-nvim;
              config = ''
                local builtin = require('telescope.builtin')
                vim.keymap.set('n', ';', builtin.find_files, { desc = "Find file" })
                vim.keymap.set('n', '<leader>g', builtin.live_grep, { desc = "Grep in project" })
                vim.keymap.set('n', '<leader>b', builtin.buffers, { desc = "Switch buffer" })
                vim.keymap.set('n', '<leader>h', builtin.help_tags, { desc = "Search help" })
                vim.keymap.set('n', '<leader>t', builtin.treesitter, { desc = "Symbols in buffer" })

                local telescope = require('telescope')
                telescope.load_extension('manix')
                vim.keymap.set('n', '<leader>nn', telescope.extensions.manix.manix, { desc = "Search nix docs" })
                vim.keymap.set('n', '<leader>nw', function()
                  telescope.extensions.manix.manix({ cword = true })
                end, { desc = "Nix docs for word under cursor" })
              '';
              type = "lua";
            }
            {
              plugin = which-key-nvim;
              config = ''
                local wk = require("which-key")
                -- Mappings defined elsewhere carry their own desc; this adds groups and leader-only shortcuts.
                wk.add({
                  { "<leader>f", group = "file" },
                  { "<leader>ff", "<cmd>Telescope find_files<cr>", desc = "Find file" },
                  { "<leader>fn", "<cmd>enew<cr>", desc = "New file" },
                  { "<leader>fs", "<cmd>w<cr>", desc = "Write" },
                  { "<leader>fd", "<cmd>Yazi cwd<cr>", desc = "File manager in working directory" },
                  { "<leader>w", proxy = "<c-w>", group = "windows" },
                  { "<leader><leader>", group = "swap buffer" },
                  { "<leader>e", group = "explore (mini.files)" },
                  { "<leader>p", group = "pick (mini.pick)" },
                  { "<leader>n", group = "nix docs (manix)" },
                  { "<A-;>", desc = "Toggle comment", mode = "v" },
                })
              '';
              type = "lua";
            }
            nvim-treesitter
            tender-vim
            lightline-vim
            minimap-vim
            {
              plugin = mini-nvim;
              config =
                (lib.strings.concatMapStrings
                  (plugin: ''
                    require('${plugin}').setup()
                  '')
                  [
                    "mini.ai" # [[id:04024110-7404-407d-b7f9-9e3817acd9db][mini-ai]]
                    "mini.operators"
                    "mini.pairs"
                    "mini.bracketed"
                    "mini.files"
                    "mini.pick"
                  ]
                )
                + ''
                  vim.keymap.set('n', '<leader>ee', function()
                    MiniFiles.open(vim.api.nvim_buf_get_name(0))
                  end, { desc = "Explore at current file" })
                  vim.keymap.set('n', '<leader>ed', function() MiniFiles.open() end, { desc = "Explore working directory" })
                  vim.keymap.set('n', '<leader>er', function() MiniFiles.open(nil, true) end, { desc = "Resume last explorer" })

                  vim.keymap.set('n', '<leader>pf', MiniPick.builtin.files, { desc = "Pick file" })
                  vim.keymap.set('n', '<leader>pg', MiniPick.builtin.grep_live, { desc = "Live grep" })
                  vim.keymap.set('n', '<leader>pb', MiniPick.builtin.buffers, { desc = "Pick buffer" })
                  vim.keymap.set('n', '<leader>ph', MiniPick.builtin.help, { desc = "Pick help tag" })
                  vim.keymap.set('n', '<leader>pr', MiniPick.builtin.resume, { desc = "Resume last picker" })
                '';
              type = "lua";
            }
            {
              plugin = yazi-nvim;
              config = ''
                local yazi = require("yazi")
                vim.keymap.set("n", "<leader>-", function()
                  yazi.yazi()
                end, { desc = "File manager at current file" })
              '';
              type = "lua";
            }
            {
              plugin = catppuccin-nvim;
              config = "colorscheme catppuccin-frappe";
              type = "viml";
            }
            {
              plugin = vim-startify;
              config = "let g:startify_change_to_vcs_root = 0";
              type = "viml";
            }
            {
              plugin = ale;
              config = ''
                let g:ale_use_neovim_diagnostics_api = 0
                let g:ale_sign_column_always = 1
              '';
              type = "viml";
            }
            vim-surround
            vim-repeat
            vim-unimpaired
            vim-commentary
          ];
          extraPackages = with pkgs; [
            code-minimap
            manix
          ];
          extraConfig = ''
            " If you have vim >=8.0 or Neovim >= 0.1.5
            if (has("termguicolors"))
             set termguicolors
            endif

            " For Neovim 0.1.3 and 0.1.4
            let $NVIM_TUI_ENABLE_TRUE_COLOR=1

            syntax enable

            let mapleader = " "
            let maplocalleader = ","

            " line numbers
            set numberwidth=3
            set number
            set relativenumber

            vmap <A-;> <Plug>Commentary
          '';
        };
        home.activation.createNvimDirectory = config.lib.dag.entryAfter [ "writeBoundary" ] ''
          test -d ~/.local/state/nvim/swap/ || mkdir -p ~/.local/state/nvim/swap/
          chown -R $(whoami) ~/.local/state/nvim/swap/
        '';
      };
  };
}
