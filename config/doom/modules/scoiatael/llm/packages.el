;;; modules/scoiatael/llm/packages.el -*- lexical-binding: t; -*-
(when (modulep! +hutch)
  (package! hutch :recipe '(:host github :repo "adjaecent/magit-hutch")) :pin "dd0191f06558f8238017f9c207ce129bb5f06fc6")

(when (modulep! +companion)
  (package! acp :recipe '(:host github :repo "xenodium/acp.el" :files ("acp*.el")) :pin "d88257acea098a4777366a42c177a27f0b2ca103")
  (package! shell-maker :recipe '(:host github :repo "xenodium/shell-maker" ) :pin "6745635b4f5e62c3fe07a0f09b8dd4d92b79839d")
  (package! agent-shell :recipe '(:host github :repo "xenodium/agent-shell" :files ("agent-shell*.el")) :pin "439f06176ce7429fd29405fa7766b8fddaeecce7"))
