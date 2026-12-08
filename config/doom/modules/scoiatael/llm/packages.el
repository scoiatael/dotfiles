;;; modules/scoiatael/llm/packages.el -*- lexical-binding: t; -*-

(when (modulep! +agent)
  (package! acp :recipe '(:host github :repo "xenodium/acp.el" :files ("acp*.el")) :pin "041470ecff003630e03f061584d41071c36f0124")
  (package! agent-shell :recipe '(:host github :repo "xenodium/agent-shell" :files ("agent-shell*.el")) :pin "065448f84feb6a769ff9e6dcbf63a64e1c906578"))

(when (modulep! +hutch)
  (package! hutch :recipe '(:host github :repo "adjaecent/magit-hutch")) :pin "dd0191f06558f8238017f9c207ce129bb5f06fc6")
