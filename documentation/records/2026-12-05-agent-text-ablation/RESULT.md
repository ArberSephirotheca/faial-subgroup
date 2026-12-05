# Result

Medians of the 0-20 total over 6 runs each: A 5, B 17, C 18. By the
pre-registered rule (keep a larger set only if it beats the smaller one by
2), the process text and the domain text were deleted from AGENTS.md, and
drf/README.md and inference/README.md were deleted. No run read any doc.
All six runs that changed nothing (four in A, two in B) cited the
"reproduce on real CUDA before you change the analysis" rule after the shell
was refused or a build timed out. The harness refused compound shell commands
and ran nine sessions on eight cores, so every condition worked under
friction; the medians measure the text under that friction.
