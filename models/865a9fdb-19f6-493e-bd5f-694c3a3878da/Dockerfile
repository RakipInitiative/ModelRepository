# Knowledge Graph Generation Evaluation (benchmark / evaluation model) on the shared Python base (bases/python-3.12).
# The model declares Python 3.11.14 and the packages below in its packages.json (written 2026-11); the base runs 3.12 and ships
# pandas 2.2.3, numpy 2.2.4, matplotlib 3.10.1. The declared versions are installed on top, the check fails the build if
# any installed version differs. The LLM client libraries (OpenAI, Anthropic, Gemini, Mistral) are model-specific.
# Hugging Face models go through the OpenAI client (openai package, router.huggingface.co), no extra package.
FROM harbor.cloudferro-dev.risk-ai-cloud.com/fskx-base/python-3.12@sha256:d17a7d550130c2e19a40235282be689fb70ed7d22fadc31583092b3335a630b6

RUN /usr/local/bin/pip install --no-cache-dir \
    pandas==3.1.0 numpy==2.4.6 matplotlib==3.11.2 \
    openai==2.54.0 google-genai==2.33.0 anthropic==0.75.0 mistralai==1.9.11 \
 && /usr/local/bin/python -c "\
from importlib.metadata import version; \
want = {'pandas': '3.1.0', 'numpy': '2.4.6', 'matplotlib': '3.11.2', 'openai': '2.54.0', 'google-genai': '2.33.0', 'anthropic': '0.75.0', 'mistralai': '1.9.11'}; \
got = {k: version(k) for k in want}; \
assert got == want, got; \
import pandas, numpy, matplotlib, openai, anthropic, mistralai; from google import genai"

ADD . /containerscripts
ADD fskx /fskx
ENTRYPOINT . ./containerscripts/entrypoint.sh
