# PetFinder.my · AI Fur Good

**PawPost** helps an adopter send a thank-you postcard to the person who fostered their pet. The browser suggests a portrait from a small photo set. If the two best pictures are close, the adopter decides. English and Bahasa Melayu are available.

[Try PawPost](https://fowobajek.github.io/pawpost/) · [Source and model](https://github.com/fowobajek/pawpost) · [Watch the demo](https://youtu.be/ox3yakbNbzM) · [Public notebook](https://www.kaggle.com/code/fowobajek/pawpost-which-photo-deserves-the-star?scriptVersionId=391163572) · [Main Track entry](https://www.kaggle.com/competitions/petfinder-ai-fur-good/writeups/pawpost-a-postcard-for-the-next-rescue)

## Why one pass?

I chose MobileNetV3-Large for on-device scoring. A second mirrored pass increased validation AUROC from 0.9302 to 0.9319 but doubled inference work. The single pass met the prespecified 0.003 tolerance and keeps the editor lighter.

The selected model achieved **0.9310 AUROC** on 1,504 held-out photos in the Kaggle notebook, with a 95% interval of 0.9173–0.9443. This reused benchmark measures portrait ranking. The hackathon judges the whole product separately. All payments and shelters in the demo are simulated. Fundraising impact has yet to be measured.

## Try it without uploading a photo

Open the app and use one of the sample rolls. Compare the suggested portrait with your own choice, write a message and download the card. The [browser check](https://fowobajek.github.io/pawpost/#check) uses synthetic inputs to compare browser and notebook scores.

The [release](https://github.com/fowobajek/pawpost/tree/7f9940a89062ffe6fb25a4158afb7f672f96f46e) contains only the improved model weights. Competition photographs and individual predictions are excluded.

[All three projects](../README.md)
