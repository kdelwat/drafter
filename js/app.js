import setData from "../data/sets/mkm/card-data.json";
import draftData from "../data/draft_mkm.json";
import cardRatings from "../data/sets/mkm/card-ratings-all.json";

import {Elm} from '../src/Main.elm';

Elm.Main.init({
    node: document.getElementById('myapp'),
    flags: {
        setData: JSON.stringify(setData),
        draftData: JSON.stringify(draftData),
        cardRatings: JSON.stringify(cardRatings)
    }
});
