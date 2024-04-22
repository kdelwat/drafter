import setData from "../data/otj.json";
import draftData from "../data/example_draft.json";

import {Elm} from '../src/Main.elm';

Elm.Main.init({
    node: document.getElementById('myapp'),
    flags: {setData: JSON.stringify(setData), draftData: JSON.stringify(draftData)}
});
