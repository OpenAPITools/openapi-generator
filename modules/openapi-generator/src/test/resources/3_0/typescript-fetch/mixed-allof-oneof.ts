import {
    NamedPet, NamedPetFromJSON, NamedPetToJSON, NamedPetCommonFromJSON, PetCatFromJSON,
    InlineBase, InlineAlternative, ClosedPetFromJSON, ClosedPetToJSON,
    MaybePetFromJSON, MaybePetToJSON, instanceOfMaybePet,
} from './models';

// @ts-expect-error missing the allOf member's required field
const noId: NamedPet = { name: 'Kit', meow: 'hi' };
// @ts-expect-error missing the enclosing schema's required field
const noName: NamedPet = { id: '1', meow: 'hi' };
// @ts-expect-error no alternative
const noBranch: NamedPet = { id: '1', name: 'Kit' };
// @ts-expect-error missing the inline allOf field
const noLabel: InlineBase = { id: '1', bark: 'woof' };
const bird: InlineAlternative = { id: '2', chirp: 'tweet' };

if (!instanceOfMaybePet(null) || MaybePetToJSON(MaybePetFromJSON(null)) !== null) {
    throw new Error('Expected null to match exactly one branch');
}

const created_at = '2025-01-01T00:00:00.000Z';
for (const sound of [{ meow: 'hi' }, { bark: 'woof' }]) {
    const input = { id: '1', name: 'Kit', note: null, state: 'paid', created_at, ...sound };
    const pet = NamedPetFromJSON(input);
    if (pet.id !== input.id || pet.name !== input.name || pet.note !== null ||
            pet.createdAt?.toISOString() !== created_at || pet.state !== input.state) {
        throw new Error('Missing or unconverted common fields');
    }
    const wire = NamedPetToJSON(pet);
    for (const [key, value] of Object.entries(input)) {
        if (wire[key] !== value) throw new Error('Lost field ' + key);
    }
}
const closed = ClosedPetToJSON(ClosedPetFromJSON({ id: '1', name: 'Kit', meow: 'hi' }));
if (closed.name !== 'Kit' || closed.meow !== 'hi') throw new Error('Lost overlapping fields');
if (NamedPetCommonFromJSON({ owner: 'Alice' }).owner !== 'Alice' || PetCatFromJSON({ code: 'K' }).code !== 'K') {
    throw new Error('Replaced an unrelated model');
}
