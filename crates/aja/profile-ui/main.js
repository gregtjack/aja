import { mount } from 'svelte';
import Report from './Report.svelte';

const profile = JSON.parse(document.getElementById('profile').textContent);
mount(Report, { target: document.querySelector('main'), props: { profile } });
