import test from 'node:test';
import assert from 'node:assert/strict';
import { safeShinyReturnPath } from '../lib/shiny-oauth.js';

const base = 'https://shiny.kylecoombs.com';

test('preserves allowlisted course-app return paths', () => {
  assert.equal(safeShinyReturnPath('/class-job-market/?view=cold-call-slide', base),
               '/class-job-market/?view=cold-call-slide');
  assert.equal(safeShinyReturnPath('https://shiny.kylecoombs.com/class-job-market?view=cold-call-slide', base),
               '/class-job-market/?view=cold-call-slide');
  assert.equal(safeShinyReturnPath('/review-quiz/', base), '/review-quiz/');
  assert.equal(safeShinyReturnPath('https://shiny.kylecoombs.com/review-quiz', base), '/review-quiz/');
  assert.equal(safeShinyReturnPath('/bonus-pot/', base), '/bonus-pot/');
  assert.equal(safeShinyReturnPath('https://shiny.kylecoombs.com/bonus-pot', base), '/bonus-pot/');
  assert.equal(safeShinyReturnPath('/prisoners-dilemma/', base), '/prisoners-dilemma/');
  assert.equal(safeShinyReturnPath('https://example.com/prisoners-dilemma/', base), '/class-job-market/');
  assert.equal(safeShinyReturnPath('/student-lite/', base), '/student-lite/');
  assert.equal(safeShinyReturnPath('https://shiny.kylecoombs.com/student-lite', base), '/student-lite/');
});

test('rejects external, unrelated, and unrecognized return routes', () => {
  assert.equal(safeShinyReturnPath('https://example.com', base), '/class-job-market/');
  assert.equal(safeShinyReturnPath('/live-wordcloud/', base), '/class-job-market/');
  assert.equal(safeShinyReturnPath('/student-lite/../class-job-market/?view=admin', base), '/class-job-market/');
  assert.equal(safeShinyReturnPath('https://example.com/student-lite/', base), '/class-job-market/');
  assert.equal(safeShinyReturnPath('/class-job-market/?view=admin', base), '/class-job-market/');
});
