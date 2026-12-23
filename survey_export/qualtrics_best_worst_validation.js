Qualtrics.SurveyEngine.addOnReady(function() {
  var qContainer = this.getQuestionContainer();
  var inputs = qContainer.querySelectorAll('input[type="radio"]');

  inputs.forEach(function(radio) {
    radio.addEventListener('change', function() {
      var row = this.closest('tr');
      if (!row) return;
      var rowRadios = row.querySelectorAll('input[type="radio"]');
      rowRadios.forEach(function(other) {
        if (other !== radio && other.checked) {
          other.checked = false;
        }
      });
    });
  });
});
