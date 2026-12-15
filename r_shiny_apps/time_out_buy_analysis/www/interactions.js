
(function () {

    // Left-click: select equipment
    document.addEventListener("click", function (event) {

        const button = event.target.closest(".buy-item");

        if (!button) return;

        event.preventDefault();
        event.stopPropagation();

        const itemId = button.dataset.item;
        const inputId = button.dataset.selectInput;

        if (!itemId || !inputId) return;

        if (window.Shiny) {

            window.Shiny.setInputValue(
                inputId,
                {
                    item: itemId,
                    eventId: Date.now() + Math.random()
                },
                { priority: "event" }
            );

        }

    }, true);


    // Right-click: deselect equipment
    document.addEventListener("contextmenu", function (event) {

        const button = event.target.closest(".buy-item");

        if (!button) return;

        event.preventDefault();
        event.stopPropagation();

        const itemId = button.dataset.item;
        const inputId = button.dataset.deselectInput;

        if (!itemId || !inputId) return;

        if (window.Shiny) {

            window.Shiny.setInputValue(
                inputId,
                {
                    item: itemId,
                    eventId: Date.now() + Math.random()
                },
                { priority: "event" }
            );

        }

    }, true);

})();
