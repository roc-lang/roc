platform ""
		requires {
			[Model : model] for main : {
				init : model,
				update : model, I64 -> Model,
				render : model -> I64
			}
		}
    exposes []
    packages {}
    provides { "roc_main": main }

main : { init : Model, }

main : { init : Model, upupdate : Model, I64 -> Model, render : Model -> I64 }
main = { crash "todo" }
