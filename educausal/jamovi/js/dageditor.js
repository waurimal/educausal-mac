// 인과 그래프 입력 상자(EduIRT qeditor.js를 줄여 만듦). 실행 버튼 또는 Ctrl+Shift+Enter로 code 옵션에 반영한다.
const events = {
    editor_creating(ui) {
        let el = ui.syntax.el;
        el.style.display = 'flex';
        el.style.flexDirection = 'column';
        el.insertAdjacentHTML('beforeend', `
            <div style="display:flex;flex-direction:column;gap:6px;width:100%;">
                <div style="font-size:12px;color:#555;line-height:1.5;">
                    화살표 — 한 줄에 하나 이상. 예) ses -&gt; program &nbsp;/&nbsp; ses -&gt; score &nbsp;/&nbsp; program -&gt; score<br>
                    이어 쓰기: A -&gt; B -&gt; C &nbsp; 관찰하지 못한 공통 원인: A &lt;-&gt; B &nbsp; 위치(선택): ses @ 1, 1 &nbsp; 주석: #
                </div>
                <textarea class="ec-text" spellcheck="false" wrap="off"
                    style="width:100%;min-height:150px;box-sizing:border-box;padding:6px 8px;font-family:Consolas,'D2Coding',monospace;
                           font-size:13px;line-height:1.45;border:1px solid #b8b8b8;border-radius:2px;resize:vertical;"></textarea>
                <div style="display:flex;align-items:center;gap:10px;">
                    <button class="ec-run" type="button" style="padding:3px 14px;border:1px solid #3e6da9;background:#3e6da9;color:#fff;border-radius:2px;cursor:pointer;font-size:12px;">실행</button>
                    <span style="font-size:11px;color:#777;">Ctrl + Shift + Enter</span>
                    <span class="ec-state" style="font-size:11px;color:#b05a00;"></span>
                </div>
            </div>`);
        this.$text = el.querySelector('.ec-text');
        this.$state = el.querySelector('.ec-state');
        this.runSyntax = () => {
            ui.view.model.options.beginEdit();
            ui.code.setValue(this.$text.value);
            ui.toggle.setValue( ! ui.toggle.value());
            ui.view.model.options.endEdit();
            this.$state.textContent = '';
        };
        el.querySelector('.ec-run').addEventListener('click', () => this.runSyntax());
        this.$text.addEventListener('input', () => {
            this.$state.textContent = this.$text.value !== (ui.code.value() || '') ? '실행하지 않은 변경이 있습니다' : '';
        });
        this.$text.addEventListener('keydown', (event) => {
            if (event.keyCode === 13 && (event.ctrlKey || event.metaKey) && event.shiftKey) {
                this.runSyntax();
                event.preventDefault();
            }
            event.stopPropagation();
        });
    },
    update(ui, event) {
        if ( ! this.$text)
            return;
        let id = (event && event.id !== undefined) ? event.id : null;
        if (id === null || this._analysisId !== id) {
            this._analysisId = id;
            this.$text.value = ui.code.value() || '';
            this.$state.textContent = '';
        }
    }
};
module.exports = events;
